;;;;
;;;; `tx diff` and `tx commit`. Commit holds the
;;;; workspace lock and the tx lock, checks the write set and the read set
;;;; against the disk, and then runs the whole staged state through the write protocol
;;;; as ONE op whose intent record also names the tx directory: the tx is
;;;; removed during the op's completion, so a crash after the commit point
;;;; can never leave a tx that would then conflict with its own result.
(in-package #:aitools.store.application)

(defun %tx-diff-result (store entry)
  (let* ((path (tx-path-path entry))
         (base (tx-path-base entry))
         (staged (tx-path-staged entry))
         (base-kind (entry-state-kind base))
         (staged-kind (entry-state-kind staged)))
    (flet ((content (state)
             (when (eq (entry-state-kind state) :file)
               (read-blob store (entry-state-hash state)))))
      (make-change-result :path
                          path
                          :action
                          (cond
                            ((eq staged-kind :absent) :deleted)
                            ((eq staged-kind :symlink) :linked)
                            ((eq base-kind :absent) :created)
                            ((and (eq base-kind staged-kind) (equal (entry-state-hash base) (entry-state-hash staged)))
                             (if (and (eq staged-kind :file)
                                      (entry-state-mtime staged))
                                 :modified
                                 :mode-changed))
                            (t :modified))
                          :before
                          base
                          :after
                          staged
                          :before-content
                          (content base)
                          :after-content
                          (content staged)))))

(defun %changed-entries (index)
  (sort
   (loop for entry being the hash-values of (tx-index-paths index)
         when (tx-staged-changed-p entry)
           collect entry)
   #'string<
   :key
   #'tx-path-path))

(defun %recheck-tx-symlink-targets (store index protected-p)
  "Refuse INDEX's staged symlinks whose parent is reached through a symlink or
whose target SYMLINK-TARGET-ESCAPES-P refuses in the state being committed."
  (let* ((view (%make-store-view store index))
         (aliases (%staged-symlink-aliases view))
         (checker
          (make-archive-symlink-prefix-checker view "" nil :deletions-visible t)))
    (unwind-protect
        (dolist (entry (%tx-commit-symlink-entries index))
          (let ((path (tx-path-path entry))
                (target (entry-state-target (tx-path-staged entry))))
            (%recheck-tx-symlink-path checker path ".")
            (when (or (not (stringp target))
                      (zerop (length target))
                      (find (code-char 0) target)
                      (symlink-target-escapes-p view path target protected-p :aliases aliases))
              (%tx-commit-symlink-refuse path))))
      (funcall checker :finish))))

(aitools.kernel.domain:define-flow
 (tx-diff/k store tx-id &key on-diff on-not-found)
 "ON-DIFF (results) with a CHANGE-RESULT from `base` to `staged` for
every path the tx changes, sorted by path, carrying both contents for the
caller's diff. ON-NOT-FOUND ()."
 (declare (type function on-diff on-not-found))
 (if (%tx-exists-p store tx-id)
     (aitools.kernel.domain:flow-continue :on-diff
                                          (mapcar
                                           (lambda (entry)
                                             (%tx-diff-result store entry))
                                           (%changed-entries
                                            (nth-value 1 (%load-tx store tx-id)))))
     (aitools.kernel.domain:flow-continue :on-not-found)))

(defun %tx-commit-requests (store index)
  "Requests reproducing INDEX's staged states on a disk that equals `base`:
everything but deletions in path order (parents first), then deletions in
reverse path order (contents before their directory)."
  (let ((writes '())
        (deletions '()))
    (dolist (entry (%changed-entries index))
      (let ((path (tx-path-path entry))
            (base (tx-path-base entry))
            (staged (tx-path-staged entry)))
        (ecase (entry-state-kind staged)
          (:absent (push (delete-request path) deletions))
          (:file
           (push
            (cond
              ((not
                (and (eq (entry-state-kind base) :file)
                     (string= (entry-state-hash base) (entry-state-hash staged))))
               (write-file-request path
                                   (read-blob store (entry-state-hash staged))
                                   :mode
                                   (entry-state-mode staged)
                                   :mtime
                                   (entry-state-mtime staged)
                                   :provisional-mtime
                                   (entry-state-provisional staged)))
              ((entry-state-mtime staged)
               (mtime-request path
                              (entry-state-mtime staged)
                              :mode
                              (entry-state-mode staged)
                              :provisional-mtime
                              (entry-state-provisional staged)))
              (t (chmod-request path (entry-state-mode staged))))
            writes))
          (:directory
           (push
            (if (eq (entry-state-kind base) :directory)
                (chmod-request path (entry-state-mode staged))
                (mkdir-request path :mode (entry-state-mode staged)))
            writes))
          (:symlink
           (push (symlink-request path (entry-state-target staged)) writes)))))
    (append (nreverse writes) deletions)))

(aitools.kernel.domain:define-flow
 (tx-commit/k store
              tx-id
              argv
              protected-p
              &key
              ignore-stale-reads
              (lock-timeout-ms +default-lock-timeout-ms+)
              on-committed
              on-rejected
              on-not-found
              on-busy)
 "Commit the tx. PROTECTED-P is as for SYMLINK-TARGET-ESCAPES-P.
Continuations, after the locks are released:
  ON-COMMITTED (op-id results)  as for COMMIT-CHANGES/K; all changes in the
                                tx are recorded as one journal operation with
                                OP-ID (NIL for an empty tx, which is removed)
  ON-REJECTED (code message &rest keys)
                                refusal.target-changed with :CONFLICTS (the
                                write and read conflicts; nothing written),
                                or environment.io
  ON-NOT-FOUND () / ON-BUSY ()."
 (declare (type function on-committed on-rejected on-not-found on-busy))
 (aitools.kernel.domain:flow-call
  (%run-under-tx-locks store
                       tx-id
                       lock-timeout-ms
                       (lambda ()
                         (multiple-value-bind (meta index ops reads)
                             (%load-tx store tx-id)
                           (declare (ignore meta ops))
                           (let ((conflicts
                                  (tx-commit-conflicts index
                                                       reads
                                                       (lambda (path)
                                                         (workspace-state store
                                                                          path))
                                                       :ignore-stale-reads
                                                       ignore-stale-reads)))
                             (if conflicts
                                 (lambda ()
                                   (aitools.kernel.domain:flow-continue
                                    :on-rejected
                                    "refusal.target-changed"
                                    (format nil
                                            "~D path~:P changed outside tx ~A"
                                            (length conflicts)
                                            tx-id)
                                    :conflicts
                                    conflicts))
                                 (let ((requests
                                        (%tx-commit-requests store index)))
                                   (if (null requests)
                                       (progn
                                         (%delete-tx-directory store tx-id)
                                         (collect-garbage store)
                                         (lambda ()
                                           (aitools.kernel.domain:flow-continue
                                            :on-committed
                                            nil
                                            '())))
                                       (aitools.kernel.domain:flow-call
                                        (%plan-and-commit/k store
                                                            argv
                                                            requests
                                                            :tx-id
                                                            tx-id
                                                            ;; Disk planning may reject a swapped parent first;
                                                            ;; check the archive boundary before planning too.
                                                            :preflight-check
                                                            (lambda ()
                                                              (%recheck-tx-symlink-targets
                                                               store
                                                               index
                                                               protected-p))
                                                            :precommit-check
                                                            (lambda ()
                                                              (%recheck-tx-symlink-targets
                                                               store
                                                               index
                                                               protected-p)))
                                        (:on-committed (op-id results)
                                                       (lambda ()
                                                         (aitools.kernel.domain:flow-continue
                                                          :on-committed
                                                          op-id
                                                          results)))
                                        (:on-rejected (code message)
                                                      (lambda ()
                                                        (aitools.kernel.domain:flow-continue
                                                         :on-rejected
                                                         code
                                                         message)))))))))))
  (:on-busy () (aitools.kernel.domain:flow-continue :on-busy))
  (:on-not-found () (aitools.kernel.domain:flow-continue :on-not-found))))
