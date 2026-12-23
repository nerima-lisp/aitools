;;;;
;;;; Write-protocol recovery. RECOVER/K runs before every command; a `batch`
;;;; element runs it only when PENDING-INTENTS-P finds a record.
;;;; CALL-WITH-WORKSPACE-LOCK/K recovers again for every writer: another process
;;;; may die after a command's startup recovery, and a write planned from the
;;;; disk before that process's record is settled would be overwritten when the
;;;; record is rolled forward later.
;;;;
;;;; The common case costs one readdir of `commit/`. Otherwise, under the
;;;; workspace lock (a live writer holds it for its whole op, so any record
;;;; still present once the lock is ours belongs to a dead process):
;;;;
;;;;   complete record   -> %COMPLETE-INTENT, the same idempotent code the
;;;;                        writer runs after its commit point: rolled-forward
;;;;   incomplete record -> delete the temp files line 1 names, then the
;;;;                        record; the workspace was never touched: discarded
;;;;   complete record naming .git, the state directory, or a path behind a
;;;;   symlink out of the root -> the record only: discarded (this store
;;;;                        would never have written it)
;;;;
;;;; A crash during recovery leaves either the record (and the next run
;;;; repeats the same idempotent work) or nothing.
(in-package #:aitools.store.application)

(defun %intent-names (store)
  (sort (remove-if-not (lambda (name)
                         (let ((length (length name)))
                           (and (> length 5) (string= ".json" name :start2 (- length 5)))))
                       (%io store list-directory (commit-directory (store-state-directory store))))
        #'string<))

(defun pending-intents-p (store)
  "Whether `commit/` holds a record, for one readdir and no lock. The record may
belong to a live writer."
  (not (null (%intent-names store))))

(defun %recover-intent (store name)
  "Recover the record NAME in `commit/`; returns (op-id . action). A complete
record naming a path the store must not write (%INTENT-VIOLATION: it was not
written by this store, e.g. forged in a state directory an agent could
reach) is discarded without touching the workspace."
  (let* ((path (join-path (commit-directory (store-state-directory store)) name))
         (text (handler-case (octets-string (%io store read-file path))
                 ;; A torn multi-byte sequence can only be in an unfinished
                 ;; line, which DECODE-INTENT already treats as incomplete.
                 (sb-int:character-decoding-error () ""))))
    (multiple-value-bind (status intent) (decode-intent text)
      (let ((op-id (if intent (intent-op-id intent) (subseq name 0 (- (length name) 5)))))
        (ecase status
          (:complete (%recover-complete-intent store path op-id intent))
          (:incomplete (%discard-incomplete-intent store path op-id intent)))))))
(defun %recover-complete-intent (store path op-id intent)
  ;; A replaced checkpoint target is an I/O failure, not an invalid
  ;; intent to discard. Keep the durable record for operator recovery.
  (dolist (step (intent-steps intent))
    (when (and (member (intent-step-op step) '(:mkdir :chmod))
               (intent-step-identity step))
      (%check-directory-identity store step)))
  (if (%intent-violation store intent)
      (progn
        (%io store unlink path)
        (cons op-id "discarded"))
      (progn
        (%complete-intent store intent :recovered t)
        (cons op-id "rolled-forward"))))
(defun %discard-incomplete-step (store op-id step)
  (let ((temp (intent-step-temp step)))
    (when (and temp (null (%path-violation store temp)))
      (let ((temp-path (%workspace-path store temp)))
        (unless (eq (%kind-at store temp-path) :absent)
          (%io store unlink temp-path)))
      (fault-point :recovery-after-discard op-id))))
(defun %discard-incomplete-intent (store path op-id intent)
  (when intent
    (dolist (step (intent-steps intent))
      (%discard-incomplete-step store op-id step)))
  (%io store unlink path)
  (cons op-id "discarded"))
(defun %recover-pending-intents (store)
  "Recover each record in `commit/`, stopping at the first that fails. The
caller holds the workspace lock. Returns (values entries failure): the
(op-id . action) list, and the STORE-COMMITTED-ERROR of the failed record or NIL."
  (let ((entries '()))
    (dolist (name (%intent-names store) (values (nreverse entries) nil))
      (handler-case (push (%recover-intent store name) entries)
        (store-io-error (condition)
          (return (values (nreverse entries) (%as-committed-error condition name))))))))

(aitools.kernel.domain:define-flow
    (%notify-recovery-entry/k entry &key on-rolled-forward on-discarded)
  (declare (type function on-rolled-forward on-discarded))
  (if (string= (cdr entry) "rolled-forward")
      (aitools.kernel.domain:flow-continue :on-rolled-forward (car entry))
      (aitools.kernel.domain:flow-continue :on-discarded (car entry))))

(aitools.kernel.domain:define-flow
    (recover/k store &key (lock-timeout-ms +default-lock-timeout-ms+)
               on-rolled-forward on-discarded on-none on-busy
               (on-failed (lambda (condition entries)
                            (declare (ignore entries))
                            (error condition))))
  "Recover unfinished write-protocol intents.

Call ON-ROLLED-FORWARD (op-id) or ON-DISCARDED (op-id) after releasing the
workspace lock for each recovered entry. On success, return the (op-id . action)
list. Call ON-NONE () when no entries remain or STORE is temporary (its records
belong to the workspace's own store), without acquiring the lock if STORE is
temporary or the initial scan is empty, or after releasing it if the locked scan is empty. Call
ON-BUSY () if acquisition times out without taking the lock. ON-FAILED
(condition entries) receives the committed error and entries recovered before
failure after lock release; the default signals that condition."
  (declare (type function on-rolled-forward on-discarded on-none on-busy on-failed))
  (if (or (store-temporary store) (not (pending-intents-p store)))
      (aitools.kernel.domain:flow-continue :on-none)
      (let ((entries '())
            (failure nil))
        (let ((lock-result
                (aitools.kernel.domain:flow-call
                    (%call-with-unsettled-workspace-lock/k store lock-timeout-ms)
                  (:on-acquired ()
                    (multiple-value-setq (entries failure) (%recover-pending-intents store))
                    :acquired)
                  (:on-timeout ()
                    :timeout))))
          (if (eq lock-result :timeout)
              (aitools.kernel.domain:flow-continue :on-busy)
              (progn
                (dolist (entry entries)
                  (aitools.kernel.domain:flow-call
                      (%notify-recovery-entry/k entry)
                    (:on-rolled-forward (op-id)
                      (aitools.kernel.domain:flow-continue :on-rolled-forward op-id))
                    (:on-discarded (op-id)
                      (aitools.kernel.domain:flow-continue :on-discarded op-id))))
                (cond
                  (failure
                   (aitools.kernel.domain:flow-continue :on-failed failure entries))
                  ((null entries)
                   (aitools.kernel.domain:flow-continue :on-none))
                  (t entries))))))))

(defun %as-committed-error (condition name)
  "CONDITION as the STORE-COMMITTED-ERROR of the record NAME: a failure to
discard a record is reported the same way as a failure to roll one forward."
  (if (typep condition 'store-committed-error)
      condition
      (make-condition 'store-committed-error
                      :op-id (subseq name 0 (- (length name) 5))
                      :operation (store-io-error-operation condition)
                      :path (store-io-error-path condition)
                      :errno (store-io-error-errno condition)
                      :detail (store-io-error-detail condition))))

(defvar *recovery-observer* (constantly nil)
  "Called with the non-empty (op-id . action) list that taking the workspace
lock recovered, while the lock is held.")

(defun %refuse-blocked-lock (failure)
  "Signal FAILURE, the STORE-COMMITTED-ERROR of another writer's record, as a
plain STORE-IO-ERROR: the op it names is not the op of the caller that wanted
the lock."
  (error 'store-io-error
         :operation "recover"
         :path (store-io-error-path failure)
         :errno (store-io-error-errno failure)
         :detail (format nil "unfinished operation ~A blocks this write: ~A failed~@[: ~A~]"
                         (store-committed-error-op-id failure)
                         (store-io-error-operation failure)
                         (store-io-error-detail failure))))

(defun %settle-pending-intents (store)
  (multiple-value-bind (entries failure) (%recover-pending-intents store)
    (when entries
      (funcall *recovery-observer* entries))
    (when failure
      (%refuse-blocked-lock failure))))

(aitools.kernel.domain:define-flow
    (call-with-workspace-lock/k store timeout-ms &key on-acquired on-timeout)
  "Hold the workspace lock around ON-ACQUIRED and return its value. No record
of a dead writer is pending when ON-ACQUIRED runs: each is recovered first and
reported to *RECOVERY-OBSERVER*. When one cannot be recovered, signal
STORE-IO-ERROR without calling ON-ACQUIRED.
A nested call leaves `commit/` alone, since a record there may be the holder's
own. So does a STORE-TEMPORARY store, whose root is not the one records name.
Call ON-TIMEOUT when retry exhaustion or the deadline prevents acquisition
(environment.busy)."
  (declare (type function on-acquired on-timeout))
  (let ((settle (not (or (store-temporary store)
                         (member (lock-file-path (store-state-directory store)) *held-locks*
                                 :test #'string=)))))
    (aitools.kernel.domain:flow-call
        (%call-with-unsettled-workspace-lock/k store timeout-ms)
      (:on-acquired ()
        (when settle
          (%settle-pending-intents store))
        (aitools.kernel.domain:flow-continue :on-acquired))
      (:on-timeout ()
        (aitools.kernel.domain:flow-continue :on-timeout)))))

(defmacro with-workspace-lock
    ((store timeout-ms &key on-timeout) &body body)
  `(aitools.kernel.domain:flow-call
       (call-with-workspace-lock/k ,store ,timeout-ms)
     (:on-acquired ()
       ,@body)
     (:on-timeout ()
       ,on-timeout)))
