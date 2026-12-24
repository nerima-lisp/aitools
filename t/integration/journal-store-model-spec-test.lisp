(in-package #:aitools.journal.test)

;;; The write protocol's mkdir, chmod and link against the state of
;;; t/models/WriteCacheAndBgLifecycle.tla: InvCacheScopedToLock and
;;; InvIntentGuarded, with a crash at the commit point and recovery.
(cl-weave/spec:defspec store-operation-model ()
  (:variables op phase dir mode link)
  (:init (op :none) (phase :idle) (dir :absent) (mode #o644) (link :absent))
  (:action mkdir (:guard (eq phase :idle)) (:next (op :mkdir) (phase :committed) (dir :directory)))
  (:action chmod (:guard (eq phase :idle)) (:next (op :chmod) (phase :committed) (mode #o600)))
  (:action link (:guard (eq phase :idle)) (:next (op :link) (phase :committed) (link :symlink)))
  (:action crash-mkdir (:guard (eq phase :idle)) (:next (op :mkdir) (phase :crashed)))
  (:action crash-chmod (:guard (eq phase :idle)) (:next (op :chmod) (phase :crashed)))
  (:action crash-link (:guard (eq phase :idle)) (:next (op :link) (phase :crashed)))
  (:action recover
    (:guard (eq phase :crashed))
    (:next (dir (if (eq op :mkdir) :directory dir)) (mode (if (eq op :chmod) #o600 mode))
           (link (if (eq op :link) :symlink link)) (phase :committed)))
  ;; The next writer settles a pending record before its guard reads the disk.
  (:action stale-guard
    (:next (dir (if (and (eq phase :crashed) (eq op :mkdir)) :directory dir))
           (mode (if (and (eq phase :crashed) (eq op :chmod)) #o600 mode))
           (link (if (and (eq phase :crashed) (eq op :link)) :symlink link))
           (phase (if (eq phase :crashed) :committed phase))))
  (:action undo
    (:guard (eq phase :committed))
    (:next (phase :undone) (dir :absent) (mode #o644) (link :absent)))
  (:deadlock-check nil))

(defstruct store-model-sut store id (probe 0) (op :none) (phase :idle) op-id)

(defun store-model-name (sut kind)
  (format nil "~A-~D" kind (store-model-sut-id sut)))

(defun store-model-request (sut op)
  (ecase op
    (:mkdir (aitools.store.domain:mkdir-request (store-model-name sut "dir")))
    (:chmod (aitools.store.domain:chmod-request (store-model-name sut "mode") #o600))
    (:link (aitools.store.domain:symlink-request (store-model-name sut "link")
                                                 (store-model-name sut "mode")))))

(defun guarded-commit (sut requests &key (expected :fresh) unguarded)
  "Commit REQUESTS only if the locked view shows EXPECTED. An external writer
first changes the probe outside the lock, so a cache that outlives the lock
reads an old value. Returns the op id, or the rejection code."
  (let* ((store (store-model-sut-store sut))
         (seen (format nil "~D" (incf (store-model-sut-probe sut)))))
    (put-file store "probe.txt" seen)
    (aitools.store.application:commit-changes/k
     store '("model")
     (lambda (commit reject)
       (let ((read (aitools.store.domain:octets-string
                    (aitools.store.application:view-read-file
                     (aitools.store.application:disk-view store) "probe.txt"))))
         (assert (equal read seen) () "stale cached read ~S, disk holds ~S" read seen)
         (if (or unguarded (eq expected :fresh) (equal read expected))
             (funcall commit requests)
             (funcall reject "selection.conflict" "guard mismatch"))))
     :on-committed (lambda (op-id results) (declare (ignore results)) op-id)
     :on-rejected (lambda (code &rest rest) (declare (ignore rest)) code)
     :on-busy (lambda () (error "commit busy")))))

(defun crash-at-intent (sut op)
  "Stop SUT's commit of OP right after the intent is sealed, as a crash would;
returns the op id."
  (catch 'crash
    (let ((aitools.store.application::*fault-hook*
            (lambda (point &rest details)
              (when (eq point :after-intent)
                (throw 'crash (first details))))))
      (guarded-commit sut (list (store-model-request sut op)))
      (error "the commit survived the injected fault"))))

(defun recover-store-model (store)
  (aitools.store.application:recover/k
   store :on-rolled-forward #'identity :on-discarded #'identity
   :on-none (constantly :none) :on-busy (constantly :busy) :on-failed (constantly :failed)))

(defun store-model-operations (unguarded record)
  (flet ((apply-op (op)
           (lambda (sut)
             (setf (store-model-sut-op-id sut) (guarded-commit sut (list (store-model-request sut op)))
                   (store-model-sut-op sut) op
                   (store-model-sut-phase sut) :committed)))
         (crash-op (op)
           (lambda (sut)
             (setf (store-model-sut-op-id sut) (crash-at-intent sut op)
                   (store-model-sut-op sut) op
                   (store-model-sut-phase sut) :crashed))))
    (mapcar
     (lambda (entry)
       (destructuring-bind (name . operation) entry
         (cons name (lambda (sut) (funcall record name) (funcall operation sut)))))
     (list
      (cons 'mkdir (apply-op :mkdir))
      (cons 'chmod (apply-op :chmod))
      (cons 'link (apply-op :link))
      (cons 'crash-mkdir (crash-op :mkdir))
      (cons 'crash-chmod (crash-op :chmod))
      (cons 'crash-link (crash-op :link))
      (cons 'recover (lambda (sut)
                       (assert (equal (recover-store-model (store-model-sut-store sut))
                                      (list (cons (store-model-sut-op-id sut) "rolled-forward"))))
                       (setf (store-model-sut-phase sut) :committed)))
      (cons 'stale-guard
            (lambda (sut)
              (let ((store (store-model-sut-store sut)))
                (guarded-commit sut (list (aitools.store.domain:write-file-request
                                           "probe.txt" (bytes "clobbered")))
                                :expected "outdated" :unguarded unguarded)
                (assert (equal (disk-text store "probe.txt")
                               (format nil "~D" (store-model-sut-probe sut)))
                        () "a rejected guard wrote the disk")
                (assert (eq :none (recover-store-model store)) () "a rejected guard left an intent")
                (when (eq (store-model-sut-phase sut) :crashed)
                  (setf (store-model-sut-phase sut) :committed)))))
      (cons 'undo (lambda (sut)
                    (assert (eq :ok (undo (store-model-sut-store sut) (store-model-sut-op-id sut))))
                    (setf (store-model-sut-phase sut) :undone)))))))

(defun check-store-model (store unguarded hits)
  (let ((serial 0))
    (cl-weave/spec:check-sequential-conformance
     (store-operation-model)
     :mode :tree :depth 6
     :reset (lambda ()
              (recover-store-model store)
              (let ((sut (make-store-model-sut :store store :id (incf serial))))
                (put-file store (store-model-name sut "mode") "base")
                sut))
     :abstraction
     (lambda (sut)
       (list 'op (store-model-sut-op sut)
             'phase (store-model-sut-phase sut)
             'dir (disk-text store (store-model-name sut "dir"))
             'mode (disk-mode store (store-model-name sut "mode"))
             'link (let ((kind (disk-text store (store-model-name sut "link"))))
                     (if (stringp kind) :file kind))))
     :operations (store-model-operations unguarded (lambda (name) (incf (gethash name hits 0)))))))

(defun violation-text (result)
  "What made RESULT's conformance check fail, or \"\" when it passed."
  (let ((violation (cl-weave/spec:spec-result-violation result)))
    (if violation
        (princ-to-string (getf (cl-weave/spec:spec-violation-detail violation) :condition))
        "")))

(describe "store operation model"
  (it "mkdir chmod and link keep the cache in the lock and the intent guarded"
    (call-with-temp-store
     (lambda (store)
       (let* ((hits (make-hash-table))
              (result (check-store-model store nil hits)))
         (expect (cl-weave/spec:spec-result-passed-p result) :to-be-truthy)
         (dolist (action '(mkdir chmod link crash-mkdir crash-chmod crash-link recover stale-guard undo))
           (assert (plusp (gethash action hits 0)) () "unreached transition ~S" action))))
     :io nil))
  (it "mkdir chmod and link broken process-lifetime cache is detected"
    (call-with-temp-store
     (lambda (store)
       (let ((aitools.store.application::*disk-view-caches*
               (list (cons (aitools.store.application::lock-file-path
                            (aitools.store.application:store-state-directory store))
                           (make-hash-table :test #'equal)))))
         (expect (violation-text (check-store-model store nil (make-hash-table)))
                 :to-contain "stale cached read")))
     :io nil))
  (it "mkdir chmod and link broken guard is detected"
    (call-with-temp-store
     (lambda (store)
       (expect (violation-text (check-store-model store t (make-hash-table)))
               :to-contain "a rejected guard wrote the disk"))
     :io nil)))
