(in-package #:aitools.journal.test)

(defun appended-marks (text)
  "How many edits and crashed edits of the guard model TEXT carries."
  (count-if (lambda (char) (find char "+!")) text))

(cl-weave/spec:defspec journal-guard-model ((mark-limit 3))
  (:variables file target prior refused)
  (:init (file "one") (target nil) (prior nil) (refused nil))
  (:action edit
    (:guard (and (null target) (< (appended-marks file) mark-limit)))
    (:next (file (concatenate 'string file "+")) (prior file) (refused nil)))
  (:action refuse
    (:guard (null target))
    (:next (file file) (refused t)))
  (:action external
    (:guard (and (null target) (not (equal file "external"))))
    (:next (file "external") (prior nil)))
  (:action crash
    (:guard (and (null target) (< (appended-marks file) mark-limit)))
    (:next (target (concatenate 'string file "!")) (refused nil)))
  (:action recover
    (:guard (stringp target))
    (:next (file target) (target nil) (prior file) (refused nil)))
  (:action edit-after-crash
    (:guard (and (stringp target) (< (appended-marks target) mark-limit)))
    (:next (file (concatenate 'string target "+")) (target nil) (prior target) (refused nil)))
  (:action undo
    (:guard (and (stringp prior) (null target)))
    (:next (file prior) (prior nil) (refused nil)))
  (:invariant intent-is-one-edit-ahead-of-disk
    (or (null target) (equal target (concatenate 'string file "!"))))
  (:deadlock-check nil))

(defun pending-target (store)
  "The content the pending intent will put on disk, or NIL without one."
  (let ((names (aitools.store.application::%intent-names store)))
    (assert (<= (length names) 1))
    (when names
      (multiple-value-bind (status intent)
          (aitools.store.domain:decode-intent
           (uiop:read-file-string
            (aitools.store.domain:join-path
             (aitools.store.domain:commit-directory (aitools.store.application:store-state-directory store))
             (first names))))
        (assert (eq status :complete))
        (disk-text store (aitools.store.domain:intent-step-temp
                          (find :replace (aitools.store.domain:intent-steps intent)
                                :key #'aitools.store.domain:intent-step-op)))))))

(defun append-under-lock (store path suffix &key refuse)
  "Append SUFFIX to PATH from the bytes read under the workspace lock, or
refuse after that read. Return the op id, or :REJECTED."
  (aitools.store.application:commit-changes/k
   store '("edit")
   (lambda (commit reject)
     (assert aitools.store.application::*disk-view-caches*)
     (let ((octets (aitools.store.application:view-read-file
                    (aitools.store.application:disk-view store) path)))
       (if refuse
           (funcall reject "refusal.target-changed" "stale hash")
           (funcall commit (list (aitools.store.domain:write-file-request
                                  path (concatenate 'aitools.store.domain:octets octets (bytes suffix))))))))
   :on-committed (lambda (op-id results) (declare (ignore results)) op-id)
   :on-rejected (lambda (&rest rejection) (declare (ignore rejection)) :rejected)
   :on-busy (lambda () (error "commit busy"))))

(defun process-lifetime-caches (store)
  (list (cons (aitools.store.domain:lock-file-path (aitools.store.application:store-state-directory store))
              (make-hash-table :test #'equal))))

(defun violating-actions (result)
  "The actions of the trace that violated RESULT's model, or NIL."
  (let ((violation (cl-weave/spec:spec-result-violation result)))
    (and violation
         (remove nil (mapcar #'cl-weave/spec:trace-step-action
                             (cl-weave/spec:spec-violation-trace violation))))))

(defun check-guard-model (store hits &key (cache-scoped t) leak-after)
  (let ((serial 0))
    (labels ((path (sut) (operations-model-sut-file sut))
             (committed (sut prior op)
               (setf (operations-model-sut-prior sut) prior (operations-model-sut-op sut) op))
             (operation (name function)
               (cons name (lambda (sut)
                            (incf (gethash name hits 0))
                            (unless (eq name 'external)
                              (setf (operations-model-sut-refused sut) (eq name 'refuse)))
                            (funcall function sut (disk-text store (path sut)))
                            (when (eq name leak-after)
                              (setf aitools.store.application::*disk-view-caches*
                                    (process-lifetime-caches store)))))))
      (cl-weave/spec:check-sequential-conformance
       (journal-guard-model)
       :mode :tree :depth 3 :allow-bounded t
       :reset (lambda ()
                (when leak-after
                  (setf aitools.store.application::*disk-view-caches* nil))
                (settle-store store)
                (let ((path (format nil "guard-~D.txt" (incf serial))))
                  (put-file store path "one")
                  (make-operations-model-sut :file path)))
       :abstraction (lambda (sut)
                      (when cache-scoped
                        (assert (null aitools.store.application::*disk-view-caches*)))
                      (list 'file (disk-text store (path sut)) 'target (pending-target store)
                            'prior (operations-model-sut-prior sut) 'refused (operations-model-sut-refused sut)))
       :operations
       (list (operation 'edit (lambda (sut text) (committed sut text (append-under-lock store (path sut) "+"))))
             (operation 'refuse (lambda (sut text)
                                  (declare (ignore text))
                                  (assert (eq :rejected (append-under-lock store (path sut) "+" :refuse t)))))
             (operation 'external (lambda (sut text)
                                    (declare (ignore text))
                                    (put-file store (path sut) "external")
                                    (committed sut nil nil)))
             (operation 'crash (lambda (sut text)
                                 (declare (ignore text))
                                 (assert (call-with-fault-at :after-intent
                                           (lambda () (append-under-lock store (path sut) "!"))))))
             (operation 'recover (lambda (sut text) (committed sut text (car (first (settle-store store))))))
             (operation 'edit-after-crash
                        (lambda (sut text)
                          (committed sut (concatenate 'string text "!") (append-under-lock store (path sut) "+"))))
             (operation 'undo (lambda (sut text)
                                (declare (ignore text))
                                (assert (eq :ok (undo store (operations-model-sut-op sut))))
                                (setf (operations-model-sut-prior sut) nil))))))))
