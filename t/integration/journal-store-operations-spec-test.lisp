(in-package #:aitools.journal.test)

(cl-weave/spec:defspec journal-namespace-model ()
  (:variables file mode dir link prior recovered)
  (:init (file "one") (mode #o644) (dir nil) (link nil) (prior nil) (recovered nil))
  (:action write
    (:guard (null file))
    (:next (file "new") (mode #o600) (prior (list file mode dir link)) (recovered nil)))
  (:action rm
    (:guard (stringp file))
    (:next (file nil) (mode nil) (prior (list file mode dir link)) (recovered nil)))
  (:action crash-rm
    (:guard (stringp file))
    (:next (file nil) (mode nil) (prior (list file mode dir link)) (recovered t)))
  (:action mkdir
    (:guard (not dir))
    (:next (dir t) (prior (list file mode dir link)) (recovered nil)))
  (:action link
    (:guard (not link))
    (:next (link t) (prior (list file mode dir link)) (recovered nil)))
  (:action chmod
    (:guard (eql mode #o644))
    (:next (mode #o600) (prior (list file mode dir link)) (recovered nil)))
  (:action undo
    (:guard (not (null prior)))
    (:next (file (first prior)) (mode (second prior)) (dir (third prior)) (link (fourth prior)) (prior nil)
           (recovered nil)))
  (:invariant mode-follows-file (eq (null file) (null mode)))
  (:deadlock-check nil))

(defstruct operations-model-sut file dir link op prior refused recovered)

(defun present-text (store path)
  (let ((text (disk-text store path))) (and (stringp text) text)))

(defun namespace-state (store sut)
  (let* ((file (operations-model-sut-file sut)) (text (present-text store file)))
    (list text (and text (disk-mode store file))
          (eq :directory (disk-text store (operations-model-sut-dir sut)))
          (equal file (aitools.store.domain:entry-state-target (disk-state store (operations-model-sut-link sut)))))))

(defun settle-store (store)
  (aitools.store.application:recover/k store
    :on-rolled-forward #'identity :on-discarded #'identity :on-none (constantly nil)
    :on-busy (lambda () (error "recovery busy"))))

(defun crash-and-recover (store request)
  "Stop the commit of REQUEST once its intent is durable, recover, and return
the recovered op id."
  (assert (call-with-fault-at :after-intent (lambda () (commit-write store (list request)))))
  (assert (= 1 (length (aitools.store.application::%intent-names store))))
  (car (first (settle-store store))))

(defun check-namespace-model (store broken hits)
  (let ((serial 0))
    (flet ((operation (name requests)
             (cons name
                   (lambda (sut)
                     (incf (gethash name hits 0))
                     (setf (operations-model-sut-prior sut) (namespace-state store sut)
                           (operations-model-sut-recovered sut) (eq name 'crash-rm))
                     (unless (eq name broken)
                       (setf (operations-model-sut-op sut)
                             (if (eq name 'crash-rm)
                                 (crash-and-recover store (funcall requests sut))
                                 (commit-write store (list (funcall requests sut))))))))))
      (cl-weave/spec:check-sequential-conformance
       (journal-namespace-model)
       :mode :tree :depth 3 :allow-bounded t
       :reset (lambda ()
                (let ((n (incf serial)))
                  (put-file store (format nil "ns-~D.txt" n) "one")
                  (make-operations-model-sut :file (format nil "ns-~D.txt" n) :dir (format nil "ns-~D.d" n)
                                        :link (format nil "ns-~D.lnk" n))))
       :abstraction (lambda (sut)
                      (assert (null (aitools.store.application::%intent-names store)) ()
                              "a commit intent outlived its operation")
                      (destructuring-bind (file mode dir link) (namespace-state store sut)
                        (list 'file file 'mode mode 'dir dir 'link link 'prior (operations-model-sut-prior sut)
                              'recovered (operations-model-sut-recovered sut))))
       :operations
       (list (operation 'write (lambda (sut)
                                 (aitools.store.domain:write-file-request
                                  (operations-model-sut-file sut) (bytes "new") :mode #o600)))
             (operation 'rm (lambda (sut) (aitools.store.domain:delete-request (operations-model-sut-file sut))))
             (operation 'crash-rm (lambda (sut) (aitools.store.domain:delete-request (operations-model-sut-file sut))))
             (operation 'mkdir (lambda (sut)(aitools.store.domain:mkdir-request (operations-model-sut-dir sut))))
             (operation 'link (lambda (sut)
                                (aitools.store.domain:symlink-request
                                 (operations-model-sut-link sut) (operations-model-sut-file sut))))
             (operation 'chmod (lambda (sut) (aitools.store.domain:chmod-request (operations-model-sut-file sut) #o600)))
             (cons 'undo (lambda (sut)
                           (incf (gethash 'undo hits 0))
                           (unless (eq broken 'undo)
                             (assert (eq :ok (undo store (operations-model-sut-op sut)))))
                           (setf (operations-model-sut-prior sut) nil
                                 (operations-model-sut-recovered sut) nil))))))))

(cl-weave/spec:defspec journal-guard-model ()
  (:variables file target prior refused)
  (:init (file "one") (target nil) (prior nil) (refused nil))
  (:action edit
    (:guard (null target))
    (:next (file (concatenate 'string file "+")) (prior file) (refused nil)))
  (:action refuse
    (:guard (null target))
    (:next (file file) (refused t)))
  (:action external
    (:guard (and (null target) (not (equal file "external"))))
    (:next (file "external") (prior nil)))
  (:action crash
    (:guard (null target))
    (:next (target (concatenate 'string file "!")) (refused nil)))
  (:action recover
    (:guard (stringp target))
    (:next (file target) (target nil) (prior file) (refused nil)))
  (:action edit-after-crash
    (:guard (stringp target))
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

(defun assert-model-conforms (check actions)
  (let* ((hits (make-hash-table))
         (result (call-with-temp-store (lambda (store) (funcall check store hits)) :io nil)))
    (assert (cl-weave/spec:spec-result-passed-p result) () "~A" result)
    (dolist (action actions)
      (assert (plusp (gethash action hits 0)) () "unreached transition ~S" action))))

(describe "journal store operation models"
  (cl-weave/spec:it-spec "journal write rm mkdir link chmod and undo conform"
    (progn
      (assert-model-conforms (lambda (store hits) (check-namespace-model store nil hits))
                             '(write rm crash-rm mkdir link chmod undo))
      (cl-weave/spec:explore-spec (journal-namespace-model) :max-depth 3 :allow-bounded t)))
  (it-each ((write (rm write)) (rm (rm)) (crash-rm (crash-rm)) (mkdir (mkdir)) (link (link))
            (chmod (chmod)) (undo (rm undo)))
      "journal write rm mkdir link chmod and undo conform broken ~S is detected at ~S"
      (operation actions)
    (call-with-temp-store
     (lambda (store)
       (let ((broken (check-namespace-model store operation (make-hash-table))))
         (expect (violating-actions broken) :to-equal actions)))
     :io nil))
  (cl-weave/spec:it-spec "journal cache scope and intent guard conform"
    (progn
      (assert-model-conforms #'check-guard-model
                             '(edit refuse external crash recover edit-after-crash undo))
      (cl-weave/spec:explore-spec (journal-guard-model) :max-depth 3 :allow-bounded t)))
  (it "journal cache scope and intent guard conform broken cache kept after the lock is detected"
    (call-with-temp-store
     (lambda (store)
       (let* ((aitools.store.application::*disk-view-caches* (process-lifetime-caches store))
              (broken (check-guard-model store (make-hash-table) :cache-scoped nil)))
         (expect (violating-actions broken) :to-equal '(refuse external edit))))
     :io nil))
  (it "journal cache scope and intent guard conform broken cache left bound after an edit is detected"
    (call-with-temp-store
     (lambda (store)
       (let* ((aitools.store.application::*disk-view-caches* nil)
              (hits (make-hash-table))
              ;; cl-weave signals an abstraction's error instead of returning it as a violation.
              (message (handler-case (progn (check-guard-model store hits :leak-after 'edit) "")
                         (error (condition) (princ-to-string condition)))))
         (expect message :to-contain "DISK-VIEW-CACHES")
         (expect (loop for action being the hash-keys of hits using (hash-value count)
                       collect (list action count))
                 :to-equal '((edit 1)))))
     :io nil))
  (it "journal cache scope and intent guard conform broken unsettled intent is detected"
    (call-with-temp-store
     (lambda (store)
       (cl-weave:with-mocked-functions
           (((symbol-function 'aitools.store.application::%settle-pending-intents) (constantly nil)))
         (let ((broken (check-guard-model store (make-hash-table))))
           (expect (violating-actions broken) :to-equal '(crash edit-after-crash)))))
     :io nil)))
