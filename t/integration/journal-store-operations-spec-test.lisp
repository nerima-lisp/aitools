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

(defun assert-model-conforms (check actions)
  (let* ((hits (make-hash-table))
         (result (call-with-temp-store (lambda (store) (funcall check store hits)) :io nil)))
    (assert (cl-weave/spec:spec-result-passed-p result) () "~A" result)
    (dolist (action actions)
      (assert (plusp (gethash action hits 0)) () "unreached transition ~S" action))))

(defun exploration-extent (model)
  (let ((result (cl-weave/spec:explore-spec model :max-depth 10)))
    (list :states (cl-weave/spec:spec-result-states-found result)
          :depth (cl-weave/spec:spec-result-depth-reached result)
          :transitions (getf (cl-weave/spec:spec-result-statistics result) :transitions)
          :truncated (cl-weave/spec:spec-result-truncated result))))

(describe "journal store operation models"
  (it "journal models are explored to their last state"
    (expect (exploration-extent (journal-namespace-model))
            :to-equal '(:states 64 :depth 6 :transitions 208 :truncated nil))
    (expect (exploration-extent (journal-guard-model))
            :to-equal '(:states 110 :depth 8 :transitions 362 :truncated nil)))
  (cl-weave/spec:it-spec "journal write rm mkdir link chmod and undo conform"
    (progn
      (assert-model-conforms (lambda (store hits) (check-namespace-model store nil hits))
                             '(write rm crash-rm mkdir link chmod undo))
      (cl-weave/spec:explore-spec (journal-namespace-model) :max-depth 8)))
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
      (cl-weave/spec:explore-spec (journal-guard-model) :max-depth 10)))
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
