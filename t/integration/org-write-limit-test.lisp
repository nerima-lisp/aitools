(in-package #:aitools.edit.test)

(defun make-small-org-boundaries ()
  (cl-boundary-kit:boundary-context-with
   (make-org-write-flow-boundaries) :org-max-input-bytes 16))

(describe "Org writes refuse a file over the input limit as refusal.too-large"
  (it "refuses a heading edit"
    (call-with-edit-workspace
     (lambda ()
       (put "big.org" (format nil "* TODO A task with a long title~%"))
       (let ((before (snapshot)))
         (expect (apply #'org-flow-error-code #'aitools.org.application:org-todo-set/k
                        (make-small-org-boundaries)
                        :path "big.org" :match "/TODO" :state "DONE"
                        (org-write-time-arguments))
                 :to-equal "refusal.too-large")
         (expect (snapshot) :to-equal before)))))
  (it-each (("source" "* A task with a long title~%" "* T~%")
            ("destination" "* S~%" "* A heading with a long title~%"))
      "refuses an archive whose ~A is over the limit"
      (side source target)
    (declare (ignore side))
    (call-with-edit-workspace
     (lambda ()
       (put "source.org" (format nil source))
       (put "target.org" (format nil target))
       (let ((before (snapshot)))
         (expect (org-flow-error-code
                  #'aitools.org.application:org-archive/k
                  (make-small-org-boundaries)
                  :path "source.org" :to "target.org" :target-heading "T" :match "LEVEL=1"
                  :expect-hash (list (format nil "target.org=~A" (hash "target.org")))
                  :root *root*)
                 :to-equal "refusal.too-large")
         (expect (snapshot) :to-equal before))))))


(defun call-with-org-limit (limit function)
  "Call FUNCTION with Org boundaries limited to LIMIT input bytes and a function
that returns the .org and staged blob paths read so far without a byte limit."
  (let ((unbounded '()))
    (flet ((open-recording-store (root)
             (let* ((io (aitools.store.application:store-boundaries (open-store root)))
                    (read-file (cl-boundary-kit:boundary-context-require io :read-file)))
               (aitools.store.application:make-store
                (cl-boundary-kit:boundary-context-with
                 io :read-file
                 (lambda (path &rest options)
                   (when (and (or (uiop:string-suffix-p path ".org") (search "/blobs/" path))
                              (null (getf options :max-bytes)))
                     (push path unbounded))
                   (apply read-file path options)))
                root *home* :temporary (%temporary-area-p root)))))
      (funcall function
               (cl-boundary-kit:boundary-context-with
                (cl-boundary-kit:boundary-context-with
                 (make-org-write-flow-boundaries) :org-max-input-bytes limit)
                :open-store #'open-recording-store)
               (lambda () unbounded)))))

(describe "Org writes at the input limit"
  (it "edits a file of exactly the limit"
    (call-with-edit-workspace
     (lambda ()
       (let ((text (format nil "* TODO T~%")))
         (put "todo.org" text)
         (call-with-org-limit
          (length text)
          (lambda (boundaries unbounded-reads)
            (declare (ignore unbounded-reads))
            (let ((fields (apply #'org-flow-ok #'aitools.org.application:org-todo-set/k boundaries
                                 :path "todo.org" :match "/TODO" :state "DONE"
                                 (org-write-time-arguments))))
              (expect (field fields "changed") :to-be t))))))))
  (it "refuses a file one byte over the limit without an unbounded read"
    (call-with-edit-workspace
     (lambda ()
       (let ((text (format nil "* TODO T~%")))
         (put "todo.org" text)
         (let ((before (snapshot)))
           (call-with-org-limit
            (1- (length text))
            (lambda (boundaries unbounded-reads)
              (expect (apply #'org-flow-error-code #'aitools.org.application:org-todo-set/k boundaries
                             :path "todo.org" :match "/TODO" :state "DONE"
                             (org-write-time-arguments))
                      :to-equal "refusal.too-large")
              (expect (funcall unbounded-reads) :to-equal '())))
           (expect (snapshot) :to-equal before))))))
  (it-each (("source" "* Long~%" "* T~%")
            ("destination" "* S~%" "* Long~%* T~%"))
      "archives when the ~A is exactly the limit"
      (side source target)
    (declare (ignore side))
    (call-with-edit-workspace
     (lambda ()
       (put "source.org" (format nil source))
       (put "target.org" (format nil target))
       (call-with-org-limit
        (max (length (format nil source)) (length (format nil target)))
        (lambda (boundaries unbounded-reads)
          (declare (ignore unbounded-reads))
          (let ((fields (apply #'org-flow-ok
                         #'aitools.org.application:org-archive/k boundaries
                         :path "source.org" :to "target.org" :target-heading "T" :match "LEVEL=1"
                         :expect-hash (list (format nil "target.org=~A" (hash "target.org")))
                         (org-write-time-arguments))))
            (expect (field fields "changed") :to-be t)))))))
  (it-each (("source" "* Long~%" "* T~%")
            ("destination" "* S~%" "* Long~%* T~%"))
      "refuses an archive whose ~A is one byte over the limit without an unbounded read"
      (side source target)
    (declare (ignore side))
    (call-with-edit-workspace
     (lambda ()
       (put "source.org" (format nil source))
       (put "target.org" (format nil target))
       (let ((before (snapshot)))
         (call-with-org-limit
          (1- (max (length (format nil source)) (length (format nil target))))
          (lambda (boundaries unbounded-reads)
            (expect (org-flow-error-code
                     #'aitools.org.application:org-archive/k boundaries
                     :path "source.org" :to "target.org" :target-heading "T" :match "LEVEL=1"
                     :expect-hash (list (format nil "target.org=~A" (hash "target.org")))
                     :root *root*)
                    :to-equal "refusal.too-large")
            (expect (funcall unbounded-reads) :to-equal '())))
         (expect (snapshot) :to-equal before)))))
  (it "refuses an archive whose destination is over the limit only in the tx"
    (call-with-edit-workspace
     (lambda ()
       (put "source.org" (format nil "* S~%"))
       (put "target.org" (format nil "* T~%"))
       (let ((tx (begin-tx))
             (staged (format nil "* Long~%"))
             (before (snapshot)))
         (expect (run-in tx "edit" '("target.org") :old "* T" :new "* Long") :to-be :ok)
         (call-with-org-limit
          4
          (lambda (boundaries unbounded-reads)
            (multiple-value-bind (kind fields)
                (run-org-flow
                 #'aitools.org.application:org-archive/k boundaries
                 :path "source.org" :to "target.org" :target-heading "T" :match "LEVEL=1"
                 :expect-hash (list (format nil "target.org=~A"
                                            (aitools.kernel.domain:content-hash (bytes staged))))
                 :tx tx :root *root*)
              (expect kind :to-be :error)
              (expect (getf fields :code) :to-equal "refusal.too-large")
              (expect (getf fields :message)
                      :to-equal "target.org exceeds the Org input limit of 4 bytes"))
            (expect (funcall unbounded-reads) :to-equal '())))
         (expect (snapshot) :to-equal before))))))
