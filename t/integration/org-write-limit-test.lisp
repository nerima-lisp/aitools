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
