(in-package #:aitools.workspace.integration-test)

(defvar *host-property-scratch* nil)

(describe "aitools workspace production filenames"
  (cl-weave:around-each (next)
    (call-with-scratch-directory
     (lambda (scratch)
       (let ((*host-property-scratch* scratch)) (funcall next)))))
  (cl-weave:it-property "lists and reads generated names with glob and escape characters"
    ((name (cl-weave:gen-string :min-length 1 :max-length 24
                                :alphabet "abcdefghijklmnopqrstuvwxyz0123456789*?[]\\")))
    (let* ((path (format nil "~A/~A" *host-property-scratch* name))
           (host (host-for *host-property-scratch*)))
      (unwind-protect
           (progn
             (write-file path name)
             (expect (entry-kinds host *host-property-scratch*) :to-equal (list (list name :file)))
             (expect (map (quote string) (function code-char)
                          (aitools.workspace.application:host-read-octets host path)) :to-equal name))
        (let ((native (sb-ext:parse-native-namestring path))) (when (probe-file native) (delete-file native)))))))
