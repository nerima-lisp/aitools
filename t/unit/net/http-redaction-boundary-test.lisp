(in-package #:aitools.net.test)

(describe "aitools.net.application secrets right after Japanese text"
  (it "masks them in the body, the headers and the continuation URL"
    (let* ((secret "CANARYPAYLOAD123456")
           (assignment (format nil "鍵password=~A" secret))
           (response (http-response
                      200
                      (aitools.text.domain:encode-utf8
                       (format nil "~A~%~A" assignment (make-string 16385 :initial-element #\x)))
                      :headers (list (cons "X-Note" assignment) (cons "鍵password" secret))
                      :url (format nil "https://fixture.invalid/?鍵password=~A" secret))))
      (multiple-value-bind (kind fields)
          (run-http-get (lambda (&rest ignored) (declare (ignore ignored)) response)
                        "https://fixture.invalid/start" :range "1:2")
        (let ((command (first (http-fields-value fields "next_commands"))))
          (expect kind :to-be :partial)
          (expect (search secret command) :to-be nil)
          (expect (search "[REDACTED_SECRET]" command) :to-be-truthy))
        (expect (first (coerce (http-fields-value fields "lines") 'list))
                :to-equal "鍵password=[REDACTED_SECRET]")
        (expect (mapcar (lambda (header)
                          (cdr (assoc "value" (aitools.protocol.domain:json-object-members header)
                                      :test #'string=)))
                        (coerce (http-fields-value fields "headers") 'list))
                :to-equal (list "鍵password=[REDACTED_SECRET]" "[REDACTED_SECRET]"))))))
