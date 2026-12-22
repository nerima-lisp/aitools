(in-package #:aitools.integration.inspect-cli-test)

(in-package #:aitools.integration.inspect-cli-test)

(defun begin-tx (store)
  (aitools.store.application:tx-begin/k store :on-begun (lambda (id name created) (declare (ignore name created)) id)
                                              :on-busy (lambda () (fail "busy"))))

(describe "read PEM redaction across representations"
  (it "masks three private key blocks on one line in text and hex"
    (aitools.test.support:with-workspace (workspace state)
      (declare (ignore state))
      (let* ((block (format nil "-----BEGIN PRIVATE KEY-----~A-----END PRIVATE KEY-----" "CANARYPAYLOAD123456"))
             (content (concatenate (quote string) block block block))
             (file (write-bytes (inspect-test-path workspace "key.txt") content)))
        (multiple-value-bind (code envelope) (run-aitools "--root" workspace "read" file "--as" "text")
          (expect code :to-be 0)
          (expect (search "CANARYPAYLOAD" (format nil "~A" (value-at envelope "lines"))) :to-be nil))
        (multiple-value-bind (code envelope) (run-aitools "--root" workspace "read" file "--as" "hex")
          (expect code :to-be 0)
          (loop for row across (value-at envelope "rows")
                do (expect (every (lambda (byte) (string-equal byte "2a"))
                                  (uiop:split-string (value-at row "hex") :separator " "))
                           :to-be t))))))
  (it "masks a selected UTF-16 key body without its BEGIN line"
    (aitools.test.support:with-workspace (workspace state)
      (declare (ignore state))
      (loop for (encoding external) in (list (list "utf-16le" :utf-16le) (list "utf-16be" :utf-16be))
            for content = (format nil "before~%-----BEGIN PRIVATE KEY-----~%CANARYPAYLOAD123456~%-----END PRIVATE KEY-----~%")
            for file = (write-bytes (inspect-test-path workspace "key16.txt")
                                    (sb-ext:string-to-octets content :external-format external))
            do (multiple-value-bind (code envelope)
                   (run-aitools "--root" workspace "read" file "--encoding" encoding "--range" "3:3")
                 (expect code :to-be 0)
                 (expect (search "CANARYPAYLOAD" (format nil "~A" (value-at envelope "lines"))) :to-be nil)
                 (expect (search "REDACTED" (format nil "~A" (value-at envelope "lines"))) :to-be-truthy))))))

(describe "read --range redaction count"
  (it "counts only the regions inside the output range"
    (aitools.test.support:with-workspace (workspace state)
      (declare (ignore state))
      (let* ((token (format nil "ghp_~A" (make-string 36 :initial-element #\a)))
             (content (format nil "-----BEGIN PRIVATE KEY-----~%CANARYPAYLOAD123456~%CANARYPAYLOAD654321~%-----END PRIVATE KEY-----~%plain~%~A~%~A~%" token token))
             (file (write-bytes (inspect-test-path workspace "mixed.txt") content)))
        (loop for (range count) in '(("2:2" 1) ("1:4" 1) ("3:6" 2) ("6:7" 2) ("1:7" 3) ("5:5" nil))
              do (multiple-value-bind (code envelope)
                     (run-aitools "--root" workspace "read" file "--range" range)
                   (expect code :to-be 0)
                   (expect (list range (value-at envelope "redactions")) :to-equal (list range count))))))))
