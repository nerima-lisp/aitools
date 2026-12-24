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

(defun call-with-redaction-routes (content function)
  "Call FUNCTION with a route name, exit code, and envelope for each command
that returns CONTENT, a file whose last lines end a private key."
  (aitools.test.support:with-workspace (workspace state)
    (declare (ignore state))
    (let ((file (write-bytes (inspect-test-path workspace "tail.txt") content)))
      (loop for (route . arguments)
              in (list (list "read" "read" file)
                       (list "search" "search" "END OPENSSH" file "--before" "4")
                       (list "util redact" "util" "redact" "--content-file" file))
            do (multiple-value-bind (code envelope)
                   (apply (function run-aitools) "--root" workspace arguments)
                 (funcall function route code (json-kit:stringify envelope)))))))

(describe "private key tail redaction across commands"
  (it "masks a key tail that ends in a short base64 line"
    (call-with-redaction-routes
     (format nil "~A~%~A~%AbC=~%-----END OPENSSH PRIVATE KEY-----~%"
             "CANARYPAYLOAD1234567890A" "CANARYPAYLOAD1234567890B")
     (lambda (route code output)
       (expect (list route code (search "CANARYPAYLOAD" output) (search "AbC=" output))
               :to-equal (list route 0 nil nil))
       (expect (search "[REDACTED_SECRET]" output) :to-be-truthy))))
  (it "keeps an identifier line directly before a lone END line"
    (call-with-redaction-routes
     (format nil "plain note~%identifier~%-----END OPENSSH PRIVATE KEY-----~%")
     (lambda (route code output)
       (expect (list route code (and (search "identifier" output) t))
               :to-equal (list route 0 t)))))
  (it "keeps JSON fields after a URL without credentials"
    (aitools.test.support:with-workspace (workspace state)
      (declare (ignore state))
      (let* ((content "{\"url\":\"http://localhost:8080\",\"contact\":\"dev@example.com\"}")
             (file (write-bytes (inspect-test-path workspace "plain.json") content)))
        (multiple-value-bind (code envelope)
            (run-aitools "--root" workspace "util" "redact" "--content-file" file)
          (expect code :to-be 0)
          (expect (value-at envelope "text") :to-equal content)
          (expect (value-at envelope "redactions") :to-be 0))))))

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

(defun range-redactions (workspace file range)
  (multiple-value-bind (code envelope) (run-aitools "--root" workspace "read" file "--range" range)
    (declare (ignore code))
    (value-at envelope "redactions")))

(describe "read --range redaction count with PEM markers"
  (it "ignores regions outside the range when a BEGIN marker is never closed"
    (aitools.test.support:with-workspace (workspace state)
      (declare (ignore state))
      (let ((token (format nil "ghp_~A" (make-string 36 :initial-element #\a))))
        (loop for marker in (list "the -----BEGIN marker" "-----BEGIN PRIVATE KEY-----")
              for file = (write-bytes (inspect-test-path workspace "open.txt")
                                      (format nil "~A~%x ~A~%y ~A~%z ~A~%plain~%" marker token token token))
              do (expect (range-redactions workspace file "4:4") :to-be 1)))))

  (it "counts an encrypted block once when the range starts after its blank line"
    (aitools.test.support:with-workspace (workspace state)
      (declare (ignore state))
      (let ((file (write-bytes (inspect-test-path workspace "enc.pem")
                               (format nil "~{~A~%~}"
                                       (list "-----BEGIN RSA PRIVATE KEY-----" "Proc-Type: 4,ENCRYPTED"
                                             "DEK-Info: AES-128-CBC,0011" "" "CANARYPAYLOAD1234567890A"
                                             "CANARYPAYLOAD1234567890B" "-----END RSA PRIVATE KEY-----")))))
        (multiple-value-bind (code envelope) (run-aitools "--root" workspace "read" file "--range" "5:6")
          (expect code :to-be 0)
          (expect (search "CANARYPAYLOAD" (json-kit:stringify envelope)) :to-be nil)
          (expect (value-at envelope "redactions") :to-be 1)))))

  (it "counts each of two blocks in the output once"
    (aitools.test.support:with-workspace (workspace state)
      (declare (ignore state))
      (let ((file (write-bytes (inspect-test-path workspace "two.pem")
                               (format nil "~{-----BEGIN PRIVATE KEY-----~%~A~%~A~%-----END PRIVATE KEY-----~%~}"
                                       (list "CANARYPAYLOAD1234567890A" "CANARYPAYLOAD1234567890B"
                                             "CANARYPAYLOAD1234567890C" "CANARYPAYLOAD1234567890D")))))
        (expect (range-redactions workspace file "2:7") :to-be 2)))))

(defun read-consed-bytes (workspace line-count)
  (let ((file (write-bytes (inspect-test-path workspace "long.txt")
                           (format nil "see -----BEGIN CERTIFICATE----- in the docs~%~{~A~%~}ghp_~A~%"
                                   (make-list (- line-count 2) :initial-element "plain text")
                                   (make-string 36 :initial-element #\a))))
        (before (sb-ext:get-bytes-consed)))
    (multiple-value-bind (code envelope)
        (run-aitools "--root" workspace "read" file "--max-lines" "100000")
      (expect (list code (value-at envelope "redactions")) :to-equal '(0 1)))
    (- (sb-ext:get-bytes-consed) before)))

(describe "read redaction count growth"
  (it "allocates in proportion to the line count when a PEM marker is present"
    (aitools.test.support:with-workspace (workspace state)
      (declare (ignore state))
      (let ((small (read-consed-bytes workspace 1000))
            (large (read-consed-bytes workspace 4000)))
        (expect (< large (* 8 small)) :to-be t)))))

(describe "read --as strings redaction"
  (it "masks a private key embedded in a binary file and keeps the other strings"
    (aitools.test.support:with-workspace (workspace state)
      (declare (ignore state))
      (flet ((strings-of (label)
               (let ((file (write-bytes (inspect-test-path workspace "key.bin")
                                        (format nil "~Cplain-before~C-----BEGIN ~A-----~%CANARYPAYLOAD123456~%-----END ~A-----~Cplain-after~C"
                                                (code-char 0) (code-char 1) label label (code-char 0) (code-char 1)))))
                 (multiple-value-bind (code envelope) (run-aitools "--root" workspace "read" file "--as" "strings")
                   (expect code :to-be 0)
                   (values (map 'list (lambda (item) (value-at item "text")) (value-at envelope "strings"))
                           (value-at envelope "redactions"))))))
        (multiple-value-bind (texts redactions) (strings-of "PRIVATE KEY")
          (expect (some (lambda (text) (search "CANARYPAYLOAD" text)) texts) :to-be nil)
          (expect (some (lambda (text) (search "[REDACTED_SECRET]" text)) texts) :to-be-truthy)
          (expect (list (first texts) (first (last texts))) :to-equal '("plain-before" "plain-after"))
          (expect redactions :to-be 1))
        (multiple-value-bind (texts redactions) (strings-of "CERTIFICATE")
          (expect (some (lambda (text) (search "CANARYPAYLOAD" text)) texts) :to-be-truthy)
          (expect redactions :to-be nil))))))
