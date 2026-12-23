(in-package #:aitools.integration.inspect-cli-test)

;;; Every key below is made up: marker lines around readable canary text.

(defun fake-key-text (tag &key (format "~A~%") (end t))
  (format nil "~{~A~}"
          (mapcar (lambda (line) (format nil format line))
                  (append (list "-----BEGIN PRIVATE KEY-----")
                          (loop for index from 1 to 9
                                collect (format nil "CANARY~APAYLOAD~4,'0D" tag index))
                          (when end (list "-----END PRIVATE KEY-----"))))))

(defun expect-canary-masked (expected-code workspace &rest arguments)
  (multiple-value-bind (code envelope) (apply #'run-aitools "--root" workspace arguments)
    (let ((output (json-kit:stringify envelope)))
      (expect (list arguments code (and (search "CANARY" output) output))
              :to-equal (list arguments expected-code nil))
      (expect (plusp (or (value-at envelope "redactions") 0)) :to-be t)
      envelope)))

(describe "aitools diff of private key files"
  (cl-weave:it-each (("unified") ("set"))
      "masks keys that differ in the middle with --output ~A"
      (output)
    (aitools.test.support:with-workspace (workspace state)
      (declare (ignore state))
      (let* ((old (fake-key-text "OLD"))
             (at (search "CANARYOLDPAYLOAD0005" old))
             (new (concatenate 'string (subseq old 0 at) "CANARYNEWPAYLOAD0005"
                               (subseq old (+ at 20))))
             (a (write-bytes (inspect-test-path workspace "a.pem") old))
             (b (write-bytes (inspect-test-path workspace "b.pem") new)))
        (expect-canary-masked 0 workspace "diff" a b "--output" output))))

  (cl-weave:it-each (("unified") ("set"))
      "keeps base64-like lines of ordinary files with --output ~A"
      (output)
    (aitools.test.support:with-workspace (workspace state)
      (declare (ignore state))
      (let ((a (write-bytes (inspect-test-path workspace "a.txt")
                            (format nil "QUJDREVGR0hJSktMTU5PUA==~%same~%")))
            (b (write-bytes (inspect-test-path workspace "b.txt")
                            (format nil "UVJTVFVWV1hZWjAxMjM0NQ==~%same~%"))))
        (multiple-value-bind (code envelope)
            (run-aitools "--root" workspace "diff" a b "--output" output)
          (let ((text (json-kit:stringify envelope)))
            (expect code :to-be 0)
            (expect (value-at envelope "redactions") :to-be nil)
            (expect (search "QUJDREVGR0hJSktMTU5PUA==" text) :to-be-truthy)
            (expect (search "UVJTVFVWV1hZWjAxMjM0NQ==" text) :to-be-truthy)))))))

(describe "read of a private key embedded one quoted string per line"
  (cl-weave:it-each (("  \"~A\\n\"~%") ("  '~A' +~%") ("\"~A\",~%") ("~A\\n\\~%") ("+  \"~A\\n\"~%")
                     ("b\"~A\\n\"~%") ("  s.append('~A'); // it~%") ("  \"~A\\n\", # c~%"))
      "masks the body written as ~S"
      (format)
    (aitools.test.support:with-workspace (workspace state)
      (declare (ignore state))
      (let ((file (write-bytes (inspect-test-path workspace "k.txt")
                               (fake-key-text "OLD" :format format))))
        (expect-canary-masked 0 workspace "read" file)
        (expect-canary-masked 0 workspace "read" file "--range" "4:5")))))

(describe "read selector failures on a private key file"
  (cl-weave:it-each ((("--match" "CANARYOLDPAYLOAD9999"))
                     (("--between" "CANARYOLDPAYLOAD9999" "x"))
                     (("--between" "CANARYOLDPAYLOAD000[12]" "PAYLOAD0009"))
                     (("--range" "99:100")))
      "masks the candidates of ~A"
      (selector)
    (aitools.test.support:with-workspace (workspace state)
      (declare (ignore state))
      (let ((file (write-bytes (inspect-test-path workspace "k.pem")
                               (fake-key-text "OLD" :end nil))))
        (apply #'expect-canary-masked 2 workspace "read" file selector))))

  (it "keeps base64-like candidates of an ordinary file"
    (aitools.test.support:with-workspace (workspace state)
      (declare (ignore state))
      (let ((file (write-bytes (inspect-test-path workspace "a.txt")
                               (format nil "QUJDREVGR0hJSktMTU5PUA==~%"))))
        (multiple-value-bind (code envelope)
            (run-aitools "--root" workspace "read" file "--match" "QUJDREVGR0hJSktMTU5PUB")
          (expect code :to-be 2)
          (expect (value-at envelope "error" "candidates" 0 "text")
                  :to-equal "QUJDREVGR0hJSktMTU5PUA=="))))))
