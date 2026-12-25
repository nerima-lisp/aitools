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

(defun long-key-text (lines &optional (end t))
  (format nil "start~%-----BEGIN PRIVATE KEY-----~%~{CANARYPAYLOAD~8,'0D~%~}~:[~;-----END PRIVATE KEY-----~%~]"
          (loop for index from 1 to lines collect index) end))

(defun hex-view-text (envelope)
  (map 'string #'code-char
       (loop for row across (value-at envelope "rows")
             append (mapcar (lambda (pair) (parse-integer pair :radix 16))
                            (uiop:split-string (value-at row "hex") :separator " ")))))

(describe "read of a private key as hex and strings"
  (cl-weave:it-each (("100:300") ("3000:3100") ("9000:9200"))
      "masks the body at bytes ~A of a long key, wherever its marker lines are"
      (bytes)
    (aitools.test.support:with-workspace (workspace state)
      (declare (ignore state))
      (dolist (end '(t nil))
        (let ((file (write-bytes (inspect-test-path workspace "k.pem") (long-key-text 600 end))))
          (multiple-value-bind (code envelope)
              (run-aitools "--root" workspace "read" file "--as" "hex" "--bytes" bytes)
            (expect code :to-be 0)
            (expect (remove-if (lambda (char) (find char (format nil "*~%"))) (hex-view-text envelope))
                    :to-equal ""))))))

  (cl-weave:it-each ((:utf-16le "12000:12100") (:utf-16le "12001:12101")
                     (:utf-16be "12000:12100") (:utf-16be "12001:12101"))
      "masks the body of a long ~A key at bytes ~A, far from its marker lines"
      (encoding bytes)
    (aitools.test.support:with-workspace (workspace state)
      (declare (ignore state))
      (dolist (end '(t nil))
        (let ((file (write-bytes (inspect-test-path workspace "k.txt")
                                 (sb-ext:string-to-octets (long-key-text 600 end) :external-format encoding))))
          (multiple-value-bind (code envelope)
              (run-aitools "--root" workspace "read" file "--as" "hex" "--bytes" bytes)
            (expect code :to-be 0)
            (expect (remove-if (lambda (char) (find char (format nil "*~%~C" (code-char 0))))
                               (hex-view-text envelope))
                    :to-equal ""))))))

  (it "masks the body of a long key written as strings on one line"
    (aitools.test.support:with-workspace (workspace state)
      (declare (ignore state))
      (let ((file (write-bytes (inspect-test-path workspace "k.json")
                               (format nil "[\"-----BEGIN PRIVATE KEY-----\",~{\"CANARY~58,'0D\",~}\"-----END PRIVATE KEY-----\"]"
                                       (loop for index from 1 to 150 collect index)))))
        (expect (find #\0 (hex-view-text
                           (nth-value 1 (run-aitools "--root" workspace "read" file "--as" "hex" "--bytes" "4722:4786"))))
                :to-be nil))))

  (it "keeps base64-like bytes of an ordinary file"
    (aitools.test.support:with-workspace (workspace state)
      (declare (ignore state))
      (let ((file (write-bytes (inspect-test-path workspace "a.txt") (format nil "QUJDREVGR0hJSktMTU5PUA==~%"))))
        (multiple-value-bind (code envelope) (run-aitools "--root" workspace "read" file "--as" "hex")
          (expect code :to-be 0)
          (expect (hex-view-text envelope) :to-equal (format nil "QUJDREVGR0hJSktMTU5PUA==~%"))))))

  (cl-weave:it-each ((0 ()) (0 ("--min-length" "20")) (3 ("--max-lines" "3")))
      "masks the body as strings, with exit code ~A under ~A"
      (expected-code options)
    (aitools.test.support:with-workspace (workspace state)
      (declare (ignore state))
      (dolist (end '(t nil))
        (let ((file (write-bytes (inspect-test-path workspace "k.pem") (long-key-text 9 end))))
          (apply #'expect-canary-masked expected-code workspace "read" file "--as" "strings" options))))))

(describe "read of source code after a private key marker constant"
  (it "returns the lines as they are, so they can be written back"
    (aitools.test.support:with-workspace (workspace state)
      (declare (ignore state))
      (let ((file (write-bytes (inspect-test-path workspace "a.js")
                               (format nil "const m = '-----BEGIN PRIVATE KEY-----';~%f(~%  \"application/json\",~%  \"utf8\",~%  \"a\",~%);~%"))))
        (multiple-value-bind (code envelope) (run-aitools "--root" workspace "read" file "--range" "2:6")
          (expect code :to-be 0)
          (expect (value-at envelope "redactions") :to-be nil)
          (expect (coerce (value-at envelope "lines") 'list)
                  :to-equal '("f(" "  \"application/json\"," "  \"utf8\"," "  \"a\"," ");")))))))
