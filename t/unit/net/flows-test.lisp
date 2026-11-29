(in-package #:aitools.net.test)

(defun make-http-test-boundaries (sender)
  (let ((boundaries (cl-boundary-kit:make-boundary-context)))
    (setf boundaries
          (cl-boundary-kit:boundary-context-with
           boundaries :net-http-send sender))
    (setf boundaries
          (cl-boundary-kit:boundary-context-with
           boundaries :net-resolve
           (lambda (&rest ignored)
             (declare (ignore ignored))
             nil)))
    boundaries))
(defun run-http-get (sender url &rest options)
  (let ((result nil))
    (apply (function aitools.net.application:get/k)
           (make-http-test-boundaries sender)
           url
           (append options
                   (list :on-ok
                         (lambda (fields)
                           (setf result (list :ok fields)))
                         :on-partial
                         (lambda (fields)
                           (setf result (list :partial fields)))
                         :on-error
                         (lambda (code detail)
                           (setf result (list :error (list code detail)))))))
    (values-list result)))

(defun run-http-head (sender url &rest options)
  (let ((result nil))
    (apply (function aitools.net.application:head/k)
           (make-http-test-boundaries sender)
           url
           (append options
                   (list :on-ok
                         (lambda (fields)
                           (setf result (list :ok fields)))
                         :on-error
                         (lambda (code detail)
                           (setf result (list :error (list code detail)))))))
    (values-list result)))

(defun http-fields-value (fields name)
  (cdr (assoc name fields :test #'string=)))

(defun http-response (status body &key (headers '()) (url "https://example.test/final"))
  (list :status status :headers headers :body body :url url))

(describe "aitools.net.application HTTP flows"
          (cl-weave:it-property
 "returns a 5xx status and decodes UTF-8 lines after a GET"
 ((body (cl-weave:gen-string :min-length 0 :max-length 60
                             :alphabet (format nil "abc漢é~C~C" #\Return #\Newline)))
  (status (cl-weave:gen-integer :min 500 :max 599)))
 (let ((call nil) (expected nil) (current nil))
  (loop for char across body
        do (if (char= char #\Newline)
               (progn
                 (when (and current (char= (first current) #\Return)) (pop current))
                 (push (coerce (nreverse current) 'string) expected)
                 (setf current nil))
               (push char current)))
  (when current (push (coerce (nreverse current) 'string) expected))
  (setf expected (nreverse expected))
  (multiple-value-bind (kind fields)
      (run-http-get (lambda (method url timeout)
                      (setf call (list method url timeout))
                      (http-response status (aitools.text.domain:encode-utf8 body)))
                    "https://example.test/start")
    (expect kind :to-be :ok)
    (expect call :to-equal (list "GET" "https://example.test/start" 30))
    (expect (http-fields-value fields "http_status") :to-be status)
    (expect (http-fields-value fields "total_lines") :to-be (length expected))
    (expect (http-fields-value fields "lines") :to-equal expected)
    (expect (http-fields-value fields "truncated") :to-be (aitools.protocol.domain:json-boolean nil)))))
          (it "handles LF and CRLF, empty lines and terminal newlines"
              (dolist (ending (list (string #\Newline) (format nil "~C~C" #\Return #\Newline)))
                (dolist (final-newline '(nil t))
                  (let* ((body (concatenate 'string "alpha" ending "" ending "漢" (if final-newline ending "")))
                         (response (http-response 200 (aitools.text.domain:encode-utf8 body))))
                    (multiple-value-bind (kind fields)
                        (run-http-get (lambda (&rest ignored) (declare (ignore ignored)) response) "https://example.test/")
                      (expect kind :to-be :ok)
                      (expect (http-fields-value fields "lines") :to-equal (list "alpha" "" "漢"))
                      (expect (http-fields-value fields "total_lines") :to-be 3))))))
          (cl-weave:it-property
           "uses range and max-lines and masks the continuation URL"
           ((count (cl-weave:gen-integer :min 2 :max 15))
            (requested (cl-weave:gen-integer :min 1 :max 14))
            (label (cl-weave:gen-string :min-length 1 :max-length 10 :alphabet "abc012"))
            (secret (cl-weave:gen-string :min-length 1 :max-length 10 :alphabet "xyz789")))
           (let* ((limit (min requested (1- count)))
                  (lines (loop for n from 1 to count collect (format nil "~A~D" label n)))
                  (private-value (concatenate (quote string) "private" secret))
                  (response (http-response 200
                                           (aitools.text.domain:encode-utf8 (format nil "~{~A~%~}" lines))
                                           :url (format nil "https://example.test/final?api_key=~A" private-value))))
             (multiple-value-bind (kind fields)
                 (run-http-get (lambda (&rest ignored) (declare (ignore ignored)) response)
                               "https://example.test/start" :max-lines limit)
               (expect kind :to-be :partial)
               (expect (http-fields-value fields "lines") :to-equal (subseq lines 0 limit))
               (expect (http-fields-value fields "truncated") :to-be (aitools.protocol.domain:json-boolean t))
               (let ((command (first (http-fields-value fields "next_commands"))))
                 (expect (not (null (search (format nil "--range ~D:~D" (1+ limit) (min count (* 2 limit))) command))) :to-be t)
                 (expect (not (null (search "[REDACTED_SECRET]" command))) :to-be t)
                 (expect (search private-value command) :to-be nil)))))
          (it "uses the default 80-line window and parses open-ended ranges"
              (loop for count from 79 to 100
                    for response = (http-response 200
                                                  (aitools.text.domain:encode-utf8
                                                   (format nil "~{~D~%~}" (loop for n from 1 to count collect n))))
                    do (multiple-value-bind (kind fields)
                           (run-http-get (lambda (&rest ignored) (declare (ignore ignored)) response)
                                         "https://example.test/" :range "1:")
                         (expect kind :to-be (if (> count 80) :partial :ok))
                         (expect (http-fields-value fields "start_line") :to-be 1)
                         (expect (http-fields-value fields "total_lines") :to-be count)
                         (expect (length (http-fields-value fields "lines")) :to-be (min count 80))
                         (when (> count 80)
                           (expect (not (null (search (format nil "--range 81:~D" count)
                                                      (first (http-fields-value fields "next_commands")))))
                                   :to-be t)))))
          (it "caps each displayed line at 16384 UTF-8 bytes"
              (loop for prefix-length from 16382 to 16385
                    for line = (concatenate (quote string) (make-string prefix-length :initial-element #\a) "é")
                    for size = (+ prefix-length 2)
                    for expected = (cond ((<= size 16384) line)
                                         (t (make-string (min prefix-length 16384) :initial-element #\a)))
                    do (multiple-value-bind (kind fields)
                           (run-http-get (lambda (&rest ignored)
                                           (declare (ignore ignored))
                                           (http-response 200 (aitools.text.domain:encode-utf8 line)))
                                         "https://example.test/" :max-lines 1)
                         (expect kind :to-be (if (> size 16384) :partial :ok))
                         (expect (first (http-fields-value fields "lines")) :to-equal expected)
                         (expect (not (null (http-fields-value fields "next_commands")))
                                 :to-be (> size 16384)))))
          (cl-weave:it-property
           "redacts a whole PEM body and masks secret headers while omitting Location"
           ((suffix (cl-weave:gen-string :min-length 1 :max-length 20 :alphabet "ABCDEF012345"))
            (safe (cl-weave:gen-string :min-length 1 :max-length 20 :alphabet "xyz789")))
           (let* ((private-value (concatenate (quote string) "private" suffix))
                  (body (aitools.text.domain:encode-utf8
                         (format nil "-----BEGIN PRIVATE KEY-----~%~A~%-----END PRIVATE KEY-----~%~A"
                                 private-value safe)))
                  (response (http-response 200 body
                                           :headers (list (cons "Authorization" (format nil "Bearer ~A" private-value))
                                                          (cons "X-Api-Key" private-value)
                                                          (cons "X-Note" (format nil "api_key=~A" private-value))
                                                          (cons "Location" (format nil "https://other.test/?token=~A" private-value))))))
             (multiple-value-bind (kind fields)
                 (run-http-get (lambda (&rest ignored) (declare (ignore ignored)) response) "https://example.test/")
               (expect kind :to-be :ok)
               (let* ((lines (http-fields-value fields "lines"))
                      (body-text (format nil "~{~A~%~}" lines))
                      (headers (http-fields-value fields "headers"))
                      (members (mapcar (function aitools.protocol.domain:json-object-members) headers)))
                 (expect (not (null (search "[REDACTED_SECRET]" body-text))) :to-be t)
                 (expect (search private-value body-text) :to-be nil)
                 (expect (not (null (search safe body-text))) :to-be t)
                 (expect members :to-equal (list (list (cons "name" "Authorization") (cons "value" "[REDACTED_SECRET]"))
                                                 (list (cons "name" "X-Api-Key") (cons "value" "[REDACTED_SECRET]"))
                                                 (list (cons "name" "X-Note") (cons "value" "api_key=[REDACTED_SECRET]"))))))))
          (it "returns no lines for a range past the end"
              (multiple-value-bind (fields truncated)
                  (aitools.net.application::%http-get-fields
                   (http-response 200 (aitools.text.domain:encode-utf8 "only"))
                   "https://example.test/final" 99 101 80 nil)
                (expect truncated :to-be nil)
                (expect (http-fields-value fields "lines") :to-equal nil)))
          (cl-weave:it-property
 "reports invalid UTF-8 replacements at generated positions"
 ((prefix (cl-weave:gen-string :min-length 0 :max-length 20 :alphabet "abc"))
  (suffix (cl-weave:gen-string :min-length 0 :max-length 20 :alphabet "xyz"))
  (bad (cl-weave:gen-integer :min 128 :max 255))
  (count (cl-weave:gen-integer :min 1 :max 4)))
 (let* ((before (aitools.text.domain:encode-utf8 prefix))
        (after (aitools.text.domain:encode-utf8 suffix))
        (middle (make-array (* count 2) :element-type '(unsigned-byte 8)))
        (replacement (format nil "~{~A~}" (loop repeat count collect "�x"))))
  (loop for i below count do (setf (aref middle (* i 2)) bad
                                  (aref middle (1+ (* i 2))) #x78))
  (let ((body (concatenate '(vector (unsigned-byte 8)) before middle after (vector #xe2))))
   (multiple-value-bind (kind fields)
       (run-http-get (lambda (&rest ignored) (declare (ignore ignored)) (http-response 200 body))
                     "https://example.test/")
    (expect kind :to-be :ok)
    (expect (http-fields-value fields "encoding_errors") :to-be (1+ count))
    (expect (first (http-fields-value fields "lines"))
            :to-equal (concatenate 'string prefix replacement suffix "�"))))))
          (it "replaces invalid leading bytes and truncated UTF-8 sequences"
              (dolist (octets (list #(#xc0) #(#xf5) #(#xff) #(#xe2) #(#xff #x80)))
                (let* ((body (make-array (length octets) :element-type '(unsigned-byte 8) :initial-contents octets))
                       (count (length octets)))
                  (multiple-value-bind (kind fields)
                      (run-http-get (lambda (&rest ignored) (declare (ignore ignored)) (http-response 200 body))
                                    "https://example.test/")
                    (expect kind :to-be :ok)
                    (expect (http-fields-value fields "encoding_errors") :to-be count)
                    (expect (first (http-fields-value fields "lines"))
                            :to-equal (make-string count :initial-element #\�))))))
          (cl-weave:it-property
           "sends HEAD and returns no body even for an HTTP error status"
           ((status (cl-weave:gen-integer :min 400 :max 599))
            (body (cl-weave:gen-string :min-length 0 :max-length 30 :alphabet "abc漢é"))
            (seconds (cl-weave:gen-integer :min 1 :max 99)))
           (let ((call nil)
                 (response (http-response status (aitools.text.domain:encode-utf8 body)
                                          :headers (list (cons "Content-Length" (write-to-string (length body)))
                                                         (cons "Location" "https://other.test/")))))
             (multiple-value-bind (kind fields)
                 (run-http-head (lambda (method url timeout)
                                  (setf call (list method url timeout))
                                  response)
                                "https://example.test/" :timeout (format nil "~Ds" seconds))
               (expect kind :to-be :ok)
               (expect call :to-equal (list "HEAD" "https://example.test/" seconds))
               (expect (http-fields-value fields "http_status") :to-be status)
               (expect (assoc "body" fields :test (function string=)) :to-be nil)
               (expect (assoc "lines" fields :test (function string=)) :to-be nil)
               (expect (length (http-fields-value fields "headers")) :to-be 1)))))
