(in-package #:aitools.integration.util-cli-test)

(describe "aitools util commands through dispatch"
  (cl-weave:it-property "evaluates big integers and exact rationals through dispatch"
      ((integer (cl-weave:gen-integer :min 0 :max 1000000)))
    (let* ((whole (+ (expt 2 100) integer))
           (expression (format nil "~D/3 + 2**100" (1+ (* 3 integer))))
           (expected (format nil "~D.3333333333" whole))
           (exact (format nil "~D/3" (1+ (* 3 whole)))))
      (multiple-value-bind (code envelope stream) (run-util-command "util" "calc" expression)
        (expect code :to-be 0)
        (expect stream :to-be :stdout)
        (expect envelope :to-match-envelope "status" "ok" "command" "util calc")
        (expect (aitools.test.support:envelope-value envelope "command") :to-equal "util calc")
        (expect (aitools.test.support:envelope-value envelope "result") :to-equal expected)
        (expect (aitools.test.support:envelope-value envelope "exact") :to-equal exact))))

  (it "exits 1 with input.syntax-error on division by zero"
    (multiple-value-bind (code envelope stream) (run-util-command "util" "calc" "1/(3-3)")
      (expect code :to-be 1)
      (progn (expect stream :to-be :stderr) (expect envelope :to-match-envelope "status" "error" "command" "util calc"))
      (expect (aitools.test.support:envelope-value envelope "error" "code") :to-equal "input.syntax-error")))

  (it "exits 1 on invalid decode input and on a missing input source"
    (expect (run-util-command "util" "decode" "hex" "--content" "xyz") :to-be 1)
    (multiple-value-bind (code envelope) (run-util-command "util" "encode" "base64")
      (expect code :to-be 1)
      (expect (aitools.test.support:envelope-value envelope "error" "code") :to-equal "argument.invalid")))

  (progn
    (flet ((base64-file-p (bytes alter)
             (let* ((octets (coerce bytes '(vector (unsigned-byte 8))))
                    (expected-hex (aitools.util.test::hex-oracle bytes)))
               (multiple-value-bind (valid text)
                   (handler-case (values t (sb-ext:octets-to-string octets :external-format :utf-8))
                     (sb-int:character-decoding-error () (values nil nil)))
                 (uiop:with-temporary-file (:pathname path :type "bin" :element-type '(unsigned-byte 8)
                                            :stream stream :direction :output)
                   (write-sequence octets stream)
                   (finish-output stream)
                   (multiple-value-bind (code envelope)
                       (run-util-command "util" "encode" "base64" "--content-file" (uiop:native-namestring path))
                     (multiple-value-bind (decode-code decoded)
                         (run-util-command "util" "decode" "base64" "--content"
                                           (aitools.test.support:envelope-value envelope "output"))
                       (and (= code 0) (= decode-code 0)
                            (eql (aitools.test.support:envelope-value decoded "bytes") (length bytes))
                            (if valid
                                (equal (funcall alter (aitools.test.support:envelope-value decoded "output")) text)
                                (and (eq (aitools.test.support:envelope-value decoded "binary") t)
                                     (equal (funcall alter (aitools.test.support:envelope-value decoded "output_hex"))
                                            expected-hex)))))))))))
      (cl-weave:it-property "round-trips arbitrary file bytes through base64"
          ((bytes (cl-weave:gen-list (cl-weave:gen-integer :min 0 :max 255) :min-length 0 :max-length 32)))
        (expect (base64-file-p bytes #'identity) :to-be-truthy))
      (it "round-trips arbitrary file bytes through base64 broken drops last decoded byte"
        (let ((broken (base64-file-p '(0 255 1 254) (lambda (text) (subseq text 0 (- (length text) 2))))))
          (expect broken :to-be-falsy)))))

  (it "reports input.not-found for a missing --content-file"
    (multiple-value-bind (code envelope) (run-util-command "util" "tokens" "--content-file" "/nonexistent/aitools-util-test")
      (expect code :to-be 1)
      (expect (aitools.test.support:envelope-value envelope "error" "code") :to-equal "input.not-found")))

  (cl-weave:it-property "generates the requested number of v4 and ordered v7 UUIDs"
      ((count (cl-weave:gen-integer :min 1 :max 100)))
    (let ((v4 (coerce (aitools.test.support:envelope-value
                       (nth-value 1 (run-util-command "util" "uuid" "--count"
                                                       (write-to-string count))) "values")
                      (quote list)))
          (v7 (coerce (aitools.test.support:envelope-value
                       (nth-value 1 (run-util-command "util" "uuid" "--kind" "v7"
                                                       "--count" (write-to-string count))) "values")
                      (quote list))))
      (expect (length v4) :to-be count)
      (expect (length v7) :to-be count)
      (expect (length (remove-duplicates v4 :test (function string=))) :to-be count)
      (expect (every (lambda (uuid) (char= (char uuid 14) #\4)) v4) :to-be t)
      (expect (every (lambda (uuid) (char= (char uuid 14) #\7)) v7) :to-be t)
      (expect (loop for (a b) on v7 while b always (string< a b)) :to-be t)))

  (cl-weave:it-property "generates random strings of the requested length and count"
      ((length (cl-weave:gen-integer :min 1 :max 128))
       (count (cl-weave:gen-integer :min 1 :max 10)))
    (multiple-value-bind (code envelope)
        (run-util-command "util" "random" "--length" (write-to-string length)
                          "--count" (write-to-string count))
      (let ((values (coerce (aitools.test.support:envelope-value envelope "values") (quote list))))
        (expect code :to-be 0)
        (expect (length values) :to-be count)
        (expect (every (lambda (value)
                         (and (= (length value) length)
                              (every (lambda (c) (digit-char-p c 16)) value)))
                       values)
                :to-be t))))

  (it "rejects an unknown --alphabet choice at the argument parser"
    (expect (run-util-command "util" "random" "--alphabet" "emoji") :to-be 1))

  (it "lists every util command in the schema"
    (let ((names (map 'list (lambda (entry) (gethash "name" entry))
                      (aitools.test.support:envelope-value (nth-value 1 (run-util-command "schema")) "commands"))))
      (dolist (name '("util encode" "util decode" "util redact" "util tokens" "util calc" "util uuid" "util random"))
        (expect (find name names :test #'string=) :to-equal name)))))

(describe "aitools util edit boundary handoff"
  (progn
    (flet ((handoff-p (tag select-store)
             (let* ((directory (concatenate 'string "/" tag))
                    (host (aitools.workspace.infrastructure:make-host-workspace-boundaries
                           :current-directory (lambda () directory)))
                    (store (lambda (&rest arguments) (declare (ignore arguments)) tag))
                    (boundaries (cl-boundary-kit:boundary-context-with
                                 (cl-boundary-kit:boundary-context-with (cl-boundary-kit:make-boundary-context)
                                                                       :workspace-host host)
                                 :open-store (funcall select-store store)))
                    (seen nil))
               (cl-weave:with-mocked-functions
                   (((symbol-function 'aitools.edit.application:run-write-command/k)
                     (lambda (received plan &rest arguments)
                       (declare (ignore plan))
                       (let ((received-host (cl-boundary-kit:boundary-context-require received :workspace-host))
                             (received-store (cl-boundary-kit:boundary-context-require received :open-store)))
                         (setf seen (list (cl-boundary-kit:working-directory-get
                                           (cl-boundary-kit:boundary-context-require received-host :working-directory))
                                          (funcall received-store))))
                       (funcall (getf arguments :on-ok) nil))))
                 (aitools.util.application::%write-decoded boundaries "hex" "6869" #(104 105) "/out"
                  :on-ok #'identity :on-error (lambda (&rest arguments) (declare (ignore arguments)))))
               (equal seen (list directory tag)))))
      (cl-weave:it-property "passes generated host and store capabilities to the write flow"
          ((tag (cl-weave:gen-string :min-length 1 :max-length 20 :alphabet "abcdefghijklmnopqrstuvwxyz")))
        (expect (handoff-p tag #'identity) :to-be-truthy))
      (it "passes generated host and store capabilities to the write flow broken swaps store capability"
        (let ((broken (handoff-p "correct"
                        (lambda (store) (lambda (&rest args) (declare (ignore args))
                                          (concatenate 'string (funcall store) "-wrong"))))))
          (expect broken :to-be-falsy)))))
  (it "passes the same workspace and store objects to the write flow"
    (let* ((host (aitools.workspace.infrastructure:make-host-workspace-boundaries))
           (store (function identity))
           (boundaries (cl-boundary-kit:boundary-context-with
                        (cl-boundary-kit:boundary-context-with
                         (cl-boundary-kit:make-boundary-context) :workspace-host host)
                        :open-store store))
           (seen nil))
      (cl-weave:with-mocked-functions
          (((symbol-function (quote aitools.edit.application:run-write-command/k))
            (lambda (received plan &rest arguments)
              (declare (ignore plan))
              (setf seen (list (cl-boundary-kit:boundary-context-require received :workspace-host)
                               (cl-boundary-kit:boundary-context-require received :open-store)))
              (funcall (getf arguments :on-ok) nil))))
        (aitools.util.application::%write-decoded boundaries "hex" "6869" #(104 105) "/out"
         :on-ok (function identity)
         :on-error (lambda (&rest arguments) (declare (ignore arguments)))))
      (expect (first seen) :to-be host)
      (expect (second seen) :to-be store))))

(describe "aitools util decode text redaction"
  (it "masks a secret in decoded text and keeps other decoded text"
    (flet ((decoded (text)
             (multiple-value-bind (code envelope)
                 (run-util-command "util" "decode" "hex" "--content"
                                   (format nil "~(~{~2,'0X~}~)" (coerce (aitools.test.support:string-bytes text) 'list)))
               (expect code :to-be 0)
               (list (aitools.test.support:envelope-value envelope "output")
                     (aitools.test.support:envelope-value envelope "redactions")))))
      (expect (decoded (format nil "a npm_~A z" "0Canary1Canary2Canary3")) :to-equal '("a [REDACTED_SECRET] z" 1))
      (expect (decoded "plain text") :to-equal '("plain text" nil)))))
