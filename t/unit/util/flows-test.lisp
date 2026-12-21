;;;;
;;;; Application flows use cl-boundary-kit contexts with deterministic fakes.
;;;; TEST-BOUNDARIES makes both input readers fail when called, so a flow that
;;;; reads standard input without `--stdin` cannot pass.
(in-package #:aitools.util.test)

(defun request (&rest arguments)
  (apply #'make-input-request arguments))

(defun file-reader (files)
  "A cl-weave mock for synchronous file reads."
  (make-mock-function
   (lambda (path limit)
     (let ((entry (assoc path files :test #'string=)))
       (cond ((null entry) (values :missing))
             ((> (length (cdr entry)) limit) (values :too-large))
             (t (values :octets (cdr entry))))))))

(describe "aitools.util.application input rules"
  (it "accepts exactly one input source across all source combinations"
    (loop for mask from 0 to 7
          for file-reader = (file-reader (list (cons "f" (string-bytes "abc"))))
          for stdin-reader = (stdin-reader "abc")
          for boundaries = (test-boundaries :read-file-octets file-reader :read-stdin-octets stdin-reader)
          for input = (request :content (and (logbitp 0 mask) "abc")
                               :content-file (and (logbitp 1 mask) "f")
                               :stdin (logbitp 2 mask))
          do (multiple-value-bind (kind fields) (run-flow #'util-tokens-flow boundaries input)
               (if (= (logcount mask) 1)
                   (progn (expect kind :to-be :ok)
                          (expect (field fields "chars") :to-be 3))
                   (progn (expect kind :to-be :error)
                          (expect (getf fields :code) :to-equal "argument.invalid")
                          (expect (getf fields :repairs) :not :to-be-falsy)))
               (expect (length (mock-calls file-reader)) :to-be (if (= mask 2) 1 0))
               (expect (length (mock-calls stdin-reader)) :to-be (if (= mask 4) 1 0)))))

  (it "forwards a missing input error through the encode flow"
    (multiple-value-bind (kind fields)
        (run-flow #'util-encode-flow (test-boundaries) "base64" (request))
      (expect kind :to-be :error)
      (expect (getf fields :code) :to-equal "argument.invalid")
      (expect (getf fields :repairs) :not :to-be-falsy)))

  (progn
    (flet ((stdin-encoding-p (text run-encode)
             (multiple-value-bind (kind fields) (funcall run-encode text)
               (and (eq kind :ok) (equal (field fields "output") (hex-oracle (string-bytes text)))))))
      (it-property "encodes generated standard input only when --stdin is given"
          ((text (cl-weave:gen-string :min-length 0 :max-length 80
                                      :alphabet (format nil "hi é~C~C" #\Return #\Newline))))
        (expect (stdin-encoding-p text
                  (lambda (input)
                    (run-flow #'util-encode-flow (test-boundaries :read-stdin-octets (stdin-reader input))
                              "hex" (request :stdin t))))
                :to-be-truthy))
      (it "encodes generated standard input only when --stdin is given broken reads empty input"
        (let ((broken (stdin-encoding-p "a"
                        (lambda (input)
                          (declare (ignore input))
                          (run-flow #'util-encode-flow (test-boundaries :read-stdin-octets (stdin-reader ""))
                                    "hex" (request :stdin t))))))
          (expect broken :to-be-falsy)))))

  (it "rejects every invalid standalone UTF-8 byte in standard input"
    (loop for byte from 128 to 255
          for reader = (make-mock-function
                        (lambda (limit)
                          (declare (ignore limit))
                          (values :octets (octets byte))))
          do (expect (getf (nth-value 1 (run-flow #'util-tokens-flow
                                                  (test-boundaries :read-stdin-octets reader)
                                                  (request :stdin t)))
                           :code)
                     :to-equal "input.not-utf8")))

  (it-property "encodes generated content-file bytes without decoding them"
      ((values (gen-list (gen-integer :min 0 :max 255) :min-length 0 :max-length 30)))
    (let* ((input (make-array (length values) :element-type '(unsigned-byte 8) :initial-contents values))
           (boundaries (test-boundaries :read-file-octets (file-reader (list (cons "bin" input)))))
           (encoded (field (nth-value 1 (run-flow #'util-encode-flow boundaries "base64"
                                                   (request :content-file "bin"))) "output")))
      (multiple-value-bind (kind decoded) (decode "base64" encoded)
        (expect kind :to-be :decoded)
        (expect decoded :to-equalp input))))

  (it "maps a missing --content-file to input.not-found and an oversized one to argument.invalid"
    (let ((boundaries (test-boundaries :read-file-octets (file-reader '()))))
      (expect (getf (nth-value 1 (run-flow #'util-encode-flow boundaries "hex" (request :content-file "nope"))) :code)
              :to-equal "input.not-found"))
    (let ((boundaries (test-boundaries :read-file-octets (make-mock-function
       (lambda (path limit)
         (declare (ignore path limit))
         (values :too-large))))))
      (expect (getf (nth-value 1 (run-flow #'util-encode-flow boundaries "hex" (request :content-file "big"))) :code)
              :to-equal "argument.invalid"))))

(describe "aitools.util.application util-encode-flow and util-decode-flow"
  (progn
    (flet ((roundtrip-p (text scheme alter)
             (let* ((encoded (field (nth-value 1 (run-flow #'util-encode-flow (test-boundaries) scheme
                                                            (request :content text))) "output")))
               (multiple-value-bind (kind fields)
                   (run-flow #'util-decode-flow (test-boundaries) scheme (request :content (funcall alter encoded)))
                 (and (eq kind :ok) (equal (field fields "output") text)
                      (null (assoc "binary" fields :test #'string=)))))))
      (it-property "round-trips generated text through each encoding"
          ((text (cl-weave:gen-string :min-length 0 :max-length 80
                                      :alphabet (format nil "héllo / wörld ✓~C~C" #\Return #\Newline)))
           (selection (gen-integer :min 0 :max 2)))
        (expect (roundtrip-p text (nth selection '("base64" "url" "hex")) #'identity) :to-be-truthy))
      (it "round-trips generated text through each encoding broken truncates encoded data"
        (let ((broken (roundtrip-p "abc" "hex"
                        (lambda (encoded) (subseq encoded 0 (- (length encoded) 2))))))
          (expect broken :to-be-falsy)))))

  (it-property "returns generated invalid UTF-8 bytes as binary hex"
      ((prefix (gen-list (gen-integer :min 0 :max 255) :min-length 0 :max-length 10))
       (suffix (gen-list (gen-integer :min 0 :max 255) :min-length 0 :max-length 10))
       (selection (gen-integer :min 0 :max 2)))
    (let* ((bytes (append prefix (list 255) suffix))
           (octets (make-array (length bytes) :element-type '(unsigned-byte 8) :initial-contents bytes))
           (hex (hex-oracle bytes))
           (scheme (nth selection '("base64" "url" "hex")))
           (encoded (encode-octets scheme octets)))
      (multiple-value-bind (kind fields) (run-flow #'util-decode-flow (test-boundaries) scheme (request :content encoded))
        (expect kind :to-be :ok)
        (expect (field fields "binary") :to-be t)
        (expect (field fields "output_hex") :to-equal hex)
        (expect (field fields "bytes") :to-be (length bytes))
        (expect (assoc "output" fields :test #'string=) :to-be nil))))

  (it "fails with input.syntax-error (exit code 1) on malformed input"
    (let ((code (getf (nth-value 1 (run-flow #'util-decode-flow (test-boundaries) "base64" (request :content "@@@@"))) :code)))
      (expect code :to-equal "input.syntax-error")
      (expect (aitools.protocol.domain:error-code-exit-code code) :to-be 1)))

  (it "rejects an unknown scheme from a direct caller"
    (expect (getf (nth-value 1 (run-flow #'util-encode-flow (test-boundaries) "rot13" (request :content "a"))) :code)
            :to-equal "argument.invalid"))
  (progn
    (flet ((binary-p (prefix kind selection alter)
             (let* ((bad (nth kind '((195) (240 159 154) (192 175) (224 128 128))))
                    (bytes (append (coerce (string-bytes prefix) 'list) bad))
                    (octets (make-array (length bytes) :element-type '(unsigned-byte 8) :initial-contents bytes))
                    (scheme (nth selection '("base64" "url" "hex")))
                    (encoded (encode-octets scheme octets)))
               (multiple-value-bind (result fields)
                   (run-flow #'util-decode-flow (test-boundaries) scheme (request :content encoded))
                 (let ((actual (funcall alter fields)))
                   (and (eq result :ok) (eq (field actual "binary") t)
                        (equal (field actual "output_hex") (hex-oracle bytes))
                        (eql (field actual "bytes") (length bytes))
                        (null (assoc "output" actual :test #'string=))))))))
      (it-property "returns binary for truncated and overlong UTF-8 after generated Unicode text"
          ((prefix (cl-weave:gen-string :min-length 0 :max-length 20 :alphabet "aé漢🚀"))
           (kind (gen-integer :min 0 :max 3))
           (selection (gen-integer :min 0 :max 2)))
        (expect (binary-p prefix kind selection #'identity) :to-be-truthy))
      (it "returns binary for truncated and overlong UTF-8 after generated Unicode text broken returns text"
        (let ((broken (binary-p "" 0 2
                        (lambda (fields) (remove "binary" fields :key #'car :test #'string=)))))
          (expect broken :to-be-falsy))))))

(describe "aitools.util.application util-redact-flow and util-tokens-flow"
  ;; Split marker and key prefix to avoid secret scanners mistaking test fixtures for credentials.
  (flet ((masks-p (value key-body prefix suffix run-redact)
         (let* ((marker (concatenate 'string "[" "REDACTED" "_SECRET]"))
                (text (format nil "~A ~A=~A key ~A~A ~A" prefix "password" value
                              (concatenate 'string "AK" "IA") key-body suffix))
                (fields (funcall run-redact text)))
           (and (equal (field fields "text")
                       (format nil "~A ~A=~A key ~A ~A" prefix "password" marker marker suffix))
                (eql (field fields "redactions") 2)))))
  (it-property "masks generated assignment and key-id values and preserves surrounding text"
      ((value (cl-weave:gen-string :min-length 1 :max-length 30 :alphabet "abcXYZ012345"))
       (key-body (cl-weave:gen-string :min-length 16 :max-length 16 :alphabet "ABCXYZ012345"))
       (prefix (cl-weave:gen-string :min-length 0 :max-length 20 :alphabet "qz "))
       (suffix (cl-weave:gen-string :min-length 0 :max-length 20 :alphabet "qz ")))
    (expect (masks-p value key-body prefix suffix
                     (lambda (text)
                       (nth-value 1 (run-flow #'util-redact-flow (test-boundaries) (request :content text)))))
            :to-be-truthy))
  (it "masks generated assignment and key-id values and preserves surrounding text broken leaks assignment value"
    (let ((broken (masks-p "fakevalue" "ABCXYZ012345ABCD" "prefix " " suffix"
                    (lambda (text)
                      (let ((fields (nth-value 1
                                      (run-flow #'util-redact-flow (test-boundaries) (request :content text)))))
                        (acons "text" text (remove "text" fields :key #'car :test #'string=)))))))
      (expect broken :to-be-falsy))))

  (progn (flet ((statistics-p (text run-tokens)
         (equal (funcall run-tokens text) (text-statistics text (length (string-bytes text))))))
  (it-property "reports statistics for generated text"
      ((text (cl-weave:gen-string :min-length 0 :max-length 50 :alphabet "abc é")))
    (expect (statistics-p text
              (lambda (input)
                (nth-value 1 (run-flow #'util-tokens-flow (test-boundaries) (request :content input)))))
            :to-be-truthy))
  (it "reports statistics for generated text broken reports character count as byte count"
    (let ((broken (statistics-p "漢a"
                    (lambda (input)
                      (let ((fields (nth-value 1
                                      (run-flow #'util-tokens-flow (test-boundaries) (request :content input)))))
                        (mapcar (lambda (entry)
                                  (if (equal (car entry) "bytes") (cons "bytes" (length input)) entry))
                                fields))))))
      (expect broken :to-be-falsy)))))
  (it "redacts only complete uppercase key identifiers and assignments"
    (let ((key-prefix (concatenate 'string "AK" "IA"))
          (marker (concatenate 'string "[" "REDACTED" "_SECRET]")))
      (dolist (length '(15 16 17))
        (let* ((text (concatenate 'string key-prefix (make-string length :initial-element #\A)))
               (fields (nth-value 1 (run-flow #'util-redact-flow (test-boundaries) (request :content text))))
               (redacted (= length 16)))
          (expect (field fields "text") :to-equal (if redacted marker text))
          (expect (field fields "redactions") :to-be (if redacted 1 0))))
      (dolist (text (list "password"
                          (concatenate 'string key-prefix (make-string 15 :initial-element #\A) "a")
                          (concatenate 'string (string-downcase key-prefix)
                                       (make-string 16 :initial-element #\A))))
        (let ((fields (nth-value 1 (run-flow #'util-redact-flow (test-boundaries) (request :content text)))))
          (expect (field fields "text") :to-equal text)
          (expect (field fields "redactions") :to-be 0)))))
  (it "reports statistic fields in the documented order"
    (let ((fields (nth-value 1 (run-flow #'util-tokens-flow (test-boundaries) (request :content "a bc")))))
      (expect (mapcar #'car fields)
              :to-equal '("approx_tokens" "chars" "bytes" "lines" "words" "max_line_chars")))))

