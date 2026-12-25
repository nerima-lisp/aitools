(in-package #:aitools.protocol.test)

(describe "aitools.protocol.infrastructure envelope buffer gap coverage"
  (it "stores nothing more once the buffer total reaches the limit"
    (let* ((buffer (make-instance 'aitools.protocol.infrastructure::envelope-buffer))
           (limit aitools.protocol.infrastructure::+envelope-max-length+))
      (setf (aitools.protocol.infrastructure::envelope-buffer-total buffer) limit)
      (sb-gray:stream-write-char buffer #\x)
      (expect (aitools.protocol.infrastructure::envelope-buffer-total buffer)
              :to-be (1+ limit))
      (expect (aitools.protocol.infrastructure::envelope-buffer-chunks buffer) :to-be nil)
      (expect (aitools.protocol.infrastructure::envelope-buffer-used buffer) :to-be 0)))

  (it "writes a string without an end argument across a full chunk"
    (let ((buffer (make-instance 'aitools.protocol.infrastructure::envelope-buffer)))
      (sb-gray:stream-write-string buffer (make-string 65536 :initial-element #\a))
      (expect (aitools.protocol.infrastructure::envelope-buffer-used buffer) :to-be 65536)
      (sb-gray:stream-write-string buffer "b")
      (expect (aitools.protocol.infrastructure::envelope-buffer-used buffer) :to-be 1)
      (expect (length (aitools.protocol.infrastructure::envelope-buffer-chunks buffer))
              :to-be 2)
      (let ((out (make-string-output-stream)))
        (aitools.protocol.infrastructure::flush-envelope-buffer buffer out)
        (expect (length (get-output-stream-string out)) :to-be 65537))))

  (it "refuses to flush a buffer whose total passed the limit"
    (let* ((buffer (make-instance 'aitools.protocol.infrastructure::envelope-buffer))
           (limit aitools.protocol.infrastructure::+envelope-max-length+))
      (setf (aitools.protocol.infrastructure::envelope-buffer-total buffer) (1+ limit))
      (let ((condition
              (handler-case
                  (progn
                    (aitools.protocol.infrastructure::flush-envelope-buffer
                     buffer (make-string-output-stream))
                    nil)
                (aitools.protocol.infrastructure:envelope-too-large (condition) condition))))
        (expect condition :to-be-truthy)
        (expect (aitools.protocol.infrastructure:envelope-too-large-limit condition)
                :to-be limit)))))

(describe "aitools.protocol.application redact-envelope-value gap coverage"
  (it "adds a redactions member to a redacted JSON object"
    (let ((object (json-object-from-alist (list (cons "token" "AKIAIOSFODNN7EXAMPLE")))))
      (multiple-value-bind (envelope count)
          (aitools.protocol.application:redact-envelope-value object)
        (expect count :to-be 1)
        (expect (json-alist-value envelope "token") :to-equal "[REDACTED_SECRET]")
        (expect (json-alist-value envelope "redactions") :to-be 1))))

  (it "adds to an existing integer redactions member"
    (let ((object (json-object-from-alist
                   (list (cons "redactions" 2) (cons "token" "AKIAIOSFODNN7EXAMPLE")))))
      (multiple-value-bind (envelope count)
          (aitools.protocol.application:redact-envelope-value object)
        (expect count :to-be 1)
        (expect (json-alist-value envelope "redactions") :to-be 3)
        (expect (length (aitools.protocol.domain:json-object-members envelope)) :to-be 2))))

  (it "appends a redactions member when the existing one is not an integer"
    (let ((object (json-object-from-alist
                   (list (cons "redactions" "seven") (cons "token" "AKIAIOSFODNN7EXAMPLE")))))
      (multiple-value-bind (envelope count)
          (aitools.protocol.application:redact-envelope-value object)
        (expect count :to-be 1)
        (expect (cdr (assoc "redactions" (aitools.protocol.domain:json-object-members envelope) :test #'equal))
                :to-equal "seven")
        (expect (cdr (car (last (aitools.protocol.domain:json-object-members envelope)))) :to-be 1))))

  (it "leaves non-object and unredacted values without a redactions member"
    (multiple-value-bind (value count)
        (aitools.protocol.application:redact-envelope-value
         (list "AKIAIOSFODNN7EXAMPLE"))
      (expect count :to-be 1)
      (expect value :to-equal '("[REDACTED_SECRET]")))
    (let ((object (json-object-from-alist (list (cons "plain" "text")))))
      (multiple-value-bind (value count)
          (aitools.protocol.application:redact-envelope-value object)
        (expect count :to-be 0)
        (expect (eq value object) :to-be t))))

  (it "reuses a redacted subtree inside a redaction scope"
    (aitools.protocol.application:call-with-redaction-scope
     (lambda ()
       (let* ((object (json-object-from-alist (list (cons "token" "AKIAIOSFODNN7EXAMPLE"))))
              (first (aitools.protocol.application:redact-envelope-value object)))
         (multiple-value-bind (again count)
             (aitools.protocol.application:redact-envelope-value first)
           (expect count :to-be 0)
           (expect (eq again first) :to-be t))))))

  (it "masks a value derived from a masked one only when the source was not masked"
    (let ((secret "AKIAIOSFODNN7EXAMPLE"))
      (flet ((object (text) (json-object-from-alist (list (cons "token" text))))
             (mask (value) (nth-value 1 (aitools.protocol.application:redact-envelope-value value))))
        (aitools.protocol.application:call-with-redaction-scope
         (lambda ()
           (let ((source (aitools.protocol.application:redact-envelope-value (object secret)))
                 (derived (object secret)))
             (expect (eq (aitools.protocol.application:inherit-redaction source derived) derived)
                     :to-be t)
             (expect (mask derived) :to-be 0)
             (expect (mask (aitools.protocol.application:inherit-redaction
                            (object secret) (object secret)))
                     :to-be 1))))
        (expect (mask (aitools.protocol.application:inherit-redaction
                       (object secret) (object secret)))
                :to-be 1))))

  (it "nests redaction scopes"
    (let ((called nil))
      (aitools.protocol.application:call-with-redaction-scope
       (lambda ()
         (aitools.protocol.application:call-with-redaction-scope
          (lambda () (setf called t)))))
      (expect called :to-be t)))

  (it "compares default pattern lists one at a time"
    (let ((aitools.data:*redaction-slack-prefixes*
            (cons "zzt-" (copy-list aitools.data:*redaction-slack-prefixes*))))
      (expect (redact-secrets "plain") :to-equal "plain"))
    (let ((aitools.data:*redaction-extra-prefixes*
            (cons "zzt-" (copy-list aitools.data:*redaction-extra-prefixes*))))
      (expect (redact-secrets "plain") :to-equal "plain"))
    (let ((aitools.data:*redaction-aws-key-prefixes*
            (cons "zzt-" (copy-list aitools.data:*redaction-aws-key-prefixes*))))
      (expect (redact-secrets "plain") :to-equal "plain")))

  (it "recognizes a non-lowercase key name is not safe lowercase"
    (let ((object (json-object-from-alist (list (cons "NOTE" "text")))))
      (multiple-value-bind (value count) (redact-json-value object)
        (expect count :to-be 0)
        (expect (json-alist-value value "NOTE") :to-equal "text"))))

  (it "rebuilds an object when a nested container was copied without redactions"
    (let* ((table (make-hash-table :test 'equal)))
      (setf (gethash "k" table) "v")
      (let ((object (json-object-from-alist (list (cons "data" table)))))
        (multiple-value-bind (value count) (redact-json-value object)
          (expect count :to-be 0)
          (expect (eq (json-alist-value value "data") table) :to-be nil))))))

(describe "aitools.protocol.domain redaction-patterns gap coverage"
  (it "handles empty and non-ASCII patterns in the live configuration"
    (let ((aitools.data:*redaction-literal-prefixes*
            (cons "秘L" (cons "" (copy-list aitools.data:*redaction-literal-prefixes*))))
          (aitools.data:*redaction-slack-prefixes*
            (cons "" (copy-list aitools.data:*redaction-slack-prefixes*)))
          (aitools.data:*redaction-extra-prefixes*
            (cons "" (copy-list aitools.data:*redaction-extra-prefixes*)))
          (aitools.data:*redaction-aws-key-prefixes*
            (cons "秘A" (cons "" (copy-list aitools.data:*redaction-aws-key-prefixes*))))
          (aitools.data:*redaction-secret-key-names*
            (cons "秘K" (cons "" (copy-list aitools.data:*redaction-secret-key-names*))))
          (aitools.data:*redaction-extra-key-names*
            (cons "" (copy-list aitools.data:*redaction-extra-key-names*))))
      (multiple-value-bind (text count) (redact-secrets "é 秘")
        (expect count :to-be 0)
        (expect text :to-equal "é 秘"))))

  (it "bounds an escaped quoted assignment value"
    (expect (multiple-value-list
             (aitools.protocol.domain::%assignment-value-bounds "\"abc\"" 0))
            :to-equal '(1 4))
    (expect (multiple-value-list
             (aitools.protocol.domain::%assignment-value-bounds "\\\"abc\"" 1))
            :to-equal '(2 6)))

  (it "walks escaped quotes to find the next unescaped quote"
    (expect (multiple-value-list
             (aitools.protocol.domain::%escaped-value-bounds "\"abc\"" 0))
            :to-equal '(1 5))
    (expect (multiple-value-list
             (aitools.protocol.domain::%escaped-value-bounds "\"ab\\\"cd\"" 0))
            :to-equal '(1 3)))

  (it "masks URL userinfo passwords"
    (multiple-value-bind (text count)
        (redact-secrets "https://user:pass@example.com/path")
      (expect count :to-be 1)
      (expect text :to-equal "https://user:[REDACTED_SECRET]@example.com/path"))
    (multiple-value-bind (text count)
        (redact-secrets "https://user:pass@host?q=1")
      (expect count :to-be 1)
      (expect text :to-equal "https://user:[REDACTED_SECRET]@host?q=1"))
    (multiple-value-bind (text count)
        (redact-secrets "https://user:pass@host#frag")
      (expect count :to-be 1)
      (expect text :to-equal "https://user:[REDACTED_SECRET]@host#frag"))
    (multiple-value-bind (text count)
        (redact-secrets "https://user:pass@host tail")
      (expect count :to-be 1)
      (expect text :to-equal "https://user:[REDACTED_SECRET]@host tail"))
    (multiple-value-bind (text count)
        (redact-secrets "https://user:pass@host")
      (expect count :to-be 1)
      (expect text :to-equal "https://user:[REDACTED_SECRET]@host"))
    (multiple-value-bind (text count)
        (redact-secrets "https://user@host/x https://a:b@c/y")
      (expect count :to-be 1)
      (expect text :to-equal "https://user@host/x https://a:[REDACTED_SECRET]@c/y"))
    (dolist (text (list "https://user:@host" "https://user@host"
                        "https://example.com/path"))
      (multiple-value-bind (masked count) (redact-secrets text)
        (expect count :to-be 0)
        (expect masked :to-equal text))))

  (it "masks Authorization Basic credentials"
    (multiple-value-bind (text count)
        (redact-secrets "Authorization: Basic dXNlcjpwYXNz")
      (expect count :to-be 1)
      (expect text :to-equal "Authorization: Basic [REDACTED_SECRET]"))
    (multiple-value-bind (text count)
        (redact-secrets "Authorization: Basic abc Authorization: Basic def")
      (expect count :to-be 2)
      (expect text :to-equal
              "Authorization: Basic [REDACTED_SECRET] Authorization: Basic [REDACTED_SECRET]"))
    (multiple-value-bind (text count) (redact-secrets "Authorization: Basic ")
      (expect count :to-be 0)
      (expect text :to-equal "Authorization: Basic "))))
