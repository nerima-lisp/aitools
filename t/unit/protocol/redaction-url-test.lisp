(in-package #:aitools.protocol.test)

(defun %url-text (template)
  "TEMPLATE with P, H, and R standing for the parts around a URL password."
  (with-output-to-string (out)
    (loop for char across template
          do (write-string (case char
                             (#\P "postgres://user:")
                             (#\H "@example.com/db")
                             (#\R "[REDACTED_SECRET]")
                             (t (string char)))
                           out))))

(defun %json-string (text)
  (with-output-to-string (out)
    (write-char #\" out)
    (loop for char across text
          do (when (find char "\"\\") (write-char #\\ out))
             (write-char char out))
    (write-char #\" out)))

(defun %url-document (password depth)
  "A JSON object holding a URL with PASSWORD and a later e-mail address, itself
held as a string in DEPTH more objects."
  (let ((text (format nil "{\"url\":~A,\"c\":\"dev@example.com\"}"
                      (%json-string (%url-text (format nil "P~AH" password))))))
    (loop repeat depth
          do (setf text (format nil "{\"m\":~A,\"c\":\"dev@example.com\"}" (%json-string text))))
    text))

(defun %generated-passwords (count)
  "COUNT passwords of 1 to 12 characters, the same ones on every run."
  (let ((state 20261223) (alphabet "\"\\,:{}[]@ab1"))
    (flet ((next (limit)
             (setf state (mod (+ (* state 1103515245) 12345) 2147483648))
             (mod (ash state -16) limit)))
      (loop repeat count
            collect (let ((password (make-string (1+ (next 12)))))
                      (map-into password (lambda () (char alphabet (next (length alphabet))))))))))

(defun %url-document-failures (passwords)
  "The (PASSWORD DEPTH) pairs whose document is not masked to exactly the
document of the mask."
  (loop for password in passwords
        append (loop for depth from 0 to 2
                     unless (equal (multiple-value-list (redact-secrets (%url-document password depth)))
                                   (list (%url-document "[REDACTED_SECRET]" depth) 1))
                       collect (list password depth))))

(describe "aitools.protocol.domain quotes that do not end a URL"
  (it-each (("Pab\",\"cdH" "PRH")
            ("Pab\"},\"cdH" "PRH")
            ("Pab\":\"cdH" "PRH")
            ("Pab\",1,\"cdH" "PRH")
            ("{\"url\":\"Pab\\\",\\\"cdH\",\"c\":\"dev@example.com\"}"
             "{\"url\":\"PRH\",\"c\":\"dev@example.com\"}")
            ("DATABASE_URL=\"Pab\",\"cdH\"" "DATABASE_URL=\"PRH\"")
            ("\"Pab\"\",\"\"cdH\",\"dev@example.com\"" "\"PRH\",\"dev@example.com\"")
            ("{\"a\":\"b\"} Pab\",\"cdH" "{\"a\":\"b\"} PRH")
            ("\"open
Pab\",\"cdH" "\"open
PRH"))
      "masks the whole password of ~S, and nothing more on a second pass"
      (template masked)
    (multiple-value-bind (text count) (redact-secrets (%url-text template))
      (expect count :to-be 1)
      (expect text :to-equal (%url-text masked))
      (expect (multiple-value-list (redact-secrets text)) :to-equal (list text 0))))

  (it-each (("{\"msg\":\"say \\\"hi\\\" http://localhost:8080\",\"c\":\"d@e\"}")
            ("f(\"http://localhost:8080\",\"dev@example.com\")")
            ("{\"msg\":\"see http://localhost:$PORT\",\"c\":\"d@e\"}"))
      "ends the URL at the quote that closes its string: ~S"
      (text)
    (expect (multiple-value-list (redact-secrets text)) :to-equal (list text 0))))

(describe "aitools.protocol.domain URL passwords in nested JSON"
  (it "masks exactly the password, whatever quotes and backslashes it holds"
    (let ((passwords (%generated-passwords 500)))
      (expect (count-if (lambda (password) (find #\" password)) passwords) :to-be-greater-than 0)
      (expect (%url-document-failures passwords) :to-equal '())))

  (it "fails for a scanner that ignores the backslashes before a quote"
    (let ((quote-level #'aitools.protocol.domain::%quote-level))
      (unwind-protect
           (progn
             (setf (symbol-function 'aitools.protocol.domain::%quote-level) (constantly 0))
             (expect (%url-document-failures (%generated-passwords 500)) :not :to-equal '()))
        (setf (symbol-function 'aitools.protocol.domain::%quote-level) quote-level)))))
