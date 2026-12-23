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
          do (case char
               (#\Newline (write-string "\\n" out))
               (#\Return (write-string "\\r" out))
               (#\Tab (write-string "\\t" out))
               ((#\" #\\) (write-char #\\ out) (write-char char out))
               (t (write-char char out))))
    (write-char #\" out)))

(defun %url-documents (url)
  "JSON texts holding URL and a later e-mail address: an object and arrays with
several line breaks and indents, each also held as a string in 1 and 2 objects."
  (loop for text in (cons (format nil "{\"url\":~A,\"c\":\"dev@example.com\"}" (%json-string url))
                          (loop for gap in (list "" (format nil "~%") (format nil "~%~C" #\Tab)
                                                 (format nil "~C~%~C~C" #\Return #\Tab #\Tab))
                                collect (format nil "[~A~A,~A\"dev@example.com\"~A]"
                                                gap (%json-string url) gap gap)))
        append (loop repeat 3
                     collect text
                     do (setf text (format nil "{\"m\":~A,\"c\":\"dev@example.com\"}" (%json-string text))))))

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
  "The documents of PASSWORDS that are not masked to exactly the document of
the mask."
  (loop with masked = (%url-documents (%url-text "PRH"))
        for password in passwords
        append (loop for document in (%url-documents (%url-text (format nil "P~AH" password)))
                     for expected in masked
                     unless (equal (multiple-value-list (redact-secrets document)) (list expected 1))
                       collect document)))

(describe "aitools.protocol.domain quotes that do not end a URL"
  (it-each (("Pab\",\"cdH" "PRH")
            ("Pab\"},\"cdH" "PRH")
            ("Pab\":\"cdH" "PRH")
            ("Pab\",1,\"cdH" "PRH")
            ("{\"url\":\"Pab\\\",\\\"cdH\",\"c\":\"dev@example.com\"}"
             "{\"url\":\"PRH\",\"c\":\"dev@example.com\"}")
            ("db=\"Pab\",\"cdH\"" "db=\"PRH\"")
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
            ("{\"msg\":\"see http://localhost:$PORT\",\"c\":\"d@e\"}")
            ("{\"body\": \"[\\n\\t\\\"http://localhost:8080\\\",\\n\\t\\\"dev@example.com\\\"\\n]\"}")
            ("{\"body\": \"f(\\n\\t\\\"http://localhost:8080\\\",\\n\\t\\\"dev@example.com\\\")\"}")
            ("{\"body\": \"list\\n\\\"http://localhost:8080\\\",\\\"dev@example.com\\\"\"}"))
      "ends the URL at the quote that closes its string: ~S"
      (text)
    (expect (multiple-value-list (redact-secrets text)) :to-equal (list text 0))))

(describe "aitools.protocol.domain URL passwords in nested JSON"
  (it "masks exactly the password, whatever quotes and backslashes it holds"
    (let ((passwords (%generated-passwords 500)))
      (expect (count-if (lambda (password) (find #\" password)) passwords) :to-be-greater-than 0)
      (expect (%url-document-failures passwords) :to-equal '())))

  (it-each (("a
\"open
Pab\",\"cdH" "a
\"open
PRH")
            ("(\"open
Pab\",\"cdH" "(\"open
PRH"))
      "masks a password on the line after an unclosed quote, in 0 to 2 JSON strings: ~S"
      (template masked)
    (loop repeat 3
          for text = (%url-text template) then (format nil "{\"log\":~A}" (%json-string text))
          for expected = (%url-text masked) then (format nil "{\"log\":~A}" (%json-string expected))
          do (expect (multiple-value-list (redact-secrets text)) :to-equal (list expected 1))
             (expect (multiple-value-list (redact-secrets expected)) :to-equal (list expected 0))))

  (it "leaves documents without a password as they are"
    (dolist (document (%url-documents "http://localhost:8080"))
      (expect (multiple-value-list (redact-secrets document)) :to-equal (list document 0))))

  (it "fails for a scanner that ignores the backslashes before a quote"
    (cl-weave:with-mocked-functions
        (((symbol-function 'aitools.protocol.domain::%quote-level) (constantly 0)))
      (expect (%url-document-failures (%generated-passwords 500)) :not :to-equal '()))))
