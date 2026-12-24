;;;; What a PEM marker constant in source code may and may not mask around it.
;;;; Every key here is made up.
(in-package #:aitools.protocol.test)

(defparameter *made-up-body* "MIIEvQIBADANBgkqhkiG9w0BAQEFAASCBKcwggSjAgEAAoIBAQC7VJTUt9Us8cKj")

(defun %lines (&rest lines)
  (format nil "~{~A~^~%~}" lines))

(describe "aitools.protocol.domain source code around a PEM marker constant"
  (it-each (("  \"application/json\",") ("  \"utf8\",") ("  \"a\",") ("  \"addEventListener\",")
            ("import a from \"components/authentication\"") ("import a from 'components/UserMenu';")
            ("  \"components/oauth2\",") ("-applicationjsontext"))
      "keeps ~S after a BEGIN constant without an END line"
      (line)
    (let ((text (%lines "const b = \"-----BEGIN PRIVATE KEY-----\";" line "  \"utf8\"," "  \"a\",")))
      (expect (redact-secrets text)
              :to-equal (%lines "const b = \"[REDACTED_SECRET]" line "  \"utf8\"," "  \"a\","))))

  (it "keeps an import directly before an END marker"
    (expect (redact-secrets (%lines "import a from \"components/authentication\"" "-----END PRIVATE KEY-----"))
            :to-equal (%lines "import a from \"components/authentication\"" "[REDACTED_SECRET]")))

  (it-each (("~A") ("\"~A\\n\"") ("k[\"pem\"] += \"~A\\n\"") ("k['a-b'] += '~A'") ("$k[\"pem\"] .= \"~A\\n\";")
            ("m.put(\"pem\", \"~A\");"))
      "masks a body line written as ~S, and the short line after it"
      (format)
    (let* ((body (format nil format *made-up-body*))
           (last (format nil format "Qx9="))
           (open (redact-secrets (%lines "-----BEGIN PRIVATE KEY-----" body last)))
           (closed (redact-secrets (%lines body last "-----END PRIVATE KEY-----"))))
      (expect open :to-equal "[REDACTED_SECRET]")
      (expect closed :to-equal "[REDACTED_SECRET]")))

  (it "takes no 64-character text for words"
    (let ((line (format nil "\"~A\"" (make-string 64 :initial-element #\a))))
      (expect (redact-secrets (%lines "-----BEGIN PRIVATE KEY-----" line)) :to-equal "[REDACTED_SECRET]")))

  (it "masks random body lines of every width a key is wrapped at"
    (let ((alphabet "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/")
          (state (sb-ext:seed-random-state 20261224)))
      (dolist (width '(48 64 70 76))
        (loop repeat 200
              for body = (map-into (make-string width) (lambda () (char alphabet (random 64 state))))
              do (expect (redact-secrets (%lines "-----BEGIN PRIVATE KEY-----" (format nil "x[\"k\"] += \"~A\\n\"" body)))
                         :to-equal "[REDACTED_SECRET]"))))))

(describe "aitools.protocol.domain redact-pem-lines"
  (it "masks the lines of each key and tells the keys apart"
    (multiple-value-bind (lines blocks)
        (redact-pem-lines (list "-----BEGIN PRIVATE KEY-----" "AAAA" "-----END PRIVATE KEY-----" "ok"
                                "-----BEGIN PRIVATE KEY-----" *made-up-body* "two words" "done"))
      (expect lines :to-equal '("[REDACTED_SECRET]" "[REDACTED_SECRET]" "[REDACTED_SECRET]" "ok"
                                "[REDACTED_SECRET]" "[REDACTED_SECRET]" "two words" "[REDACTED_SECRET]"))
      (expect blocks :to-equal '((1) (1) (1) nil (2) (2) nil (2)))
      (expect (count-pem-blocks blocks) :to-be 2)
      (expect (count-pem-blocks (nthcdr 5 blocks)) :to-be 1)
      (expect (count-pem-blocks '()) :to-be 0))))

(describe "aitools.protocol.domain short key lines after other text"
  (it-each ((("") t) (("") nil) (("two words") t))
      "masks the short last line after ~S, with an END line: ~A"
      (between end)
    (let ((lines (redact-pem-lines `("-----BEGIN PRIVATE KEY-----" ,*made-up-body* ,@between "LASTq8Zk3=="
                                     ,@(and end '("-----END PRIVATE KEY-----"))))))
      (expect (nth 3 lines) :to-equal "[REDACTED_SECRET]")))

  (it "masks words between marker constants, but not code or blank lines"
    (let ((lines '("" "else" "f(1);" "else")))
      (expect (subseq (redact-pem-lines `("a = '-----BEGIN PRIVATE KEY-----'" "f(1);" ,@lines
                                          "b = '-----END PRIVATE KEY-----'"))
                      2 6)
              :to-equal '("" "[REDACTED_SECRET]" "f(1);" "[REDACTED_SECRET]"))))

  (it "masks a word line of a second block without a long line"
    (expect (nth 5 (redact-pem-lines (list "-----BEGIN PRIVATE KEY-----" *made-up-body* "-----END PRIVATE KEY-----"
                                           "a = '-----BEGIN PRIVATE KEY-----'" "" "else")))
            :to-equal "[REDACTED_SECRET]")))

(defparameter *begin-constant* "const b = \"-----BEGIN PRIVATE KEY-----\";")
(defparameter *end-constant* "const e = \"-----END PRIVATE KEY-----\";")
(defparameter *digest-literal* "  \"AbC123dEf456GhI789\",")

(describe "aitools.protocol.domain source code after a short or quoted line"
  (it-each (("else") ("  \"AbC123dEf456GhI789\",") ("-AbC123dEf456GhI789")
            ("else
  \"AbC123dEf456GhI789\","))
      "keeps the quoted lines after ~S, with a BEGIN constant"
      (line)
    (let ((text (redact-secrets (%lines *begin-constant* line "  \"utf8\"," "  \"a\","))))
      (expect text :to-contain (%lines "  \"utf8\"," "  \"a\","))))

  (it "keeps the quoted lines between a quoted line and an END constant"
    (let ((text (redact-secrets (%lines *digest-literal* "  \"utf8\"," "  \"a\"," *end-constant*))))
      (expect text :to-contain (%lines "  \"utf8\"," "  \"a\",")))))

(describe "aitools.protocol.domain short key lines that start with a plus"
  (it-each (("+") ("+Qx9=") ("+/8=") ("+Qx9aZk3Lm2Np4=") ("    +Qx9="))
      "masks ~S directly after the BEGIN line"
      (tail)
    (expect (redact-secrets (%lines "-----BEGIN PRIVATE KEY-----" tail)) :to-equal "[REDACTED_SECRET]"))

  (it-each (("+") ("+Qx9=") ("+/8="))
      "masks ~S as the last line, with only the END line"
      (tail)
    (expect (redact-secrets (%lines *made-up-body* tail "-----END PRIVATE KEY-----"))
            :to-equal "[REDACTED_SECRET]")))

(describe "aitools.protocol.domain short lines of a key stay masked"
  (it-each ((("~A" "Qx9=")) (("-~A" "-Qx9=" "+~A" "+Zk3=")) ((" ~A" "-Qx9=" "+Zk3="))
            (("\"~A\\n\" +" "\"Qx9=\\n\" +" "\"Zk3=\\n\"")) (("key = '~A'" "  'Qx9='")))
      "masks ~S after a full body line"
      (formats)
    (let ((lines (mapcar (lambda (line) (format nil line *made-up-body*)) formats)))
      (expect (redact-secrets (apply #'%lines "-----BEGIN PRIVATE KEY-----" lines))
              :to-equal "[REDACTED_SECRET]")
      (expect (redact-secrets (apply #'%lines (append lines (list "-----END PRIVATE KEY-----"))))
              :to-equal "[REDACTED_SECRET]")))

  (it-each (("\"~A\"") ("-~A"))
      "masks the short tail after two lines wrapped at 20 characters, written as ~S"
      (format)
    (let ((lines (list (format nil format "MIIEvQIBADANBgkqhkiG") (format nil format "9w0BAQEFAASCBKcwggSj")
                       (format nil format "Qx9="))))
      (expect (redact-secrets (apply #'%lines "-----BEGIN PRIVATE KEY-----" lines))
              :to-equal "[REDACTED_SECRET]")
      (expect (redact-secrets (apply #'%lines (append lines (list "-----END PRIVATE KEY-----"))))
              :to-equal "[REDACTED_SECRET]"))))

(describe "aitools.protocol.domain short key lines after a narrow or split line"
  (it-each (("'Zm9vYmFyMTIzNDU2Nzg5'" "'Qx9aZk3='") ("-Zm9vYmFyMTIzNDU2Nzg5MDEyMzQ1Ng" "-Qx9aZk3=")
            ("abcd" "-Qx9="))
      "masks ~S and ~S before an END line, with or without the BEGIN line"
      (line tail)
    (expect (redact-secrets (%lines "-----BEGIN PRIVATE KEY-----" line tail "-----END PRIVATE KEY-----"))
            :to-equal "[REDACTED_SECRET]")
    (expect (redact-secrets (%lines "-----BEGIN PRIVATE KEY-----" line tail)) :to-equal "[REDACTED_SECRET]"))

  (it "masks a short quoted line before an END line without the BEGIN line"
    (expect (redact-secrets (%lines "'Zm9vYmFyMTIzNDU2Nzg5'" "'Qx9aZk3='" "-----END PRIVATE KEY-----"))
            :to-equal "[REDACTED_SECRET]"))

  (it "carries nothing past the END line of a block"
    (let ((text (redact-secrets (%lines "-----BEGIN PRIVATE KEY-----" *made-up-body* "-----END PRIVATE KEY-----"
                                        "else" "  \"utf8\"," *end-constant*))))
      (expect text :to-contain (%lines "else" "  \"utf8\",")))))

(describe "aitools.protocol.domain a word-like last line before an END line"
  (it-each ((("+Zm9vYmFyMTIzNDU2Nzg5MDEyMzQ1Njc4" " abcd"))
            (("+Zm9vYmFyMTIzNDU" " abcd"))
            (("+Zm9vYmFyMTIzNDU2Nzg5MDEyMzQ1Njc4" "+abcd"))
            (("Zm9vYmFyMTIzNDU2Nzg5MDEyMzQ1Njc4OTAxMjM0" "abcd")))
      "masks every line of ~S without the BEGIN line"
      (body)
    (let ((lines (append body (list "-----END PRIVATE KEY-----")))
          (marks (make-list (1+ (length body)) :initial-element "[REDACTED_SECRET]")))
      (expect (redact-secret-sequence lines) :to-equal marks)
      (expect (redact-pem-lines lines) :to-equal marks))))

(describe "aitools.protocol.domain short plus lines inside a block"
  (it "masks a plus line after a path between two body lines"
    (expect (nth 3 (redact-pem-lines (list "-----BEGIN PRIVATE KEY-----"
                                           "MIIEvQIBADANBgkqhkiG9w0BAQEFAASCBKcwggSjAgEAAoIB" "src/a.pem" "+7z")))
            :to-equal "[REDACTED_SECRET]"))

  (it "masks a plus line after short lines of a diff"
    (expect (redact-pem-lines (list "-----BEGIN PRIVATE KEY-----" "YNld" "-qGht" "+vVpv"))
            :to-equal (make-list 4 :initial-element "[REDACTED_SECRET]"))))

(describe "aitools.protocol.domain a quoted word line between key lines"
  (it "does not end an open block"
    (expect (redact-pem-lines (list "-----BEGIN PRIVATE KEY-----" "nrwG" "  \"utf8\"," "LI"))
            :to-equal (list "[REDACTED_SECRET]" "[REDACTED_SECRET]" "  \"utf8\"," "[REDACTED_SECRET]")))

  (it "does not end the lines before an END line"
    (let ((lines (list "+QE6cNV9TMR1CQlHT" "  \"utf8\"," "++" "-----END PRIVATE KEY-----"))
          (masked (list "[REDACTED_SECRET]" "  \"utf8\"," "[REDACTED_SECRET]" "[REDACTED_SECRET]")))
      (expect (redact-secret-sequence lines) :to-equal masked)
      (expect (redact-pem-lines lines) :to-equal masked))))
