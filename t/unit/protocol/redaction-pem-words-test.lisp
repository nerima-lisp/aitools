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
                                "[REDACTED_SECRET]" "[REDACTED_SECRET]" "two words" "done"))
      (expect blocks :to-equal '((1) (1) (1) nil (2) (2) nil nil))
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

  (it "keeps words between marker constants without a long body line"
    (let ((lines '("" "else" "f(1);" "else")))
      (expect (subseq (redact-pem-lines `("a = '-----BEGIN PRIVATE KEY-----'" "f(1);" ,@lines
                                          "b = '-----END PRIVATE KEY-----'"))
                      2 6)
              :to-equal lines)))

  (it "does not carry a long line of one key over to the next"
    (expect (nth 5 (redact-pem-lines (list "-----BEGIN PRIVATE KEY-----" *made-up-body* "-----END PRIVATE KEY-----"
                                           "a = '-----BEGIN PRIVATE KEY-----'" "" "else")))
            :to-equal "else")))
