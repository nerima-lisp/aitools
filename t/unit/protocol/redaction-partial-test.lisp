;;;; PEM private keys in diffs, in source code, and in output that shows only
;;;; part of a file. Every key here is made up.
(in-package #:aitools.protocol.test)

(defun masked-body-line-p (line)
  "True when LINE is masked as the body line of an open key block."
  (let ((text (redact-secrets (format nil "-----BEGIN PRIVATE KEY-----~%~A~%tail end" line))))
    (null (search line text))))

(describe "aitools.protocol.domain PEM body lines with a sign or quotes"
  (it-each (("-MIIEfakefakefake") ("+MIIEfakefakefake") (" MIIEfakefakefake") ("- MIIEfakefakefake")
            ("-  \"MIIEfakefakefake\\n\"") ("\"MIIEfakefakefake\\n\" +") ("'MIIEfakefakefake',")
            ("`MIIEfakefakefake`;") ("\"MIIEfakefakefake\" \\") ("MIIEfakefakefake\\n\\")
            ("\"MIIEfakefakefake") ("\"MIIEfakefake\\r\\nfake==\"") ("b'MIIEfakefakefake'") ("k = \"MIIEfakefakefake\" // c")
            ("-MIIEfakefakefake
-fak="))
      "masks ~S inside a key block"
      (line)
    (expect (masked-body-line-p line) :to-be t))

  (it-each (("-") ("--- a/key.pem") ("@@ -1,3 +1,3 @@") ("\"\"") ("\"MIIE\" : \"value\"")
            ("\"C:\\dir\"") ("-two words") ("return;") ("  \"express\",") ("- item"))
      "keeps ~S inside a key block"
      (line)
    (expect (masked-body-line-p line) :to-be nil))

  (it "masks a deleted key and the key that replaces it, with only END in the text"
    (multiple-value-bind (text count)
        (redact-secrets (format nil "@@ -9,3 +9,3 @@~%-MIIEoldoldoldoldold~%+MIIEnewnewnewnewnew~%-----END PRIVATE KEY-----~%"))
      (expect count :to-be 1)
      (expect text :to-equal (format nil "@@ -9,3 +9,3 @@~%[REDACTED_SECRET]~%"))))

  (it-each (("-QUJDREVGR0hJSktMTU5PUA==") ("+\"QUJDREVGR0hJSktMTU5PUA==\\n\"") ("-----BEGIN CERTIFICATE-----
-QUJDREVGR0hJSktMTU5PUA=="))
      "keeps ~S when no private key marker is near"
      (text)
    (expect (multiple-value-list (redact-secrets text)) :to-equal (list text 0)))

  (it "keeps a short signed word before an END line"
    (expect (redact-secrets (format nil "-identifier~%-----END PRIVATE KEY-----"))
            :to-equal (format nil "-identifier~%[REDACTED_SECRET]"))))

(describe "aitools.protocol.domain masks for part of a file"
  (it "has no masks for files without a private key"
    (expect (pem-line-masks '("QUJDREVGR0hJSktMTU5PUA==" "a") #()) :to-be nil)
    (expect (multiple-value-list (mask-pem-lines '("a") nil)) :to-equal '(("a") 0))
    (expect (multiple-value-list (mask-pem-diff nil nil)) :to-equal '(nil 0)))

  (it "masks word lines of an open block for part of the file"
    (let ((masks (pem-line-masks '("x = '-----BEGIN PRIVATE KEY-----'" "f(1);" "else"
                                   "MIIEfakefakefake" "fake="))))
      (expect (mask-pem-lines '("else" "MIIEfakefakefake" "fake=") masks)
              :to-equal '("[REDACTED_SECRET]" "[REDACTED_SECRET]" "[REDACTED_SECRET]"))))

  (it "masks shown lines and counts each run of them once"
    (let ((masks (pem-line-masks '("k = -----BEGIN PRIVATE KEY-----" "AAAA" "BBBB"
                                   "-----END PRIVATE KEY----- # note" "CCCC"))))
      (expect (multiple-value-list
               (mask-pem-lines '("AAAA" "BBBB" "CCCC" "k = -----BEGIN PRIVATE KEY-----"
                                 "-----END PRIVATE KEY----- # note")
                               masks))
              :to-equal '(("[REDACTED_SECRET]" "[REDACTED_SECRET]" "CCCC"
                           "k = [REDACTED_SECRET]" "[REDACTED_SECRET] # note")
                          2))))

  (it "keeps diff signs and counts a deleted and an inserted region apart"
    (let ((masks (pem-line-masks '("-----BEGIN PRIVATE KEY-----" "AAAA" "BBBB" "CCCC"))))
      (expect (multiple-value-list
               (mask-pem-diff (format nil "@@ -2,2 +2,2 @@~% AAAA~%-BBBB~%+CCCC~% other~% AAAA~%") masks))
              :to-equal
              (list (format nil "@@ -2,2 +2,2 @@~% [REDACTED_SECRET]~%-[REDACTED_SECRET]~%+[REDACTED_SECRET]~% other~% [REDACTED_SECRET]~%")
                    3)))))
