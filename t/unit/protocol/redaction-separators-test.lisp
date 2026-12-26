(in-package #:aitools.protocol.test)

;;; A full-width separator, and Shift_JIS or EUC-JP text read as UTF-8 or as one
;;; character per byte. *BOUNDARY-SECRETS* holds the made-up secrets.

(defun %codes (&rest codes)
  (map 'string #'code-char codes))

(defparameter *separator-value* "CANARYPAYLOAD123456")

(defparameter *wide-colons* (mapcar #'%codes '(#xFF1A #xFE55 #xFE13)))

(defparameter *wide-equals* (mapcar #'%codes '(#xFF1D #xFE66)))

(defparameter *wide-spaces*
  (mapcar #'%codes (append '(#xA0 #x202F #x205F #x3000)
                           (loop for code from #x2000 to #x200A collect code))))

(defparameter *garbled-signs*
  (list (%codes #xEF #xBC #x9A) (%codes #x81 #x46) (%codes #xA1 #xA7) (%codes #xFFFD #x46)
        (%codes #xEF #xBC #x9D) (%codes #x81 #x81) (%codes #xA1 #xE1) (%codes #xFFFD #xFFFD))
  "The full-width colon and equals sign: as bytes in UTF-8, Shift_JIS and EUC-JP,
and as what is left of them in text decoded as UTF-8.")

(defparameter *garbled-spaces*
  (list (%codes #xE3 #x80 #x80) (%codes #xC2 #xA0) (%codes #x81 #x40) (%codes #xA1 #xA1)
        (%codes #xFFFD #x40) (%codes #xFFFD #xFFFD) "\\u{3000}" "\\u{00A0}"))

(defparameter *garbled-katakana*
  (list (%codes #xFFFD #x41) (%codes #x83 #x41) (%codes #xE3 #x81 #x83 #x41)
        (%codes #x3043 #x41 #xFFFD #x41))
  "Text that ends in the Shift_JIS katakana A, whose second byte is the letter A.")

(defun %join (&rest parts)
  (apply #'concatenate 'string parts))

(defun %expect-value-masked (before &optional (after " end"))
  "Expect the value between BEFORE and AFTER to be masked, and nothing else."
  (expect (multiple-value-list (redact-secrets (%join before *separator-value* after)))
          :to-equal (list (%join before "[REDACTED_SECRET]" after) 1)))

(describe "aitools.protocol.domain secrets in garbled Japanese text"
  (it "masks a secret right after a Shift_JIS katakana whose second byte is a letter"
    (dolist (katakana *garbled-katakana*)
      (%expect-masked-after (%join "line " katakana))))
  (it "needs both a non-ASCII character before the letter and garbled text"
    (let ((boundary-p (symbol-function 'aitools.protocol.domain::%boundary-before-p)))
      (loop for (text index expected)
              in (list (list (%codes #xFFFD #x41 #x73) 2 t)
                       (list (%codes #x83 #x41 #x73) 2 t)
                       (list (%codes #xFFFD #x31 #x73) 2 nil)
                       (list (%codes #x41 #x41 #x73 #xFFFD) 2 nil)
                       (list (%codes #x41 #x73 #xFFFD) 1 nil)
                       (list (%codes #x201C #x41 #x73) 2 nil))
            do (expect (list text (and (funcall boundary-p text index) t))
                       :to-equal (list text expected)))))
  (it "masks a value after a garbled full-width separator"
    (dolist (sign *garbled-signs*)
      (%expect-value-masked (%join "line password" sign))
      (%expect-value-masked (%join "line Authorization" sign "Basic ")))
    (dolist (space *garbled-spaces*)
      (%expect-value-masked (%join "line password" space "="))
      (%expect-value-masked (%join "line Bearer" space))
      (%expect-value-masked (%join "line Authorization: Basic" space))))
  (it "masks a value when both the word before the key and the separator are garbled"
    (dolist (katakana *garbled-katakana*)
      (%expect-value-masked (%join "line " katakana "password" (%codes #xFFFD #x46)))
      (%expect-value-masked (%join "line " katakana "password" (%codes #x81 #x46)))))
  (it "masks a value that holds or follows other separators in one byte per character"
    (let ((sign (%codes #xA1 #xA7)))
      (%expect-unmasked (%join "password：" sign))
      (expect (redact-secrets (%join "password" sign "abc" sign "def end"))
              :to-equal (%join "password" sign "[REDACTED_SECRET] end"))))
  (it "masks a garbled value to the next ASCII blank"
    (loop for value in (list (%codes #x78 #xFFFD #x40 #x61 #x62 #x63)
                             (%codes #xFFFD #xFFFD #x61 #x62 #x63)
                             (%codes #x78 #xFFFD #x46 #x61 #x62 #x63))
          for masked = (redact-secrets (%join "password" (%codes #xFFFD #x46) value " end"))
          do (expect (list value (search "abc" masked)) :to-equal (list value nil))
             (expect (uiop:string-suffix-p masked " end") :to-be-truthy)))
  (it "masks a quoted value after a Shift_JIS equals sign and full-width space"
    (let ((head (%join "password" (%codes #xFFFD #xFFFD #xFFFD #x40) "\"")))
      (expect (multiple-value-list (redact-secrets (%join head "two words\" end")))
              :to-equal (list (%join head "[REDACTED_SECRET]\" end") 1))))
  (it "takes one unreadable character, five, or a run before a blank for no separator"
    (dolist (run (list (%codes #xFFFD) (%codes #xFFFD #xFFFD #xFFFD #xFFFD #xFFFD)
                       (%codes #xFFFD #xFFFD #x20) (%codes #xFFFD #xFFFD #x9D)))
      (%expect-unmasked (%join "password" run "value")))
    (%expect-unmasked (%join "password" (%codes #xFFFD #xFFFD)))))

(describe "aitools.protocol.domain secrets after a full-width separator"
  (it "masks a value assigned with each colon, equals sign and space"
    (dolist (sign (append *wide-colons* *wide-equals*))
      (%expect-value-masked (%join "line password" sign))
      (%expect-value-masked (%join "line \"api_key\"" sign "\"") "\" end"))
    (dolist (space *wide-spaces*)
      (dolist (sign '("=" ":"))
        (%expect-value-masked (%join "line password" space sign))
        (%expect-value-masked (%join "line password" space sign " ")))
      (%expect-value-masked (%join "line password" (first *wide-colons*) space))))
  (it "masks the credentials after Bearer and Authorization: Basic"
    (dolist (space *wide-spaces*)
      (%expect-value-masked (%join "line Bearer" space))
      (%expect-value-masked (%join "line Authorization: Basic" space)))
    (dolist (sign (append *wide-colons* *wide-equals* '(":" " : " "=")))
      (%expect-value-masked (%join "line Authorization" sign "Basic "))
      (%expect-value-masked (%join "line authorization" sign "basic  "))))
  (it "takes more spaces or an equals sign after Bearer"
    (%expect-value-masked "line Bearer  ")
    (%expect-value-masked "line Bearer="))
  (it "leaves a scheme without credentials alone"
    (dolist (text (list "Authorization" "Authorization: " "Authorization Basic x" "Authorization: Digest x"
                        "Authorization: Basic" "Authorization: Basic " "Authorization: Basically x"
                        "Bearer" "Bearers x" (%join "Bearer" (first *wide-spaces*))
                        (%join "password" (first *wide-colons*))))
      (%expect-unmasked text)))
  (it "masks a quoted value after a full-width space to its closing quote and beyond"
    (expect (multiple-value-list (redact-secrets "password=　\"two words\" end"))
            :to-equal (list "password=[REDACTED_SECRET] end" 1))
    (dolist (text '("password=　\"two words\"" "password=　\"two words"))
      (expect (multiple-value-list (redact-secrets text))
              :to-equal (list "password=[REDACTED_SECRET]" 1)))
    (expect (multiple-value-list (redact-secrets "password：　\"two words\" end"))
            :to-equal (list "password：　\"[REDACTED_SECRET]\" end" 1)))
  (it "keeps a hash after the full-width space that ends the value"
    (expect (multiple-value-list
             (redact-secrets
              "password：CANARYPAYLOAD123456　コミット4b825dc642cb6eb9a060e54bf8d69288fbee4904です"))
            :to-equal
            (list "password：[REDACTED_SECRET]　コミット4b825dc642cb6eb9a060e54bf8d69288fbee4904です" 1)))
  (it-each (("コミット：4b825dc642cb6eb9a060e54bf8d69288fbee4904は空の木です")
            ("識別子＝550e8400-e29b-41d4-a716-446655440000です")
            ("“Ask-me”") ("「Ask-me」") ("färsk-ost") ("desk-lamp") ("task-1")
            ("パスワード：値") ("passwordless：値") ("password「値」") ("passwordは　値"))
      "leaves ~A alone" (text)
    (%expect-unmasked text)))

(describe "aitools.protocol.domain hashes after a token in Japanese text"
  (it-each (("4b825dc642cb6eb9a060e54bf8d69288fbee4904") ("550e8400-e29b-41d4-a716-446655440000"))
      "ends a token at the first non-ASCII character and keeps ~A" (identifier)
    (dolist (head '("鍵" "鍵Bearer " "鍵Authorization: Basic "))
      (let ((tail (%join "のコミット" identifier "です")))
        (expect (multiple-value-list
                 (redact-secrets (%join head (second (first *boundary-secrets*)) tail)))
                :to-equal (list (%join head "[REDACTED_SECRET]" tail) 1)))))
  (it "masks an assigned value to its end, Japanese text and all"
    (expect (multiple-value-list
             (redact-secrets "鍵token=xのときコミット4b825dc642cb6eb9a060e54bf8d69288fbee4904です end"))
            :to-equal (list "鍵token=[REDACTED_SECRET] end" 1))))
