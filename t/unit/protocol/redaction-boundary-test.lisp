(in-package #:aitools.protocol.test)

;;; SBCL calls kanji, kana, full-width letters and accented letters
;;; ALPHANUMERICP, but a secret next to one of them is not part of a word.

(defparameter *non-ascii-neighbours* '("鍵" "ぺ" "ズ" "Ｊ" "１" "：" "ê")
  "Kanji, hiragana, katakana, full-width letter, digit and sign, and an
accented letter.")

(defparameter *boundary-secrets*
  (list (list "" (format nil "ghp_~A" (make-string 36 :initial-element #\a)))
        (list "" "AKIAIOSFODNN7EXAMPLE")
        (list "password=" "CANARYPAYLOAD123456")
        (list "api-key: " "CANARYPAYLOAD123456")
        (list "Bearer " "CANARYPAYLOAD123456"))
  "What stands before each secret, and the secret.")

(describe "aitools.protocol.domain secrets next to non-ASCII text"
  (it "takes only ASCII letters and digits for word characters"
    (let ((word-char-p (symbol-function 'aitools.protocol.domain::%word-char-p)))
      (dolist (char '(#\a #\z #\A #\Z #\0 #\9))
        (expect (list char (and (funcall word-char-p char) t)) :to-equal (list char t)))
      (dolist (char (append '(#\Space #\_ #\- #\=)
                            (mapcar (lambda (text) (char text 0)) *non-ascii-neighbours*)))
        (expect (list char (funcall word-char-p char)) :to-equal (list char nil)))))
  (it "masks a secret right after each character and keeps the text around it"
    (dolist (neighbour *non-ascii-neighbours*)
      (loop for (head secret) in *boundary-secrets*
            for before = (concatenate 'string "line " neighbour head)
            do (expect (multiple-value-list
                        (redact-secrets (concatenate 'string before secret " end")))
                       :to-equal (list (concatenate 'string before "[REDACTED_SECRET] end") 1)))))
  (it "masks a secret right before each character"
    (dolist (neighbour *non-ascii-neighbours*)
      (loop for (head secret) in *boundary-secrets*
            for text = (concatenate 'string "line " head secret neighbour " end")
            do (multiple-value-bind (masked count) (redact-secrets text)
                 (expect (list text count (search secret masked)) :to-equal (list text 1 nil))
                 (expect (uiop:string-suffix-p masked " end") :to-be-truthy)))))
  (it "keeps the character after an AWS key ID, which has a fixed length"
    (dolist (neighbour *non-ascii-neighbours*)
      (expect (redact-secrets (concatenate 'string "AKIAIOSFODNN7EXAMPLE" neighbour))
              :to-equal (concatenate 'string "[REDACTED_SECRET]" neighbour))))
  (it "takes a key name right after each character for a whole word"
    (dolist (neighbour *non-ascii-neighbours*)
      (expect (secret-key-name-p (concatenate 'string neighbour "password")) :to-be-truthy)
      (expect (secret-key-name-p (concatenate 'string "password" neighbour)) :to-be-truthy)))
  (it-each (("コミット4b825dc642cb6eb9a060e54bf8d69288fbee4904は空の木です")
            ("識別子は550e8400-e29b-41d4-a716-446655440000です")
            ("机のdesk-lampとtask-1の話")
            ("AKIAIOSFODNN7EXAMPLEXは長すぎる")
            ("鍵passwordless: 値"))
      "leaves ~A alone" (text)
    (expect (multiple-value-list (redact-secrets text)) :to-equal (list text 0))))
