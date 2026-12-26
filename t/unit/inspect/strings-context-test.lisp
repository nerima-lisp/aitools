;;;; `read --as strings` drops what is not printable, so a secret is judged with
;;;; the text right before its run; `read --as hex` judges UTF-16 text by code unit.
(in-package #:aitools.inspect.test)

(defparameter *context-value* "CANARYPAYLOAD123456")

(defun %octets-of (&rest parts)
  "One octet vector of PARTS, each a string (as UTF-8) or a list of octets."
  (apply #'concatenate '(simple-array (unsigned-byte 8) (*))
         (mapcar (lambda (part) (if (stringp part) (string-bytes part) part)) parts)))

(defun %shown-strings (octets)
  (multiple-value-bind (kind fields) (read-file `(("/work/s.bin" . ,octets)) "s.bin" :as "strings")
    (expect kind :to-be :ok)
    (values (mapcar (lambda (item) (json-object-get item "text")) (field fields "strings"))
            (field fields "redactions"))))

(describe "read --as strings masks a secret by the text before its run"
  (it "masks a value and a token after bytes that are not shown"
    (loop for (parts expected)
            in (list (list (list "password=　" *context-value* " end")
                           '("password=" "[REDACTED_SECRET] end"))
                     (list (list "password" '(#x81 #x46) *context-value* " end")
                           '("password" "F[REDACTED_SECRET] end"))
                     (list (list "line " '(#x83 #x41) "sk-" *context-value* " end")
                           '("line " "A[REDACTED_SECRET] end"))
                     (list (list "Bearer　" *context-value* " end")
                           '("Bearer" "[REDACTED_SECRET] end")))
          do (expect (multiple-value-list (%shown-strings (apply #'%octets-of parts)))
                     :to-equal (list expected 1))))
  (it "keeps a string that a control character separates from a key name"
    (dolist (control '(0 10 31 127))
      (expect (multiple-value-list
               (%shown-strings (%octets-of "password=" (list control) "plain text")))
              :to-equal '(("password=" "plain text") nil))))
  (it "masks a value whose key name ends the chunk before"
    (expect (multiple-value-list
             (%shown-strings (%octets-of (make-list 65524 :initial-element 0) "password=　"
                                         *context-value* " end")))
            :to-equal '(("password=" "[REDACTED_SECRET] end") 1))))

(defun %utf-16-octets (text high-first-p)
  (apply #'%octets-of
         (map 'list (lambda (char)
                      (multiple-value-bind (high low) (floor (char-code char) 256)
                        (if high-first-p (list high low) (list low high))))
              text)))

(describe "read --as hex masks UTF-16 text after a full-width separator"
  (it-each (("password：") ("password＝") ("password　=") ("password=　") ("Bearer　")
            ("Authorization：Basic ") ("鍵password："))
      "masks the value after ~A" (head)
    (dolist (high-first-p '(t nil))
      (let* ((octets (%utf-16-octets (concatenate 'string head *context-value* " end") high-first-p))
             (start (* 2 (length head)))
             (end (+ start (* 2 (length *context-value*))))
             (masked (redact-hex-octets octets 0 (length octets))))
        (expect (list head (count #x2A masked :start start :end end))
                :to-equal (list head (- end start)))
        (expect (subseq masked end) :to-equalp (subseq octets end)))))
  (it "keeps other characters over one byte apart from separators"
    (let ((octets (%utf-16-octets "鍵password鍵value end" t)))
      (expect (redact-hex-octets octets 0 (length octets)) :to-equalp octets))))
