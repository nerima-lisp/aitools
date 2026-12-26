;;;; Text often spells a control character with ASCII letters and digits: `\n` in
;;;; JSON, `ESC[32m` in a colored log. A secret right after one starts a word.
(in-package #:aitools.protocol.domain)

(defun %marked-digits-before-p (text index marker count digits)
  "True when MARKER and then COUNT characters of DIGITS end right before INDEX."
  (let* ((digits-start (- index count))
         (start (- digits-start (length marker))))
    (and (>= start 0)
         (string= marker text :start2 start :end2 digits-start)
         (loop for position from digits-start below index
               always (find (char text position) digits)))))

(defun %spelled-escape-before-p (text index)
  "True when `\\n`, `\\r`, `\\t`, `\\uXXXX`, `\\UXXXXXXXX`, `\\xXX` or an octal
`\\NNN` ends right before INDEX. `\\b` and `\\f` do not count, because `\\b`
stands before a word in a regular expression."
  (let ((hex "0123456789abcdefABCDEF"))
    (or (%marked-digits-before-p text index "\\" 1 "nrt")
        (%marked-digits-before-p text index "\\u" 4 hex)
        (%marked-digits-before-p text index "\\U" 8 hex)
        (%marked-digits-before-p text index "\\x" 2 hex)
        (%marked-digits-before-p text index "\\" 3 "01234567"))))

(defun %terminal-sequence-before-p (text index)
  "True when a terminal control sequence such as `ESC[1;32m` ends right before
INDEX, which must be positive. With parameters, ESC is not required: `read --as
strings` drops it. Without them, `[m` needs ESC, a spelled ESC or the start of
TEXT before it, so that `[ask-me]` stays as it is."
  (let* ((final (1- index))
         (letter (char text final))
         (open (and (or (char<= #\A letter #\Z) (char<= #\a letter #\z))
                    (position-if-not (lambda (char) (char<= #\0 char #\?)) text
                                     :end final :from-end t))))
    (and open
         (char= (char text open) #\[)
         (cond ((< (1+ open) final) t)
               ((zerop open) (find letter "mK"))
               ;; `read --escape-invisible` writes ESC as \u{001B}.
               (t (or (find (char text (1- open)) '(#\Escape #\}))
                      (%marked-digits-before-p text open "\\" 1 "e")
                      (%spelled-escape-before-p text open)))))))

(defun %ambiguous-escape-before-p (text index)
  "Backspace and form feed can also introduce regular expression examples."
  (%marked-digits-before-p text index "\\" 1 "bf"))

(defun %escape-before-p (text index)
  "True when a spelled escape or a terminal control sequence ends right before
INDEX, which must be positive."
  (or (%spelled-escape-before-p text index)
      (%marked-digits-before-p text index "%0" 1 "Aa")
      (and (>= index 3)
           (char= (char text (1- index)) #\B)
           (char= (char text (- index 2)) #\()
           (char= (char text (- index 3)) #\Escape))
      (%terminal-sequence-before-p text index)))
