;;;; Full-width separators, and Shift_JIS or EUC-JP text read as something else.
;;;; Matching also runs on a reading of the text: a copy of the same length with
;;;; ASCII separators, so that a position in one is the same position in the other.
(in-package #:aitools.protocol.domain)

(defun %separator-table (entries)
  "A table from the first character of each spelling in ENTRIES, a list like
*REDACTION-SEPARATOR-SPELLINGS*, to a list of (SPELLING . SEPARATOR). A single
character is also spelled by its UTF-8 bytes read as one character each."
  (let ((table (make-hash-table)))
    (flet ((add (spelling separator)
             (push (cons spelling separator) (gethash (char spelling 0) table))))
      (loop for (separator . spellings) in entries
            do (dolist (entry spellings table)
                 (let ((spelling (if (stringp entry) entry (map 'string #'code-char entry))))
                   (add spelling separator)
                   (when (= (length spelling) 1)
                     (add (map 'string #'code-char
                               (sb-ext:string-to-octets spelling :external-format :utf-8))
                          separator))))))
    table))

(defparameter *separator-table* (%separator-table aitools.data:*redaction-separator-spellings*))

(defun separator-character (char)
  "The ASCII colon, equals sign or space that CHAR is another form of, or NIL."
  (cdr (assoc (string char) (gethash char *separator-table*) :test #'string=)))

(defun %unreadable-run-separator (text start end)
  "What the U+FFFD run TEXT[START,END) stands for, or NIL. The full-width equals
sign in Shift_JIS and each full-width separator in EUC-JP are two unreadable
bytes, so two to four before a visible ASCII character may be one."
  (let ((next (and (<= 2 (- end start) 4) (< end (length text)) (char text end))))
    (cond ((null next) nil)
          ((find next "=:") #\Space)
          ((char< #\Space next #\Rubout) #\=))))

(defun %separator-at (text index)
  "(VALUES SEPARATOR LENGTH): what the LENGTH characters of TEXT at INDEX stand
for, or NIL and the number of characters to skip. The third of three unreadable
bytes is the first half of the next Shift_JIS character."
  (declare (type simple-string text) (type fixnum index))
  (let ((run-end (or (position (code-char #xFFFD) text :start index :test #'char/=) (length text))))
    (if (> run-end (1+ index))
        (values (%unreadable-run-separator text index run-end)
                (if (= (- run-end index) 3) 2 (- run-end index)))
        (loop for (spelling . separator) in (gethash (char text index) *separator-table*)
              when (%string-at-p spelling text index #'char=)
                return (values separator (length spelling))
              finally (return (values nil 1))))))

(defun %separator-reading (text)
  "A copy of TEXT with each character of a separator that is not ASCII replaced by
the ASCII separator, or NIL when TEXT has none."
  (declare (type simple-string text))
  (let ((reading nil) (index 0) (length (length text)))
    (declare (type fixnum index length))
    (loop while (< index length)
          do (let ((char (schar text index)))
               (if (and (char< char #\Rubout) (char/= char #\\))
                   (incf index)
                   (multiple-value-bind (separator width) (%separator-at text index)
                     (declare (type fixnum width))
                     (when separator
                       (unless reading (setf reading (copy-seq text)))
                       (fill reading separator :start index :end (+ index width)))
                     (incf index width)))))
    reading))

(defun %garbled-text-p (text)
  "True when TEXT holds a character that only text in another encoding leaves:
U+FFFD, or a C1 control, which is a byte read as one character."
  (find-if (lambda (char) (or (char= char (code-char #xFFFD)) (<= #x80 (char-code char) #x9F))) text))

(defun %after-garbled-letter-p (text index garbled-p)
  "True when the ASCII letter before INDEX can be the second byte of a Shift_JIS
character: the character before it is not ASCII, and GARBLED-P holds for TEXT."
  (and (> index 1)
       (char<= #\A (char-upcase (char text (1- index))) #\Z)
       (> (char-code (char text (- index 2))) 127)
       (funcall garbled-p text)))

(defun %skip-separators (text reading index characters)
  "The index of the first character of READING from INDEX on that is neither in
CHARACTERS nor part of a separator that TEXT spells in another way."
  (or (loop for position from index below (length text)
            unless (or (find (char reading position) characters)
                       (char/= (char reading position) (char text position)))
              return position)
      (length text)))

(defun %after-sign (text reading index before after)
  "The index after the `=` or `:` that follows INDEX in READING, with any of
BEFORE ahead of it and any of AFTER behind it, or NIL."
  (let ((sign (position-if-not (lambda (char) (find char before)) reading :start index)))
    (and sign
         (find (char reading sign) "=:")
         (%skip-separators text reading (1+ sign) after))))

(defparameter *key-quoting* (coerce '(#\\ #\Space #\Tab #\" #\') 'simple-string)
  "What may stand between a key name and the sign after it.")

(defparameter *value-padding* (coerce '(#\\ #\Space #\Tab) 'simple-string)
  "What may stand between the sign and the value.")

(defun %blank-p (char)
  (member char '(#\Space #\Tab #\Return #\Newline)))

(defun %holding-span (source start known)
  "KNOWN, the span of the value found last, when it holds the whole value at START
in SOURCE, or NIL. An unquoted value ends at the next blank, so it cannot pass a
KNOWN that ends at one. This keeps a long line of keys without blanks linear."
  (and known
       (< start (cdr known))
       (not (find (char source start) "\"'"))
       (or (= (cdr known) (length source)) (%blank-p (char source (cdr known))))
       known))

(defun %assigned-value-span (text reading garbled-p index known)
  "The (START . END) of the value assigned to the key name that ends at INDEX in
TEXT, or NIL, or KNOWN, the span of the value found last, when it holds that
value. READING is the separator reading of TEXT or NIL. When the reading
puts the end further, the value goes on to the next blank, so that masking the
result again changes nothing. In garbled text only the start comes from READING:
a separator inside the value may be half of a character."
  (flet ((span (line source)
           (let ((start (%after-sign text line index *key-quoting* *value-padding*)))
             (when start
               (or (%holding-span source start known)
                   (multiple-value-bind (value-start value-end) (%assignment-value-bounds source start)
                     (and (> value-end value-start) (cons value-start value-end))))))))
    (let ((plain (span text text))
          (read (and reading (span reading (if (funcall garbled-p text) text reading)))))
      (cond ((null read) plain)
            ((null plain) read)
            ((> (cdr read) (cdr plain))
             (cons (car plain)
                   (or (position-if #'%blank-p text :start (cdr read)) (length text))))
            (t plain)))))

(defun %scheme-token-span (text reading index)
  "The (START . END) of the token of TEXT after the scheme name that ends at INDEX
in READING, with a space or an equals sign and any more spaces between, or NIL."
  (when (and (< index (length reading)) (find (char reading index) " ="))
    (let* ((start (%skip-separators text reading (1+ index) " "))
           (end (%scan-token-run-end text start)))
      (and (> end start) (cons start end)))))

(defun %basic-credentials-span (text reading index)
  "The (START . END) of the credentials of TEXT after the header name that ends
at INDEX in READING and `: Basic`, or NIL."
  (let ((scheme (%after-sign text reading index " " " ")))
    (and scheme
         (%string-at-p "Basic" reading scheme #'char-equal)
         (%scheme-token-span text reading (+ scheme (length "Basic"))))))
