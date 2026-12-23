;;;; The password in a URL's `scheme://user:password@host`. A password may hold
;;;; double quotes, so a quote ends the URL only when it closes a string that
;;;; opened earlier on the same line.
(in-package #:aitools.protocol.domain)

(defun %blank-char-p (char)
  (member char '(#\Space #\Tab #\Return #\Newline)))

(defun %json-continues-after-quote-p (text index)
  "True when the double quote at INDEX is followed by what can follow a JSON
string: the next member or element, or the end of the enclosing object or
array."
  (labels ((next (from)
             (position-if-not #'%blank-char-p text :start from))
           (value-start-p (from)
             (and from
                  (or (find (char text from) "\"\\{[")
                      (let ((end (position-if-not (lambda (char) (or (alphanumericp char) (find char "+-."))) text :start from)))
                        (and end (> end from) (find (char text end) ",}]")
                             (let ((word (subseq text from end)))
                               (or (member word '("true" "false" "null") :test #'string=)
                                   (every (lambda (char) (find char "0123456789+-.eE")) word)))))))))
    (let* ((at (next (1+ index)))
           (char (and at (char text at))))
      (case char
        ((#\, #\:) (value-start-p (next (1+ at))))
        ((#\} #\])
         (let ((after (next (1+ at))))
           (or (null after) (find (char text after) ",}]"))))))))

(defun %escapes-before (text index)
  "The number of backslashes directly before INDEX."
  (declare (type simple-string text) (type fixnum index))
  (loop for i of-type fixnum downfrom (1- index) to 0
        while (char= (schar text i) #\\)
        count t))

(defun %quote-level (escapes)
  "The level of the string that a quote after ESCAPES backslashes can close.
A string's level is the number of backslashes before its own quotes: 0, then
1, 3, 7 and so on for each JSON string it is nested in. A quote after ESCAPES
backslashes closes level N when ESCAPES mod 2(N+1) is N, which holds for one N
only: the trailing one bits of ESCAPES."
  (logandc2 escapes (1+ escapes)))

(defun %string-may-open-p (text end level)
  "True when a string of LEVEL may open at END: at the start of a line, or
after a character that a JSON value, an object key, or a function argument
follows. In the text that holds a string of LEVEL above 0, a line break or tab
is itself escaped, as `n`, `r`, or `t` after (LEVEL+1)/2 backslashes."
  (declare (type simple-string text) (type fixnum end level))
  (loop with escapes of-type fixnum = (ceiling level 2)
        with i of-type fixnum = (1- end)
        while (>= i 0)
        do (let ((char (schar text i)))
             (cond ((member char '(#\Space #\Tab #\Return)) (decf i))
                   ((and (plusp level) (find char "nrt") (= (%escapes-before text i) escapes))
                    (when (char= char #\n) (return t))
                    (decf i (1+ escapes)))
                   (t (return (member char '(#\Newline #\{ #\[ #\, #\: #\())))))
        finally (return t)))

(defun %levels-after-quote (text index levels)
  "The levels of the strings still open after the quote at INDEX, innermost
first, given LEVELS, those open before it."
  (let* ((escapes (%escapes-before text index))
         (level (%quote-level escapes))
         (closed (member level levels)))
    (cond (closed (rest closed))
          ((and (= escapes level)
                (or (null levels) (> level (first levels)))
                (%string-may-open-p text (- index escapes) level))
           (cons level levels))
          (t levels))))

(defun %levels-after-n (text index levels)
  "The levels still open after the `n` at INDEX, given LEVELS, those open
before it. After (N+1)/2 backslashes it is a line break in the text that holds
strings of level N, and no string of that text spans lines."
  (let ((escapes (%escapes-before text index)))
    (if (= (logcount escapes) 1)
        (member-if (lambda (level) (< level (1- (* 2 escapes)))) levels)
        levels)))

(defun %url-part-end (text start limit levels delimiters)
  "The end of the URL part at START, inside open strings of LEVELS: LIMIT, or
the first blank, character of DELIMITERS, or quote that closes a string before
it. Only the first quote that could close a string is tried for each level:
when JSON does not continue after it, the text is not JSON at that level."
  (declare (type simple-string text) (type fixnum start limit))
  (loop with open = levels
        for index of-type fixnum from start below limit
        for char = (schar text index)
        do (cond ((or (find char delimiters) (%blank-char-p char)) (return index))
                 ((char= char #\")
                  (let ((level (%quote-level (%escapes-before text index))))
                    (when (member level open)
                      (when (%json-continues-after-quote-p text index) (return index))
                      (setf open (remove level open))))))
        finally (return limit)))

(defun %port-placeholder-p (word)
  "True when WORD stands for a port in a template or in source code: `$PORT`,
`${port}`, `{}`, `<port>`, `%d`, `*`, or a quote that ends a string literal."
  (let ((size (length word)))
    (flet ((starts-with-p (prefix)
             (and (>= size (length prefix)) (string= prefix word :end2 (length prefix)))))
      (or (member (string-trim "_" word) '("port" "*" "%d" "%i" "%s" "%u" "%v") :test #'string-equal)
          (some #'starts-with-p '("${" "$(" "%(" "%{"))
          (and (> size 1)
               (or (member (list (char word 0) (char word (1- size))) '((#\{ #\}) (#\< #\>) (#\[ #\]) (#\% #\%)) :test #'equal)
                   (and (find (char word 0) "\"'`") (find (char word 1) "+.,);&|$"))
                   (and (char= (char word 0) #\$)
                        (every (lambda (char) (or (alphanumericp char) (char= char #\_))) (subseq word 1))
                        (or (notany #'lower-case-p word) (search "port" word :test #'char-equal)))))))))

(defun %authority-colon (text start end)
  "The first colon of the URL authority TEXT[START,END) outside a placeholder
such as `${HOST:-localhost}`, or NIL."
  (loop with from = start
        for colon = (position #\: text :start from :end end)
        for brace = (and colon (position-if (lambda (char) (find char "{}")) text :start from :end colon :from-end t))
        while (and brace (char= (char text brace) #\{))
        do (setf from (or (position #\} text :start colon :end end) end))
        finally (return colon)))

(defun %port-ends-p (text index)
  "True when a port in TEXT can end at INDEX, before punctuation or a template."
  (or (find (char text index) ",;)]}>|\"'`\\&")
      (some (lambda (prefix) (eql (mismatch prefix text :start2 index) 2)) '("${" "$(" "{{"))))

(defun %host-and-port-p (text start colon end)
  "True when the URL authority TEXT[START,END) can be a host and a port around
COLON. END is the index of the `/`, `?`, or `#` after it."
  (let* ((from (1+ colon))
         (digits-end (or (position-if-not #'digit-char-p text :start from :end end) end)))
    (or (char= (char text start) #\[)
        (and (<= 1 (- digits-end from) 5)
             (or (= digits-end end) (%port-ends-p text digits-end)))
        (and (= from end)
             (or (and (char= (char text end) #\/) (= (- colon start) 1))
                 (some (lambda (prefix) (eql (mismatch prefix text :start2 end) 2)) '("#{" "/@"))))
        (%port-placeholder-p (subseq text from end)))))

(defun %delimited-password-span (text start authority-end levels)
  "The bounds of a password that holds the `/`, `?`, or `#` at AUTHORITY-END,
or NIL. Only a port can follow the colon of a URL without a password, so any
other text there starts a password, which ends before an `@` of the same URL."
  (let ((colon (%authority-colon text start authority-end)))
    (when (and colon
               (< authority-end (length text))
               (find (char text authority-end) "/?#")
               (not (%host-and-port-p text start colon authority-end)))
      (let* ((next-url (or (search "://" text :start2 authority-end) (length text)))
             (at (position #\@ text :start authority-end
                                    :end (%url-part-end text start next-url levels ""))))
        (when at
          (cons (1+ (position #\: text :start start))
                (position #\@ text :start at
                                   :end (%url-part-end text at (length text) levels "/?#")
                                   :from-end t)))))))

(defun %url-password-span (text start levels)
  "The bounds (START . END) of the password in the URL authority at START, or
NIL when it has none."
  (let* ((end (%url-part-end text start (length text) levels "/?#"))
         (at (position #\@ text :start start :end end :from-end t))
         (colon (and at (position #\: text :start start :end at))))
    (cond ((null at) (%delimited-password-span text start end levels))
          ((and colon (< (1+ colon) at)) (cons (1+ colon) at)))))

(defun %collect-url-password-spans (text spans)
  "Add the bounds of every URL password in TEXT to SPANS. The scan resumes at
the `@` after a password, so quotes inside one never open or close a string and
masked text scans as the original did."
  (declare (type simple-string text))
  (when (search "://" text)
    (loop with levels = '()
          with index of-type fixnum = 0
          while (< index (length text))
          do (let ((char (schar text index)) (next (1+ index)))
               (cond ((char= char #\Newline) (setf levels '()))
                     ((char= char #\") (setf levels (%levels-after-quote text index levels)))
                     ((char= char #\n) (setf levels (%levels-after-n text index levels)))
                     ((and (char= char #\:)
                           (search "://" text :start2 index :end2 (min (length text) (+ index 3))))
                      (let ((span (%url-password-span text (+ index 3) levels)))
                        (when span (push span spans))
                        (setf next (if span (cdr span) (+ index 3))))))
               (setf index next))))
  spans)
