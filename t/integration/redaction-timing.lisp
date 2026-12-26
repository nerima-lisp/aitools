(defpackage #:aitools.redaction-base
  (:use #:cl)
  (:import-from #:aitools.protocol.domain #:json-object)
  (:import-from #:aitools.inspect.domain #:octet-vector))
;;;; First-character dispatch for the token matchers in redaction-patterns.lisp.
;;;; The table for the shipped patterns is built once, at load time.
(in-package #:aitools.redaction-base)

(defconstant +literal-candidate+ 1)

(defconstant +aws-candidate+ 2)

(defconstant +bearer-candidate+ 4)

(defconstant +assignment-candidate+ 8)

(defun %redaction-candidate-table (literals aws-prefixes key-names)
  (let ((table (make-array 128 :element-type (quote (unsigned-byte 8)) :initial-element 0)))
    (declare (type (simple-array (unsigned-byte 8) (128)) table))
    (flet ((mark (character kind)
             (let ((code (char-code character)))
               (when (< code 128)
                 (setf (aref table code) (logior (aref table code) kind))))))
      (dolist (prefix literals)
        (when (plusp (length prefix)) (mark (char prefix 0) +literal-candidate+)))
      (dolist (prefix aws-prefixes)
        (when (plusp (length prefix)) (mark (char prefix 0) +aws-candidate+)))
      (dolist (name key-names)
        (when (plusp (length name))
          (mark (char-upcase (char name 0)) +assignment-candidate+)
          (mark (char-downcase (char name 0)) +assignment-candidate+)))
      (mark (char "b" 0) +bearer-candidate+)
      (mark (char "B" 0) +bearer-candidate+))
    table))
(defparameter *redaction-patterns-snapshot*
  (map (quote vector)
       (lambda (patterns) (mapcar (function copy-seq) patterns))
       (list aitools.data:*redaction-literal-prefixes*
             aitools.data:*redaction-slack-prefixes*
             aitools.data:*redaction-extra-prefixes*
             aitools.data:*redaction-aws-key-prefixes*
             aitools.data:*redaction-secret-key-names*
             aitools.data:*redaction-extra-key-names*)))
(defparameter *redaction-defaults*
  (let ((literals (append (aref *redaction-patterns-snapshot* 0)
                          (aref *redaction-patterns-snapshot* 1)
                          (aref *redaction-patterns-snapshot* 2)))
        (aws-prefixes (aref *redaction-patterns-snapshot* 3))
        (key-names (append (aref *redaction-patterns-snapshot* 4)
                           (aref *redaction-patterns-snapshot* 5))))
    (list literals aws-prefixes key-names
          (%redaction-candidate-table literals aws-prefixes key-names))))
(defun %redaction-default-patterns-p ()
  (and (equal aitools.data:*redaction-literal-prefixes* (aref *redaction-patterns-snapshot* 0))
       (equal aitools.data:*redaction-slack-prefixes* (aref *redaction-patterns-snapshot* 1))
       (equal aitools.data:*redaction-extra-prefixes* (aref *redaction-patterns-snapshot* 2))
       (equal aitools.data:*redaction-aws-key-prefixes* (aref *redaction-patterns-snapshot* 3))
       (equal aitools.data:*redaction-secret-key-names* (aref *redaction-patterns-snapshot* 4))
       (equal aitools.data:*redaction-extra-key-names* (aref *redaction-patterns-snapshot* 5))))
(defun redaction-safe-lowercase-key-p (key) (and (%redaction-default-patterns-p) (loop for character across key for code = (char-code character) always (and (<= 97 code 122) (zerop (aref (fourth *redaction-defaults*) code))))))
(defun %redaction-nonascii-kind (character literals aws-prefixes key-names)
  (logior
   (if (some (lambda (prefix) (and (plusp (length prefix)) (char= character (char prefix 0))))
             literals)
       +literal-candidate+ 0)
   (if (some (lambda (prefix) (and (plusp (length prefix)) (char= character (char prefix 0))))
             aws-prefixes)
       +aws-candidate+ 0)
   (if (some (lambda (name)
               (and (plusp (length name))
                    (let ((first (char name 0)))
                      (or (char= character (char-upcase first))
                          (char= character (char-downcase first))))))
             key-names)
       +assignment-candidate+ 0)))

;;;; Hosts and ports after the `scheme://` of a URL, also as templates and string
;;;; concatenations write them. redaction-url.lisp takes any other text after
;;;; the colon for a password.
(in-package #:aitools.redaction-base)

(defun %blank-char-p (char)
  (member char '(#\Space #\Tab #\Return #\Newline)))

(defun %prefix-at-p (prefix text start end)
  (let ((prefix-end (+ start (length prefix))))
    (and (<= prefix-end end) (string= prefix text :start2 start :end2 prefix-end))))

(defun %name-char-p (char)
  (or (alphanumericp char) (char= char #\_)))

(defparameter *port-name-wrappers*
  '(("%" . "%") ("%{" . "}") ("__" . "__") ("\"$" . "\"") ("'$" . "'") ("\"||" . "||\"") ("'||" . "||'"))
  "What stands around the name of a port in a template or a concatenation.")

(defun %port-name-p (name)
  "True when `port` is a word of NAME, as in `HTTP_PORT` or `httpPort`, and
not only a part of one, as in `Passport`."
  (and (every #'%name-char-p name)
       (loop for at = (search "port" name :test #'char-equal)
               then (search "port" name :start2 (1+ at) :test #'char-equal)
             while at
               thereis (and (or (= at 0)
                                (char= (char name (1- at)) #\_)
                                (and (char= (char name at) #\P) (lower-case-p (char name (1- at)))))
                            (or (= (+ at 4) (length name))
                                (char= (char name (+ at 4)) #\_))))))

(defun %wrapped-port-name-p (word)
  "True when WORD is a name such as `HTTP_PORT` in one of *PORT-NAME-WRAPPERS*."
  (loop with size = (length word)
        for (open . close) in *port-name-wrappers*
        for start = (length open)
        for end = (- size (length close))
          thereis (and (< start end)
                       (%prefix-at-p open word 0 size)
                       (%prefix-at-p close word end size)
                       (%port-name-p (subseq word start end)))))

(defun %port-placeholder-p (word)
  "True when WORD stands for a port in a template or in source code: `$PORT`,
`${port}`, `{}`, `<port>`, `%d`, `*`, or a quote that ends a string literal."
  (let ((size (length word)))
    (or (member word '("port" "*" "%d" "%i" "%s" "%u" "%v") :test #'string-equal)
        (some (lambda (prefix) (%prefix-at-p prefix word 0 size)) '("${" "$(" "%("))
        (%wrapped-port-name-p word)
        (and (> size 1)
             (or (member (list (char word 0) (char word (1- size))) '((#\{ #\}) (#\< #\>) (#\[ #\])) :test #'equal)
                 (and (find (char word 0) "\"'`") (find (char word 1) "+.,);&"))
                 (and (char= (char word 0) #\$)
                      (every #'%name-char-p (subseq word 1))
                      (or (notany #'lower-case-p word) (search "port" word :test #'char-equal))))))))

(defconstant +placeholder-limit+ 256
  "The most characters read for the end of a placeholder, so that text full of
unclosed ones is still scanned in linear time.")

(defun %default-placeholder-end (text start colon)
  "The index after the placeholder of TEXT that opens after START and holds
COLON before a default or a second name, as in `${HOST:-a/b}` or
`${AWS::Region}`; or NIL."
  (let* ((open (search "${" text :start2 start :end2 colon :from-end t))
         (close (and open
                     (< (1+ colon) (length text))
                     (every #'%name-char-p (subseq text (+ open 2) colon))
                     (find (char text (1+ colon)) "-=+?:")
                     (position-if (lambda (char) (or (find char "}@\"") (%blank-char-p char)))
                                  text :start colon
                                       :end (min (length text) (+ colon +placeholder-limit+))))))
    (and close (char= (char text close) #\}) (1+ close))))

(defun %placeholder-end (text start end)
  "The index after the closed `${}`, `$()`, or `{{}}` at START, or NIL."
  (loop for (open . close) in '(("${" . "}") ("$(" . ")") ("{{" . "}}"))
        for found = (and (%prefix-at-p open text start end)
                         (search close text :start2 (+ start 2) :end2 end))
        when found
          return (+ found (length close))))

(defun %placeholders-to-end-p (text start end)
  "True when TEXT[START,END) is nothing but closed placeholders, or empty."
  (loop for at = start then (%placeholder-end text at end)
        while at
          thereis (= at end)))

(defun %exact-port-p (text start end)
  "True when TEXT[START,END) is up to five digits, closed placeholders, or both."
  (let ((digits-end (or (position-if-not #'digit-char-p text :start start :end end) end)))
    (and (< start end)
         (<= (- digits-end start) 5)
         (%placeholders-to-end-p text digits-end end))))

(defun %port-ends-p (text index end)
  "True when a port in the URL authority that ends at END can end at INDEX:
before punctuation, before a query parameter such as `&next=` that ends at END, or before
nothing but placeholders."
  (or (find (char text index) ",;)]}>|\"'`\\")
      (and (char= (char text index) #\&)
           (let ((name-end (position-if-not #'%name-char-p text :start (1+ index) :end end)))
             (and name-end (> name-end (1+ index)) (= (1+ name-end) end) (char= (char text name-end) #\=))))
      (%placeholders-to-end-p text index end)))

(defun %scoped-path-p (text start)
  "True when TEXT has a path such as `/@vite/client` at START, and not the
first or last character of a password: a host or a later `@` follows that."
  (and (%prefix-at-p "/@" text start (length text))
       (let ((name-end (position-if-not (lambda (char) (or (%name-char-p char) (char= char #\-)))
                                        text :start (+ start 2))))
         (and name-end
              (> name-end (+ start 2))
              (char= (char text name-end) #\/)
              (let ((stop (position-if (lambda (char) (or (find char "@\"'`") (%blank-char-p char)))
                                       text :start name-end)))
                (not (and stop (char= (char text stop) #\@))))))))

(defun %host-and-port-p (text start colon end)
  "True when the URL authority TEXT[START,END) can be a host and a port around
COLON. END is the index of the `/`, `?`, or `#` after it."
  (let* ((from (1+ colon))
         (digits-end (or (position-if-not #'digit-char-p text :start from :end end) end)))
    (or (char= (char text start) #\[)
        (and (<= 1 (- digits-end from) 5)
             (or (= digits-end end) (%port-ends-p text digits-end end)))
        (and (= from end)
             (or (and (= (- colon start) 1) (%prefix-at-p "/" text end (length text)))
                 (%prefix-at-p "#{" text end (length text))
                 (%scoped-path-p text end)))
        (%port-placeholder-p (subseq text from end)))))

;;;; The password in a URL's `scheme://user:password@host`. A password may hold
;;;; double quotes, so a quote ends the URL only when it closes a string that
;;;; opened earlier on the same line.
(in-package #:aitools.redaction-base)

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

(defun %authority-colon-and-end (text start end levels)
  "(VALUES COLON END): the first colon of the URL authority TEXT[START,END)
outside a placeholder such as `${HOST:-localhost}`, or NIL, and the end of the
authority, which moves on when a placeholder holds the character at END."
  (loop with from = start
        for colon = (position #\: text :start from :end end)
        for close = (and colon (%default-placeholder-end text from colon))
        while close
        do (when (> close end)
             (setf end (%url-part-end text close (length text) levels "/?#")))
           (setf from close)
        finally (return (values colon end))))

(defun %delimited-password-span (text start authority-end levels)
  "The bounds of a password that holds the `/`, `?`, or `#` at AUTHORITY-END,
or NIL. Only a port can follow the colon of a URL without a password, so any
other text there starts a password, which ends before an `@` of the same URL.
After a placeholder that may as well be a user name, only an exact port counts."
  (multiple-value-bind (colon end) (%authority-colon-and-end text start authority-end levels)
    (when (and colon
               (< authority-end (length text))
               (find (char text authority-end) "/?#")
               (not (if (= colon (position #\: text :start start))
                        (%host-and-port-p text start colon end)
                        (%exact-port-p text (1+ colon) end))))
      (let* ((next-url (or (search "://" text :start2 authority-end) (length text)))
             (at (position #\@ text :start authority-end
                                    :end (%url-part-end text start next-url levels ""))))
        (when at
          (cons (1+ (position #\: text :start start))
                ;; A password that starts with `/@` holds that `@`.
                (position #\@ text :start at
                                   :end (if (and (= authority-end (1+ colon)) (= at (1+ authority-end)))
                                            (%url-part-end text at next-url levels "")
                                            (%url-part-end text at (length text) levels "/?#"))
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

;;;; Text often spells a control character with ASCII letters and digits: `\n` in
;;;; JSON, `ESC[32m` in a colored log. A secret right after one starts a word.
(in-package #:aitools.redaction-base)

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
                      (%spelled-escape-before-p text open)))))))

(defun %escape-before-p (text index)
  "True when a spelled escape or a terminal control sequence ends right before
INDEX, which must be positive."
  (or (%spelled-escape-before-p text index)
      (%terminal-sequence-before-p text index)))

;;;; Redaction matches known secret formats, not strings selected by entropy.
;;;; Entropy matching can mask a git SHA or UUID. These matchers use literal
;;;; prefixes or named keys.
(in-package #:aitools.redaction-base)

;; DEFPARAMETER, not DEFCONSTANT: a string literal is not EQL-comparable, and
;; DEFCONSTANT of a non-EQL value signals on every recompile that finds the
;; symbol already bound to an EQUAL-but-not-EQL string.
(defparameter +redacted-secret+ "[REDACTED_SECRET]")

(declaim (inline %token-char-p %word-char-p %boundary-before-p))

(defun %token-char-p (char)
  (or (alphanumericp char) (find char "_-./+=")))

(defun %word-char-p (char)
  "True for an ASCII letter or digit. ALPHANUMERICP is also true for kanji and
kana, which text puts right next to a secret without a space."
  (and (< (char-code char) 128) (alphanumericp char)))

(defun %boundary-before-p (text index)
  "True when INDEX is the string start, is not preceded by an ASCII letter or
digit, or follows an escape such as `\\n` or `ESC[32m` -- the guard that keeps
a short prefix like `sk-` from matching inside an ordinary word such as
\"desk-lamp\" or \"task-1\"."
  (or (zerop index)
      (not (%word-char-p (char text (1- index))))
      (%escape-before-p text index)))

(defun %scan-token-run-end (text start)
  (let ((end start))
    (loop while (and (< end (length text)) (%token-char-p (char text end)))
          do (incf end))
    end))

(defun %aws-key-body-char-p (char)
  (or (char<= #\A char #\Z) (char<= #\0 char #\9)))

(defun %word-boundary-match-p (text start length)
  (and (%boundary-before-p text start)
       (let ((end (+ start length)))
         (or (= end (length text)) (not (%word-char-p (char text end)))))))

(defun %string-at-p (needle text start test)
  "True when TEXT[START, START+|NEEDLE|) lies inside TEXT and matches NEEDLE
character by character under TEST."
  (declare (type string needle) (type simple-string text) (type fixnum start)
           (type function test))
  (let ((len (length needle)) (n (length text)))
    (declare (type fixnum len n))
    (and (<= (+ start len) n)
         (loop for k fixnum below len
               always (funcall test (char needle k) (schar text (+ start k)))))))

(defun %collect-token-spans (text spans)
  "Collect spans for literal/Slack prefixes, AWS access-key IDs, Bearer tokens,
and values assigned to configured secret keys. TEXT must be a simple string;
return the extended SPANS list."
  (declare (type simple-string text))
  (let* ((defaultp (%redaction-default-patterns-p))
       (n (length text))
       (literals (if defaultp (first *redaction-defaults*) (append aitools.data:*redaction-literal-prefixes* aitools.data:*redaction-slack-prefixes* aitools.data:*redaction-extra-prefixes*)))
       (aws-prefixes (if defaultp (second *redaction-defaults*) aitools.data:*redaction-aws-key-prefixes*))
       (key-names (if defaultp (third *redaction-defaults*) (append aitools.data:*redaction-secret-key-names* aitools.data:*redaction-extra-key-names*)))
       (aws-body aitools.data:*redaction-aws-key-body-length*)
       (table (if defaultp (fourth *redaction-defaults*)
                  (%redaction-candidate-table literals aws-prefixes key-names))))
  (declare (type fixnum n aws-body) (type (simple-array (unsigned-byte 8) (128)) table))
    (labels ((try-literal (j)
               (dolist (prefix literals)
                 (when (and (plusp (length prefix))
                            (%string-at-p prefix text j #'char=)
                            (%boundary-before-p text j))
                   (let* ((body (+ j (length prefix)))
                          (end (%scan-token-run-end text body)))
                     (when (> end body) (push (cons j end) spans))))))
             (try-aws (j)
               (dolist (prefix aws-prefixes)
                 (when (and (plusp (length prefix))
                            (%string-at-p prefix text j #'char=)
                            (%boundary-before-p text j))
                   (let* ((body-start (+ j (length prefix)))
                          (end (+ body-start aws-body)))
                     (declare (type fixnum body-start end))
                     (when (and (<= end n)
                                (loop for k fixnum from body-start below end
                                      always (%aws-key-body-char-p (schar text k)))
                                (or (= end n) (not (%word-char-p (schar text end)))))
                       (push (cons j end) spans))))))
             (try-bearer (j)
               (when (and (%string-at-p "Bearer " text j #'char-equal)
                          (%boundary-before-p text j))
                 (let* ((token-start (+ j 7))
                        (end (%scan-token-run-end text token-start)))
                   (when (> end token-start) (push (cons token-start end) spans)))))
             (try-assignment (j c)
               (dolist (key-name key-names)
                 (when (and (plusp (length key-name))
                            (char-equal (char key-name 0) c)
                            (%string-at-p key-name text j #'char-equal)
                            (%word-boundary-match-p text j (length key-name)))
                   (let ((index (+ j (length key-name))))
                     ;; Skip whitespace/quotes, require `=` or `:`, skip spaces/tabs.
                     (loop while (and (< index n) (or (char= (schar text index) #\\) (member (schar text index) '(#\Space #\Tab #\" #\'))))
                           do (incf index))
                     (when (and (< index n) (find (schar text index) "=:"))
                       (incf index)
                       (loop while (and (< index n) (or (char= (schar text index) #\\) (member (schar text index) '(#\Space #\Tab))))
                             do (incf index))
                       (multiple-value-bind (value-start value-end) (%assignment-value-bounds text index)
                         (when (> value-end value-start)
                           (push (cons value-start value-end) spans)))))))))
      (loop with i fixnum = 0
            while (< i n)
            do (let* ((c (schar text i))
                      (kind (if (< (char-code c) 128) (aref table (char-code c)) (%redaction-nonascii-kind c literals aws-prefixes key-names))))
                 (when (logtest +literal-candidate+ kind) (try-literal i))
                 (when (logtest +aws-candidate+ kind) (try-aws i))
                 (when (logtest +bearer-candidate+ kind) (try-bearer i))
                 (when (logtest +assignment-candidate+ kind) (try-assignment i c))
                 (incf i))))
    spans))

(defun %assignment-value-bounds (text index)
  "Return the value bounds at INDEX. Quoted values end at the first matching
quote or newline; backslash escapes are not interpreted, except the quotes of
JSON inside a string and those inside a word SHELL-QUOTE wrapped. Unquoted
values end at whitespace or the end of line."
  (let ((char (and (< index (length text)) (char text index))))
    (flet ((end-from (start stops)
             (or (position-if (lambda (char) (member char stops)) text :start start)
                 (length text))))
      (cond ((and (eql char #\") (> index 0) (char= (char text (1- index)) #\\))
             (%escaped-value-bounds text index))
            ((%string-at-p "'\\''" text index #'char=)
             (let* ((start (+ index 4))
                    (line-end (end-from start '(#\Newline))))
               (values start (or (search "'\\''" text :start2 start :end2 line-end) line-end))))
            ((find char "\"'")
             (values (1+ index) (end-from (1+ index) (list char #\Newline))))
            (t (values index (end-from index '(#\Space #\Tab #\Return #\Newline))))))))

(defun %marker-at-p (text start end)
  "True when TEXT[START,END) is the redaction marker from an earlier call, alone
or with the quote that closes the word SHELL-QUOTE wrapped it in."
  (let ((marker-end (+ start (length +redacted-secret+))))
    (and (or (= end marker-end)
             (and (= end (1+ marker-end)) (char= (char text marker-end) #\')))
         (string= +redacted-secret+ text :start2 start :end2 marker-end))))

(defun %merge-spans (spans)
  "Sort SPANS by start and merge any that touch or overlap, so a value that
happens to satisfy two matchers (e.g. a `sk-...` token assigned to
`api_key`) counts and masks as one redaction."
  (let ((sorted (sort (copy-list spans) #'< :key #'car)) merged)
    (dolist (span sorted (nreverse merged))
      (let ((top (first merged)))
        (if (and top (<= (car span) (cdr top)))
            (setf (cdr top) (max (cdr top) (cdr span)))
            (push (cons (car span) (cdr span)) merged))))))

(defun %replace-spans (text spans)
  (with-output-to-string (out)
    (let ((cursor 0))
      (dolist (span spans)
        (write-string text out :start cursor :end (car span))
        (write-string +redacted-secret+ out)
        (setf cursor (cdr span)))
      (write-string text out :start cursor))))

(defun %redact-patterns (text)
  ;; Coerce once so the token scan can use SCHAR.
  (let* ((simple (coerce text 'simple-string))
         (spans (%merge-spans
                 ;; A mask from an earlier pass is not a second secret.
                 (remove-if (lambda (span) (%marker-at-p simple (car span) (cdr span)))
                            (%extra-token-spans simple (%collect-token-spans simple nil))))))
    (if (null spans)
        (values text 0)
        (values (%replace-spans simple spans) (length spans)))))

(defun %find-pem-private-key-marker (kind text start end)
  "(VALUES MARKER-START MARKER-END) of the first `-----KIND <label>PRIVATE
KEY-----` (or OpenPGP's `-----KIND PGP PRIVATE KEY BLOCK-----`) in
TEXT[START,END), KIND being \"BEGIN\" or \"END\", or NIL."
  (let ((opener (concatenate 'string "-----" kind " "))
        (from start))
    (loop
      (let ((found (search opener text :start2 from :end2 end)))
        (unless found (return nil))
        (let* ((label-start (+ found (length opener)))
               (close (search "-----" text :start2 label-start :end2 end)))
          (flet ((label-ends-with-p (suffix)
                   (and (>= (- close label-start) (length suffix))
                        (string= suffix text :start2 (- close (length suffix)) :end2 close))))
            (when (and close (or (label-ends-with-p "PRIVATE KEY") (label-ends-with-p "PRIVATE KEY BLOCK")))
              (return (values found (+ close 5)))))
          (setf from (1+ found)))))))

(defun %extra-token-spans (text spans)
  "Add the spans of URL passwords and Basic credentials in TEXT to SPANS."
  (let ((spans (%collect-url-password-spans text spans)))
    (loop for pos = (search "Authorization: Basic " text :test #'char-equal)
            then (search "Authorization: Basic " text :start2 (1+ pos) :test #'char-equal)
          while pos
          do (let* ((start (+ pos 21)) (end (%scan-token-run-end text start)))
               (when (> end start) (push (cons start end) spans))))
    spans))

(defun %escaped-value-bounds (text index) (let ((start (1+ index))) (values start (loop for quote = (position #\" text :start start) then (position #\" text :start (1+ quote)) while quote do (let ((slash-start (loop for i downfrom (1- quote) to start while (char= (char text i) #\\) finally (return (1+ i))))) (when (= (- quote slash-start) 1) (return slash-start))) finally (return (length text))))))

;;;;
;;;; The alternative views `read` gives of a file: `--escape-invisible` (the `cat -A`
;;;; replacement), `--as hex` rows, and `--as strings` runs.
(in-package #:aitools.redaction-base)

(defun invisible-char-p (char)
  "Characters `--escape-invisible` spells out: C0 and C1 controls (tab
included, as `cat -A` shows it), DEL, NBSP, soft hyphen, zero-width and
bidirectional format characters, the BOM, and the ideographic space."
  (let ((code (char-code char)))
    (or (< code #x20) (<= #x7F code #x9F)
        (= code #xA0) (= code #xAD)
        (<= #x200B code #x200F) (<= #x202A code #x202E) (<= #x2060 code #x2064)
        (<= #x2066 code #x2069) (= code #xFEFF) (= code #x3000))))

(defun escape-invisible (line)
  "LINE with each invisible character written as `\\u{XXXX}`. A CR kept at
the end of LINE (a CRLF terminator) is shown the same way."
  (if (notany #'invisible-char-p line)
      line
      (with-output-to-string (out)
        (loop for char across line
              do (if (invisible-char-p char)
                     (format out "\\u{~4,'0X}" (char-code char))
                     (write-char char out))))))

(defconstant +hex-row-bytes+ 16)

(defun hex-rows (octets start end &key (base 0))
  "OCTETS[START,END) as {offset,hex} objects of 16 bytes each, HEX being
space-separated lowercase byte pairs. OCTETS[0] is byte BASE of the file, so
each offset is BASE plus the row's index."
  (declare (type octet-vector octets))
  (loop for row-start from start below end by +hex-row-bytes+
        collect (json-object "offset" (+ base row-start)
                             "hex" (with-output-to-string (out)
                                     (loop for index from row-start below (min end (+ row-start +hex-row-bytes+))
                                           for first = t then nil
                                           do (unless first (write-char #\Space out))
                                              (format out "~(~2,'0X~)" (aref octets index)))))))

(defun %utf8-sequence (octets index end)
  "(VALUES char length) for a well-formed UTF-8 sequence at INDEX, or NIL."
  (let* ((lead (aref octets index))
         (length (cond ((< lead #x80) 1) ((<= #xC2 lead #xDF) 2) ((<= #xE0 lead #xEF) 3)
                       ((<= #xF0 lead #xF4) 4) (t 0))))
    (when (and (plusp length) (<= (+ index length) end)
               (loop for offset from 1 below length
                     always (= (logand (aref octets (+ index offset)) #xC0) #x80)))
      (let ((code (if (= length 1)
                      lead
                      (let ((value (logand lead (ash #xFF (- (1+ length))))))
                        (loop for offset from 1 below length
                              do (setf value (logior (ash value 6) (logand (aref octets (+ index offset)) #x3F))))
                        value))))
        (when (and (< code char-code-limit)
                   (not (<= #xD800 code #xDFFF))
                   (> code (case length (2 #x7F) (3 #x7FF) (4 #xFFFF) (t -1))))
          (values (code-char code) length))))))

(defun %printable-for-strings-p (char)
  (or (char= char #\Tab)
      (and (not (invisible-char-p char)) (graphic-char-p char))))

(defstruct (strings-scan (:constructor make-strings-scan (&key (min-length 4) max-text-length emit))
                         (:copier nil) (:predicate nil))
  "An `--as strings` walk carried across successive chunks of one file. EMIT
is called with (offset text cut-offset) for each run of at least MIN-LENGTH
printable characters; a run longer than MAX-TEXT-LENGTH characters keeps only
its first MAX-TEXT-LENGTH, and CUT-OFFSET is then the byte offset where the
kept text stops (else NIL). EMIT returning :STOP ends the walk."
  (min-length 4 :read-only t)
  (max-text-length nil :read-only t)
  (emit nil :type function :read-only t)
  (run-start nil)
  (run (make-string-output-stream) :read-only t)
  (run-length 0)
  (cut-offset nil))

(defun scan-strings-chunk (scan octets base &key (start 0) end final)
  "Continue SCAN over OCTETS[START,END), OCTETS[0] being byte BASE of the
file. Returns the index of the first byte not consumed: END when FINAL, which
also ends the last run; otherwise up to three trailing bytes that may begin a
character the next chunk completes are left for the caller to pass again at
the head of the next chunk. Returns NIL once EMIT has returned :STOP."
  (declare (type octet-vector octets))
  (let* ((end (or end (length octets)))
         (limit (if final end (max start (- end 3))))
         (index start)
         (max-text-length (strings-scan-max-text-length scan)))
    (flet ((flush ()
             (let ((text (get-output-stream-string (strings-scan-run scan)))
                   (run-start (strings-scan-run-start scan)))
               (when (and run-start (>= (strings-scan-run-length scan) (strings-scan-min-length scan)))
                 (when (eq (funcall (strings-scan-emit scan) run-start text (strings-scan-cut-offset scan)) :stop)
                   (return-from scan-strings-chunk nil))))
             (setf (strings-scan-run-start scan) nil
                   (strings-scan-run-length scan) 0
                   (strings-scan-cut-offset scan) nil)))
      (loop while (< index limit)
            do (multiple-value-bind (char length) (%utf8-sequence octets index end)
                 (if (and char (%printable-for-strings-p char))
                     (progn (unless (strings-scan-run-start scan)
                              (setf (strings-scan-run-start scan) (+ base index)))
                            (cond ((or (null max-text-length) (< (strings-scan-run-length scan) max-text-length))
                                   (write-char char (strings-scan-run scan)))
                                  ((null (strings-scan-cut-offset scan))
                                   (setf (strings-scan-cut-offset scan) (+ base index))))
                            (incf (strings-scan-run-length scan))
                            (incf index length))
                     (progn (flush) (incf index)))))
      (when final (flush))
      index)))

(defun extract-strings (octets &key (min-length 4) (start 0) end emit)
  "Call EMIT (offset text) for each run of at least MIN-LENGTH printable
characters (ASCII or well-formed UTF-8) in OCTETS[START,END), the `strings`
replacement. EMIT returning :STOP ends the walk."
  (declare (type octet-vector octets) (type function emit))
  (scan-strings-chunk (make-strings-scan :min-length min-length
                                         :emit (lambda (offset text cut-offset)
                                                 (declare (ignore cut-offset))
                                                 (funcall emit offset text)))
                      octets 0 :start start :end end :final t)
  nil)

(defun %timing-lines (path)
  (with-open-file (in path :external-format :utf-8)
    (loop for line = (read-line in nil) while line collect line)))

(defun %timing-repeat (text count)
  (format nil "~{~A~}" (loop repeat count collect text)))

(defun %timing-japanese ()
  (loop repeat 400
        collect "設定：接続先は　本番＝東京、予備＝大阪です。コミット4b825dc642cb6eb9a060e54bf8d69288fbee4904は空の木。"
        collect "説明：token　の扱い、password：は空欄。　Bearer　の後ろも見る。"))

(defun %timing-octets (lines encoding)
  (aitools.text.domain:encode-string/k
   (format nil "~{~A~%~}" lines) encoding
   :on-encoded (lambda (octets replaced) (declare (ignore replaced)) octets)
   :on-unmappable (lambda (index char) (error "~A ~A" index char))))

(defun %timing-binary ()
  (let ((octets (make-array 4000000 :element-type '(unsigned-byte 8))) (state (sb-ext:seed-random-state 7)))
    (dotimes (index (length octets) octets)
      (setf (aref octets index)
            (if (< (mod index 40) 24) (+ 97 (random 26 state)) (random 256 state))))))

(defun %timing-redact (function lines)
  (lambda () (dolist (line lines) (funcall function line))))

(defun %timing-scan (make scan octets)
  (lambda ()
    (let ((walk (funcall make :min-length 4 :max-text-length 65536
                              :emit (lambda (&rest arguments) (declare (ignore arguments)) nil))))
      (loop for start from 0 below (length octets) by 65536
            for end = (min (length octets) (+ start 65536))
            do (funcall scan walk (subseq octets start end) start :final (= end (length octets)))))))

(defun %timing-run (function count)
  (let ((start (get-internal-real-time)))
    (dotimes (index count) (funcall function))
    (/ (- (get-internal-real-time) start) internal-time-units-per-second 1d0)))

(defun %timing-compare (name old new)
  (%timing-run old 1)
  (%timing-run new 1)
  (let* ((count (max 1 (ceiling 0.03d0 (max 1d-6 (/ (%timing-run old 3) 3)))))
         (pairs (loop for pair below 41
                      collect (if (evenp pair)
                                  (let ((a (%timing-run old count))) (list a (%timing-run new count)))
                                  (let ((b (%timing-run new count))) (list (%timing-run old count) b))))))
    (flet ((quantile (values part)
             (let ((sorted (sort (copy-list values) #'<)))
               (nth (floor (* part (1- (length sorted)))) sorted))))
      (let ((ratios (mapcar (lambda (pair) (/ (second pair) (first pair))) pairs)))
        (format t "~&REDACTION_TIMING input=~A count=~D base_ms=~,3F new_ms=~,3F ratio_p25=~,3F ratio_median=~,3F ratio_p75=~,3F~%"
                name count
                (/ (* 1000 (quantile (mapcar #'first pairs) 1/2)) count)
                (/ (* 1000 (quantile (mapcar #'second pairs) 1/2)) count)
                (quantile ratios 1/4) (quantile ratios 1/2) (quantile ratios 3/4))
        (finish-output)))))

(when (equal (uiop:getenv "AITOOLS_ALLOCATION_CACHE_STATE") "warm")
  (let ((base '%redact-patterns)
        (new 'aitools.protocol.domain::%redact-patterns)
        (japanese (%timing-japanese))
        (plain (loop repeat 800 collect "この行には区切りも鍵の名前もない普通の日本語の文が入っている。English words too.")))
    (flet ((compare (name lines)
             (%timing-compare name (%timing-redact base lines) (%timing-redact new lines))))
      (compare "ascii-pem-source" (%timing-lines "packages/core/protocol/src/domain/redaction-pem.lisp"))
      (%timing-compare "base-against-base" (%timing-redact base japanese) (%timing-redact base japanese))
      (compare "ascii-source" (append (%timing-lines "packages/core/protocol/src/domain/redaction-pem-line.lisp")
                                      (%timing-lines "packages/feature/inspect/src/domain/read-render.lisp")))
      (compare "japanese-plain" plain)
      (compare "japanese-separators" japanese)
      (dolist (encoding '(:shift_jis :euc-jp))
        (let ((text (aitools.text.domain:decode-utf8 (%timing-octets japanese encoding))))
          (compare (format nil "garbled-~(~A~)" encoding) (uiop:split-string text :separator '(#\Newline)))))
      (dolist (size '(2000 4000 8000))
        (compare (format nil "one-line-~D-letters-before-prefix" size)
                 (list (%timing-repeat "éAsk-x " size))))
      (dolist (size '(500 1000 2000))
        (compare (format nil "one-line-~D-keys" size)
                 (list (%timing-repeat "password　=　x " size)))))
    (dolist (size '(1000 2000 4000))
      (let ((wide (list (%timing-repeat "token：x、" size))) (narrow (list (%timing-repeat "token:x," size))))
        (%timing-compare (format nil "one-line-~D-keys-no-blank-base-ascii-new-wide" size)
                         (%timing-redact base narrow) (%timing-redact new wide))
        (%timing-compare (format nil "one-line-~D-keys-no-blank-wide" size)
                         (%timing-redact base wide) (%timing-redact new wide))))
    (let ((octets (%timing-binary)))
      (%timing-compare "strings-scan-4MB"
                       (%timing-scan 'make-strings-scan 'scan-strings-chunk octets)
                       (%timing-scan 'aitools.inspect.domain:make-strings-scan
                                     'aitools.inspect.domain:scan-strings-chunk octets)))))
