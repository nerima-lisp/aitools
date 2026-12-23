;;;; Hosts and ports after the `scheme://` of a URL, also as templates and string
;;;; concatenations write them. redaction-url.lisp takes any other text after
;;;; the colon for a password.
(in-package #:aitools.protocol.domain)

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
