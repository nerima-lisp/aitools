;;;;
;;;; Correspondence table rows 1-5: read selectors, views, info. Expected values
;;;; come from ORACLE; --escape-invisible is modeled (inspect.md:18, read-render.lisp:6-14).
(in-package #:aitools.e2e.test)
(defparameter +read-search-alphabet+ "abcXYZ 09é日")
(defparameter +read-search-invisible+
  (format nil "~C~C~C~C~C~C" #\Tab (code-char 27) (code-char 127) (code-char #xA0) (code-char #x200B) (code-char #x3000)))
(defmacro define-read-search-row-property ((row name &key foreign) (workspace)
                                           trials bindings &body body)
  "DEFINE-ROW-PROPERTY with the trial count TRIALS its processes allow."
  `(describe ,(format nil "aitools e2e row ~2,'0D trial budget" row)
     (cl-weave:around-each (next)
       (let ((cl-weave:*property-test-count* ,trials)) (funcall next)))
     (define-row-property (,row ,name :foreign ,foreign) (,workspace) ,bindings ,@body)))
(defun read-search-content (lines &key crlf bom (final t))
  (let ((eol (if crlf (format nil "~C~C" #\Return #\Newline) (string #\Newline))))
    (format nil "~@[~C~]~{~A~}~A" (and bom lines (code-char #xFEFF))
            (loop for line in lines for first = t then nil
                  append (if first (list line) (list eol line)))
            (if (and final lines) eol ""))))
(defun read-search-oracle-lines (workspace tools script &key bom)
  (let ((lines (text-lines (oracle workspace tools script nil))))
    ;; The BOM can also sit after NL's number; a terminator CR is dropped.
    (when (and bom lines)
      (setf (first lines) (remove (code-char #xFEFF) (first lines))))
    (mapcar (lambda (line) (string-right-trim (string #\Return) line)) lines)))
(defun read-search-escape (line)
  (with-output-to-string (out)
    (loop for char across line
          for code = (char-code char)
          do (if (or (< code #x20) (<= #x7F code #x9F) (= code #xA0)
                     (<= #x200B code #x200F) (= code #x3000))
                 (format out "\\u{~4,'0X}" code)
                 (write-char char out)))))
(defun read-search-strings (workspace)
  (mapcar (lambda (line)
            (let* ((line (string-left-trim " " line)) (space (position #\Space line)))
              (cons (parse-integer (subseq line 0 space)) (subseq line (1+ space)))))
          (text-lines (oracle workspace '("strings") "strings -a -n 4 -t d b.bin" nil))))
(defun read-lines (workspace &rest arguments)
  (jlist (jget (run-ok workspace (cons "read" arguments)) "lines")))

;;; Row 1
(define-read-search-row-property
    (1 "read selectors follow cat, sed -n, nl -ba, and tail"
     :foreign ("cat" "head" "tail" "sed" "nl")) (ws) 3
    ((lines (cl-weave:gen-list (cl-weave:gen-string :min-length 0 :max-length 7
                                                    :alphabet +read-search-alphabet+)
                               :min-length 1 :max-length 5))
     (start (cl-weave:gen-integer :min 1 :max 5))
     (span (cl-weave:gen-integer :min 0 :max 3))
     (tail (cl-weave:gen-integer :min 1 :max 7))
     (crlf (cl-weave:gen-boolean))
     (bom (cl-weave:gen-boolean))
     (final (cl-weave:gen-boolean)))
  (let* ((total (length lines))
         (first (if (plusp total) (1+ (mod (1- start) total)) 0))
         (last (min total (+ first span))))
    (put ws "f.txt" (read-search-content lines :crlf crlf :bom bom :final final))
    (expect (read-lines ws "f.txt")
            :to-equal (read-search-oracle-lines ws '("cat") "cat f.txt" :bom bom))
    (when (plusp total)
      (let* ((envelope (run-ok ws (list "read" "f.txt" "--range"
                                        (format nil "~D:~D" first last))))
             (number (jget envelope "start_line"))
             (shown (jlist (jget envelope "lines"))))
        (expect shown
                :to-equal (read-search-oracle-lines
                           ws '("sed") (format nil "sed -n '~D,~Dp' f.txt" first last)
                           :bom bom))
        (expect (loop for line in shown for n from number
                      collect (format nil "~6D~C~A" n #\Tab line))
                :to-equal (read-search-oracle-lines
                           ws '("nl" "sed")
                           (format nil "nl -ba f.txt | sed -n '~D,~Dp'" first last)
                           :bom bom))))
    (let ((tail-envelope (run-ok ws (list "read" "f.txt" "--tail"
                                          (princ-to-string tail)))))
      (expect (jlist (jget tail-envelope "lines"))
              :to-equal (read-search-oracle-lines
                         ws '("tail") (format nil "tail -n ~D f.txt" tail)
                         :bom bom)))))
(define-row-case (1 "read range, tail, limit, and past-end boundaries" :foreign ("head" "tail" "sed")) (ws)
  (put ws "f.txt" (format nil "one~%two~%three~%four~%five~%"))
  (dolist (range '("1:1" "5:5" "2:99"))
    (expect (read-lines ws "f.txt" "--range" range)
            :to-equal (read-search-oracle-lines
                       ws '("sed")
                       (format nil "sed -n '~Ap' f.txt" (substitute #\, #\: range)))))
  (dolist (tail-count '("1" "5" "9"))
    (expect (read-lines ws "f.txt" "--tail" tail-count)
            :to-equal (read-search-oracle-lines
                       ws '("tail") (format nil "tail -n ~A f.txt" tail-count))))
  (let ((zero (aitools ws '("read" "f.txt" "--tail" "0"))))
    (expect (list (aitools-exit-code zero) (jget (aitools-envelope zero) "error" "code"))
            :to-equal '(1 "argument.invalid")))
  (let* ((one (aitools ws '("read" "f.txt" "--max-lines" "1")))
         (envelope (aitools-envelope one))
         (past (run-ok ws '("read" "f.txt" "--max-lines" "9"))))
    (expect (aitools-exit-code one) :to-be 3)
    (expect (jget envelope "status") :to-equal "partial")
    (expect (jlist (jget envelope "lines")) :to-equal '("one"))
    (expect (jget envelope "truncated") :to-be t)
    (expect (jget envelope "next_commands") :to-be-truthy)
    (expect (jget past "truncated") :to-be nil)
    (expect (length (jlist (jget past "lines"))) :to-be 5))
  (let ((result (aitools ws '("read" "f.txt" "--range" "6:7"))))
    (expect (list (aitools-exit-code result)
                  (jget (aitools-envelope result) "error" "code"))
            :to-equal '(2 "selection.no-match"))))
;;; Row 2
(define-read-search-row-property (2 "sed -n '/A/,/B/p' is read --between"
                                   :foreign ("sed")) (ws) 6
    ((middle (cl-weave:gen-list
              (cl-weave:gen-string :min-length 0 :max-length 6
                                   :alphabet +read-search-alphabet+)
              :min-length 0 :max-length 2)))
  (let ((lines (cons "@@s" (append middle (list "@@e")))))
    (put ws "f.txt" (read-search-content lines))
    (expect (read-lines ws "f.txt" "--between" "^@@s" "^@@e")
            :to-equal (read-search-oracle-lines
                       ws '("sed") "sed -n '/^@@s/,/^@@e/p' f.txt"))))
(define-row-case (2 "read --between rejects no match and two blocks"
                    :foreign ("sed")) (ws)
  (put ws "f.txt" (format nil "one~%two~%three~%four~%five~%"))
  (dolist (arguments '(("--between" "^nope" "^never") ("--between" "^one" "^nope")))
    (let ((result (aitools ws (list* "read" "f.txt" arguments))))
      (expect (list (aitools-exit-code result)
                    (jget (aitools-envelope result) "error" "code"))
              :to-equal '(2 "selection.no-match"))))
  (put ws "twice.txt" (format nil "a~%x~%b~%a~%y~%b~%"))
  (let ((result (aitools ws '("read" "twice.txt" "--between" "^a" "^b"))))
    (expect (list (aitools-exit-code result)
                  (jget (aitools-envelope result) "error" "code"))
            :to-equal '(2 "selection.ambiguous"))))

;;; Row 3
(define-read-search-row-property (3 "cat -A flags what read --escape-invisible escapes"
                                   :foreign ("cat" "perl")) (ws) 6
    ((lines (cl-weave:gen-list
             (cl-weave:gen-string :min-length 0 :max-length 8
                                  :alphabet (concatenate 'string "abcXYZ 09"
                                                         +read-search-invisible+))
             :min-length 1 :max-length 5))
     (crlf (cl-weave:gen-boolean)))
  (let ((raw (if crlf
                 (mapcar (lambda (line) (concatenate 'string line (string #\Return)))
                         lines)
                 lines)))
    (put ws "inv.txt" (read-search-content lines :crlf crlf))
    (let* ((escaped (jlist (jget (run-ok ws '("read" "inv.txt" "--escape-invisible"))
                                "lines")))
           (shown (mapcar (lambda (line) (subseq line 0 (1- (length line))))
                          (text-lines (oracle ws '("cat") "cat -vet inv.txt" nil)))))
      (expect escaped :to-equal (mapcar #'read-search-escape raw))
      (expect (loop for line in raw for other in escaped for n from 1
                    unless (string= line other) collect n)
              :to-equal (loop for line in raw for other in shown for n from 1
                              unless (string= line other) collect n)))))
;;; Row 4
(define-read-search-row-property
    (4 "xxd -p and strings are read --as hex and --as strings"
     :foreign ("xxd" "od" "strings")) (ws) 3
    ((parts (cl-weave:gen-list
             (cl-weave:gen-one-of
              (cl-weave:gen-string :min-length 4 :max-length 8
                                   :alphabet "abcdefghijklmnopqrstuvwxyz0123456789")
              (cl-weave:gen-member '(#(0) #(1) #(127) #(128) #(254) #(255))))
             :min-length 0 :max-length 6)))
  (let ((bytes (coerce (loop for part in parts
                             append (coerce (if (stringp part) (octets part) part) 'list))
                       '(vector (unsigned-byte 8)))))
    (put ws "b.bin" bytes)
    (let ((rows (jlist (jget (run-ok ws '("read" "b.bin" "--as" "hex")) "rows"))))
      (expect (apply #'concatenate 'string
                     (mapcar (lambda (row) (remove #\Space (jget row "hex"))) rows))
              :to-equal (remove #\Newline (oracle ws '("xxd") "xxd -p b.bin" nil)))
      (expect (mapcar (lambda (row) (jget row "offset")) rows)
              :to-equal (loop for offset from 0 below (length bytes) by 16
                              collect offset)))
    (expect (mapcar (lambda (entry) (cons (jget entry "offset") (jget entry "text")))
                    (jlist (jget (run-ok ws '("read" "b.bin" "--as" "strings"))
                                 "strings")))
            :to-equal (read-search-strings ws))))

;;; Row 5
(define-read-search-row-property (5 "wc, stat, sha256sum, md5sum are info's facts"
     :foreign ("wc" "stat" "sha256sum" "md5sum")) (ws) 3
    ((lines (cl-weave:gen-list (cl-weave:gen-string
                               :min-length 0 :max-length 10
                               :alphabet (concatenate 'string "abcXYZ 09é日"
                                                      (string #\Tab)))
                               :min-length 0 :max-length 5))
     (crlf (cl-weave:gen-boolean))
     (final (cl-weave:gen-boolean))
     (mode (cl-weave:gen-integer :min #o400 :max #o777)))
  (let ((content (read-search-content lines :crlf crlf :final final)))
    (put ws "f.txt" content :mode mode)
    (let* ((envelope (run-ok ws '("info" "f.txt")))
           (counts (mapcar #'parse-integer
                           (remove "" (uiop:split-string
                                       (oracle ws '("wc") "wc -l -w -c < f.txt" nil)
                                       :separator '(#\Space #\Tab #\Newline))
                                   :test #'string=))))
      (expect (list (jget envelope "lines") (jget envelope "words")
                    (jget envelope "size"))
              :to-equal (list (+ (first counts)
                                 (if (and (not (string= content ""))
                                          (/= (char-code
                                               (char content (1- (length content))))
                                              10))
                                     1 0))
                              (second counts) (third counts)))
      (expect (parse-integer (jget envelope "mode") :radix 8)
              :to-be (parse-integer
                      (trimmed (oracle ws '("stat")
                                       "stat -c %a f.txt 2>/dev/null || stat -f %Lp f.txt"
                                       nil))
                      :radix 8)))
    (dolist (entry '(("sha256" "sha256sum" 64) ("md5" "md5sum" 32)))
      (let ((command (second entry)))
        (expect (jget (run-ok ws (list "info" "f.txt" "--digest" (first entry)))
                      "digest" "value")
                :to-equal (subseq (oracle ws (list command)
                                          (format nil "~A f.txt" command) nil)
                                  0 (third entry)))))))
(define-row-case (5 "file --mime-type is info's mime" :foreign ("file")) (ws)
  ;; MIME is a host `file` fact, the same for every generated text (mime.lisp:19-29).
  (put ws "f.txt" (format nil "plain text~%"))
  (expect (jget (run-ok ws '("info" "f.txt")) "mime")
          :to-equal (string-trim '(#\Newline)
                                 (oracle ws '("file") "file -b --mime-type f.txt"
                                         (format nil "text/plain~%")))))
(define-read-search-row-property (5 "test -e, realpath, readlink -f are info's path facts"
     :foreign ("test" "realpath" "readlink")) (ws) 3
    ((name (cl-weave:gen-string :min-length 1 :max-length 8
                                :alphabet "abcdefghijklmnopqrstuvwxyz0123456789")))
  (put ws (format nil "d/~A/f.txt" name) "x")
  (shell ws (format nil "ln -s d/~A/f.txt link" name))
  (dolist (path (list "link" (format nil "~A-missing.txt" name)))
    (expect (if (jget (run-ok ws (list "info" path "--allow-missing")) "exists")
                "0" "1")
            :to-equal (string-trim '(#\Newline)
                                   (oracle ws '("test")
                                           (format nil "test -e ~A; echo $?" path)
                                           nil))))
  (let ((real (jget (run-ok ws '("info" "link")) "real")))
    (expect real :to-equal (trimmed (oracle ws '("realpath") "realpath link" nil)))
    (expect real
            :to-equal (trimmed (oracle ws '("readlink") "readlink -f link" nil)))))
