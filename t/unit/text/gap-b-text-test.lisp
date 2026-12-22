(in-package #:aitools.text.test)

(defun gap-b-lines (&rest lines)
  (coerce lines 'vector))

(describe "coverage gap b text byte scanning helpers"
  (it "returns line content ends for LF, CRLF, at-position LF, and no LF"
    (let ((lf (octets 97 10 98 10))
          (crlf (octets 97 13 10 98))
          (none (octets 97 98)))
      (expect (aitools.text.domain::line-content-end lf 0) :to-be 1)
      (expect (aitools.text.domain::line-content-end crlf 0) :to-be 1)
      (expect (aitools.text.domain::line-content-end (octets 10) 0) :to-be 0)
      (expect (aitools.text.domain::line-content-end none 0) :to-be 2)
      (expect (aitools.text.domain::count-newlines (octets 10 97 10) 0 3) :to-be 2)))
  (it "returns the next line start with and without a line feed"
    (expect (aitools.text.domain::next-line-start (octets 97 10 98) 0) :to-be 2)
    (expect (aitools.text.domain::next-line-start (octets 97 98) 0) :to-be 2))
  (it "returns the next character boundary across continuation bytes and at EOF"
    (expect (aitools.text.domain::next-char-boundary (octets 97 98 99) 0) :to-be 1)
    (expect (aitools.text.domain::next-char-boundary (octets 195 169 98) 0) :to-be 2)
    (expect (aitools.text.domain::next-char-boundary (octets 195 169) 0) :to-be 2)))

(defun gap-b-sexp (text &optional (start 0) block-comment)
  (aitools.text.domain:%sexp-end (string-bytes text) start block-comment))

(describe "coverage gap b %sexp-end"
  (it "counts nested parentheses and skips an escaped byte"
    (expect (gap-b-sexp "(a (b) c)") :to-be 8)
    (expect (gap-b-sexp (concatenate 'string "(a" (string #\\) ")b)")) :to-be 5))
  (it "skips strings with escapes and an unterminated string"
    (expect (gap-b-sexp
             (concatenate 'string "(" (string #\") "a" (string #\\)
                          (string #\") "b)" (string #\") " c)"))
            :to-be 10)
    (expect (gap-b-sexp (concatenate 'string "(" (string #\") "abc")) :to-be 4))
  (it "skips line comments and both block comment pairs"
    (expect (gap-b-sexp (format nil "(a ; )~% b)")) :to-be 9)
    (expect (gap-b-sexp (concatenate 'string "(a #| ) |# b)") 0 '("#|" "|#"))
            :to-be 12)
    (expect (gap-b-sexp (concatenate 'string "(a /* ) */ b)") 0 '("/*" "*/"))
            :to-be 12))
  (it "returns the last byte for an unclosed form and starts at START"
    (expect (gap-b-sexp "(a b") :to-be 3)
    (expect (gap-b-sexp "xx(a" 2) :to-be 3)
    (expect (gap-b-sexp "text" 2) :to-be 2)))

(describe "coverage gap b python triple-string lines"
  (it "ignores plain code, single-quoted strings, comments, and empty lines"
    (expect (coerce (python-triple-string-lines
                     (gap-b-lines "x" "\"a\"" "'b'" "" "# \"\"\"" "x\"" "\"\"x"))
                    'list)
            :to-equal '(nil nil nil nil nil nil nil)))
  (it "continues inside a triple-quoted block through escapes and single quotes"
    (expect (coerce (python-triple-string-lines
                     (gap-b-lines "\"\"\"open" "inside" "tail\"\"\"" "after"))
                    'list)
            :to-equal '(nil t t nil))
    (expect (coerce (python-triple-string-lines
                     (gap-b-lines "\"\"\"start" "body \\ slash" "a\"b" "single'q"
                                  "end\"\"\"" "after"))
                    'list)
            :to-equal '(nil t t t t nil))
    (expect (coerce (python-triple-string-lines (gap-b-lines "s = 'a\\b'"))
                    'list)
            :to-equal '(nil)))
  (it "toggles on single-quote triple strings and closing mid-line"
    (expect (coerce (python-triple-string-lines
                     (gap-b-lines "'''x" "in" "y''' z" "later"))
                    'list)
            :to-equal '(nil t t nil)))
  (it "starts a triple string after two quotes and ordinary code"
    (expect (coerce (python-triple-string-lines
                     (gap-b-lines "\"\"x" "\"\"\"a" "b\"\"\"" "c"))
                    'list)
            :to-equal '(nil nil t nil))))

(describe "coverage gap b indent end with python triple strings"
  (it "continues a python block through a triple-string body at column zero"
    (let ((source
            (format nil "def f():~%    x = \"\"\"~%dedented~%\"\"\"~%    return 1~%~%def g():~%    pass~%")))
      (expect (aitools.text.domain:%indent-end-line (string-bytes source) 1 0)
              :to-be 5)))
  (it "uses an explicitly bound indent string table"
    (let* ((source (format nil "def f():~%  child~%dedented~%  more~%"))
           (aitools.text.domain:*indent-string-lines* (vector nil nil t nil nil)))
      (expect (aitools.text.domain:%indent-end-line (string-bytes source) 1 0)
              :to-be 4)))
  (it "ends an indented block at end of input"
    (let ((source (format nil "def f():~%    return 1~%")))
      (expect (aitools.text.domain:%indent-end-line (string-bytes source) 1 0)
              :to-be 2))))

(describe "coverage gap b lisp scanner"
  (it "skips emacs-lisp modifier character literals"
    (expect (lisp-balance-diagnostics
             (gap-b-lines (format nil "(list ?~C~C-x)" #\\ #\C))
             :emacs-lisp)
            :to-be nil)
    (expect (lisp-balance-diagnostics
             (gap-b-lines (format nil "(list ?~C~C)" #\\ #\C))
             :emacs-lisp)
            :to-be nil)
    (expect (lisp-balance-diagnostics
             (gap-b-lines (format nil "(list ?~C~C-()" #\\ #\C))
             :emacs-lisp)
            :to-be nil))
  (it "walks lines with the default start line and emits both delimiters"
    (let ((emitted nil))
      (expect (scan-lisp-delimiters
               (gap-b-lines "(a)")
               :common-lisp
               (lambda (kind char line column)
                 (declare (ignore char line column))
                 (push kind emitted)
                 nil))
              :to-be nil)
      (expect (nreverse emitted) :to-equal '(:open :close))))
  (it "caps diagnostics with the default limit"
    (let ((problems (lisp-balance-diagnostics
                     (gap-b-lines (make-string 21 :initial-element #\)))
                     :common-lisp)))
      (expect (length problems) :to-be 20))))

(defun gap-b-descriptor-closed-p (fd)
  (handler-case (progn (sb-posix:fcntl fd sb-posix:f-getfd) nil)
    (sb-posix:syscall-error () t)))

(defmacro with-unlocked-packages ((&rest packages) &body body)
  `(unwind-protect
       (progn
         (dolist (package (list ,@packages))
           (sb-ext:unlock-package package))
         ,@body)
     (dolist (package (list ,@packages))
       (sb-ext:lock-package package))))

(describe "coverage gap b stdin cleanup"
  (it "closes the duplicated descriptor when stream construction fails"
    (with-unlocked-packages ("SB-SYS")
      (let (captured)
        (cl-weave:with-mocked-functions
            (((symbol-function 'sb-sys:make-fd-stream)
              (lambda (fd &rest arguments)
                (declare (ignore arguments))
                (setf captured fd)
                (error "mock stream failure"))))
          (multiple-value-bind (kind message)
              (aitools.text.infrastructure:read-stdin-octets 4)
            (expect kind :to-be :failure)
            (expect message :to-contain "mock stream failure")))
        (expect captured :to-be-truthy)
        (expect (gap-b-descriptor-closed-p captured) :to-be t))))
  (it "closes the duplicated stream after reading octets"
    (with-unlocked-packages ("SB-SYS")
      (let ((saved (sb-posix:dup 0))
            (captured nil)
            (original (symbol-function 'sb-sys:make-fd-stream)))
        (unwind-protect
             (multiple-value-bind (read write) (sb-posix:pipe)
               (unwind-protect
                    (progn
                      (sb-posix:dup2 read 0)
                      (sb-posix:close read)
                      (let ((payload (string-bytes "abc")))
                        (sb-sys:with-pinned-objects (payload)
                          (sb-posix:write write (sb-sys:vector-sap payload) 3)))
                      (sb-posix:close write)
                      (setf write nil)
                      (cl-weave:with-mocked-functions
                          (((symbol-function 'sb-sys:make-fd-stream)
                            (lambda (fd &rest arguments)
                              (setf captured fd)
                              (apply original fd arguments))))
                        (multiple-value-bind (kind octets)
                            (aitools.text.infrastructure:read-stdin-octets 10)
                          (expect kind :to-be :octets)
                          (expect (sb-ext:octets-to-string octets) :to-equal "abc"))))
                 (when write (sb-posix:close write))))
          (sb-posix:dup2 saved 0)
          (sb-posix:close saved))
        (expect captured :to-be-truthy)
        (expect (gap-b-descriptor-closed-p captured) :to-be t)))))

(describe "coverage gap b indent string table shorter than the text"
  (it "handles a string-line table that ends before the document"
    (let* ((source (format nil "def f():~%  child~%  more~%"))
           (aitools.text.domain:*indent-string-lines* (vector nil)))
      (expect (aitools.text.domain:%indent-end-line (string-bytes source) 1 0)
              :to-be 3))))
