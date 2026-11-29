(in-package #:cl-user)

(defpackage #:aitools.md.test
            (:use #:cl)
            (:shadowing-import-from #:cl-weave #:describe)
            (:import-from #:cl-weave #:it #:expect))

(in-package #:aitools.md.test)

(defparameter *md-utf8-width-alphabet*
  (coerce (append (coerce "abc 09 é漢🚀" 'list)
                  (mapcar #'code-char '(#x7f #x80 #x7ff #x800 #xffff #x10000 #x10ffff)))
          'string)
  "Text characters covering ASCII plus both ends of each UTF-8 width class.")

(defparameter *md-text-alphabet*
  "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789日本"
  "ASCII letters and digits plus two non-ASCII characters.")

(defun md-title-generator ()
  "Titles of one to four non-empty words joined by single spaces: no leading,
trailing or consecutive spaces."
  (cl-weave:gen-map (lambda (words) (format nil "~{~A~^ ~}" words))
                    (cl-weave:gen-list
                     (cl-weave:gen-string :min-length 1 :max-length 8 :alphabet "abcXYZ019日本é")
                     :min-length 1 :max-length 4)))
