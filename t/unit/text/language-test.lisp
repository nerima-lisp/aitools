(in-package #:aitools.text.test)

(describe "aitools.text.domain language lookup"
  (it "returns a unique list of names that all resolve"
    (let ((names (language-names)))
      (expect names :to-be-truthy)
      (expect (length (remove-duplicates (copy-list names) :test #'string=))
              :to-be (length names))
      (expect (every (lambda (name)
                       (let ((language (find-language name)))
                         (and language (string= name (language-name language)))))
                     names)
              :to-be t)))

  (it "accepts every capitalization of the named languages and rejects unknown names"
    (dolist (name (list "common-lisp" "rust"))
      (loop for mask below (ash 1 (length name))
            for varied = (copy-seq name)
            do (loop for i below (length name)
                     when (logbitp i mask)
                       do (setf (char varied i) (char-upcase (char varied i))))
               (expect (language-name (find-language varied)) :to-equal name)))
    (dolist (name (list "" "cobol" "common-lisp " "rus" "common_lisp" "rustt"))
      (expect (find-language name) :to-be nil)))

  (it-property "resolves generated names exactly when they are registered"
    ((name (cl-weave:gen-string :min-length 0 :max-length 20
                                :alphabet "abcdefghijklmnopqrstuvwxyz-")))
    (let ((canonical (find name (language-names) :test (function string-equal)))
          (language (find-language name)))
      (expect (and language (language-name language)) :to-equal canonical)))

  (it-property "maps generated nested paths with supported extensions"
    ((stem (cl-weave:gen-string :min-length 1 :max-length 30 :alphabet "abxyz漢"))
     (mapping (cl-weave:gen-member (quote (("lisp" "common-lisp") ("RS" "rust"))))))
    (let ((path (format nil "src/~A.~A" stem (first mapping))))
      (expect (language-name (language-for-path path)) :to-equal (second mapping))))

  (it "maps exact dotfile names and rejects unsupported and empty paths"
    (dolist (case (quote (("home/.emacs" "emacs-lisp")
                          ("home/.bashrc" "shell")
                          ("bundle.tar.gz" nil) ("Makefile" nil) (".hidden" nil) ("" nil))))
      (let ((language (language-for-path (first case))))
        (expect (and language (language-name language)) :to-equal (second case)))))

  (it-property "builds language predicates for generated paths"
    ((stem (cl-weave:gen-string :min-length 1 :max-length 30 :alphabet "abxy漢"))
     (mapping (cl-weave:gen-member (quote (("Python" "PY" "lisp")
                                           ("common-lisp" "cl" "py"))))))
    (let ((predicate (language-path-predicate (first mapping))))
      (expect (funcall predicate (format nil "src/~A.~A" stem (second mapping))) :to-be-truthy)
      (expect (funcall predicate (format nil "src/~A.~A" stem (third mapping))) :to-be nil)))

  (it "builds an exact-filename predicate and rejects unknown languages"
    (let ((predicate (language-path-predicate "Emacs-Lisp")))
      (expect (funcall predicate "home/.emacs") :to-be-truthy)
      (expect (funcall predicate "home/.bashrc") :to-be nil))
    (dolist (case (quote (("Python" "a.PY" "a.lisp")
                          ("common-lisp" "a.cl" "a.py")
                          ("Emacs-Lisp" "home/.emacs" "home/.bashrc"))))
      (let ((predicate (language-path-predicate (first case))))
        (dolist (path (rest case))
          (expect (typep (funcall predicate path) (quote boolean)) :to-be t))))
    (expect (language-path-predicate "cobol") :to-be nil)))

(describe "aitools.text.domain language constructor guards"
  (it "rejects an invalid language extent"
    (let ((invalid-extent (read-from-string ":bad")))
      (signals type-error
        (aitools.text.domain::make-language :extent invalid-extent)))))
