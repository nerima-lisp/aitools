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

  (it "resolves every registered name in lower and upper case"
    (dolist (name (language-names))
      (dolist (variant (list (string-downcase name) (string-upcase name)))
        (expect (language-name (find-language variant)) :to-equal name))))

  (it-each (("src/a.lisp" "common-lisp") ("src/漢.lisp" "common-lisp")
            ("src/a.RS" "rust") ("src/漢.RS" "rust"))
      "maps the nested path ~A"
      (path expected)
    (expect (language-name (language-for-path path)) :to-equal expected))

  (it "maps exact dotfile names and rejects unsupported and empty paths"
    (dolist (case '(("home/.emacs" "emacs-lisp")
                    ("home/.bashrc" "shell")
                    ("bundle.tar.gz" nil) ("Makefile" nil) (".hidden" nil) ("" nil)))
      (let ((language (language-for-path (first case))))
        (expect (and language (language-name language)) :to-equal (second case)))))

  (it-each (("Python ASCII" "Python" "src/a.PY" "src/a.lisp")
            ("Python Unicode" "Python" "src/漢.PY" "src/漢.lisp")
            ("Common Lisp ASCII" "common-lisp" "src/a.cl" "src/a.py")
            ("Common Lisp Unicode" "common-lisp" "src/漢.cl" "src/漢.py"))
      "builds a path predicate for ~A"
      (description name matching-path other-path)
    (declare (ignore description))
    (let ((predicate (language-path-predicate name)))
      (expect (funcall predicate matching-path) :to-be-truthy)
      (expect (funcall predicate other-path) :to-be nil)))

  (it "builds an exact-filename predicate and rejects unknown languages"
    (let ((predicate (language-path-predicate "Emacs-Lisp")))
      (expect (funcall predicate "home/.emacs") :to-be-truthy)
      (expect (funcall predicate "home/.bashrc") :to-be nil))
    (expect (language-path-predicate "cobol") :to-be nil)))

(describe "aitools.text.domain language constructor guards"
  (it "rejects an invalid language extent"
    (let ((invalid-extent (read-from-string ":bad")))
      (signals type-error
        (aitools.text.domain::make-language :extent invalid-extent)))))
