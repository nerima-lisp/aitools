(in-package #:aitools.search.test)

(describe "aitools.search.domain definition extents"
  (it "skips character literals, strings, and comments when closing a Lisp form"
    (let ((name "f"))
      (expect (outline-of "/w/a.lisp" (lines (format nil "(defun ~A ()" name)
                          "  #\\( \"a\\\"(\" ; )" "  #| ) |# 1)" "(defun g ())"))
         :to-equal (list (list 1 3 "function" name) (list 4 4 "function" "g")))))

  (it "ends an unclosed Lisp form on the last line of the file"
    (let ((name "f"))
      (expect (outline-of "/w/a.lisp"
                        (lines "(defun g ())" (format nil "(defun ~A (" name) "  x"))
            :to-equal (list (list 1 1 "function" "g") (list 2 3 "function" name)))))

  (it "skips strings, escapes, and comments when closing a brace definition"
    (let ((name "f"))
      (expect (outline-of "/w/a.rs" (lines (format nil "fn ~A() {" name) "  let s = \"}\\\"\";"
                    "  // }" "  /* } */" "}" "fn b() {" "  let s = \"abc" "}"))
         :to-equal (list (list 1 5 "function" name) (list 6 8 "function" "b")))))

  (it "follows a brace after every number of blank lines up to ten"
    (loop for blanks from 0 to 10
          for content = (apply (function lines)
                               (append (list "fn c()") (make-list blanks :initial-element "")
                                       (list "  {" "}" "fn d()" "fn e() {}")))
          do (expect (outline-of "/w/a.rs" content)
                     :to-equal (list (list 1 (+ blanks 3) "function" "c")
                                     (list (+ blanks 4) (+ blanks 4) "function" "d")
                                     (list (+ blanks 5) (+ blanks 5) "function" "e")))))

  (it "ends a definition in an unclosed comment at the end of the file"
    (let ((name "f"))
      (expect (outline-of "/w/a.rs" (format nil "fn ~A() {~%/* never closed" name))
            :to-equal (list (list 1 2 "function" name)))))

  (it "closes the outermost brace and stops at an unclosed string"
    (let ((name "f"))
      (expect (outline-of "/w/a.rs" (format nil "fn ~A() { { } }~%fn g() { \"abc" name))
         :to-equal (list (list 1 1 "function" name) (list 2 2 "function" "g")))
 (expect (outline-of "/w/a.rs" (format nil "fn ~A() {~%  { }~%}~%" name))
         :to-equal (list (list 1 3 "function" name)))
 (expect (outline-of "/w/a.lisp" (format nil "(defun ~A () \"abc" name))
         :to-equal (list (list 1 1 "function" name)))))

  (it "ends a brace definition followed by up to twenty blank lines at its own line"
    (loop for blank-lines from 1 to 20
          do (expect (outline-of "/w/a.rs"
                                 (concatenate (quote string) "fn g()" (make-string blank-lines :initial-element #\Newline)))
                     :to-equal (quote ((1 1 "function" "g"))))))

  (it "leaves headings visible outside invalid Markdown fences"
    (let ((title "visible"))
      (let ((second (concatenate (quote string) "also " title)))
   (expect (outline-of "/w/a.md" (lines "``" (format nil "# ~A" title)
                                       "    ```" (format nil "# ~A" second)))
           :to-equal (list (list 2 3 "heading" title) (list 4 4 "heading" second))))))

  (it-property "finds the matching close of generated nested Lisp forms"
      ((depth (gen-integer :min 1 :max 20)))
    (let ((content (apply #'lines
                          (append (list "(defun probe ()")
                                  (loop repeat depth collect "  (list")
                                  (loop repeat depth collect "  )")
                                  (list "  )")))))
      (expect (outline-of "/w/probe.lisp" content)
              :to-equal (list (list 1 (+ 2 (* 2 depth)) "function" "probe")))))

  (it-property "hides headings between generated matching Markdown fences"
      ((opening-length (gen-integer :min 3 :max 12))
       (closing-extra (gen-integer :min 0 :max 12)))
    (let ((opening (make-string opening-length :initial-element #\`))
          (closing (make-string (+ opening-length closing-extra) :initial-element #\`)))
      (expect (outline-of "/w/a.md" (lines "# before" opening "# hidden" closing "# after"))
              :to-equal '((1 4 "heading" "before") (5 5 "heading" "after")))))

  (it "stops an unterminated JavaScript string at a newline"
    (let ((name "f"))
      (expect (outline-of "/w/a.js" (lines (format nil "function ~A() {" name)
                                      "  const close = '}';" "  return close;" "}" "function b() {}"))
         :to-equal (list (list 1 4 "function" name) (list 5 5 "function" "b")))
 (expect (outline-of "/w/a.js" (lines (format nil "function ~A() {" name)
                                      "  const close = 'unterminated" "  }" "function later() {}"))
         :to-equal (list (list 1 3 "function" name) (list 4 4 "function" "later")))))

  (it "skips JavaScript template literals"
    (let ((name "f"))
      (expect (outline-of "/w/a.js" (lines (format nil "function ~A() {" name)
                   "  const close = `}`;" "  return close;" "}" "function b() {}"))
         :to-equal (list (list 1 4 "function" name) (list 5 5 "function" "b")))
 (expect (outline-of "/w/a.js" (lines (format nil "function ~A() {" name)
                   "  const value = `$}`;" "}" "function b() {}"))
         :to-equal (list (list 1 3 "function" name) (list 4 4 "function" "b"))))))

  