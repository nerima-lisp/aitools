(in-package #:aitools.search.test)

(describe "aitools.search.application Markdown fence boundaries"
  (describe "matching closing fences"
    (it-property "keeps headings hidden after non-matching closing fences"
        ((suffix (cl-weave:gen-string :min-length 0 :max-length 12 :alphabet "abc")))
      (let ((title (concatenate (quote string) "visible" suffix)))
        (expect (outline-of "/w/a.md"
                            (lines "# title" "````" "```` not a close" "```" "~~~" "# hidden" "````  "
                                   (format nil "## ~A" title)))
                :to-equal (list (list 1 8 "heading" "title") (list 8 8 "heading" title)))))
    (it-property "accepts a trailing tab on a closing fence"
        ((suffix (cl-weave:gen-string :min-length 0 :max-length 12 :alphabet "abc")))
      (let ((title (concatenate (quote string) "visible" suffix)))
        (expect (outline-of "/w/a.md"
                            (lines "# title" "```" "# hidden" (format nil "```~C" #\Tab) (format nil "## ~A" title)))
                :to-equal (list (list 1 5 "heading" "title") (list 5 5 "heading" title))))))

  (describe "fence info strings with backticks"
    (it-property "rejects a backtick in a backtick fence info string"
        ((suffix (cl-weave:gen-string :min-length 0 :max-length 12 :alphabet "abc")))
      (let ((title (concatenate (quote string) "visible" suffix)))
        (expect (outline-of "/w/a.md" (lines "```lang`name" (format nil "# ~A" title)))
                :to-equal (list (list 2 2 "heading" title)))))
    (it-property "allows a backtick in a tilde fence info string"
        ((suffix (cl-weave:gen-string :min-length 0 :max-length 12 :alphabet "abc")))
      (let ((title (concatenate (quote string) "visible" suffix)))
        (expect (outline-of "/w/a.md" (lines "~~~lang`name" "# hidden" "~~~" (format nil "# ~A" title)))
                :to-equal (list (list 4 4 "heading" title))))))

  (describe "tab-indented fences"
    (it-property "rejects a tab-indented opener"
        ((suffix (cl-weave:gen-string :min-length 0 :max-length 12 :alphabet "abc")))
      (let ((title (concatenate (quote string) "visible after tab-indented opener" suffix)))
        (expect (outline-of "/w/a.md" (lines (format nil "~C```" #\Tab) (format nil "# ~A" title)))
                :to-equal (list (list 2 2 "heading" title)))))
    (it-property "rejects a tab-indented closer"
        ((suffix (cl-weave:gen-string :min-length 0 :max-length 12 :alphabet "abc")))
      (let ((title (concatenate (quote string) "visible" suffix)))
        (expect (outline-of "/w/a.md" (lines "```" (format nil "~C```" #\Tab) "# hidden" "```" (format nil "# ~A" title)))
                :to-equal (list (list 5 5 "heading" title)))))))
