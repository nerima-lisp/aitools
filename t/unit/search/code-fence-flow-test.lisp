(in-package #:aitools.search.test)

(describe "aitools.search.application Markdown fence boundaries"
  (describe "matching closing fences"
    (it "keeps headings hidden after non-matching closing fences"
      (let ((title "visible"))
        (expect (outline-of "/w/a.md"
                            (lines "# title" "````" "```` not a close" "```" "~~~" "# hidden" "````  "
                                   (format nil "## ~A" title)))
                :to-equal (list (list 1 8 "heading" "title") (list 8 8 "heading" title)))))
    (it "accepts a trailing tab on a closing fence"
      (let ((title "visible"))
        (expect (outline-of "/w/a.md"
                            (lines "# title" "```" "# hidden" (format nil "```~C" #\Tab) (format nil "## ~A" title)))
                :to-equal (list (list 1 5 "heading" "title") (list 5 5 "heading" title))))))

  (describe "fence info strings with backticks"
    (it "rejects a backtick in a backtick fence info string"
      (let ((title "visible"))
        (expect (outline-of "/w/a.md" (lines "```lang`name" (format nil "# ~A" title)))
                :to-equal (list (list 2 2 "heading" title)))))
    (it "allows a backtick in a tilde fence info string"
      (let ((title "visible"))
        (expect (outline-of "/w/a.md" (lines "~~~lang`name" "# hidden" "~~~" (format nil "# ~A" title)))
                :to-equal (list (list 4 4 "heading" title))))))

  (describe "tab-indented fences"
    (it "rejects a tab-indented opener"
      (let ((title "visible after tab-indented opener"))
        (expect (outline-of "/w/a.md" (lines (format nil "~C```" #\Tab) (format nil "# ~A" title)))
                :to-equal (list (list 2 2 "heading" title)))))
    (it "rejects a tab-indented closer"
      (let ((title "visible"))
        (expect (outline-of "/w/a.md" (lines "```" (format nil "~C```" #\Tab) "# hidden" "```" (format nil "# ~A" title)))
                :to-equal (list (list 5 5 "heading" title)))))))
