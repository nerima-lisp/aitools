(in-package #:aitools.search.test)

(describe "aitools.search.application Markdown fence boundaries"
  (describe "matching closing fences"
    (it "keeps headings hidden after non-matching closing fences"
      (expect (outline-of "/w/a.md"
                          (lines "# title" "````" "```` not a close" "```" "~~~"
                                 "# hidden" "````  " "## visible"))
              :to-equal '((1 8 "heading" "title") (8 8 "heading" "visible"))))
    (it "accepts a trailing tab on a closing fence"
      (expect (outline-of "/w/a.md"
                          (lines "# title" "```" "# hidden" (format nil "```~C" #\Tab) "## visible"))
              :to-equal '((1 5 "heading" "title") (5 5 "heading" "visible")))))
  (describe "fence info strings with backticks"
    (it "rejects a backtick in a backtick fence info string"
      (expect (outline-of "/w/a.md" (lines "```lang`name" "# visible"))
              :to-equal '((2 2 "heading" "visible"))))
    (it "allows a backtick in a tilde fence info string"
      (expect (outline-of "/w/a.md" (lines "~~~lang`name" "# hidden" "~~~" "# visible"))
              :to-equal '((4 4 "heading" "visible")))))
  (describe "tab-indented fences"
    (it "rejects a tab-indented opener"
      (expect (outline-of "/w/a.md" (lines (format nil "~C```" #\Tab) "# visible after tab-indented opener"))
              :to-equal '((2 2 "heading" "visible after tab-indented opener"))))
    (it "rejects a tab-indented closer"
      (expect (outline-of "/w/a.md" (lines "```" (format nil "~C```" #\Tab) "# hidden" "```" "# visible"))
              :to-equal '((5 5 "heading" "visible"))))))
