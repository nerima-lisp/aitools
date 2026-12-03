(in-package #:aitools.search.test)

(describe "aitools.search.application Markdown fence boundaries"
  (describe "matching closing fences"
    (it "keeps headings hidden after non-matching closing fences"
      (expect (outline-of "/w/a.md"
                            (lines "# title" "````" "```` not a close" "```" "~~~" "# hidden" "````  "
                                   "## visible"))
                :to-equal (list (list 1 8 "heading" "title") (list 8 8 "heading" "visible"))))
    (it "accepts a trailing tab on a closing fence"
      (expect (outline-of "/w/a.md"
                            (lines "# title" "```" "# hidden" "```	" "## visible"))
                :to-equal (list (list 1 5 "heading" "title") (list 5 5 "heading" "visible")))))

  (describe "fence info strings with backticks"
    (it "rejects a backtick in a backtick fence info string"
      (expect (outline-of "/w/a.md" (lines "```lang`name" "# visible"))
                :to-equal (list (list 2 2 "heading" "visible"))))
    (it "allows a backtick in a tilde fence info string"
      (expect (outline-of "/w/a.md" (lines "~~~lang`name" "# hidden" "~~~" "# visible"))
                :to-equal (list (list 4 4 "heading" "visible")))))

  (describe "tab-indented fences"
    (it "rejects a tab-indented opener"
      (expect (outline-of "/w/a.md" (lines "	```" "# visible after tab-indented opener"))
                :to-equal (list (list 2 2 "heading" "visible after tab-indented opener"))))
    (it "rejects a tab-indented closer"
      (expect (outline-of "/w/a.md" (lines "```" "	```" "# hidden" "```" "# visible"))
                :to-equal (list (list 5 5 "heading" "visible"))))))
