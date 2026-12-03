(in-package #:aitools.search.test)

(describe "aitools.search.application search/k output modes"
  (it "matches: returns each match with col, groups, named, and null for an unmatched group"
    (multiple-value-bind (kind fields)
        (search-in (list (list "/w/a.txt" (format nil "~Cx id=12~%id=7 q~%" (code-char #x3042))))
                   :patterns (list "id=(?<num>[0-9]+)( q)?") :output :matches)
      (expect kind :to-be :ok)
      (let ((matches (field fields "matches")))
        (expect (length matches) :to-be 2)
        (expect (jfield (first matches) "col") :to-be 4)
        (expect (jfield (first matches) "text") :to-equal "id=12")
        (expect (first (jfield (first matches) "groups")) :to-equal "12")
        (expect (second (jfield (first matches) "groups")) :to-be json-kit:+json-null+)
        (expect (json-alist-value (jfield (first matches) "named") "num") :to-equal "12")
        (expect (jfield (second matches) "groups") :to-equal (list "7" " q"))
        (expect (jfield (first matches) "pattern_index") :to-be nil))))

  (it-property "matches: --limit bounds matches, not lines"
      ((limit (gen-integer :min 1 :max 30))
       (extra (gen-integer :min 1 :max 30)))
    (let* ((count (+ limit extra))
           (content (with-output-to-string (out)
                      (loop repeat count do (write-string "a " out)))))
      (multiple-value-bind (kind fields)
          (search-in (list (list "/w/a.txt" content))
                     :patterns (list "a") :output :matches :limit limit)
        (expect kind :to-be :partial)
        (expect (length (field fields "matches")) :to-be limit)
        (expect (field fields "total_matches") :to-be count))))

  (it-property "count: per-file selected lines"
      ((count (gen-integer :min 1 :max 30)))
    (let ((generated-files (list (list "/w/a.txt" (concatenate 'string (numbered-lines count :prefix "id=") "none"))
                                 (list "/w/b.txt" "nothing"))))
      (multiple-value-bind (kind fields)
          (search-in generated-files :patterns (list "id=") :output :count)
        (expect kind :to-be :ok)
        (expect (mapcar (lambda (entry) (list (jfield entry "path") (jfield entry "count")))
                        (field fields "counts"))
                :to-equal (list (list "a.txt" count)))
        (expect (field fields "total") :to-be 1))))

  (it "files and files-without-match: paths with and without a selected line"
    (let ((generated-files (list (list "/w/a.txt" "id=12")
                                  (list "/w/b.txt" "nothing")))) (expect (field (nth-value 1 (search-in generated-files :patterns (list "id=") :output :files)) "paths")
              :to-equal (list "a.txt"))
      (expect (field (nth-value 1 (search-in generated-files :patterns (list "id=") :output :files-without-match)) "paths")
              :to-equal (list "b.txt"))))

  (it "--invert selects the lines without a match"
    (let ((generated-files (list (list "/w/a.txt" (format nil "id=12~%none~%id=7~%"))
                                  (list "/w/b.txt" "nothing")))) (multiple-value-bind (kind fields)
          (search-in generated-files :patterns (list "id=") :invert t :context 0)
        (expect kind :to-be :ok)
        (expect (mapcar (lambda (block) (jfield block "lines")) (field fields "blocks"))
                :to-equal (list (list "none") (list "nothing"))))))

  (it "rejects --output matches with --invert"
    (expect (getf (nth-value 1
                             (search-in (list (list "/w/a.txt" (format nil "id=12 name=ab~%none~%id=7~%"))
                                              (list "/w/b.txt" (format nil "nothing~%")))
                                        :patterns '("id=") :invert t :output :matches))
                  :code)
            :to-equal "argument.invalid"))

  (it "--multiline matches across lines"
    (multiple-value-bind (kind fields)
        (search-in (list (list "/w/a.txt" (format nil "id=12 name=ab~%none~%id=7~%"))) :patterns (list "none\\nid") :multiline t :context 0)
      (expect kind :to-be :ok)
      (let ((block (first (field fields "blocks"))))
        (expect block :to-be-truthy)
        (expect (jfield block "match_lines") :to-equal (list 2 3))
        (expect (jfield block "lines") :to-equal (list "none" "id=7")))))

  (it "--line-regexp matches whole lines"
    (let ((files (list (list "/w/a.txt" (format nil "id=72~%id=7~%")))))
      (expect (field (nth-value 1 (search-in files :patterns (list "id=7") :line-regexp t)) "total_matches") :to-be 1)
      (expect (field (nth-value 1 (search-in files :patterns (list "id=") :line-regexp t)) "total_matches") :to-be 0)))

  (it "repeated --pattern selects lines matching any, with pattern_index on matches"
    (multiple-value-bind (kind fields)
        (search-in (list (list "/w/a.txt" (format nil "id=12 name~%none~%id=7~%")))
                   :patterns (list "name" "none") :output :matches)
      (expect kind :to-be :ok)
      (expect (mapcar (lambda (match) (list (jfield match "line") (jfield match "pattern_index") (jfield match "text")))
                      (field fields "matches"))
              :to-equal (list (list 1 0 "name") (list 2 1 "none"))))))
