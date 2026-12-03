(in-package #:aitools.search.test)

(describe "aitools.search.application search/k output modes"
  (let ((files (list (list "/w/a.txt" (format nil "id=12 name=ab~%none~%id=7~%"))
                     (list "/w/b.txt" (format nil "nothing~%")))))
    (it-property "matches: returns each match with col, groups, named, and null for an unmatched group"
        ((first-number (gen-integer :min 0 :max 999))
         (second-number (gen-integer :min 0 :max 999)))
      (let ((first-text (format nil "~D" first-number))
            (second-text (format nil "~D" second-number)))
        (multiple-value-bind (kind fields)
            (search-in (list (list "/w/a.txt" (format nil "~Cx id=~A~%id=~A q~%" (code-char #x3042) first-text second-text)))
                       :patterns (list "id=(?<num>[0-9]+)( q)?") :output :matches)
          (expect kind :to-be :ok)
          (let ((matches (field fields "matches")))
            (expect (length matches) :to-be 2)
            (expect (jfield (first matches) "col") :to-be 4)
            (expect (jfield (first matches) "text") :to-equal (concatenate 'string "id=" first-text))
            (expect (first (jfield (first matches) "groups")) :to-equal first-text)
            (expect (second (jfield (first matches) "groups")) :to-be json-kit:+json-null+)
            (expect (json-alist-value (jfield (first matches) "named") "num") :to-equal first-text)
            (expect (jfield (second matches) "groups") :to-equal (list second-text " q"))
            (expect (jfield (first matches) "pattern_index") :to-be nil)))))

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
      (let* ((generated-files (list (list "/w/a.txt" "id=12")
                                    (list "/w/b.txt" "nothing"))))
        (expect (field (nth-value 1 (search-in generated-files :patterns (list "id=") :output :files)) "paths")
                :to-equal (list "a.txt"))
        (expect (field (nth-value 1 (search-in generated-files :patterns (list "id=") :output :files-without-match)) "paths")
                :to-equal (list "b.txt"))))

    (it "--invert selects the lines without a match"
      (let* ((generated-files (list (list "/w/a.txt" "id=12
none
id=7
")
                                    (list "/w/b.txt" "nothing"))))
        (multiple-value-bind (kind fields)
            (search-in generated-files :patterns (list "id=") :invert t :context 0)
          (expect kind :to-be :ok)
          (expect (mapcar (lambda (block) (jfield block "lines")) (field fields "blocks"))
                  :to-equal (list (list "none") (list "nothing"))))))

    (it "rejects --output matches with --invert"
      (expect (getf (nth-value 1 (search-in files :patterns '("id=") :invert t :output :matches)) :code)
              :to-equal "argument.invalid"))

    (it "--multiline matches across lines"
      (multiple-value-bind (kind fields)
          (search-in (list (list "/w/a.txt" "id=12 name=ab
none
id=7
")) :patterns (list "none\\nid") :multiline t :context 0)
        (expect kind :to-be :ok)
        (let ((block (first (field fields "blocks"))))
          (expect block :to-be-truthy)
          (when block
            (expect (jfield block "match_lines") :to-equal (list 2 3))
            (expect (jfield block "lines") :to-equal (list "none" "id=7"))))))

    (it "--line-regexp matches whole lines for every digit"
      (loop for digit from 0 to 9 do
        (let* ((pattern (format nil "id=~D" digit))
               (generated-files (list (list "/w/a.txt" (format nil "~A2~%~A~%" pattern pattern)))))
          (expect (field (nth-value 1 (search-in generated-files :patterns (list pattern) :line-regexp t)) "total_matches") :to-be 1)
          (expect (field (nth-value 1 (search-in generated-files :patterns (list (subseq pattern 0 (1- (length pattern)))) :line-regexp t)) "total_matches") :to-be 0))))

    (it "repeated --pattern selects lines matching any, with pattern_index on matches"
      (multiple-value-bind (kind fields)
          (search-in (list (list "/w/a.txt" "id=12 name
none
id=7
"))
                     :patterns (list "name" "none") :output :matches)
        (expect kind :to-be :ok)
        (expect (mapcar (lambda (match) (list (jfield match "line") (jfield match "pattern_index") (jfield match "text")))
                        (field fields "matches"))
                :to-equal (list (list 1 0 "name") (list 2 1 "none")))))))
