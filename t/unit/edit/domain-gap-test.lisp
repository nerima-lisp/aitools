(in-package #:aitools.edit.test)

(describe "aitools.edit.domain similarity window gap coverage"
  (it "skips a candidate whose length bound cannot beat the full result set"
    (expect (similar-windows #("cat" "cab" "zzzzzzzzzz") '("cap") :limit 2)
            :to-equal '((1 . "cat") (2 . "cab"))))

  (it "keeps a later window when its length bound beats the worst result"
    (expect (similar-windows #("cat" "cab" "cap") '("cap") :limit 2)
            :to-equal '((3 . "cap") (1 . "cat")))))

(describe "aitools.edit.domain replacement template gap coverage"
  (it "refuses an empty group designator before a filter"
    (let ((condition (handler-case
                         (progn (parse-replacement-template "${:upper}") nil)
                       (edit-refusal (condition) condition))))
      (expect condition :to-be-truthy)
      (expect (edit-refusal-code condition) :to-equal "argument.invalid")
      (expect (edit-refusal-detail condition) :to-equal "empty replacement group"))))

(describe "aitools.edit.domain similarity window default gap coverage"
  (it "keeps at most three windows when the limit is omitted"
    (let ((windows (similar-windows #("xb" "xc" "xd" "xe") '("x"))))
      (expect (length windows) :to-be 3)
      (expect (mapcar #'car windows) :to-equal '(1 2 3)))))

(describe "aitools.edit.domain rendered bytes"
  (flet ((decoded (octets)
           (decode-text-document/k (apply #'octet-vector octets)
                                   :on-decoded #'identity
                                   :on-binary (lambda () (error "binary"))
                                   :on-invalid (lambda (offset) (error "invalid at ~D" offset))))
         (rendered (document)
           (coerce (render-document document) 'list))
         (replacer (pattern replacement &optional nth)
           (make-replacer (compile-search-pattern/k pattern :on-regex #'identity :on-invalid #'error)
                          (literal-replacement replacement)
                          :nth nth)))
    (it "keeps the BOM, every line ending, and the final newline when replacing"
      (loop for (input expected)
              in '((() ())
                   ((#xEF #xBB #xBF) (#xEF #xBB #xBF))
                   ((98) (98))
                   ((97 98) (#xC3 #xA9 98))
                   ((#xEF #xBB #xBF 97) (#xEF #xBB #xBF #xC3 #xA9))
                   ((97 10) (#xC3 #xA9 10))
                   ((10 10 97) (10 10 #xC3 #xA9))
                   ((97 13 98) (#xC3 #xA9 13 98))
                   ((97 13 10 98 10 97) (#xC3 #xA9 13 10 98 10 #xC3 #xA9))
                   ((#xEF #xBB #xBF 97 13 10 #xE6 #xBC #xA2 97 13 10)
                    (#xEF #xBB #xBF #xC3 #xA9 13 10 #xE6 #xBC #xA2 #xC3 #xA9 13 10)))
            for document = (decoded input)
            do (expect (rendered document) :to-equal input)
               (expect (rendered (replace-document document (replacer "a" "é") nil nil))
                       :to-equal expected)
               (expect (rendered document) :to-equal input)))

    (it "keeps characters and line endings in order across encoding blocks"
      (loop for length in '(65533 65534 65535 65536 65537 131072)
            for text = (format nil "~A漢~C~%é~%~%~A😀" (make-string length :initial-element #\a) #\Return
                               (make-string 70000 :initial-element #\é))
            do (expect (equalp (render-document (make-text-document text)) (bytes text)) :to-be t)
               (expect (equalp (render-document (make-text-document text :bom-p t))
                               (concatenate 'vector '(#xEF #xBB #xBF) (bytes text)))
                       :to-be t)))

    (it "joins the text around matches for longer, empty, and selected replacements"
      (flet ((replaced (text replacer &optional ranges multiline)
               (doc-string (replace-document (doc text) replacer ranges multiline))))
        (expect (replaced "xaayaz" (replacer "a" "bcd")) :to-equal "xbcdbcdybcdz")
        (expect (replaced "abab" (replacer "a" "")) :to-equal "bb")
        (expect (replaced "aa" (replacer "a" "")) :to-equal "")
        (expect (replaced "ab" (replacer "b*" "-")) :to-equal "-a-")
        (expect (replaced "xayaz" (replacer "a" "bc" 2)) :to-equal "xaybcz")
        (expect (replaced (format nil "a~%a~%a~%") (replacer "a" "bb") '((1 . 1) (3 . 3)) t)
                :to-equal (format nil "bb~%a~%bb~%"))
        (expect (replaced (format nil "a~%a~%a") (replacer "a" "bb") '((2 . 2)) t)
                :to-equal (format nil "a~%bb~%a")))
      (let ((document (doc (format nil "a~%b~%")))
            (before-range (replacer (format nil "(?<=\\Ka~%)b") "X")))
        (signals type-error (replace-document document before-range '((2 . 2)) t))))))
