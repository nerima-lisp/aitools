(in-package #:aitools.similarity.test)
(describe "similarity extraction boundaries"
  (it "keeps sentence locations and break markers in Markdown"
    (let* ((text (format nil "# Title~%~%Alpha beta `hidden` gamma delta.~%Second sentence has four words.~%"))
           (units (aitools.similarity.domain:extract-markdown-units "a.md" text :sentence 2)))
      (expect (length units) :to-equal 2)
      (expect (cl-text-similarity-kit:unit-location (first units)) :to-equal (list "a.md" 3 3))
      (expect (cl-text-similarity-kit:unit-location (second units)) :to-equal (list "a.md" 4 4))
      (expect (cl-text-similarity-kit:unit-tokens (first units)) :to-equal (list "alpha" "beta" :break "gamma" "delta"))))
  (it "drops units below the minimum word count"
    (dolist (minimum (list 2 3))
      (let ((text (format nil "# Heading~%~%one~%~%one two~%")))
        (expect (length (aitools.similarity.domain:extract-markdown-units "a.md" text :paragraph minimum))
                :to-equal (if (= minimum 2) 1 0))
        (expect (length (aitools.similarity.domain:extract-phrase-units "a.md" text t minimum))
                :to-equal (if (= minimum 2) 1 0))
        (expect (length (aitools.similarity.domain:extract-units "a.txt" (format nil "one~%~%one two") :paragraph minimum))
                :to-equal (if (= minimum 2) 1 0))))))

(describe "similarity units"
  (it "splits soft line breaks and retains source lines"
    (let* ((text (format nil "First sentence has enough words.~%Second sentence contains several different words."))
           (units (aitools.similarity.domain:extract-units "a.txt" text :sentence 2)))
      (expect (length units) :to-equal 2)
      (expect (cl-text-similarity-kit:unit-location (first units)) :to-equal '("a.txt" 1 1))
      (expect (cl-text-similarity-kit:unit-location (second units)) :to-equal '("a.txt" 2 2))))
  (it "omits code blocks and inserts breaks for code spans and links"
    (let* ((text (format nil "# Heading~%~%Alpha beta `secret` gamma [hidden](x) delta.~%~%```~%code block text~%```~%"))
           (units (aitools.similarity.domain:extract-markdown-units "a.md" text :paragraph 1))
           (tokens (cl-text-similarity-kit:unit-tokens (first units))))
      (expect (length units) :to-equal 1)
      (expect tokens :to-equal '("alpha" "beta" :break "gamma" :break "delta"))))
  (it "includes child sections in their parent until the next peer"
    (let* ((text (format nil "# One~%~%Alpha text here.~%~%## Child~%~%Beta text here.~%~%# Two~%~%Gamma text here.~%"))
           (units (aitools.similarity.domain:extract-markdown-units "a.md" text :section 1)))
      (expect (length units) :to-equal 3)
      (expect (member "beta" (remove :break (cl-text-similarity-kit:unit-tokens (first units))) :test (function string=)) :to-be-truthy)
      (expect (member "gamma" (remove :break (cl-text-similarity-kit:unit-tokens (first units))) :test #'string=) :to-be nil))))

(describe "plain text line indexing"
  (it "builds one line table per extraction and retains every source line"
    (let ((*trace-output* (make-string-output-stream))
          (text (with-output-to-string (out)
                  (dotimes (index 24) (format out "word~D~%~%" index)))))
      (unwind-protect
           (progn
             (trace aitools.similarity.domain::%line-starts)
             (dolist (kind '(:sentence :paragraph :phrase))
               (let* ((units (if (eq kind :phrase)
                                 (aitools.similarity.domain:extract-phrase-units "a.txt" text nil 1)
                                 (aitools.similarity.domain:extract-units "a.txt" text kind 1)))
                      (trace (get-output-stream-string *trace-output*))
                      (first (search "0: (" trace)))
                 (expect first :to-be-truthy)
                 (expect (search "0: (" trace :start2 (1+ first)) :to-be nil)
                 (expect (length units) :to-equal 24)
                 (loop for unit in units for index from 0
                       do (expect (second (cl-text-similarity-kit:unit-location unit))
                                  :to-equal (1+ (* 2 index)))))))
        (untrace aitools.similarity.domain::%line-starts)))))
