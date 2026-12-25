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

(describe "similarity Markdown front matter" (flet ((front-matter-p (operation body marked) (equal (funcall operation body) (funcall operation marked)))) (aitools.test.support:with-reached-classes ((reach :empty :boundary :multibyte :crlf))
    (cl-weave:it-property "keeps metadata out of generated body units"
        ((word (cl-weave:gen-one-of (cl-weave:gen-member (list "a" "abcdeabcdeab" "日本"))
                                    (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "abcde")))
         (ending (cl-weave:gen-member (list (string #\Newline) (format nil "~C~%" #\Return))))
         (has-body (cl-weave:gen-member (list t nil))))
      (let* ((body (if has-body (format nil "alpha ~A omega~A" word ending) ""))
             (marked (format nil "---~Atitle: secretword ~A~A~Aauthor: hiddenword~A---~A~A~A"
                             ending word ending ending ending ending ending body)))
        (reach (aitools.test.support:text-classes (concatenate 'string word ending)))
        (unless has-body (reach '(:empty)))
        (when (member (length word) '(1 12)) (reach '(:boundary)))
        (flet ((tokens (text)
                 (mapcar #'cl-text-similarity-kit:unit-tokens
                         (aitools.similarity.domain:extract-markdown-units "a.md" text :paragraph 1)))
               (broken-no-front-matter (text)
                 (loop for (level start end pieces) in
                       (aitools.similarity.domain::%markdown-blocks
                        (cl-markdown-kit:parse-string text :gfm t :front-matter nil))
                       for unit = (and (null level)
                                       (aitools.similarity.domain::%pieces-unit "a.md" pieces start end 1))
                       when unit collect (cl-text-similarity-kit:unit-tokens unit))))
          (expect (tokens marked) :to-equal (tokens body))
          (when has-body
            (expect (equal (broken-no-front-matter marked) (broken-no-front-matter body)) :to-be-falsy)
            (expect (front-matter-p (function tokens) body marked) :to-be-truthy)
            (let ((broken (lambda (text) (append (tokens text) (when (search "title:" text) (tokens (subseq text (search "title:" text))))))))
              (expect (front-matter-p broken body marked) :to-be-falsy)))))))))
