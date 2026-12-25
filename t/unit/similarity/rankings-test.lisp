(in-package #:aitools.similarity.test)

(describe "similarity ranking candidate limit"
  (it "returns no rankings when each measure reaches the candidate limit"
    (let ((units (loop for path in '("a" "b" "c")
                       for word in '("delta" "epsilon" "zeta")
                       collect (cl-text-similarity-kit:make-unit
                                :group path :location (list path 1 1)
                                :text (format nil "alpha beta gamma ~A" word)
                                :tokens (list "alpha" "beta" "gamma" word))))
          (aitools.similarity.application::*similarity-candidate-cap* 1))
      (dolist (measure '(:content :trigram :char5 :bm25))
        (let ((aitools.similarity.application::*similarity-measures* (list measure)))
          (multiple-value-bind (rankings capped)
              (aitools.similarity.application::%rankings units 40)
            (expect rankings :to-be nil)
            (expect capped :to-be-truthy)))))))

(describe "similarity ranking lower scores"
  (it "keeps the higher-scored duplicate and sorts distinct scores"
    (let* ((units (loop for path in '("a" "a" "b" "c")
                        for line from 1
                        collect (cl-text-similarity-kit:make-unit
                                 :group path :location (list path line line) :text path)))
           (best (cl-text-similarity-kit::make-pair :first 0 :second 2 :score 0.8d0))
           (duplicate (cl-text-similarity-kit::make-pair :first 1 :second 2 :score 0.2d0))
           (other (cl-text-similarity-kit::make-pair :first 0 :second 3 :score 0.4d0))
           (search (function cl-text-similarity-kit:search-pairs))
           (aitools.similarity.application::*similarity-measures* '(:content)))
      (unwind-protect
           (dolist (pairs (list (list best duplicate other) (list other best duplicate)))
             (setf (symbol-function 'cl-text-similarity-kit:search-pairs)
                   (lambda (&rest arguments)
                     (declare (ignore arguments))
                     (values pairs nil)))
             (let ((items (cdr (first (aitools.similarity.application::%rankings units 10)))))
               (expect (mapcar #'fifth items) :to-equal '(0.8d0 0.4d0))
               (expect (mapcar #'fourth items) :to-equal '(1 2))))
        (setf (symbol-function 'cl-text-similarity-kit:search-pairs) search)))))

(describe "similarity pool rankings"
  (it "uses stable pair IDs, merges rankings, and removes judged pairs"
    (let* ((a (cl-text-similarity-kit:make-unit :group "a" :location '("a" 1 1)
                                                :text "alpha beta gamma delta" :tokens '("alpha" "beta" "gamma" "delta")))
           (b (cl-text-similarity-kit:make-unit :group "b" :location '("b" 1 1)
                                                :text "alpha beta gamma epsilon" :tokens '("alpha" "beta" "gamma" "epsilon")))
           (id (aitools.similarity.application::%pair-id a b))
           (rankings (aitools.similarity.application::%rankings (list a b) 40))
           (judged (make-hash-table :test #'equal))
           (pool (aitools.similarity.application::%pool rankings judged)))
      (expect id :to-equal (aitools.similarity.application::%pair-id b a))
      (expect (length rankings) :to-equal 4)
      (expect (length pool) :to-equal 1)
      (expect (first (first pool)) :to-equal id)
      (expect (length (fourth (first pool))) :to-equal 4)
      (setf (gethash id judged) t)
      (expect (length (aitools.similarity.application::%pool rankings judged)) :to-equal 0))))
(describe "similarity ranking duplicate scores" (it "keeps the best score for each pair and preserves rank order for ties" (let* ((a (cl-text-similarity-kit:make-unit :group "a" :location (list "a" 1 1) :text "alpha" :tokens (list "alpha"))) (duplicate (cl-text-similarity-kit:make-unit :group "a" :location (list "a" 2 2) :text "alpha" :tokens (list "alpha"))) (b (cl-text-similarity-kit:make-unit :group "b" :location (list "b" 1 1) :text "beta" :tokens (list "beta"))) (c (cl-text-similarity-kit:make-unit :group "c" :location (list "c" 1 1) :text "gamma" :tokens (list "gamma"))) (search (function cl-text-similarity-kit:search-pairs)) (aitools.similarity.application::*similarity-measures* (list :content))) (unwind-protect (progn (setf (symbol-function (quote cl-text-similarity-kit:search-pairs)) (lambda (&rest arguments) (declare (ignore arguments)) (values (list (cl-text-similarity-kit::make-pair :first 0 :second 2 :score 0.2d0) (cl-text-similarity-kit::make-pair :first 1 :second 2 :score 0.8d0) (cl-text-similarity-kit::make-pair :first 0 :second 3 :score 0.8d0)) nil))) (let ((items (cdr (first (aitools.similarity.application::%rankings (list a duplicate b c) 10))))) (expect (length items) :to-equal 2) (expect (first (first items)) :to-equal (aitools.similarity.application::%pair-id a b)) (expect (fifth (first items)) :to-equal 0.8d0) (expect (first (second items)) :to-equal (aitools.similarity.application::%pair-id a c)) (expect (mapcar (function fourth) items) :to-equal (list 1 2)))) (setf (symbol-function (quote cl-text-similarity-kit:search-pairs)) search)))))

(describe "similarity pair identity symmetry" (flet ((symmetric-p (operation first second) (equal (funcall operation first second) (funcall operation second first)))) (aitools.test.support:with-reached-classes ((reach :empty :boundary :multibyte :crlf))
    (cl-weave:it-property "similarity symmetry keeps the identity under both input orders"
      ((suffix (cl-weave:gen-integer :min 0 :max 100))
       (text (cl-weave:gen-member (list "" "a" "日本" (format nil "a~C~%b" #\Return)))))
      (let* ((a-path (format nil "a-~D" suffix))
             (b-path (format nil "b-~D" suffix))
             (a (cl-text-similarity-kit:make-unit :group a-path :location (list a-path 1 1)
                                                  :text text :tokens (list text)))
             (b (cl-text-similarity-kit:make-unit :group b-path :location (list b-path 1 1)
                                                  :text "beta" :tokens (list "beta"))))
        (reach (aitools.test.support:text-classes text))
        (when (= 1 (length text)) (reach '(:boundary)))
        (flet ((broken-unsorted-identity (first second) (aitools.kernel.domain:sha256-hex (aitools.text.domain:encode-utf8 (format nil "~A~C~A~C~A~C~A" (first (cl-text-similarity-kit:unit-location first)) #\Null (cl-text-similarity-kit:unit-text first) #\Null (first (cl-text-similarity-kit:unit-location second)) #\Null (cl-text-similarity-kit:unit-text second))))))
          (loop for (first second) in (list (list a b) (list b a))
                do (expect (symmetric-p (function aitools.similarity.application::%pair-id) first second) :to-be-truthy)
                   (expect (equal (broken-unsorted-identity first second) (broken-unsorted-identity second first)) :to-be-falsy)
                   (let ((broken (lambda (left right) (format nil "~A:~A" (aitools.similarity.application::%pair-id left right) (first (cl-text-similarity-kit:unit-location left))))))
                     (expect (symmetric-p broken first second) :to-be-falsy)))))))))

(describe "similarity pair identity input classes"
  (it "keeps the identity symmetric in every input class"
    (aitools.test.support:call-with-reached-classes
     '(:empty :multibyte :crlf)
     (lambda (reach)
       (dolist (text (list "" "日本" (format nil "a~C~%b" #\Return)))
         (flet ((unit (group text)
                  (cl-text-similarity-kit:make-unit :group group :location (list group 1 1)
                                                    :text text :tokens (list text))))
           (let ((a (unit "a" text)) (b (unit "b" "other")))
             (expect (aitools.similarity.application::%pair-id a b)
                     :to-equal (aitools.similarity.application::%pair-id b a))
             (expect (equal (aitools.similarity.application::%pair-id a b)
                            (aitools.similarity.application::%pair-id (unit "a" "changed") b))
                     :to-be-falsy)))
         (funcall reach (aitools.test.support:text-classes text)))))))
