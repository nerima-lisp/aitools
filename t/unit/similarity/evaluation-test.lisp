(in-package #:aitools.similarity.test)
(describe "consensus requires every rater"
  (it "omits IDs absent from any label file"
    (let ((first (make-hash-table :test (function equal)))
          (second (make-hash-table :test (function equal))))
      (setf (gethash "both" first) :d
            (gethash "both" second) :d
            (gethash "first-only" first) :d)
      (let ((consensus (aitools.similarity.application::%consensus (list first second))))
        (expect (gethash "both" consensus) :to-equal :d)
        (expect (gethash "first-only" consensus) :to-be nil)
        (expect (hash-table-count consensus) :to-equal 1)))))
(describe "label input validation"
  (it "accepts each label and rejects invalid or duplicate IDs"
    (let ((id (make-string 64 :initial-element #\a)))
      (dolist (label (list "D" "R" "U"))
        (multiple-value-bind (table error-line)
            (aitools.similarity.domain:parse-labels
             (format nil "{~S:~S,~S:~S}" "id" id "label" label))
          (expect error-line :to-be nil)
          (expect (gethash id table) :to-equal (intern label :keyword))))
      (dolist (invalid (list (make-string 63 :initial-element #\a)
                             (make-string 64 :initial-element #\g)))
        (multiple-value-bind (table error-line)
            (aitools.similarity.domain:parse-labels
             (format nil "{~S:~S,~S:~S}" "id" invalid "label" "D"))
          (expect table :to-be nil)
          (expect error-line :to-equal 1)))
      (multiple-value-bind (table error-line)
          (aitools.similarity.domain:parse-labels
           (format nil "{~S:~S,~S:~S}~%{~S:~S,~S:~S}"
                   "id" id "label" "D" "id" id "label" "R"))
        (expect table :to-be nil)
        (expect error-line :to-equal 2)))))

(describe "similarity evaluation"
  (it "computes consensus, unjudged counts and inter-rater agreement"
    (let ((first (make-hash-table :test #'equal))
          (second (make-hash-table :test #'equal)))
      (setf (gethash "one" first) :d (gethash "two" first) :r
            (gethash "one" second) :d (gethash "two" second) :u)
      (multiple-value-bind (metrics kappas)
          (aitools.similarity.application::%evaluation
           '((:content ("one") ("two") ("missing"))
             (:trigram ("two") ("missing")))
           (list first second) 3 :content)
        (expect (second (first metrics)) :to-equal 1/3)
        (expect (sixth (first metrics)) :to-equal 1)
        (expect (fifth (first metrics)) :to-equal 1)
        (expect (third (first kappas)) :to-equal 1)
        (expect (fourth (first kappas)) :to-equal 1/3)))))

(describe "agreement and reference comparisons"
  (it "computes the hand-calculated binary and three-label kappas"
    (let ((first (make-hash-table :test #'equal)) (second (make-hash-table :test #'equal)))
      (setf (gethash "a" first) :d (gethash "b" first) :d (gethash "c" first) :r
            (gethash "a" second) :d (gethash "b" second) :u (gethash "c" second) :r)
      (let ((entry (first (aitools.similarity.application::%kappas (list first second)))))
        (expect (third entry) :to-equal 2/5)
        (expect (fourth entry) :to-equal 1/2))))
  (it "compares the non-reference measure against the reference IDs"
    (let ((label-table (make-hash-table :test #'equal)) (forward nil))
      (dolist (id '("a" "b" "c")) (setf (gethash id label-table) :d))
      (multiple-value-bind (metrics kappas)
          (aitools.similarity.application::%evaluation
           '((:content) (:trigram ("a") ("b") ("c"))) (list label-table) 3 :content)
        (declare (ignore kappas))
        (setf forward (seventh (second metrics)))
        (expect forward :to-equal 1/4))
      (multiple-value-bind (metrics kappas)
          (aitools.similarity.application::%evaluation
           '((:content) (:trigram ("a") ("b") ("c"))) (list label-table) 3 :trigram)
        (declare (ignore kappas))
        (expect (seventh (first metrics)) :to-equal 1/4)
        (expect (seventh (first metrics)) :to-equal forward)))))

(describe "similarity flow defaults"
  (it "returns the expected units and pairs with omitted options"
    (aitools.test.support:with-workspace (root state :chdir t)
      (declare (ignore state))
      (aitools.test.support:write-text
       (concatenate 'string root "/a.txt") "alpha bravo charlie delta echo foxtrot golf hotel india")
      (aitools.test.support:write-text
       (concatenate 'string root "/b.txt") "alpha bravo charlie delta echo foxtrot golf hotel juliet")
      (let ((boundaries (aitools.similarity.composition::make-similarity-dependencies :clock (cl-boundary-kit:make-clock)
                         :workspace-host (aitools.workspace.infrastructure:make-host-workspace-boundaries))))
        (dolist (flow (list #'aitools.similarity.application:similar-pairs/k
                            #'aitools.similarity.application:similar-phrases/k
                            #'aitools.similarity.application:similar-pool-eval/k))
          (let ((fields (funcall flow boundaries :root root
                                 :on-ok #'identity
                                 :on-partial (lambda (&rest args) (error "Unexpected partial: ~S" args))
                                 :on-error (lambda (&rest args) (error "Unexpected error: ~S" args)))))
            (expect (cdr (assoc "files_scanned" fields :test #'equal)) :to-equal 2)
            (expect (length (cdr (assoc "pairs" fields :test #'equal))) :to-equal 1)
            (let* ((pair (first (cdr (assoc "pairs" fields :test #'equal))))
                   (members (aitools.protocol.domain:json-object-members pair))
                   (a (cdr (assoc "a" members :test #'equal)))
                   (b (cdr (assoc "b" members :test #'equal))))
              (if a
                  (progn
                    (expect (cdr (assoc "text" (aitools.protocol.domain:json-object-members a) :test #'equal))
                            :to-equal "alpha bravo charlie delta echo foxtrot golf hotel india")
                    (expect (cdr (assoc "text" (aitools.protocol.domain:json-object-members b) :test #'equal))
                            :to-equal "alpha bravo charlie delta echo foxtrot golf hotel juliet"))
                  (progn
                    (expect (cdr (assoc "a_path" members :test #'equal)) :to-equal "a.txt")
                    (expect (cdr (assoc "b_path" members :test #'equal)) :to-equal "b.txt")
                    (let* ((runs (cdr (assoc "runs" members :test #'equal)))
                           (run (aitools.protocol.domain:json-object-members (first runs))))
                      (expect (length runs) :to-equal 1)
                      (expect (cdr (assoc "text" run :test #'equal))
                              :to-equal "alpha bravo charlie delta echo foxtrot golf hotel")))))
            (when (eq flow #'aitools.similarity.application:similar-pairs/k)
              (expect (cdr (assoc "units" fields :test #'equal)) :to-equal 2))))))))

(describe "similarity default unit and measure"
  (it "uses sentence units and content scoring when options are omitted"
    (aitools.test.support:with-workspace (root state :chdir t)
      (declare (ignore state))
      (aitools.test.support:write-text
       (concatenate 'string root "/a.txt")
       (format nil "Alpha bravo charlie delta echo foxtrot golf hotel india. Red orange yellow green blue indigo violet bright sky.~%~%short."))
      (aitools.test.support:write-text
       (concatenate 'string root "/b.txt")
       (format nil "Alpha bravo charlie delta echo foxtrot golf hotel juliet. Red orange yellow green blue indigo violet bright night.~%~%short."))
      (let ((boundaries (aitools.similarity.composition::make-similarity-dependencies :clock (cl-boundary-kit:make-clock)
                         :workspace-host (aitools.workspace.infrastructure:make-host-workspace-boundaries))))
        (flet ((pairs (&rest options)
                 (apply #'aitools.similarity.application:similar-pairs/k boundaries
                        :root root :on-ok #'identity
                        :on-partial (lambda (&rest args) (error "Unexpected partial: ~S" args))
                        :on-error (lambda (&rest args) (error "Unexpected error: ~S" args)) options)))
          (let* ((defaults (pairs))
                 (content (pairs :measure :content))
                 (trigram (pairs :measure :trigram))
                 (default-pair (first (cdr (assoc "pairs" defaults :test #'equal))))
                 (content-pair (first (cdr (assoc "pairs" content :test #'equal))))
                 (trigram-pair (first (cdr (assoc "pairs" trigram :test #'equal))))
                 (default-score (cdr (assoc "score" (aitools.protocol.domain:json-object-members default-pair) :test #'equal)))
                 (content-score (cdr (assoc "score" (aitools.protocol.domain:json-object-members content-pair) :test #'equal)))
                 (trigram-score (cdr (assoc "score" (aitools.protocol.domain:json-object-members trigram-pair) :test #'equal))))
            (expect (cdr (assoc "units" defaults :test #'equal)) :to-equal 4)
            (expect (= default-score content-score) :to-be-truthy)
            (expect (= default-score trigram-score) :to-be nil)))
        (let ((pool (aitools.similarity.application:similar-pool-eval/k
                     boundaries :root root :on-ok #'identity
                     :on-partial (lambda (&rest args) (error "Unexpected partial: ~S" args))
                     :on-error (lambda (&rest args) (error "Unexpected error: ~S" args)))))
          (expect (> (length (cdr (assoc "pairs" pool :test #'equal))) 1) :to-be-truthy))))))

(describe "similarity average precision bounds" (flet ((precision-bounded-p (operation) (let ((ap (funcall operation))) (and (realp ap) (<= 0 ap 1))))) (aitools.test.support:with-reached-classes ((reach :empty :boundary :multibyte :truncated))
    (cl-weave:it-property "keeps generated relevance classes between zero and one"
        ((size (cl-weave:gen-integer :min 2 :max 10))
         (positive-share (cl-weave:gen-member (list :none :half :all)))
         (prefix (cl-weave:gen-member (list "id" "日本")))
         (cut (cl-weave:gen-member (list 0 1))))
      (flet ((broken-unnormalized-precision (label-list)
               (loop with relevant = 0
                     for label in label-list
                     for rank from 1
                     sum (if (eq label :d) (/ (incf relevant) rank) 0))))
        (let* ((positives (ecase positive-share (:none 0) (:half (floor size 2)) (:all size)))
               (depth (- size cut))
               (label-list (loop for i below size collect (if (< i positives) :d :r)))
               (table (make-hash-table :test #'equal))
               (rows (loop for i below size collect (list (format nil "~A-~D" prefix i))))
               (rankings (list (cons :content rows))))
          (loop for row in rows for label in label-list
                do (setf (gethash (first row) table) label))
          (when (eq positive-share :none) (reach '(:empty)))
          (when (member size '(2 10)) (reach '(:boundary)))
          (reach (aitools.test.support:text-classes prefix))
          (when (plusp cut) (reach '(:truncated)))
          (let ((ap (fifth (first (aitools.similarity.application::%evaluation rankings (list table) depth :content)))))
            (expect (precision-bounded-p (lambda () ap)) :to-be-truthy)
            (expect (<= 0 (broken-unnormalized-precision '(:d :d :d)) 1) :to-be-falsy)
            (when (and (eq positive-share :all) (zerop cut))
              (expect (<= 0 (broken-unnormalized-precision label-list) 1) :to-be-falsy)
              (expect (precision-bounded-p (lambda () (* size ap))) :to-be-falsy)))))))))
