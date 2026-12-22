(in-package #:aitools.search.test)

(describe "coverage gap b search code pagination"
  (it "pages definitions and references with a nonzero offset"
    (let ((boundaries (make-fake-search-boundaries :files *code-files*)))
      (multiple-value-bind (kind fields)
          (run-flow #'code-defs/k boundaries
                    :name "parse" :prefix t :offset 1 :limit 1)
        (expect kind :to-be :ok)
        (expect (field fields "total") :to-be 2)
        (expect (length (field fields "defs")) :to-be 1)
        (expect (jfield (first (field fields "defs")) "name") :to-equal "parse-inner"))
      (multiple-value-bind (kind fields)
          (run-flow #'code-refs/k boundaries
                    :name "parse" :offset 1 :limit 1)
        (expect kind :to-be :partial)
        (expect (field fields "total") :to-be 3)
        (expect (length (field fields "refs")) :to-be 1)
        (expect (jfield (first (field fields "refs")) "path") :to-equal "src/use.lisp")))))

(describe "coverage gap b search count entries"
  (it "skips, takes, and truncates count entries across files"
    (let ((files (list (list "/w/a.txt" "hit")
                       (list "/w/b.txt" "hit")
                       (list "/w/c.txt" "hit"))))
      (multiple-value-bind (kind fields)
          (search-in files :patterns '("hit") :output :count
                     :limit 1 :offset 1)
        (expect kind :to-be :partial)
        (expect (mapcar (lambda (entry) (jfield entry "path"))
                        (field fields "counts"))
                :to-equal '("b.txt"))
        (expect (field fields "total") :to-be 3)
        (expect (field fields "truncated") :to-be-truthy)))))

(describe "coverage gap b search matches limit with multiple files"
  (it "uses the counting worker for files after the match limit is reached"
    (multiple-value-bind (kind fields)
        (search-in (list (list "/w/a.txt" (format nil "hit hit~%"))
                         (list "/w/b.txt" "hit"))
                   :patterns '("hit") :output :matches :limit 1)
      (expect kind :to-be :partial)
      (expect (length (field fields "matches")) :to-be 1)
      (expect (field fields "total_matches") :to-be 3))))

(describe "coverage gap b search sniffed disk reads"
  (it "reports a missing sniffed read"
    (let ((missing (cl-boundary-kit:make-boundary-context
                    :text-read-sniffed
                    (lambda (absolute chunk-size consume)
                      (declare (ignore absolute chunk-size consume))
                      (values nil nil))))
          (seen nil))
      (aitools.search.application::%read-disk-file/k
       missing "/w/missing"
       :on-text (lambda (octets) (declare (ignore octets)) (setf seen :text))
       :on-binary (lambda () (setf seen :binary))
       :on-missing (lambda () (setf seen :missing)))
      (expect seen :to-be :missing)))
  (it "reports a binary sniffed read"
    (let ((binary (cl-boundary-kit:make-boundary-context
                   :text-read-sniffed
                   (lambda (absolute chunk-size consume)
                     (declare (ignore absolute chunk-size))
                     (let ((prefix (coerce #(104 105 0) '(vector (unsigned-byte 8)))))
                       (funcall consume prefix (length prefix))
                       (values prefix nil)))))
          (seen nil))
      (aitools.search.application::%read-disk-file/k
       binary "/w/binary"
       :on-text (lambda (octets) (declare (ignore octets)) (setf seen :text))
       :on-binary (lambda () (setf seen :binary))
       :on-missing (lambda () (setf seen :missing)))
      (expect seen :to-be :binary))))

(describe "coverage gap b search find path conflict"
  (it "rejects --path together with a positional path"
    (multiple-value-bind (code stdout stderr)
        (dispatch-search (make-fake-search-boundaries :files *command-files*)
                         "find" "*.lisp" "src" "--path" "src")
      (declare (ignore stdout))
      (expect code :to-be 1)
      (expect (json-get stderr "error" "code") :to-equal "argument.invalid")
      (expect (json-get stderr "error" "message")
              :to-equal "--path cannot be combined with a positional path"))))

(describe "coverage gap b search zero-limit workers"
  (it "uses the match-count worker for a zero-limit matches search"
    (multiple-value-bind (kind fields)
        (search-in (list (list "/w/a.txt" "hit hit\n"))
                   :patterns '("hit") :output :matches :limit 0)
      (expect kind :to-be :partial)
      (expect (field fields "total_matches") :to-be 2)))
  (it "uses the block-count worker for a zero-limit blocks search"
    (multiple-value-bind (kind fields)
        (search-in (list (list "/w/a.txt" "hit hit\n"))
                   :patterns '("hit") :output :blocks :limit 0)
      (expect kind :to-be :partial)
      (expect (field fields "total_matches") :to-be 1))))
