(in-package #:aitools.search.test)

(describe "aitools.search.domain parser and entry-depth contracts"
  (it "checks entry-depth and gates a nonempty mutation set"
    (let* ((source-form
             (or (function-lambda-expression (function entry-depth))
                 (with-open-file (source (asdf:system-relative-pathname
                                          "aitools/feature/search"
                                          "src/domain/find.lisp"))
                   (let ((*package* (find-package "AITOOLS.SEARCH.DOMAIN")))
                     (loop for form = (read source nil :eof)
                           until (eq form :eof)
                           when (and (eq (first form) (quote defun))
                                     (eq (second form)
                                         (quote aitools.search.domain:entry-depth)))
                             return (cons (quote lambda) (cddr form)))))
                 (error "ENTRY-DEPTH source is unavailable for mutation testing.")))
           (cases (loop for start in (quote ("" "src" "src/deep"))
                        append (loop for suffix in (quote ("a" "deep/a" "deep/nested/a"))
                                     for depth from 1
                                     collect (list start
                                                   (if (zerop (length start)) suffix
                                                       (format nil "~A/~A" start suffix))
                                                   depth))))
           (mutants (cl-weave:collect-mutations source-form)))
      (expect (plusp (length mutants)) :to-be t)
      (dolist (case cases)
        (destructuring-bind (start path expected) case
          (expect (entry-depth start path) :to-be expected)))
      (let* ((results
               (cl-weave:run-mutations
                source-form
                (lambda (form mutation)
                  (declare (ignore mutation))
                  (let ((mutant-entry-depth (eval form)))
                    (every (lambda (case)
                             (destructuring-bind (start path expected) case
                               (= (funcall mutant-entry-depth start path)
                                  expected)))
                           cases)))))
             (summary (cl-weave:assert-mutation-score results 0.9)))
        (expect (getf summary :total) :to-be (length mutants)))))
  (it "counts root and start paths at their depth boundaries"
    (dolist (case (quote (("" "" 0) ("" "a" 1) ("" "a/b" 2)
                          ("src" "src" 0) ("src" "src/a" 1))))
      (destructuring-bind (start path expected) case
        (expect (entry-depth start path) :to-be expected))))
  (cl-weave:it-property
 "counts generated descendants relative to their start path"
 ((start (cl-weave:gen-string :min-length 0 :max-length 12 :alphabet "src"))
  (child (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "adepnst"))
  (depth (cl-weave:gen-integer :min 1 :max 10)))
 (let* ((suffix (format nil "~{~A~^/~}" (make-list depth :initial-element child)))
        (path (if (zerop (length start)) suffix (format nil "~A/~A" start suffix))))
   (expect (entry-depth start path) :to-be depth))))

