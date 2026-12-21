(in-package #:aitools.data)

(let* ((existing (first *similarity-command-schemas*))
       (args (getf existing :args))
       (path (first args))
       (scan (remove-if-not (lambda (arg) (member (getf arg :name) (list "--glob" "--lang" "--no-ignore" "--skip-larger-than" "--newer" "--tx") :test (function string=))) args))
       (unit (second args))
       (min-words (find "--min-words" args :key (lambda (arg) (getf arg :name)) :test (function string=)))
       (errors '("argument.invalid" "input.not-found" "refusal.too-large")))
  (setf *similarity-command-schemas*
        (append *similarity-command-schemas*
                (list
                 (list :name "similar.phrases" :summary "Find shared word sequences."
                       :description "Work grows roughly with the square of the input unit count and has no work limit. Restrict paths or scan filters for large trees; a local run with 10,000 units took about 17 seconds."
                       :args (append (list path '(:name "--words" :type "integer" :default 8 :description "Minimum run length.") '(:name "--limit" :type "integer" :default 40 :description "Maximum file pairs.") '(:name "--offset" :type "integer" :default 0 :description "Results skipped.") (quote (:name "--max-runs" :type "integer" :description "Maximum runs per file pair."))) scan)
                       :output-fields '((:name "pairs" :description "File pairs and shared runs.")
                                        (:name "files_scanned" :description "Files scanned.")
                                        (:name "skipped" :description "Skipped files.")
                                        (:name "truncated" :description "Whether results were limited.")) :error-codes (list "argument.invalid" "input.not-found"))
                 (list :name "similar.pool" :summary "Build a pool for annotation."
                       :args (append (list path unit '(:name "--depth" :type "integer" :default 40 :description "Ranking depth.")
                                           min-words '(:name "--judged" :type "string" :repeatable t :description "Previously judged labels.")) scan)
                       :output-fields '((:name "pairs" :description "Unjudged pairs.") (:name "key" :description "Ranking key.")
                                        (:name "files_scanned" :description "Files scanned.") (:name "skipped" :description "Skipped files.")) :error-codes errors)
                 (list :name "similar.eval" :summary "Evaluate similarity rankings."
                       :args (append (list path unit '(:name "--depth" :type "integer" :default 40 :description "Ranking depth.")
                                           min-words '(:name "--labels" :type "string" :repeatable t :required t :description "Label file.")
                                           '(:name "--reference" :type "enum" :choices ("content" "trigram" "char5" "bm25") :default "content" :description "Reference measure.")) scan)
                       :output-fields '((:name "measures" :description "Evaluation metrics.") (:name "kappa" :description "Inter-rater agreement; first and second are zero-based label-file indices.")
                                        (:name "files_scanned" :description "Files scanned.") (:name "skipped" :description "Skipped files.")) :error-codes errors)))))
