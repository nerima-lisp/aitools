(in-package #:aitools.similarity.presentation)

(defun %named-schema (name)
  (let ((entry (find name aitools.data:*similarity-command-schemas* :key (lambda (item) (getf item :name)) :test #'string=)))
    (aitools.protocol.domain:make-command-schema
     (getf entry :name) (getf entry :summary) :description (getf entry :description) :args (getf entry :args)
     :output-fields (getf entry :output-fields) :error-codes (getf entry :error-codes))))

(defun %scan-options ()
  (mapcar (lambda (definition)
            (let ((name (getf definition :name)))
              (apply #'make-option :description (if (string= name "no-ignore")
                                                    "Include ignored files."
                                                    name)
                     definition)))
          (aitools.protocol.domain:scan-option-definitions)))

(defun %scan-arguments (invocation)
  (list :paths (positional-value invocation :paths) :root (option-value invocation :root)
        :glob (option-value invocation :glob) :lang (option-value invocation :lang)
        :no-ignore (option-value invocation :no-ignore) :skip-larger-than (option-value invocation :skip-larger-than)
        :newer (option-value invocation :newer) :tx (option-value invocation :tx)))

(defun %phrases-command (boundaries)
  (make-command
   :name "phrases" :description "Find shared word sequences."
   :positionals (list (make-positional :key :paths :name "path" :rest-p t :required-p nil))
   :options (append (list (%value "words" :type :integer :min 4 :default 8) (%value "limit" :type :integer :min 1 :default 40)
                          (%value "offset" :type :integer :min 0 :default 0) (%value "max-runs" :type :integer :min 0)) (%scan-options))
   :handler (lambda (invocation)
              (aitools.protocol.application:call-with-command-result/k
               (lambda (&rest continuations)
                 (apply #'aitools.similarity.application:similar-phrases/k boundaries :words (option-value invocation :words) :limit (option-value invocation :limit) :offset (option-value invocation :offset) :max-runs (option-value invocation :max-runs) (append (%scan-arguments invocation) continuations)))))))

(defun %pool-eval-command (boundaries eval-p)
  (make-command
   :name (if eval-p "eval" "pool")
   :description (if eval-p "Evaluate similarity rankings." "Build a pool for annotation.")
   :positionals (list (make-positional :key :paths :name "path" :rest-p t :required-p nil))
   :options (append (list (%value "unit" :choices '("sentence" "paragraph" "section") :default "sentence")
                          (%value "depth" :type :integer :min 1 :default 40)
                          (%value "min-words" :type :integer :min 0 :default 6))
                    (if eval-p
                        (list (%value "labels" :multiple-p t :required-p t)
                              (%value "reference" :choices '("content" "trigram" "char5" "bm25") :default "content"))
                        (list (%value "judged" :multiple-p t)))
                    (%scan-options))
   :handler (lambda (invocation)
              (aitools.protocol.application:call-with-command-result/k
               (lambda (&rest continuations)
                 (if (and eval-p (null (option-value invocation :labels)))
                     (funcall (getf continuations :on-error) "argument.invalid" "--labels is required")
                     (apply #'aitools.similarity.application:similar-pool-eval/k boundaries
                            :unit (intern (string-upcase (option-value invocation :unit)) :keyword)
                            :depth (option-value invocation :depth) :min-words (option-value invocation :min-words)
                            :label-paths (option-value invocation (if eval-p :labels :judged))
                            :reference (and eval-p (intern (string-upcase (option-value invocation :reference)) :keyword))
                            (append (%scan-arguments invocation) continuations))))))))

(defun %pool-command (boundaries) (%pool-eval-command boundaries nil))
(defun %eval-command (boundaries) (%pool-eval-command boundaries t))
