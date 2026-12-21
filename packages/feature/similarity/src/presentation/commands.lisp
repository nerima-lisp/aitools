(in-package #:aitools.similarity.presentation)

(defun %schema ()
  (let ((entry (first aitools.data:*similarity-command-schemas*)))
    (aitools.protocol.domain:make-command-schema
     (getf entry :name) (getf entry :summary) :args (getf entry :args)
     :output-fields (getf entry :output-fields) :error-codes (getf entry :error-codes))))

(defun %value (name &rest args)
  (apply #'make-option :name name :kind :value :description name args))

(defun %decimal-minimum (text)
  (let ((numerator 0) (scale 1) (dot nil) (digits 0))
    (loop for character across text
          do (cond ((and (char<= #\0 character) (char<= character #\9))
                    (incf digits)
                    (setf numerator (+ (* numerator 10) (- (char-code character) (char-code #\0))))
                    (when dot (setf scale (* scale 10))))
                   ((and (char= character #\.) (not dot)) (setf dot t))
                   (t (return-from %decimal-minimum nil))))
    (when (and (plusp digits) (or (not dot) (not (char= (char text (1- (length text))) #\.))))
      (/ numerator scale))))

(defun %pairs-command (boundaries)
  (make-command
   :name "pairs" :description "Find similar text in files."
   :positionals (list (make-positional :key :paths :name "path" :rest-p t :required-p nil))
   :options (append (list (%value "unit" :choices '("sentence" "paragraph" "section") :default "sentence") (%value "measure" :choices '("content" "trigram" "char5" "bm25") :default "content")
                  (%value "min" :default 0.5)
                  (%value "limit" :type :integer :min 1 :default 40)
                  (%value "offset" :type :integer :min 0 :default 0)
                  (%value "min-words" :type :integer :min 0 :default 6)
                  (%value "scope" :choices '("across" "within" "all") :default "across") (make-option :name "locations-only" :kind :flag :description "Omit pair text."))
                    (%scan-options))
   :handler
   (lambda (invocation)
     (aitools.protocol.application:call-with-command-result/k
      (lambda (&rest continuations)
        (let* ((minimum (%decimal-minimum (if (eq (cl-cli:option-value-source invocation :min) :default) "0.5" (option-value invocation :min)))))
          (if (and (realp minimum) (<= 0 minimum 1))
              (apply #'aitools.similarity.application:similar-pairs/k boundaries :paths (positional-value invocation :paths)
                     :unit (intern (string-upcase (option-value invocation :unit)) :keyword)
                     :measure (intern (string-upcase (option-value invocation :measure)) :keyword)
                     :scope (intern (string-upcase (option-value invocation :scope)) :keyword)
                     :minimum minimum :minimum-text (if (eq (cl-cli:option-value-source invocation :min) :default) "0.5" (option-value invocation :min)) :limit (option-value invocation :limit)
                     :offset (option-value invocation :offset)
                     :min-words (option-value invocation :min-words)
                     :glob (option-value invocation :glob) :lang (option-value invocation :lang)
                     :no-ignore (option-value invocation :no-ignore)
                     :skip-larger-than (option-value invocation :skip-larger-than)
                     :newer (option-value invocation :newer) :tx (option-value invocation :tx) :root (option-value invocation :root) :locations-only (option-value invocation :locations-only) continuations)
              (funcall (getf continuations :on-error) "argument.invalid" "--min must be between 0 and 1"))))))))

(defun register-similarity-commands (registry boundaries) (aitools.protocol.application:register-command-declarations registry (list (aitools.protocol.application:define-command "similar.pairs" (:group "similar" :command-builder (function %pairs-command) :schema (%schema))) (aitools.protocol.application:define-command "similar.phrases" (:group "similar" :command-builder (function %phrases-command) :schema (%named-schema "similar.phrases"))) (aitools.protocol.application:define-command "similar.pool" (:group "similar" :command-builder (function %pool-command) :schema (%named-schema "similar.pool"))) (aitools.protocol.application:define-command "similar.eval" (:group "similar" :command-builder (function %eval-command) :schema (%named-schema "similar.eval")))) boundaries) registry)
