(in-package #:cl-user)
(progn
  (defun coverage-counts (statistics metric)
    (let ((keys (ecase metric
                  (:expression '(:expression-covered :expression-total))
                  (:branch '(:branch-covered :branch-total)))))
      (values (getf statistics (first keys)) (getf statistics (second keys)))))

  (defun require-positive-coverage-counts (statistics context metric)
    (multiple-value-bind (covered total) (coverage-counts statistics metric)
      (unless (and (integerp covered) (integerp total) (plusp covered)
                   (plusp total) (<= covered total))
        (error "~A ~A coverage counts are missing, zero, or invalid: ~S/~S"
               context metric covered total))
      (values covered total)))

  (progn
    (defun coverage-baseline-path (root context)
      (if (eq context :aggregate)
          (merge-pathnames "coverage-baseline.lisp" root)
          (merge-pathnames (format nil "coverage-baselines/~(~A~).lisp" context) root)))
    (defun read-coverage-baseline (root context)
      (let ((path (coverage-baseline-path root context)))
        (unless (probe-file path)
          (error "Missing coverage baseline for ~S: ~A" context path))
        (with-open-file (stream path)
          (let* ((*read-eval* nil)
                 (baseline (read stream nil :eof)))
            (unless (and (listp baseline) (evenp (length baseline))
                         (eq (getf baseline :context) context)
                         (eq (getf baseline :state) :measured)
                         (eq (getf baseline :source) :linux-ci)
                         (and (coverage-exclusion-records-valid-p
                               (getf baseline :coverage-exclusions))
                              (or (not (eq context :aggregate))
                                  (null (getf baseline :coverage-exclusions)))))
              (error "Invalid coverage baseline for ~S: ~A" context path))
            (unless (eq (read stream nil :eof) :eof)
              (error "Coverage baseline has trailing data: ~A" path))
            (dolist (metric (list :expression :branch))
              (require-positive-coverage-counts baseline context metric))
            baseline))))
    (defun read-coverage-baseline-if-present (root context)
      (when (probe-file (coverage-baseline-path root context))
        (read-coverage-baseline root context)))
    (defun coverage-exclusion-records-valid-p (entries)
      (let ((seen nil))
        (and (listp entries)
             (integerp (ignore-errors (list-length entries)))
             (loop for entry in entries
                   always
                   (let ((entry-length
                           (and (listp entry)
                                (ignore-errors (list-length entry)))))
                     (and (eql entry-length 10) (let* ((keys (loop for key in entry by (function cddr) collect key))
                                 (has-expected-count
                                   (member :expected-uncovered-count keys))
                                 (allowed-keys
                                   (list :kind :package :symbol :reason :expected-uncovered-count))
                                 (kind (getf entry :kind))
                                 (package (getf entry :package))
                                 (symbol (getf entry :symbol))
                                 (reason (getf entry :reason))
                                 (expected-count
                                   (getf entry :expected-uncovered-count))
                                 (key (list kind
                                            (and (stringp package)
                                                 (string-upcase package))
                                            (and (stringp symbol)
                                                 (string-upcase symbol)))))
                            (and (= (length (remove-duplicates keys))
                                    5)
                                 (every (lambda (name) (member name allowed-keys)) keys)
                                 (member kind (list :expression :branch))
                                 (stringp package) (plusp (length package))
                                 (stringp symbol) (plusp (length symbol))
                                 (stringp reason)
                                 (plusp (length (string-trim
                                                 '(#\Space #\Tab #\Newline #\Return #\Page)
                                                 reason)))
                                 (and has-expected-count (integerp expected-count) (plusp expected-count))
                                 (not (member key seen :test (function equal)))
                                 (push key seen)))))))))
    (progn
      (defun require-context-coverage-baselines (measured)
        (let ((missing (loop for entry in measured
                             unless (fourth entry) collect (first entry))))
          (when missing
            (error "Missing coverage baselines for contexts: ~{~A~^, ~}" missing)))
        t)
      (defun coverage-measurement-record (context source-count statistics baseline)
        (list :context context :source-count source-count
              :baseline-state (getf baseline :state) :baseline-source (getf baseline :source)
              :expression-covered (getf statistics :expression-covered)
              :expression-total (getf statistics :expression-total)
              :branch-covered (getf statistics :branch-covered)
              :branch-total (getf statistics :branch-total)))
      (defun write-context-measurements (root aggregate contexts exclusions)
        (let* ((path (merge-pathnames "coverage/context-measurements.sexp" root))
               (record (list :schema-version 1 :platform (software-type) :aggregate aggregate
                             :contexts contexts :exclusions exclusions)))
          (ensure-directories-exist path)
          (with-open-file (stream path :direction :output :if-exists :supersede
                                        :if-does-not-exist :create)
            (write record :stream stream :pretty t :readably t) (terpri stream))
          (format t "~&coverage-context-measurements-sexp ")
          (write record :stream *standard-output* :readably t)
          (terpri)
          path)))))

(defun assert-coverage-baseline (statistics baseline context)
  (dolist (metric '(:expression :branch))
    (multiple-value-bind (covered total)
        (require-positive-coverage-counts statistics context metric)
      (multiple-value-bind (base-covered base-total)
          (require-positive-coverage-counts baseline context metric)
        (unless (>= (* covered base-total) (* base-covered total))
          (error "~A ~A coverage ~D/~D fell below baseline ~D/~D"
                 context metric covered total base-covered base-total))
        (format t
                "~&coverage comparison ~A ~A: measured ~D/~D, baseline ~D/~D (pass)~%"
                context metric covered total base-covered base-total))))
  t)

(defun coverage-uncovered-form-locations-for (pathnames)
  (loop for file in (uiop:symbol-call "CL-WEAVE" "COVERAGE-FILE-STATISTICS"
                                      :include-pathnames pathnames)
        for source = (namestring (getf file :pathname))
        append (coverage-uncovered-form-locations-for-file source)))

(defun coverage-statistics-for (pathnames &optional exclusions)
  (assert-coverage-package-forms-covered pathnames)
  (let ((statistics
         (uiop:symbol-call "CL-WEAVE" "COVERAGE-STATISTICS"
                           :include-pathnames pathnames)))
    (if exclusions
        (coverage-statistics-with-exclusions statistics exclusions (coverage-uncovered-form-locations-for pathnames))
      (values statistics nil))))

(defun measure-context-coverage (root groups)
  (mapcar (lambda (group)
            (let* ((context (car group))
                   (pathnames (cdr group))
                   (baseline (read-coverage-baseline-if-present root context)))
              (multiple-value-bind (statistics applied)
                  (coverage-statistics-for
                   pathnames (getf baseline :coverage-exclusions))
                (list context (length pathnames) statistics baseline applied))))
          groups))
