(in-package #:aitools.similarity.application)

(defun %load-label-files (boundaries paths)
  (let ((host (cl-boundary-kit:boundary-context-require boundaries :similarity-workspace-host))
        (result nil))
    (dolist (path paths)
      (let ((bytes (aitools.workspace.application:host-read-octets
                    host (aitools.workspace.application:user-path-absolute host path))))
        (unless bytes (return-from %load-label-files (values nil "input.not-found" (format nil "Label file ~A is unavailable" path))))
        (multiple-value-bind (label-table invalid-line)
            (aitools.similarity.domain:parse-labels (aitools.text.domain:decode-utf8 bytes))
          (when invalid-line
            (return-from %load-label-files
              (values nil "argument.invalid" (format nil "Invalid label in ~A at line ~D" path invalid-line))))
          (push label-table result))))
    (values (nreverse result) nil nil)))

(defun %pool-fields (rankings label-files files skipped)
  (let ((judged (make-hash-table :test #'equal)))
    (dolist (label-table label-files) (maphash (lambda (id label) (declare (ignore label)) (setf (gethash id judged) t)) label-table))
    (let ((pool (%pool rankings judged)))
      (list
       (cons "pairs" (mapcar (lambda (item)
                               (aitools.protocol.domain:json-object
                                "id" (first item) "a" (%unit-json (second item)) "b" (%unit-json (third item)))) pool))
       (cons "key" (mapcar (lambda (item)
                             (aitools.protocol.domain:json-object
                              "id" (first item)
                              "measures" (mapcar (lambda (ranking)
                                                   (aitools.protocol.domain:json-object
                                                    "measure" (string-downcase (symbol-name (first ranking)))
                                                    "rank" (second ranking) "score" (float (third ranking) 1d0)))
                                                 (fourth item)))) pool))
       (cons "files_scanned" files) (cons "skipped" skipped)))))

(defun %metric-number (value)
  (if value (float value 1d0) (aitools.protocol.domain:json-null)))

(defun %pool-command-line (paths root tx unit depth min-words glob lang no-ignore
                           skip-larger-than newer label-paths reference)
  (aitools.protocol.domain:command-line
   (append (list "aitools") (when root (list "--root" root))
           (list "similar" (if reference "eval" "pool") "--unit" (string-downcase (symbol-name unit))
                 "--depth" (princ-to-string depth) "--min-words" (princ-to-string min-words))
           (loop for path in label-paths append (list (if reference "--labels" "--judged") path))
           (when reference (list "--reference" (string-downcase (symbol-name reference))))
           (loop for pattern in glob append (list "--glob" pattern))
           (when lang (list "--lang" lang)) (when no-ignore (list "--no-ignore"))
           (when skip-larger-than (list "--skip-larger-than" skip-larger-than))
           (when newer (list "--newer" newer)) (when tx (list "--tx" tx)) paths)))

(defun %evaluation-fields (rankings label-tables depth reference files skipped)
  (multiple-value-bind (metrics kappas) (%evaluation rankings label-tables depth reference)
    (list
     (cons "measures"
           (mapcar (lambda (item)
                     (aitools.protocol.domain:json-object
                      "measure" (string-downcase (symbol-name (first item)))
                      "precision" (%metric-number (second item))
                      "wilson_low" (%metric-number (third item)) "wilson_high" (%metric-number (fourth item))
                      "average_precision" (%metric-number (fifth item))
                      "unjudged" (sixth item) "mcnemar_p" (%metric-number (seventh item)))) metrics))
     (cons "kappa"
           (mapcar (lambda (item)
                     (aitools.protocol.domain:json-object "first" (first item) "second" (second item)
                                                          "binary" (%metric-number (third item))
                                                          "three_label" (%metric-number (fourth item)))) kappas))
     (cons "files_scanned" files) (cons "skipped" skipped))))

(aitools.kernel.domain:define-flow
    (similar-pool-eval/k boundaries &key paths root tx (unit :sentence) (depth 40) (min-words 6) glob lang no-ignore skip-larger-than newer label-paths reference on-ok on-partial on-error)
  (multiple-value-bind (label-files code detail) (%load-label-files boundaries label-paths)
    (if code
        (aitools.kernel.domain:flow-continue :on-error code detail)
        (%scan/k boundaries paths root tx unit min-words glob lang no-ignore skip-larger-than newer
         :on-error (lambda (error-code message &key repairs)
                     (aitools.kernel.domain:flow-continue :on-error error-code message :repairs repairs))
         :on-scanned
         (lambda (units files skipped)
           (if (> (length units) 20000)
               (aitools.kernel.domain:flow-continue :on-error "refusal.too-large" "The similarity search exceeds its work limit."
                :repairs (list (aitools.protocol.domain:repair "narrow-search" "Narrow paths or raise --min-words."
                                (%pool-command-line paths root tx unit depth (1+ min-words) glob lang no-ignore
                                                    skip-larger-than newer label-paths reference))))
               (multiple-value-bind (rankings capped) (%rankings units depth)
                 (if capped
                     (aitools.kernel.domain:flow-continue :on-error "refusal.too-large" "The similarity search exceeds its work limit."
                :repairs (list (aitools.protocol.domain:repair "narrow-search" "Narrow paths or raise --min-words."
                                (%pool-command-line paths root tx unit depth (1+ min-words) glob lang no-ignore
                                                    skip-larger-than newer label-paths reference))))
                     (aitools.kernel.domain:flow-continue
                      :on-ok (if reference
                                 (%evaluation-fields rankings label-files depth reference files skipped)
                                 (%pool-fields rankings label-files files skipped)))))))))))
