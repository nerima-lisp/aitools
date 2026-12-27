(in-package #:aitools.similarity.application)
(defparameter *similarity-candidate-cap* 10000000)

(defun %unit-json (unit &optional locations-only)
  (destructuring-bind (path line end-line) (cl-text-similarity-kit:unit-location unit)
    (aitools.protocol.domain:json-object-from-alist
     (append (list (cons "path" path) (cons "line" line) (cons "end_line" end-line)) (unless locations-only (list (cons "text" (cl-text-similarity-kit:unit-text unit))))))))

(defun %pairs-command-line (paths root tx unit measure minimum-text limit min-words scope
                            glob lang no-ignore skip-larger-than newer locations-only &optional offset)
  (aitools.protocol.domain:command-line
   (append (list "aitools") (when root (list "--root" root))
           (append (list "similar" "pairs" "--unit" (string-downcase (symbol-name unit))
                         "--measure" (string-downcase (symbol-name measure)) "--min" minimum-text
                         "--min-words" (princ-to-string min-words) "--scope" (string-downcase (symbol-name scope)))
                   (when offset (list "--offset" (princ-to-string offset)))
                   (list "--limit" (princ-to-string limit)))
           (loop for pattern in glob append (list "--glob" pattern))
           (when lang (list "--lang" lang)) (when no-ignore (list "--no-ignore"))
           (when skip-larger-than (list "--skip-larger-than" skip-larger-than))
           (when newer (list "--newer" newer)) (append (when locations-only (list "--locations-only")) (when tx (list "--tx" tx))) paths)))

(aitools.kernel.domain:define-flow
    (similar-pairs/k boundaries &rest options &key paths root tx (unit :sentence) (measure :content)
      (minimum 1/2) (minimum-text "0.5") (limit 40) offset (min-words 6) (scope :across)
      glob lang no-ignore skip-larger-than newer on-ok on-partial on-error locations-only)
  (declare (ignore offset))
  (%scan/k boundaries paths root tx unit min-words glob lang no-ignore skip-larger-than newer
   :on-error (lambda (code message &key repairs)
               (aitools.kernel.domain:flow-continue :on-error code message :repairs repairs))
   :on-scanned
   (lambda (units files skipped)
     (multiple-value-bind (pairs capped)
         (if (> (length units) 20000)
             (values nil t)
             (cl-text-similarity-kit:search-pairs units :measure measure :scope scope
                                                 :threshold minimum :candidate-cap *similarity-candidate-cap*))
       (if capped
           (aitools.kernel.domain:flow-continue
            :on-error "refusal.too-large" "The similarity search exceeds its work limit."
            :repairs (list (aitools.protocol.domain:repair
                            "narrow-search" "Narrow paths, raise --min-words, or choose another measure."
                            (%pairs-command-line paths root tx unit measure minimum-text limit (1+ min-words)
                                                 scope glob lang no-ignore skip-larger-than newer locations-only))))
           (let* ((offset (getf options :offset 0))
                  (vector (coerce units 'vector))
                  (truncated (> (length pairs) (+ offset limit)))
                  (fields (list (cons "pairs"
                                     (loop for pair in (nthcdr (min offset (length pairs)) pairs)
                                           repeat limit
                                           collect (aitools.protocol.domain:json-object-from-alist
                                                    (list (cons "score" (float (cl-text-similarity-kit:pair-score pair) 1d0))
                                                          (cons "a" (%unit-json (aref vector (cl-text-similarity-kit:pair-first pair)) locations-only))
                                                          (cons "b" (%unit-json (aref vector (cl-text-similarity-kit:pair-second pair)) locations-only))))))
                                (cons "units" (length units)) (cons "files_scanned" files)
                                (cons "skipped" skipped)
                                (cons "truncated" (aitools.protocol.domain:json-boolean truncated)))))
             (if truncated
                 (aitools.kernel.domain:flow-continue :on-partial
                  (append fields (list (cons "next_commands" (list (%pairs-command-line paths root tx unit measure minimum-text limit min-words scope glob lang no-ignore skip-larger-than newer locations-only (+ offset limit)))))))
                 (aitools.kernel.domain:flow-continue :on-ok fields))))))))
