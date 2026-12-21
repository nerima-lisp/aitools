(in-package #:aitools.similarity.application)

(defun %phrase-pairs (units words)
  (let ((groups (make-hash-table :test #'equal)))
    (dolist (run (cl-text-similarity-kit:shared-runs units words))
      (let* ((first (cl-text-similarity-kit:shared-run-first-location run))
             (second (cl-text-similarity-kit:shared-run-second-location run))
             (swap (string< (first second) (first first)))
             (a (if swap second first))
             (b (if swap first second))
             (a-start (if swap (cl-text-similarity-kit:shared-run-second-start run)
                          (cl-text-similarity-kit:shared-run-first-start run)))
             (b-start (if swap (cl-text-similarity-kit:shared-run-first-start run)
                          (cl-text-similarity-kit:shared-run-second-start run)))
             (key (cons (first a) (first b)))
             (tokens (cl-text-similarity-kit:shared-run-tokens run)))
        (push (list (aref (fourth a) a-start) (aref (fourth b) b-start) tokens a-start)
              (gethash key groups))))
    (sort (loop for key being the hash-keys of groups using (hash-value runs)
                collect (cons key (stable-sort (nreverse runs) (lambda (a b) (or (< (first a) (first b)) (and (= (first a) (first b)) (< (fourth a) (fourth b))))))))
          (lambda (left right)
            (or (string< (caar left) (caar right))
                (and (string= (caar left) (caar right))
                     (string< (cdar left) (cdar right))))))))

(defun %phrase-pair-json (entry)
  (aitools.protocol.domain:json-object-from-alist
   (list (cons "a_path" (caar entry)) (cons "b_path" (cdar entry))
         (cons "runs"
               (mapcar (lambda (run)
                         (aitools.protocol.domain:json-object-from-alist
                          (list (cons "text" (format nil "~{~A~^ ~}" (third run)))
                                (cons "words" (length (third run)))
                                (cons "a_line" (first run)) (cons "b_line" (second run)))))
                       (cdr entry))))))

(aitools.kernel.domain:define-flow
    (similar-phrases/k boundaries &key paths root tx (words 8) (limit 40) (offset 0)
      glob lang no-ignore skip-larger-than newer on-ok on-partial on-error max-runs)
  (%scan/k boundaries paths root tx :phrase words glob lang no-ignore skip-larger-than newer
   :on-error (lambda (code message &key repairs)
               (aitools.kernel.domain:flow-continue :on-error code message :repairs repairs))
   :on-scanned
   (lambda (units files skipped)
     (let* ((pairs (%phrase-pairs units words))
            (truncated (> (length pairs) (+ offset limit)))
            (fields (list (cons "pairs" (mapcar (lambda (entry) (%phrase-pair-json (cons (car entry) (if max-runs (subseq (cdr entry) 0 (min max-runs (length (cdr entry)))) (cdr entry))))) (subseq pairs (min offset (length pairs)) (min (+ offset limit) (length pairs)))))
                          (cons "files_scanned" files) (cons "skipped" skipped)
                          (cons "truncated" (aitools.protocol.domain:json-boolean truncated)))))
       (if truncated
           (aitools.kernel.domain:flow-continue
            :on-partial
            (append fields
                    (list (cons "next_commands"
                                (list (aitools.protocol.domain:command-line
                                       (append (list "aitools") (when root (list "--root" root))
                                               (list "similar" "phrases" "--words" (princ-to-string words) "--offset" (princ-to-string (+ offset limit)) "--limit" (princ-to-string limit))
                                               (loop for pattern in glob append (list "--glob" pattern))
                                               (when lang (list "--lang" lang))
                                               (when no-ignore (list "--no-ignore"))
                                               (when skip-larger-than (list "--skip-larger-than" skip-larger-than))
                                               (when newer (list "--newer" newer))
                                               (append (when max-runs (list "--max-runs" (princ-to-string max-runs))) (when tx (list "--tx" tx))) paths)))))))
           (aitools.kernel.domain:flow-continue :on-ok fields))))))
