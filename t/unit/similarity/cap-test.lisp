(in-package #:aitools.similarity.test)

(describe "similar pairs work limit"
  (it "preserves search options in the narrowing repair"
    (aitools.test.support:with-workspace (root state :chdir t)
      (declare (ignore state))
      (aitools.test.support:write-text
       (concatenate 'string root "/many.lisp")
       (with-output-to-string (out) (dotimes (i 20001) (declare (ignore i)) (format out "x~%~%"))))
      (let ((tx (aitools.test.support:envelope-value (%run-ok root '("tx" "begin")) "tx")))
        (multiple-value-bind (code envelope stream)
            (aitools.test.support:run-aitools
             root (list "similar" "pairs" "many.lisp" "--unit" "paragraph" "--measure" "trigram"
                        "--min-words" "1" "--min" "0.6" "--limit" "1" "--scope" "all"
                        "--glob" "*.lisp" "--no-ignore" "--newer" "1d" "--tx" tx))
          (expect code :to-equal 1)
          (expect stream :to-equal :stderr)
          (expect (aitools.test.support:envelope-value envelope "error" "code") :to-equal "refusal.too-large")
          (let* ((repairs (aitools.test.support:envelope-value envelope "error" "repairs"))
                 (command (aitools.test.support:envelope-value (aref repairs 0) "command")))
            (dolist (part (list "--unit paragraph" "--measure trigram" "--min 0.6" "--limit 1"
                                "--min-words 2" "--scope all" "--glob" "*.lisp" "--no-ignore"
                                "--newer 1d" "--tx" tx "many.lisp"))
              (expect (search part command) :to-be-truthy))))
        (aitools.test.support:write-text (concatenate 'string root "/labels.jsonl") "")
        (dolist (subcommand '("pool" "eval"))
          (multiple-value-bind (code envelope stream)
              (aitools.test.support:run-aitools
               root (append (list "similar" subcommand "many.lisp" "--unit" "paragraph"
                                  "--min-words" "1" "--depth" "7" "--glob" "*.lisp" "--lang" "common-lisp"
                                  "--no-ignore" "--skip-larger-than" "1MiB" "--newer" "1d" "--tx" tx)
                            (when (string= subcommand "eval") (list "--labels" "labels.jsonl"))))
            (expect code :to-equal 1)
            (expect stream :to-equal :stderr)
            (expect (aitools.test.support:envelope-value envelope "error" "code") :to-equal "refusal.too-large")
            (let ((command (aitools.test.support:envelope-value envelope "error" "repairs" 0 "command")))
              (dolist (part (list subcommand "--unit paragraph" "--min-words 2" "--depth 7" "--glob" "*.lisp" "--lang common-lisp"
                                "--no-ignore" "--skip-larger-than 1MiB" "--newer 1d" "--tx" tx "many.lisp"))
                (expect (search part command) :to-be-truthy))
              (when (string= subcommand "eval")
                (expect (search "--labels labels.jsonl" command) :to-be-truthy)))))
        (%run-ok root (list "tx" "abort" tx))))))

(defun %scrambled-word (index)
  (let ((state (+ 12345 (* index 2654435761))))
    (coerce (loop repeat 8
                  do (setf state (mod (+ (* state 1103515245) 12345) 2147483648))
                  collect (code-char (+ 97 (mod (ash state -8) 26))))
            'string)))

(describe "similarity work limit boundary"
  (it "runs every command at exactly 20000 units"
    (aitools.test.support:with-workspace (root state :chdir t)
      (declare (ignore state))
      (aitools.test.support:write-text
       (concatenate 'string root "/exact.txt")
       (with-output-to-string (out)
         (dotimes (i 20000) (format out "~A~%~%" (%scrambled-word i)))))
      (aitools.test.support:write-text (concatenate 'string root "/labels.jsonl") "")
      (let ((pairs (%run-ok root '("similar" "pairs" "exact.txt" "--unit" "paragraph" "--min-words" "1"))))
        (expect (aitools.test.support:envelope-value pairs "units") :to-equal 20000))
      (%run-ok root '("similar" "pool" "exact.txt" "--unit" "paragraph" "--min-words" "1"))
      (%run-ok root '("similar" "eval" "exact.txt" "--unit" "paragraph" "--min-words" "1"
                      "--labels" "labels.jsonl")))))
(describe "similarity candidate limit"
  (it "reports the work limit for pairs, pool, and eval"
    (aitools.test.support:with-workspace (root state :chdir t)
      (declare (ignore state))
      (aitools.test.support:write-text (concatenate (quote string) root "/a.txt") "alpha beta gamma delta")
      (aitools.test.support:write-text (concatenate (quote string) root "/b.txt") "alpha beta gamma epsilon")
      (aitools.test.support:write-text (concatenate (quote string) root "/c.txt") "alpha beta gamma zeta")
      (aitools.test.support:write-text (concatenate (quote string) root "/labels.jsonl") "")
      (let ((aitools.similarity.application::*similarity-candidate-cap* 1))
        (dolist (measure (list :content :trigram :char5 :bm25)) (let ((aitools.similarity.application::*similarity-measures* (list measure))) (dolist (subcommand (list "pairs" "pool" "eval")) (multiple-value-bind (code envelope stream)
              (aitools.test.support:run-aitools
               root (append (list "similar" subcommand "a.txt" "b.txt" "c.txt" "--min-words" "1")
                            (when (string= subcommand "eval") (list "--labels" "labels.jsonl"))))
            (expect code :to-equal 1)
            (expect stream :to-equal :stderr)
            (expect (aitools.test.support:envelope-value envelope "error" "code") :to-equal "refusal.too-large")))))))))
