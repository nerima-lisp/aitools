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

