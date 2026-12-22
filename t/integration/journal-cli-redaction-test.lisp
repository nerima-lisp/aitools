(in-package #:aitools.journal.test)

(describe "aitools.journal cli masks cut argument values"
  (it "shows no part of a secret in history or tx status and counts it once"
    (call-with-cli-workspace
     (lambda (root store)
       (declare (ignore store))
       (let ((content (concatenate 'string (make-string 85 :initial-element #\x) " AKIA" "FAKEFAKEFAKEFAKE "
                                   (make-string 40 :initial-element #\y)))
             (tx (envelope-value (nth-value 1 (run-aitools "--root" root "tx" "begin")) "tx")))
         (expect (run-aitools "--root" root "write" (concatenate 'string root "/a.txt") "--content" content) :to-be 0)
         (expect (run-aitools "--root" root "write" (concatenate 'string root "/b.txt") "--content" content "--tx" tx) :to-be 0)
         (dolist (envelope (list (nth-value 1 (run-aitools "--root" root "history"))
                                 (nth-value 1 (run-aitools "--root" root "tx" "status" tx))))
           (let* ((items (or (envelope-value envelope "items") (envelope-value envelope "ops")))
                  (command (envelope-value (aref items 0) "command")))
             (expect (search "AKIA" command) :to-be nil)
             (expect (search "[REDACTED_SECRET]" command) :to-be-truthy)
             (expect (envelope-value envelope "redactions") :to-be 1))))))))
