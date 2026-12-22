;;;;
;;;; `history`, `undo` and `tx` end to end through the composition root:
;;;; argv parsing with the global `--root`, the production boundaries and store,
;;;; the envelope, and the exit code. XDG_STATE_HOME points at a
;;;; temporary directory for the duration of each test so no state reaches
;;;; the user's real state directory.
(in-package #:aitools.journal.test)

(defun run-aitools (&rest arguments)
  "Return (VALUES EXIT-CODE ENVELOPE STREAM): the parsed JSON envelope and
whether it went to :STDOUT or :STDERR."
  (multiple-value-bind (app registry) (aitools/cli:build-app)
    (let* ((out (make-string-output-stream))
           (err (make-string-output-stream))
           (code (aitools/cli:dispatch app registry (cons "aitools" arguments) :stdout out :stderr err))
           (stdout (get-output-stream-string out))
           (stderr (get-output-stream-string err)))
      (multiple-value-bind (envelope stream)
          (if (plusp (length stdout))
              (values (json-kit:parse stdout) :stdout)
              (values (json-kit:parse stderr) :stderr))
        (expect envelope :to-match-envelope '())
        (values code envelope stream)))))

(defun envelope-value (object &rest keys)
  (reduce (lambda (value key) (and value (gethash key value))) keys :initial-value object))
(defun gen-journal-content ()
  (cl-weave:gen-string
   :min-length 0 :max-length 24
   :alphabet (concatenate 'string
                          (coerce (loop for code from 32 to 126 collect (code-char code))
                                  'string)
                          (string #\Newline) (string #\Return) "é")))

(defun call-with-cli-workspace (function)
  "Call FUNCTION with (ROOT STORE): a fresh workspace and the store the
production CLI opens for it, with XDG_STATE_HOME redirected meanwhile."
  (call-with-temp-store (lambda (scratch) (let* ((root (aitools.store.application:store-root scratch))
           (xdg (concatenate 'string (subseq root 0 (position #\/ root :from-end t)) "/xdg"))
           (previous (sb-posix:getenv "XDG_STATE_HOME")))
      (sb-posix:mkdir xdg #o700)
      (unwind-protect
           (progn
             (sb-posix:setenv "XDG_STATE_HOME" xdg 1)
             (funcall function root (aitools.store.infrastructure:make-posix-store root)))
        (if previous
            (sb-posix:setenv "XDG_STATE_HOME" previous 1)
            (sb-posix:unsetenv "XDG_STATE_HOME"))))) :io nil))

(describe "aitools journal commands through dispatch"
  (flet ((undo-restores-p (content operation)
           (call-with-cli-workspace
            (lambda (root store)
              (put-file store "a.txt" content)
              (let ((op (write-op store "a.txt" (concatenate 'string "after" content))))
                (and (= 0 (funcall operation root op))
                     (equal (disk-text store "a.txt") content)))))))
    (cl-weave:it-property "restores generated content through undo" ((content (gen-journal-content)))
      (expect (undo-restores-p content
                (lambda (root op) (run-aitools "--root" root "undo" op))) :to-be-truthy))
    (it "restores generated content through undo broken skips undo"
      (expect (undo-restores-p "before"
                (lambda (root op) (declare (ignore op)) (run-aitools "--root" root "history")))
              :to-be-falsy)))

  (it "answers a bare undo with argument.invalid and aitools history as the repair"
    (call-with-cli-workspace (lambda (root store) (declare (ignore store))
      (multiple-value-bind (code envelope) (run-aitools "--root" root "undo")
        (expect code :to-be 1)
        (expect (envelope-value envelope "error" "code") :to-equal "argument.invalid")
        (expect (envelope-value (aref (envelope-value envelope "error" "repairs") 0) "command")
                :to-equal (format nil "aitools --root ~A history" root))))))
  (it "reports the default history limit at and around its boundary"
    (dolist (count (list 0 1 49 50 51))
      (call-with-cli-workspace
       (lambda (root store)
         (dotimes (i count)
           (write-op store (format nil "entry-~D.txt" i) (princ-to-string i)))
         (multiple-value-bind (code envelope stream) (run-aitools "--root" root "history")
           (expect (list code stream) :to-equal (list (if (> count 50) 3 0) :stdout))
           (expect (envelope-value envelope "status") :to-equal (if (> count 50) "partial" "ok"))
           (expect (length (envelope-value envelope "items")) :to-be (min count 50))
           (expect (envelope-value envelope "total") :to-be count)
           (expect (envelope-value envelope "truncated") :to-be (if (> count 50) t json-kit:+json-false+)))))))

  (flet ((tx-commits-p (content operation)
           (call-with-cli-workspace
            (lambda (root store)
              (put-file store "a.txt" content)
              (let ((tx (envelope-value (nth-value 1 (run-aitools "--root" root "tx" "begin" "--name" "t")) "tx")))
                (stage-append store tx "a.txt" (concatenate 'string "+" content))
                (and (= 0 (funcall operation root tx))
                     (equal (disk-text store "a.txt") (concatenate 'string content "+" content))))))))
    (cl-weave:it-property "runs a tx from begin to commit" ((content (gen-journal-content)))
      (expect (tx-commits-p content (lambda (root tx) (run-aitools "--root" root "tx" "commit" tx))) :to-be-truthy))
    (it "runs a tx from begin to commit broken skips commit"
      (expect (tx-commits-p "base" (lambda (root tx) (run-aitools "--root" root "tx" "diff" tx))) :to-be-falsy)))
  (it "reports undo and refuses undoing an operation twice"
    (call-with-cli-workspace
     (lambda (root store)
       (put-file store "a.txt" "before")
       (let ((op (write-op store "a.txt" "after")))
         (multiple-value-bind (code envelope stream) (run-aitools "--root" root "history")
           (expect (list code stream) :to-equal (quote (0 :stdout)))
           (expect envelope :to-match-envelope (quote ("command" "history")))
           (expect (envelope-value (aref (envelope-value envelope "items") 0) "op_id") :to-equal op))
         (multiple-value-bind (code envelope) (run-aitools "--root" root "undo" op "--dry-run")
           (expect code :to-be 0)
           (expect envelope :to-match-envelope (list "dry_run" t "op_id" nil)))
         (multiple-value-bind (code envelope) (run-aitools "--root" root "undo" op)
           (expect code :to-be 0)
           (expect envelope :to-match-envelope (list "undoes" op))
           (expect (envelope-value (aref (envelope-value envelope "changes") 0) "action") :to-equal "modified"))
         (multiple-value-bind (code envelope stream) (run-aitools "--root" root "undo" op)
           (expect (list code stream) :to-equal (quote (2 :stderr)))
           (expect (envelope-value envelope "error" "code") :to-equal "refusal.target-changed")
           (expect (length (envelope-value envelope "error" "conflicts")) :to-be 1))))))
  (it "reports transaction status, diff and committed operation"
    (call-with-cli-workspace
     (lambda (root store)
       (put-file store "a.txt" "a")
       (let ((tx (envelope-value (nth-value 1 (run-aitools "--root" root "tx" "begin" "--name" "t")) "tx")))
         (expect (aitools.store.domain:valid-tx-id-p tx) :to-be-truthy)
         (stage-append store tx "a.txt" "+1")
         (multiple-value-bind (code envelope) (run-aitools "--root" root "tx" "status")
           (expect code :to-be 0)
           (expect (envelope-value (aref (envelope-value envelope "items") 0) "ops") :to-be 1))
         (multiple-value-bind (code envelope) (run-aitools "--root" root "tx" "diff" tx)
           (expect code :to-be 0)
           (expect (length (envelope-value envelope "changes")) :to-be 1))
         (multiple-value-bind (code envelope) (run-aitools "--root" root "tx" "commit" tx)
           (expect code :to-be 0)
           (expect (aitools.store.domain:valid-op-id-p (envelope-value envelope "op_id")) :to-be-truthy))
         (expect (run-aitools "--root" root "tx" "abort" tx) :to-be 1))))))

(describe "aitools journal store failures through dispatch"
  (flet ((tx-rebases-p (content operation)
           (call-with-append-replayer
            (lambda ()
              (call-with-cli-workspace
               (lambda (root store)
                 (put-file store "a.txt" content)
                 (let ((tx (envelope-value (nth-value 1 (run-aitools "--root" root "tx" "begin")) "tx")))
                   (stage-append store tx "a.txt" (concatenate 'string "+" content))
                   (stage-append store tx "a.txt" "+2")
                   (multiple-value-bind (drop-code drop) (run-aitools "--root" root "tx" "drop" tx "2")
                     (and (= drop-code 0)
                          (equalp (envelope-value drop "dropped") #(2))
                          (progn
                            (put-file store "a.txt" (concatenate 'string "external" content))
                            (multiple-value-bind (code result) (funcall operation root tx)
                              (and (= code 0)
                                   (equalp (envelope-value result "rebased") #("a.txt"))
                                   (equal (tx-text store tx "a.txt")
                                          (concatenate 'string "external" content "+" content))))))))))))))
    (cl-weave:it-property "drops and rebases a tx through dispatch" ((content (gen-journal-content)))
      (expect (tx-rebases-p content (lambda (root tx) (run-aitools "--root" root "tx" "rebase" tx))) :to-be-truthy))
    (it "drops and rebases a tx through dispatch broken skips rebase"
      (expect (tx-rebases-p "base" (lambda (root tx) (run-aitools "--root" root "tx" "diff" tx))) :to-be-falsy)))
  (flet ((post-commit-recovers-p (content operation)
           (call-with-cli-workspace
            (lambda (root store)
              (put-file store "a.txt" content)
              (let ((tx (envelope-value (nth-value 1 (run-aitools "--root" root "tx" "begin")) "tx")))
                (stage-append store tx "a.txt" (concatenate 'string "+" content))
                (multiple-value-bind (code failure) (funcall operation root tx store content)
                  (declare (ignore code))
                  (let* ((diagnostics (envelope-value failure "error" "diagnostics"))
                         (op-id (and (vectorp diagnostics) (plusp (length diagnostics))
                                     (envelope-value (aref diagnostics 0) "op_id"))))
                    (and (aitools.store.domain:valid-op-id-p op-id)
                         (multiple-value-bind (history-code history) (run-aitools "--root" root "history")
                           (and (= history-code 0)
                                (equal (envelope-value (aref (envelope-value history "items") 0) "op_id") op-id)))
                         (equal (disk-text store "a.txt") (concatenate 'string content "+" content))))))))))
    (cl-weave:it-property "recovers generated content after a post-commit failure" ((content (gen-journal-content)))
      (expect (post-commit-recovers-p content
                (lambda (root tx store original)
                  (declare (ignore store original))
                  (call-with-io-fault-at :after-apply (lambda () (run-aitools "--root" root "tx" "commit" tx)))))
              :to-be-truthy))
    (it "recovers generated content after a post-commit failure broken loses applied data"
      (expect (post-commit-recovers-p "base"
                (lambda (root tx store original)
                  (multiple-value-prog1
                      (call-with-io-fault-at :after-apply (lambda () (run-aitools "--root" root "tx" "commit" tx)))
                    (put-file store "a.txt" original))))
              :to-be-falsy)))
  (it "serialises a post-commit failure with recovery diagnostics"
    (call-with-cli-workspace
     (lambda (root store)
       (put-file store "a.txt" "a")
       (let ((tx (envelope-value (nth-value 1 (run-aitools "--root" root "tx" "begin")) "tx")))
         (stage-append store tx "a.txt" "+1")
         (multiple-value-bind (code envelope stream)
             (call-with-io-fault-at :after-apply
               (lambda () (run-aitools "--root" root "tx" "commit" tx)))
           (expect (list code stream) :to-equal (quote (1 :stderr)))
           (expect (envelope-value envelope "error" "code") :to-equal "environment.io")
           (let ((diagnostics (envelope-value envelope "error" "diagnostics")))
             (expect (length diagnostics) :to-be 1)
             (expect (envelope-value (aref diagnostics 0) "recovery") :to-equal "pending"))
           (expect (envelope-value (aref (envelope-value envelope "error" "repairs") 0) "command")
                   :to-equal (format nil "aitools --root ~A history" root))))))))

(describe "aitools journal flags through dispatch"
  (flet ((undo-dry-preserves-p (content operation)
           (call-with-cli-workspace
            (lambda (root store)
              (put-file store "a.txt" content)
              (let* ((after (concatenate 'string "after" content))
                     (op (write-op store "a.txt" after)))
                (and (= 0 (funcall operation root op))
                     (equal (disk-text store "a.txt") after)))))))
    (cl-weave:it-property "preserves generated content on undo dry-run" ((content (gen-journal-content)))
      (expect (undo-dry-preserves-p content
                (lambda (root op) (run-aitools "--root" root "undo" op "--dry-run")))
              :to-be-truthy))
    (it "preserves generated content on undo dry-run broken performs undo"
      (expect (undo-dry-preserves-p "before"
                (lambda (root op) (run-aitools "--root" root "undo" op)))
              :to-be-falsy)))
  (flet ((ignores-stale-reads-p (content operation)
           (call-with-cli-workspace
            (lambda (root store)
              (put-file store "r.txt" "r")
              (let ((tx (envelope-value (nth-value 1 (run-aitools "--root" root "tx" "begin")) "tx")))
                (record-read store tx "r.txt")
                (stage-append store tx "w.txt" (concatenate 'string "w" content))
                (put-file store "r.txt" "r2")
                (and (= 0 (funcall operation root tx))
                     (equal (disk-text store "w.txt") (concatenate 'string "w" content))))))))
    (cl-weave:it-property "commits generated content with ignore-stale-reads" ((content (gen-journal-content)))
      (expect (ignores-stale-reads-p content
                (lambda (root tx) (run-aitools "--root" root "tx" "commit" tx "--ignore-stale-reads")))
              :to-be-truthy))
    (it "commits generated content with ignore-stale-reads broken omits flag"
      (expect (ignores-stale-reads-p "value"
                (lambda (root tx) (run-aitools "--root" root "tx" "commit" tx)))
              :to-be-falsy)))
  (it "refuses stale reads without the flag"
    (call-with-cli-workspace
     (lambda (root store)
       (put-file store "r.txt" "r")
       (let ((tx (envelope-value (nth-value 1 (run-aitools "--root" root "tx" "begin")) "tx")))
         (record-read store tx "r.txt")
         (stage-append store tx "w.txt" "w")
         (put-file store "r.txt" "r2")
         (expect (run-aitools "--root" root "tx" "commit" tx) :to-be 2))))))

(describe "aitools.journal cli masks cut argument values"
  (it "shows no part of a secret in history or tx status and counts it once"
    (call-with-cli-workspace
     (lambda (root store)
       (declare (ignore store))
       (let ((content (concatenate 'string (make-string 85 :initial-element #\x) " AKIA" "FAKEFAKEFAKEFAKE "
                                   (make-string 40 :initial-element #\y)))
             (tx (envelope-value (nth-value 1 (run-aitools "--root" root "tx" "begin")) "tx")))
         (expect (run-aitools "--root" root "write" "a.txt" "--content" content) :to-be 0)
         (expect (run-aitools "--root" root "write" "b.txt" "--content" content "--tx" tx) :to-be 0)
         (dolist (envelope (list (nth-value 1 (run-aitools "--root" root "history"))
                                 (nth-value 1 (run-aitools "--root" root "tx" "status" tx))))
           (let* ((items (or (envelope-value envelope "items") (envelope-value envelope "ops")))
                  (command (envelope-value (aref items 0) "command")))
             (expect (search "AKIA" command) :to-be nil)
             (expect (search "[REDACTED_SECRET]" command) :to-be-truthy)
             (expect (envelope-value envelope "redactions") :to-be 1))))))))
