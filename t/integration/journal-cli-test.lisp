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
  (cl-weave:it-property "restores generated content through undo"
    ((content (cl-weave:gen-string :min-length 0 :max-length 24 :alphabet (concatenate (quote string) (coerce (loop for code from 32 to 126 collect (code-char code)) (quote string)) (string #\Newline) (string #\Return) "é"))))
    (call-with-cli-workspace (lambda (root store) (put-file store "a.txt" content)
      (let ((op (write-op store "a.txt" (concatenate 'string "after" content))))
        (multiple-value-bind (code envelope stream) (run-aitools "--root" root "history")
          (expect (list code stream) :to-equal '(0 :stdout))
          (expect envelope :to-match-envelope (quote ("command" "history")))
          (expect (envelope-value (aref (envelope-value envelope "items") 0) "op_id") :to-equal op))
        (multiple-value-bind (code envelope) (run-aitools "--root" root "undo" op)
          (expect code :to-be 0)
          (expect envelope :to-match-envelope (list "undoes" op))
          (expect (envelope-value (aref (envelope-value envelope "changes") 0) "action") :to-equal "modified"))
        (expect (disk-text store "a.txt") :to-equal content)))))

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

  (cl-weave:it-property "runs a tx from begin to commit"
    ((content (cl-weave:gen-string :min-length 0 :max-length 24 :alphabet (concatenate (quote string) (coerce (loop for code from 32 to 126 collect (code-char code)) (quote string)) (string #\Newline) (string #\Return) "é"))))
    (call-with-cli-workspace (lambda (root store) (put-file store "a.txt" content)
      (let ((tx (envelope-value (nth-value 1 (run-aitools "--root" root "tx" "begin" "--name" "t")) "tx")))
        (expect (aitools.store.domain:valid-tx-id-p tx) :to-be-truthy)
        (stage-append store tx "a.txt" (concatenate 'string "+" content))
        (multiple-value-bind (code envelope) (run-aitools "--root" root "tx" "status")
          (expect code :to-be 0)
          (expect (envelope-value (aref (envelope-value envelope "items") 0) "ops") :to-be 1))
        (multiple-value-bind (code envelope) (run-aitools "--root" root "tx" "diff" tx)
          (expect code :to-be 0)
          (expect (length (envelope-value envelope "changes")) :to-be 1))
        (multiple-value-bind (code envelope) (run-aitools "--root" root "tx" "commit" tx)
          (expect code :to-be 0)
          (expect (aitools.store.domain:valid-op-id-p (envelope-value envelope "op_id")) :to-be-truthy))
        (expect (disk-text store "a.txt") :to-equal (concatenate 'string content "+" content))
        (expect (run-aitools "--root" root "tx" "abort" tx) :to-be 1)))))
  (it "refuses undoing an operation twice"
    (call-with-cli-workspace
     (lambda (root store)
       (put-file store "a.txt" "before")
       (let ((op (write-op store "a.txt" "after")))
         (run-aitools "--root" root "undo" op)
         (multiple-value-bind (code envelope stream) (run-aitools "--root" root "undo" op)
           (expect (list code stream) :to-equal '(2 :stderr))
           (expect (envelope-value envelope "error" "code") :to-equal "refusal.target-changed")
           (expect (length (envelope-value envelope "error" "conflicts")) :to-be 1)))))))

(describe "aitools journal store failures through dispatch"
  (cl-weave:it-property "recovers generated content after a post-commit failure"
    ((content (cl-weave:gen-string :min-length 0 :max-length 24 :alphabet (concatenate (quote string) (coerce (loop for code from 32 to 126 collect (code-char code)) (quote string)) (string #\Newline) (string #\Return) "é"))))
    (call-with-cli-workspace (lambda (root store) (put-file store "a.txt" content)
      (let ((tx (envelope-value (nth-value 1 (run-aitools "--root" root "tx" "begin")) "tx")))
        (stage-append store tx "a.txt" (concatenate 'string "+" content))
        (multiple-value-bind (code envelope stream)
            (call-with-io-fault-at :after-apply (lambda () (run-aitools "--root" root "tx" "commit" tx)))
          (declare (ignore code stream))



          (let* ((diagnostics (envelope-value envelope "error" "diagnostics"))
                 (op-id (envelope-value (aref diagnostics 0) "op_id")))

            (expect (aitools.store.domain:valid-op-id-p op-id) :to-be-truthy)


            (multiple-value-bind (code envelope) (run-aitools "--root" root "history")
              (expect code :to-be 0)
              (expect (envelope-value (aref (envelope-value envelope "items") 0) "op_id") :to-equal op-id))
            (expect (disk-text store "a.txt") :to-equal (concatenate 'string content "+" content))))))))

  (cl-weave:it-property "drops and rebases a tx through dispatch"
    ((content (cl-weave:gen-string :min-length 0 :max-length 24 :alphabet (concatenate (quote string) (coerce (loop for code from 32 to 126 collect (code-char code)) (quote string)) (string #\Newline) (string #\Return) "é"))))
    (call-with-append-replayer
     (lambda ()
       (call-with-cli-workspace (lambda (root store) (put-file store "a.txt" content)
         (let ((tx (envelope-value (nth-value 1 (run-aitools "--root" root "tx" "begin")) "tx")))
           (stage-append store tx "a.txt" (concatenate 'string "+" content))
           (stage-append store tx "a.txt" "+2")
           (multiple-value-bind (code envelope) (run-aitools "--root" root "tx" "drop" tx "2")
             (expect code :to-be 0)
             (expect envelope :to-match-envelope (list "dropped" #(2))))
           (put-file store "a.txt" (concatenate 'string "external" content))
           (multiple-value-bind (code envelope) (run-aitools "--root" root "tx" "rebase" tx)
             (expect code :to-be 0)
             (expect envelope :to-match-envelope (list "rebased" #("a.txt"))))
           (expect (tx-text store tx "a.txt") :to-equal (concatenate 'string "external" content "+" content))))))))
  (it "serialises a post-commit failure with recovery diagnostics"
    (call-with-cli-workspace
     (lambda (root store)
       (put-file store "a.txt" "a")
       (let ((tx (envelope-value (nth-value 1 (run-aitools "--root" root "tx" "begin")) "tx")))
         (stage-append store tx "a.txt" "+1")
         (multiple-value-bind (code envelope stream)
             (call-with-io-fault-at :after-apply
               (lambda () (run-aitools "--root" root "tx" "commit" tx)))
           (expect (list code stream) :to-equal '(1 :stderr))
           (expect (envelope-value envelope "error" "code") :to-equal "environment.io")
           (let ((diagnostics (envelope-value envelope "error" "diagnostics")))
             (expect (length diagnostics) :to-be 1)
             (expect (envelope-value (aref diagnostics 0) "recovery") :to-equal "pending"))
           (expect (envelope-value (aref (envelope-value envelope "error" "repairs") 0) "command")
                   :to-equal (format nil "aitools --root ~A history" root))))))))

(describe "aitools journal flags through dispatch"
  (cl-weave:it-property "preserves and commits generated content through flags"
    ((content (cl-weave:gen-string :min-length 0 :max-length 24 :alphabet (concatenate (quote string) (coerce (loop for code from 32 to 126 collect (code-char code)) (quote string)) (string #\Newline) (string #\Return) "é"))))
    (call-with-cli-workspace (lambda (root store) (put-file store "a.txt" content)
      (let ((op (write-op store "a.txt" (concatenate 'string "after" content))))
        (run-aitools "--root" root "undo" op "--dry-run")
        (expect (disk-text store "a.txt") :to-equal (concatenate 'string "after" content)))
      (put-file store "r.txt" "r")
      (let ((tx (envelope-value (nth-value 1 (run-aitools "--root" root "tx" "begin")) "tx")))
        (record-read store tx "r.txt")
        (stage-append store tx "w.txt" (concatenate 'string "w" content))
        (put-file store "r.txt" "r2")
        (run-aitools "--root" root "tx" "commit" tx)
        (run-aitools "--root" root "tx" "commit" tx "--ignore-stale-reads")
        (expect (disk-text store "w.txt") :to-equal (concatenate 'string "w" content))))))
  (it "reports dry-run and stale-read flag results"
    (call-with-cli-workspace
     (lambda (root store)
       (put-file store "a.txt" "before")
       (let ((op (write-op store "a.txt" "after")))
         (multiple-value-bind (code envelope) (run-aitools "--root" root "undo" op "--dry-run")
           (expect code :to-be 0)
           (expect envelope :to-match-envelope (list "dry_run" t "op_id" nil))))
       (put-file store "r.txt" "r")
       (let ((tx (envelope-value (nth-value 1 (run-aitools "--root" root "tx" "begin")) "tx")))
         (record-read store tx "r.txt")
         (stage-append store tx "w.txt" "w")
         (put-file store "r.txt" "r2")
         (expect (run-aitools "--root" root "tx" "commit" tx) :to-be 2)
         (expect (run-aitools "--root" root "tx" "commit" tx "--ignore-stale-reads") :to-be 0))))))
