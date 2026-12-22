;;;;
;;;; Another aitools process dying after its commit point while this one is
;;;; past startup recovery: its edit survives the edits that follow, and the
;;;; envelope of the command that finished it says so. Helpers come from
;;;; batch-test.lisp.
(in-package #:aitools.integration.batch-test)

(defun kill-writer-after-commit-point (old new)
  "Replace OLD in f.txt from another process that dies right after the commit
point, before f.txt changes."
  (let ((pid (aitools.store.test-support:call-in-child-process
              (lambda ()
                (aitools.store.test-support:call-with-fault-at
                 :after-intent
                 (lambda () (run-aitools (list "edit" "f.txt" "--old" old "--new" new)))
                 :mode :exit)))))
    (expect (multiple-value-list (aitools.store.test-support:wait-for-child pid))
            :to-equal '(:exited 99))))

(defun call-interrupted-after (name interruption thunk &key (nth 1))
  "Call THUNK, running INTERRUPTION once, when the function NAME returns for the NTH time."
  (let ((original (fdefinition name))
        (remaining nth))
    (cl-weave:with-mocked-functions
        (((symbol-function name)
          (lambda (&rest arguments)
            (multiple-value-prog1 (apply original arguments)
              (when (zerop (decf remaining))
                (funcall interruption))))))
      (funcall thunk))))

(defun commit-blocker-path ()
  "Where a directory stands for a record that recovery cannot read."
  (concatenate 'string
               (aitools.store.application:store-state-directory
                (aitools.store.infrastructure:make-posix-store *root*))
               "/commit/blocker.json"))

(defun recovered-actions (envelope)
  (map 'list (lambda (entry) (value entry "action")) (value envelope "recovered")))

(defun expect-text-after-next-command (expected)
  (expect (text "f.txt") :to-equal expected)
  (expect (run-aitools (list "read" (disk "f.txt"))) :to-be 0)
  (expect (text "f.txt") :to-equal expected))

(describe "aitools batch beside a writer that dies after its commit point"
  (it "keeps the element's edit and the other writer's edit"
    (aitools.test.support:with-workspace (*root* state-home :chdir t)
      (declare (ignore state-home))
      (put "f.txt" "one two three")
      (multiple-value-bind (code envelope)
          (call-interrupted-after
           'aitools/cli::%dispatch-captured
           (lambda () (kill-writer-after-commit-point "one" "ONE"))
           (lambda ()
             (run-batch (list (list "read" (disk "f.txt"))
                              (list "edit" "f.txt" "--old" "three" "--new" "THREE")))))
        (expect code :to-be 0)
        (expect (statuses (value envelope "results")) :to-equal '("ok" "ok"))
        (expect (recovered-actions (value envelope "results" 0)) :to-equal '())
        (expect (recovered-actions (value envelope "results" 1)) :to-equal '("rolled-forward")))
      (expect-text-after-next-command "ONE two THREE")))

  (it "keeps both edits under --atomic"
    (aitools.test.support:with-workspace (*root* state-home :chdir t)
      (declare (ignore state-home))
      (put "f.txt" "one two three")
      (expect (call-interrupted-after
               'aitools/cli::%dispatch-captured
               (lambda () (kill-writer-after-commit-point "one" "ONE"))
               (lambda ()
                 (run-batch (list (list "edit" "f.txt" "--old" "three" "--new" "THREE")) "--atomic")))
              :to-be 0)
      (expect-text-after-next-command "ONE two THREE")))

  (it "reports what the --atomic commit recovered in the batch envelope"
    (aitools.test.support:with-workspace (*root* state-home :chdir t)
      (declare (ignore state-home))
      (put "f.txt" "one two three")
      (put "g.txt" "old")
      (multiple-value-bind (code envelope)
          (call-interrupted-after
           'aitools/cli::%dispatch-captured
           (lambda () (kill-writer-after-commit-point "one" "ONE"))
           (lambda () (run-batch (list (list "edit" "g.txt" "--old" "old" "--new" "new")) "--atomic"))
           :nth 2)
        (expect code :to-be 0)
        (expect (recovered-actions envelope) :to-equal '("rolled-forward")))
      (expect (text "g.txt") :to-equal "new")
      (expect-text-after-next-command "ONE two three")))

  (it "does not call another writer's op the batch's own when the --atomic commit is blocked"
    (aitools.test.support:with-workspace (*root* state-home :chdir t)
      (declare (ignore state-home))
      (put "f.txt" "one")
      (let ((blocker (commit-blocker-path)))
        (multiple-value-bind (code envelope)
            (call-interrupted-after
             'aitools/cli::%dispatch-captured
             (lambda () (sb-posix:mkdir blocker #o700))
             (lambda () (run-batch (list (list "edit" "f.txt" "--old" "one" "--new" "ONE")) "--atomic"))
             :nth 2)
          (expect code :to-be 1)
          (expect (value envelope "error" "code") :to-equal "environment.io")
          (let ((message (value envelope "error" "message")))
            (expect (search "could not commit and could not be aborted" message) :to-be-truthy)
            (expect (search "staged changes may remain in the transaction" message) :to-be-truthy)
            (expect (search "the committed op" message) :to-be nil)))
        (expect (text "f.txt") :to-equal "one")
        (sb-posix:rmdir blocker))))

  (it "fails the element with environment.io and writes nothing when the record cannot be settled"
    (aitools.test.support:with-workspace (*root* state-home :chdir t)
      (declare (ignore state-home))
      (put "f.txt" "one two")
      (expect (run-aitools '("edit" "f.txt" "--old" "two" "--new" "three")) :to-be 0)
      (let ((blocker (commit-blocker-path)))
        (multiple-value-bind (code envelope)
            (call-interrupted-after
             'aitools/cli::%dispatch-captured
             (lambda () (sb-posix:mkdir blocker #o700))
             (lambda ()
               (run-batch (list (list "read" (disk "f.txt"))
                                (list "edit" "f.txt" "--old" "one" "--new" "ONE")))))
          (expect code :to-be 1)
          (expect (value envelope "error" "code") :to-equal "environment.io")
          (expect (statuses (value envelope "error" "diagnostics")) :to-equal '("ok" "error")))
        (expect (text "f.txt") :to-equal "one three")
        (sb-posix:rmdir blocker)))))

(describe "aitools batch elements that only read"
  (it "return the dead writer's committed edit and report its recovery"
    (aitools.test.support:with-workspace (*root* state-home :chdir t)
      (declare (ignore state-home))
      (put "f.txt" "one two three")
      (multiple-value-bind (code envelope)
          (call-interrupted-after
           'aitools/cli::%dispatch-captured
           (lambda () (kill-writer-after-commit-point "one" "ONE"))
           (lambda ()
             (run-batch (list (list "read" (disk "f.txt")) (list "read" (disk "f.txt"))))))
        (expect code :to-be 0)
        (expect (coerce (value envelope "results" 0 "lines") 'list) :to-equal '("one two three"))
        (expect (coerce (value envelope "results" 1 "lines") 'list) :to-equal '("ONE two three"))
        (expect (recovered-actions (value envelope "results" 1)) :to-equal '("rolled-forward")))))

  (it "do not repeat startup recovery while no record is waiting"
    (aitools.test.support:with-workspace (*root* state-home :chdir t)
      (declare (ignore state-home))
      (put "f.txt" "one")
      (let ((recoveries 0)
            (original #'aitools/cli::%recover-invocation-workspace))
        (cl-weave:with-mocked-functions
            (((symbol-function 'aitools/cli::%recover-invocation-workspace)
              (lambda (root timeout)
                (incf recoveries)
                (funcall original root timeout))))
          (expect (run-batch (list (list "read" (disk "f.txt"))
                                   (list "edit" "f.txt" "--old" "one" "--new" "two")
                                   (list "read" (disk "f.txt"))))
                  :to-be 0))
        (expect recoveries :to-be 1))))

  (it "fail with environment.io when commit/ cannot be listed"
    (aitools.test.support:with-workspace (*root* state-home :chdir t)
      (declare (ignore state-home))
      (put "f.txt" "one")
      (expect (run-aitools '("edit" "f.txt" "--old" "one" "--new" "two")) :to-be 0)
      (let ((commit (string-right-trim "/" (directory-namestring (commit-blocker-path)))))
        (multiple-value-bind (code envelope)
            (call-interrupted-after
             'aitools/cli::%dispatch-captured
             (lambda ()
               (sb-posix:rmdir commit)
               (with-open-file (out (sb-ext:parse-native-namestring commit) :direction :output)
                 (write-string "x" out)))
             (lambda ()
               (run-batch (list (list "read" (disk "f.txt")) (list "read" (disk "f.txt"))))))
          (expect code :to-be 1)
          (expect (value envelope "error" "code") :to-equal "environment.io")
          (expect (statuses (value envelope "error" "diagnostics")) :to-equal '("ok" "error")))))))

(describe "aitools edit beside a writer that dies between startup recovery and the lock"
  (it "keeps every edit and reports both recoveries in order"
    (aitools.test.support:with-workspace (*root* state-home :chdir t)
      (declare (ignore state-home))
      (put "f.txt" "one two three")
      (kill-writer-after-commit-point "one" "ONE")
      (multiple-value-bind (code envelope)
          (call-interrupted-after
           'aitools/cli::%recover-invocation-if-needed
           (lambda () (kill-writer-after-commit-point "two" "TWO"))
           (lambda () (run-aitools '("edit" "f.txt" "--old" "three" "--new" "THREE"))))
        (expect code :to-be 0)
        (expect (recovered-actions envelope) :to-equal '("rolled-forward" "rolled-forward")))
      (expect-text-after-next-command "ONE TWO THREE")))

  (it "writes nothing when the record found under the lock cannot be settled"
    (aitools.test.support:with-workspace (*root* state-home :chdir t)
      (declare (ignore state-home))
      (put "f.txt" "one")
      (expect (run-aitools '("edit" "f.txt" "--old" "one" "--new" "two")) :to-be 0)
      (let ((blocker (commit-blocker-path)))
        (multiple-value-bind (code envelope)
            (call-interrupted-after
             'aitools/cli::%recover-invocation-if-needed
             (lambda () (sb-posix:mkdir blocker #o700))
             (lambda () (run-aitools '("edit" "f.txt" "--old" "two" "--new" "three"))))
          (expect code :to-be 1)
          (expect (value envelope "error" "code") :to-equal "environment.io")
          (expect (search "unfinished operation blocker blocks this write"
                          (value envelope "error" "message"))
                  :to-be-truthy))
        (expect (text "f.txt") :to-equal "two")
        (sb-posix:rmdir blocker)))))
