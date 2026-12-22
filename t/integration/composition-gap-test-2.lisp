(in-package #:aitools/test)

(defun %gap-value (object &rest keys)
  (reduce (lambda (value key)
            (cond ((null value) nil)
                  ((integerp key) (and (< key (length value)) (aref value key)))
                  (t (gethash key value))))
          keys :initial-value object))

(defun %gap-dispatch (root arguments &key stdin)
  (multiple-value-bind (app registry) (aitools/cli:build-app)
    (let* ((out (make-string-output-stream))
           (err (make-string-output-stream))
           (code (with-input-from-string (*standard-input* (or stdin ""))
                   (aitools/cli:dispatch app registry (list* "aitools" "--root" root arguments)
                                         :stdout out :stderr err)))
           (stdout (get-output-stream-string out))
           (stderr (get-output-stream-string err)))
      (values code (json-kit:parse (if (plusp (length stdout)) stdout stderr))))))

(defun %gap-run-batch (root argvs &rest flags)
  (%gap-dispatch root (list* "batch" "--stdin" flags)
                 :stdin (json-kit:stringify
                         (coerce (mapcar (lambda (argv) (coerce argv 'vector)) argvs)
                                 'vector))))

(defun %gap-put (root relative text)
  (with-open-file (out (concatenate 'string root "/" relative) :direction :output
                                                            :if-exists :supersede
                                                            :external-format :utf-8)
    (write-string text out))
  relative)

(defun %json-length (value &optional (limit 1000))
  (aitools/cli::%json-output-length value limit))


(describe "aitools CLI additional gap coverage"
  (it "rejects a complex number that the JSON number encoder cannot size"
    (expect (%json-length #c(1 2)) :to-be nil))

  (it "rejects malformed members of an otherwise JSON-looking object"
    (let ((object (aitools.protocol.domain:json-object-from-alist (list (cons "a" 1)))))
      (dolist (members (list (cons 1 2)
                             (let ((x (list (cons "a" 1)))) (setf (cdr x) x) x)
                             (list 5)
                             (list (cons 5 1))))
        (cl-weave:with-mocked-functions
            (((symbol-function 'json-kit:json-object-members)
              (lambda (object) (declare (ignore object)) members)))
          (expect (%json-length object) :to-be nil)))))

  (it "rejects a hash table with more than a million entries"
    (let ((table (make-hash-table :test #'equal :size 1000001)))
      (dotimes (i 1000001) (setf (gethash (write-to-string i) table) 0))
      (expect (%json-length table) :to-be nil)))

  (it "errors when a child dispatch produced no envelope"
    (cl-weave:with-mocked-functions
        (((symbol-function 'aitools/cli::dispatch)
          (lambda (&rest arguments) (declare (ignore arguments)) 0)))
      (let ((condition (handler-case
                          (progn (aitools/cli::%dispatch-captured nil nil '("x")) nil)
                        (error (condition) condition))))
        (expect condition :to-be-truthy)
        (expect (search "did not produce an envelope" (format nil "~A" condition))
                :to-be-truthy))))

  (it "inserts batch output flags past a global option value"
    (multiple-value-bind (app registry) (aitools/cli:build-app)
      (declare (ignore registry))
      (let ((result (aitools/cli::%batch-insert-output-args
                     app '("--root" "/tmp" "write" "a.txt" "--content" "x")
                     '(:no-diff t :limit-explicit t :limit 7))))
        (expect (member "--no-diff" result :test #'string=) :to-be-truthy)
        (expect (member "--max-diff-lines" result :test #'string=) :to-be-truthy))))

  (it "strips atomic result diffs when batch is run with --no-diff"
    (aitools.test.support:with-workspace (*root* state-home :chdir t)
      (declare (ignore state-home))
      (%gap-put *root* "a.txt" (format nil "one~%"))
      (multiple-value-bind (code envelope)
          (%gap-run-batch *root* (list (list "edit" "a.txt" "--old" "one" "--new" "two"))
                         "--atomic" "--no-diff" "--max-diff-lines" "1")
        (expect code :to-be 0)
        (expect (%gap-value envelope "status") :to-equal "ok")
        (let ((results (%gap-value envelope "results")))
          (expect (length results) :to-be 1)
          (let ((result (aref results 0)))
            (expect (%gap-value result "status") :to-equal "ok")
            (let ((change (%gap-value result "changes" 0)))
              (expect (%gap-value change "path") :to-equal "a.txt")
              (expect (gethash "diff" change) :to-be nil)
              (expect (gethash "diff_truncated" change) :to-be nil))
            (expect (gethash "next_commands" result) :to-be nil)))
        (with-open-file (in (concatenate 'string *root* "/a.txt") :external-format :utf-8)
          (expect (read-line in) :to-equal "two")))))

  (it "rejects oversized inline batch input with the plain message"
    (aitools.test.support:with-workspace (*root* state-home :chdir t)
      (declare (ignore state-home))
      (let ((data (make-string (1+ aitools/cli::+batch-max-input-chars+) :initial-element #\a)))
        (multiple-value-bind (code envelope)
            (%gap-dispatch *root* (list "batch" "--stdin-data" data))
          (expect code :to-be 1)
          (expect (%gap-value envelope "error" "code") :to-equal "argument.invalid")
          (expect (%gap-value envelope "error" "message")
                  :to-contain "Batch input is larger than")))))

  (it "reads invalid batch input from both --stdin-data and --stdin"
    (aitools.test.support:with-workspace (*root* state-home :chdir t)
      (declare (ignore state-home))
      (multiple-value-bind (code envelope)
          (%gap-dispatch *root* (list "batch" "--stdin-data" "{}"))
        (expect code :to-be 1)
        (expect (%gap-value envelope "error" "code") :to-equal "argument.invalid"))
      (multiple-value-bind (code envelope)
          (%gap-dispatch *root* (list "batch" "--stdin") :stdin "{}")
        (expect code :to-be 1)
        (expect (%gap-value envelope "error" "code") :to-equal "argument.invalid")))))

(describe "aitools CLI document-format value count gap coverage"
  (it "returns early from the format scan for an option with a variadic value count"
    (let* ((leaf (cl-cli:make-command
                  :name "set"
                  :options (list (cl-cli:make-option
                                  :key :format :name "format" :kind :value
                                  :value-count :+))))
           (doc (cl-cli:make-command :name "doc" :subcommands (list leaf)))
           (app (cl-cli:make-app :name "gap" :commands (list doc))))
      (let ((invocation
              (aitools/cli::%parse-argv-preserving-document-format
               app '("aitools" "doc" "set" "--format" "json"))))
        (expect invocation :to-be-truthy)))))

(describe "aitools CLI batch output argument insertion gap coverage"
  (it "skips equals-form, flag, and empty tokens before inserting output flags"
    (multiple-value-bind (app registry) (aitools/cli:build-app)
      (declare (ignore registry))
      (let* ((group (cl-cli:make-command :name "grp"))
             (leaf (cl-cli:make-command :name "leaf"))
             (invocation (cl-cli::%make-invocation
                          :command-path (list group leaf) :command leaf)))
        (cl-weave:with-mocked-functions
            (((symbol-function 'aitools/cli::%element-invocation)
              (lambda (&rest ignored) (declare (ignore ignored)) invocation))
             ((symbol-function 'aitools/cli::%batch-output-args)
              (lambda (&rest ignored) (declare (ignore ignored)) (list "--no-diff"))))
          (dolist (argv '(("grp" "--unknown-flag" "" "leaf")
                          ("grp" "--x=1" "leaf")
                          ("grp" "" "leaf")))
            (expect (aitools/cli::%batch-insert-output-args app argv '(:no-diff t))
                    :to-equal (append argv '("--no-diff")))))))))


(describe "aitools CLI batch output insertion branch gap coverage"
  (it "returns argv unchanged when there is no eligible node to insert before"
    (multiple-value-bind (app registry) (aitools/cli:build-app)
      (declare (ignore registry))
      (let ((argv '("write" "a.txt" "--content" "x")))
        (expect (aitools/cli::%batch-insert-output-args app argv nil) :to-equal argv)
        (expect (aitools/cli::%batch-insert-output-args app '("no-such-command") '(:no-diff t))
                :to-equal '("no-such-command")))))

  (it "takes the remaining-token drop paths before the command word"
    (let* ((group (cl-cli:make-command :name "grp"))
           (leaf (cl-cli:make-command :name "leaf"))
           (invocation (cl-cli::%make-invocation
                        :command-path (list group leaf) :command leaf)))
      (cl-weave:with-mocked-functions
          (((symbol-function 'aitools/cli::%element-invocation)
            (lambda (&rest ignored) (declare (ignore ignored)) invocation))
           ((symbol-function 'aitools/cli::%batch-output-args)
            (lambda (&rest ignored) (declare (ignore ignored)) (list "--no-diff"))))
        (expect (aitools/cli::%batch-insert-output-args
                 nil '("grp" "" "leaf") '(:no-diff t))
                :to-equal '("grp" "" "leaf" "--no-diff"))
        (expect (aitools/cli::%batch-insert-output-args
                 nil '("grp" "--x=1" "leaf") '(:no-diff t))
                :to-equal '("grp" "--x=1" "leaf" "--no-diff"))))))
