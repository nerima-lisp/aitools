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

(describe "aitools CLI json output length gap coverage"
  (it "measures string escapes and rejects surrogates"
    (expect (%json-length (string #\")) :to-be 4)
    (expect (%json-length (format nil "~C~C" #\" #\\)) :to-be 6)
    (expect (%json-length (string #\Newline)) :to-be 4)
    (expect (%json-length (string (code-char 1))) :to-be 8)
    (expect (%json-length "é") :to-be 3)
    (expect (%json-length (string (code-char #xd800))) :to-be nil))

  (it "measures integers and ratios"
    (expect (%json-length 42) :to-be 2)
    (expect (%json-length -42) :to-be 3)
    (expect (%json-length (expt 2 100) 1) :to-be 2)
    (expect (%json-length 1/2) :to-be 3)
    (expect (%json-length -1/2) :to-be 4)
    (expect (%json-length 1/5) :to-be 3)
    (expect (%json-length 3/8) :to-be 5)
    (expect (%json-length 123/8) :to-be 6)
    (expect (%json-length 1/3) :to-be nil)
    (expect (%json-length 1/16 2) :to-be 3)
    (expect (%json-length (/ 1025 2) 1) :to-be 2))

  (it "measures finite floats and rejects infinities"
    (expect (%json-length 1.5d0)
            :to-be (length (let ((*print-readably* t) (*print-pretty* nil)
                                 (*read-default-float-format* 'double-float))
                             (write-to-string 1.5d0))))
    (expect (%json-length 1.5f0)
            :to-be (length (let ((*print-readably* t) (*print-pretty* nil)
                                 (*read-default-float-format* 'single-float))
                             (write-to-string 1.5f0))))
    (expect (%json-length sb-ext:double-float-positive-infinity) :to-be nil))

  (it "measures arrays and rejects unmeasurable lists"
    (expect (%json-length (list 1 2 3)) :to-be 7)
    (expect (%json-length (vector 1 2 3)) :to-be 7)
    (expect (%json-length (vector)) :to-be 2)
    (let ((x (list 1)))
      (setf (cdr x) x)
      (expect (%json-length x) :to-be nil))
    (expect (%json-length (cons 1 2)) :to-be nil)
    (expect (%json-length nil) :to-be 2)
    (expect (%json-length (make-list 1000001)) :to-be nil))

  (it "measures objects and rejects malformed ones"
    (expect (%json-length (aitools.protocol.domain:json-object-from-alist
                           (list (cons "a" 1))))
            :to-be 7))

  (it "measures hash tables and rejects bad or duplicate keys"
    (let ((table (make-hash-table :test #'equal)))
      (setf (gethash "a" table) 1)
      (expect (%json-length table) :to-be 7))
    (let ((table (make-hash-table :test #'equal)))
      (setf (gethash 7 table) 1)
      (expect (%json-length table) :to-be nil))
    (let ((table (make-hash-table :test #'eq)))
      (setf (gethash (copy-seq "a") table) 1
            (gethash (copy-seq "a") table) 2)
      (expect (%json-length table) :to-be nil)))

  (it "rejects cycles and over-deep nesting"
    (let ((v (vector nil nil))
          (completed nil)
          (timed-out nil))
      (setf (aref v 0) v (aref v 1) v)
      (handler-case
          (sb-ext:with-timeout 1
            (expect (%json-length v) :to-be nil)
            (setf completed t))
        (sb-ext:timeout () (setf timed-out t)))
      (expect timed-out :to-be nil)
      (expect completed :to-be t))
    (let ((v nil))
      (dotimes (i 514 v) (setf v (vector v)))
      (expect (%json-length v) :to-be nil))))

(describe "aitools CLI child envelope size gap coverage"
  (it "reports a writer serialization error when the measured size is unknown"
    (let ((value (make-string 16777216 :initial-element #\a)))
      (cl-weave:with-mocked-functions
          (((symbol-function 'aitools/cli::%json-output-length)
            (lambda (value limit)
              (declare (ignore value limit))
              nil)))
        (let ((condition
                (handler-case
                    (progn (aitools/cli::%check-child-envelope-size value) nil)
                  (aitools.protocol.infrastructure:envelope-too-large (condition) condition))))
          (expect condition :to-be-truthy))))))

(describe "aitools CLI batch element problem gap coverage"
  (it "names the commands that do not support --tx under batch --atomic"
    (aitools.test.support:with-workspace (*root* state-home :chdir t)
      (declare (ignore state-home))
      (%gap-put *root* "a.txt" "one")
      (multiple-value-bind (code envelope)
          (%gap-run-batch *root* (list (list "history")) "--atomic")
        (expect code :to-be 1)
        (expect (%gap-value envelope "error" "message")
                :to-contain "does not support --tx under batch --atomic"))))

  (it "inserts tx after a global flag and skips equals-form global values"
    (multiple-value-bind (app registry) (aitools/cli:build-app)
      (declare (ignore registry))
      (expect (member "--tx" (aitools/cli::%with-tx app '("--trace" "tx" "status") "tx-gap")
                      :test #'string=)
              :to-be-truthy)
      (expect (member "--tx" (aitools/cli::%with-tx app '("--root=/tmp" "tx" "status") "tx-gap")
                      :test #'string=)
              :to-be-truthy))))

(describe "aitools CLI document-format parser gap coverage"
  (it "tolerates an empty token and flags after the leaf command"
    (multiple-value-bind (app registry) (aitools/cli:build-app)
      (declare (ignore registry))
      (let ((invocation
              (aitools/cli::%parse-argv-preserving-document-format
               app '("aitools" "doc" "fmt" "" "--format=json"))))
        (expect (cl-cli:option-value invocation :format) :to-equal "json"))
      (let ((invocation
              (aitools/cli::%parse-argv-preserving-document-format
               app '("aitools" "doc" "fmt" "x" "--format=json" "-h"))))
        (expect (cl-cli:option-value invocation :format) :to-equal "json")))))

(describe "aitools CLI workspace-context gap coverage"
  (it "returns nil when the real path does not match the recorded root"
    (let* ((root (aitools.workspace.domain:make-workspace-root
                  :path "/work" :real "/work"))
           (host (aitools.workspace.infrastructure:make-host-workspace-boundaries)))
      (cl-weave:with-mocked-functions
          (((symbol-function 'aitools.workspace.application:resolve-real-path)
            (lambda (host path) (declare (ignore host path)) nil)))
        (expect (aitools/cli::%workspace-root-identity host root) :to-be nil))))

  (it "returns nil when the directory entry has no device"
    (let* ((root (aitools.workspace.domain:make-workspace-root
                  :path "/work" :real "/work"))
           (host (aitools.workspace.infrastructure:make-host-workspace-boundaries))
           (entry (aitools.workspace.domain:make-workspace-entry
                   :name "work" :kind :directory :device nil :inode 1)))
      (cl-weave:with-mocked-functions
          (((symbol-function 'aitools.workspace.application:resolve-real-path)
            (lambda (host path) (declare (ignore host path)) "/work"))
           ((symbol-function 'aitools.workspace.application:host-stat)
            (lambda (host path) (declare (ignore host path)) entry)))
        (expect (aitools/cli::%workspace-root-identity host root) :to-be nil))))

  (it "keeps recovery dirty on busy and recovery-error outcomes"
    (let ((aitools/cli::*batch-recovered-root* "r")
          (aitools/cli::*batch-recovered-identity* 'ident)
          (aitools/cli::*invocation-root-identity* 'ident)
          (aitools/cli::*batch-recovery-dirty* t))
      (dolist (outcome (list :busy (cons :recovery-error (make-condition (quote simple-error) :format-control "boom"))))
        (cl-weave:with-mocked-functions
            (((symbol-function 'aitools/cli::%recover-invocation-workspace)
              (lambda (root timeout)
                (declare (ignore root timeout))
                outcome)))
          (expect (aitools/cli::%recover-invocation-if-needed "r" 100) :to-equal outcome)
          (expect aitools/cli::*batch-recovery-dirty* :to-be t)))
    (let ((aitools/cli::*batch-recovered-root* "r")
          (aitools/cli::*batch-recovered-identity* 'ident)
          (aitools/cli::*invocation-root-identity* 'ident)
          (aitools/cli::*batch-recovery-dirty* t))
      (cl-weave:with-mocked-functions
          (((symbol-function 'aitools/cli::%recover-invocation-workspace)
            (lambda (root timeout) (declare (ignore root timeout)) nil)))
        (expect (aitools/cli::%recover-invocation-if-needed "r" 100) :to-be nil)
        (expect aitools/cli::*batch-recovery-dirty* :to-be nil)))))
)
