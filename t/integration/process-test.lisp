;;;; `run` and `wait`, driven through the real cl-cli
;;;; dispatch with production boundary context and real child processes (sh, sleep,
;;;; printf) in temporary directories. Package setup is in
;;;; t/support/process-test-support.lisp; shared temporary-directory and
;;;; workspace helpers are in t/support/workspace.lisp.
(in-package #:aitools.process.integration-test)
(defparameter *dummy-token* "ghp_abcdefghijklmnopqrstuvwxyz0123456789"
  "A GitHub-token-shaped dummy value in a format redaction detects, not a real secret.")

(defun dispatch-process-command (boundaries argv stdout stderr)
  "Dispatch `aitools ARGV` against the process commands bound to BOUNDARIES,
running a wait pattern query in this process. Returns the exit code."
  (let ((registry (aitools.protocol.application:make-command-registry)))
    (aitools.process.presentation:register-process-commands
     registry
     (cl-boundary-kit:boundary-context-with
      boundaries :jobs-wait-query
      (lambda (id pattern deadline)
        (aitools.process.application::%jobs-scan-pattern boundaries id pattern deadline))))
    (aitools/cli:dispatch (cl-cli:make-app :name "aitools"
                                           :commands (aitools/cli:finalize-app-commands registry))
                          registry (cons "aitools" argv) :stdout stdout :stderr stderr)))

(defun invoke (argv &key state-directory cwd jobs-state-path)
  "Dispatch `aitools ARGV` against the process commands with production
boundary context. CWD, when given, wires in a production workspace host whose working
directory is CWD. Returns (VALUES EXIT-CODE ENVELOPE), ENVELOPE parsed from
whichever stream the command wrote."
  (let* ((boundaries
           (aitools.process.composition::make-process-dependencies
            :state-directory-function (and state-directory (lambda () state-directory))
            :jobs-state-path jobs-state-path
            :workspace-host (and cwd (aitools.workspace.infrastructure:make-host-workspace-boundaries
                                      :current-directory (lambda () (string-right-trim "/" (namestring cwd)))))))
         (stdout (make-string-output-stream))
         (stderr (make-string-output-stream))
         (code (dispatch-process-command boundaries argv stdout stderr))
         (text (let ((out (get-output-stream-string stdout)))
                 (if (plusp (length out)) out (get-output-stream-string stderr)))))
    (values code (json-kit:parse text))))

(defun value (envelope &rest path)
  "Follow PATH (strings for object keys, integers for array indexes)."
  (reduce (lambda (node key) (if (integerp key) (aref node key) (gethash key node)))
          path :initial-value envelope))

(defun lines (envelope &rest path)
  (coerce (apply #'value envelope path) 'list))

(defun sh (script)
  (list "sh" "-c" script))

(defun program-on-path (name)
  "Return an absolute executable path for SBCL child fixtures. The Nix
sandbox exposes coreutils on PATH rather than at /bin/sleep; keeping NAME as
argv[0] preserves the command name for multi-call executables."
  (or (loop for directory in (uiop:split-string (or (uiop:getenv "PATH") "") :separator ":")
            for candidate = (and (plusp (length directory))
                                 (char= (char directory 0) #\/)
                                 (uiop:native-namestring
                                  (merge-pathnames name (uiop:ensure-directory-pathname directory))))
            when (and candidate
                      (uiop:file-exists-p candidate)
                      (not (uiop:directory-exists-p candidate))
                      (eql 0 (ignore-errors (sb-posix:access candidate sb-posix:x-ok))))
              return candidate)
      (error "~A is not on PATH" name)))

(defun file-octets (path)
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (let ((octets (make-array (file-length in) :element-type '(unsigned-byte 8))))
      (read-sequence octets in)
      octets)))

(defun stdout-to (root state target &rest argv)
  (invoke (list* "run" "--stdout-to" target "--" argv) :cwd root :state-directory state))

(describe "aitools run --stdout-to (integration)"
  (it "writes the child's stdout byte for byte to a new file inside the workspace"
    (call-with-process-workspace (lambda (root state)
      (declare (ignorable state))
      (multiple-value-bind (code envelope) (stdout-to root state "out.txt" "printf" "\\033[31mx\\ny\\n")
        (expect code :to-be 0)
        (expect (value envelope "stdout" "path") :to-equal "out.txt")
        (expect (value envelope "stdout" "bytes") :to-be 9)
        (expect (value envelope "stdout" "head") :to-be nil)
        (expect (coerce (file-octets (merge-pathnames "out.txt" root)) 'list)
                :to-equal '(27 91 51 49 109 120 10 121 10))))))

  (it "refuses an existing file and leaves it unchanged"
    (call-with-process-workspace (lambda (root state)
      (declare (ignorable state))
      (with-open-file (out (merge-pathnames "out.txt" root) :direction :output)
        (write-string "keep" out))
      (multiple-value-bind (code envelope) (stdout-to root state "out.txt" "printf" "new")
        (expect code :to-be 1)
        (expect (value envelope "error" "code") :to-equal "refusal.exists"))
      (expect (uiop:read-file-string (merge-pathnames "out.txt" root)) :to-equal "keep"))))

  (it "refuses a path outside the root, through a symlink, and inside .git"
    (call-with-process-workspace (lambda (root state)
      (declare (ignorable state))
      (let ((outside (merge-pathnames "../outside/" root)))
        (ensure-directories-exist outside)
        (sb-posix:symlink (string-right-trim "/" (namestring (truename outside)))
                          (namestring (merge-pathnames "link" root)))
        (ensure-directories-exist (merge-pathnames ".git/" root))
        (with-open-file (out (merge-pathnames ".git/HEAD" root) :direction :output)
          (write-line "ref: refs/heads/main" out))
        (dolist (target '("../outside/a.txt" "link/b.txt" ".git/c.txt"))
          (multiple-value-bind (code envelope) (stdout-to root state target "printf" "x")
            (expect code :to-be 1)
            (expect (value envelope "error" "code") :to-equal "refusal.outside-workspace")))
        (expect (directory (merge-pathnames "*.txt" outside)) :to-equal '())
        (expect (probe-file (merge-pathnames ".git/c.txt" root)) :to-be nil)))))

  (it "allows the mktemp area outside the root"
    (call-with-process-workspace (lambda (root state)
      (declare (ignorable state))
      (let ((target (namestring (merge-pathnames "tmp/run.out" (truename state)))))
        (multiple-value-bind (code envelope) (stdout-to root state target "printf" "ok")
          (expect code :to-be 0)
          (expect (value envelope "stdout" "bytes") :to-be 2))
        (expect (uiop:read-file-string target) :to-equal "ok")))))

  ;; `--root` is a global option the full aitools app adds, so the flow is
  ;; called directly, with the production boundary context this suite's INVOKE wires.
  (it "fails with environment.io, running nothing, when --root names a missing directory"
    (call-with-process-workspace (lambda (root state)
      (declare (ignorable state))
      (let* ((marker (merge-pathnames "ran" root))
             (result (aitools.protocol.application:call-with-command-result/k
                      (lambda (&rest continuations)
                        (apply #'aitools.process.application:run-command/k
                               (aitools.process.composition::make-process-dependencies :state-directory-function (lambda () state)
                                :workspace-host (aitools.workspace.infrastructure:make-host-workspace-boundaries :current-directory
                                                 (lambda () (string-right-trim "/" (namestring root)))))
                               (aitools.process.application:make-run-request
                                :argv (list "touch" (namestring marker)) :stdout-to "out.txt" :root "gone")
                               continuations))))
             (fields (aitools.protocol.application:command-result-fields result)))
        (expect (aitools.protocol.application:command-result-kind result) :to-be :error)
        (expect (getf fields :code) :to-equal "environment.io")
        (expect (eql 0 (search (format nil "cannot resolve the workspace root (not-found: ~A"
                                       (namestring (merge-pathnames "gone" root)))
                               (getf fields :message)))
                :to-be t)
        (expect (probe-file marker) :to-be nil))))))

(defun call-with-listener (function)
  (let ((socket (make-instance 'sb-bsd-sockets:inet-socket :type :stream :protocol :tcp)))
    (unwind-protect
         (progn
           (setf (sb-bsd-sockets:sockopt-reuse-address socket) t)
           (sb-bsd-sockets:socket-bind socket #(127 0 0 1) 0)
           (sb-bsd-sockets:socket-listen socket 4)
           (funcall function (nth-value 1 (sb-bsd-sockets:socket-name socket))))
      (sb-bsd-sockets:socket-close socket))))

(describe "aitools wait (integration)"
  (it "waits for a line that a child writes to a file later"
    (aitools.test.support:call-with-temporary-directory (lambda (directory)
      (let ((path (uiop:native-namestring (merge-pathnames "app.log" directory))))
        ;; SPAWN with no :ENVIRONMENT gives the child an empty environment, so
        ;; sh falls back to its built-in PATH; in the Nix build sandbox no
        ;; directory on it holds `sleep`, the sleep failed, and the lines were
        ;; written at once. The child gets this process's environment.
        (process-kit:spawn "/bin/sh" (list "-c" (format nil "sleep 0.3; echo booting > '~A'; echo ready on 8080 >> '~A'" path path))
                           :environment (sb-ext:posix-environ))
        (multiple-value-bind (code envelope)
            (invoke (list "wait" "--file" path "--pattern" "^ready" "--timeout" "10s"))
          (expect code :to-be 0)
          (expect (value envelope "line") :to-equal "ready on 8080")
          (expect (>= (value envelope "elapsed_ms") 200) :to-be t))))
    :prefix "aitools-process"))

  (it "resolves a relative --file against the working directory, not the process's"
    (aitools.test.support:call-with-temporary-directory (lambda (directory)
      (with-open-file (out (merge-pathnames "app.log" directory) :direction :output)
        (format out "booting~%ready on 8080~%"))
      (multiple-value-bind (code envelope)
          (invoke (list "wait" "--file" "app.log" "--pattern" "^ready" "--timeout" "2s") :cwd directory)
        (expect code :to-be 0)
        (expect (value envelope "line") :to-equal "ready on 8080")))
    :prefix "aitools-process"))

  (it "waits for a listening TCP port"
    (call-with-listener
     (lambda (port)
       (multiple-value-bind (code envelope) (invoke (list "wait" "--port" (princ-to-string port) "--timeout" "5s"))
         (expect code :to-be 0)
         (expect (value envelope "port") :to-be port)))))

  (it "fails with environment.timeout, exit 1, when nothing listens"
    (let ((port (call-with-listener #'identity)))
      (multiple-value-bind (code envelope) (invoke (list "wait" "--port" (princ-to-string port) "--timeout" "300ms"))
        (expect code :to-be 1)
        (expect (value envelope "error" "code") :to-equal "environment.timeout"))))

  (it "waits out --duration"
    (multiple-value-bind (code envelope) (invoke (list "wait" "--duration" "200ms"))
      (expect code :to-be 0)
      (expect (>= (value envelope "elapsed_ms") 200) :to-be t))))

(describe "run stdout state boundary"
  (it "rejects another workspace temporary directory inside the workspace"
    (call-with-process-workspace
     (lambda (root unused-state)
       (declare (ignore unused-state))
       (let* ((state (merge-pathnames "aitools/current/" root))
              (sibling (merge-pathnames "aitools/other/tmp/out.txt" root)))
         (ensure-directories-exist (merge-pathnames "tmp/" state))
         (ensure-directories-exist sibling)
         (multiple-value-bind (code envelope) (stdout-to root state (namestring sibling) "printf" "x")
           (expect code :to-be 1)
           (expect (value envelope "error" "code") :to-equal "refusal.outside-workspace"))
         (expect (probe-file sibling) :to-be nil))))))
