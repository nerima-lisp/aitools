;;;;
;;;; The `sys` and `time` commands through cl-cli parsing and the composition
;;;; root's dispatch, against a fake boundary context: argv in, one JSON envelope and an
;;;; exit code out.
(in-package #:aitools.env.test)

(defun dispatch-env (boundaries &rest argv)
  "(VALUES EXIT-CODE STDOUT STDERR) for `aitools ARGV...`."
  (let ((registry (aitools.protocol.application:make-command-registry)))
    (aitools.env.presentation:register-env-commands registry boundaries)
    (let ((app (cl-cli:make-app :name "aitools" :version "0.0.0" :require-command t
                                :commands (aitools/cli:finalize-app-commands registry)))
          (stdout (make-string-output-stream))
          (stderr (make-string-output-stream)))
      (values (aitools/cli:dispatch app registry (cons "aitools" argv) :stdout stdout :stderr stderr)
              (get-output-stream-string stdout)
              (get-output-stream-string stderr)))))

(defun json-field (text name)
  (let ((document (json-kit:parse text)))
    (gethash name document)))
(defun check-tool-dispatch (name milliseconds &optional (timeout (format nil "~Dms" milliseconds)))
  (let* ((seen nil)
         (path (concatenate 'string "/b/" name))
         (host (make-fake-host
                :programs (list (cons path (lambda (arguments timeout)
                                             (setf seen (list arguments timeout))
                                             (values :exited 0 "version" "")))))))
    (multiple-value-bind (code stdout)
        (dispatch-env (make-fake-env-boundaries :environment '(("PATH" . "/b"))
                                                :executables (list path) :host host)
                      "sys" "tools" name "--timeout" timeout)
      (expect code :to-be 0)
      (expect (json-field stdout "total") :to-be 1)
      (expect (gethash "name" (aref (json-field stdout "items") 0)) :to-equal name)
      (expect seen :to-equal (list (if (string= name "go") (list "version") (list "--version"))
                                     (/ milliseconds 1000))))))
(defun check-convert-options-dispatch (day hours)
  (let ((seen nil)
        (value (format nil "2026-01-~2,'0DT00:00:00Z" day))
        (addition (format nil "~Dh" hours)))

    (cl-weave:with-mocked-functions
        (((symbol-function 'aitools.env.application:time-convert/k)
          (lambda (boundaries input &key to add sub tz on-ok on-error)
            (declare (ignore boundaries on-error))
            (setf seen (list input to add sub tz))
            (funcall on-ok
                     (list (cons "input" input) (cons "input_format" "iso8601")
                           (cons "to" to) (cons "result" 42) (cons "timezone" tz))))))
      (multiple-value-bind (code stdout stderr)
          (dispatch-env (make-fake-env-boundaries) "time" "convert" value
                        "--to" "epoch_s" "--add" "1d" "--add" addition
                        "--sub" "15m" "--tz" "UTC")
        (expect code :to-be 0)
        (expect stderr :to-equal "")
        (expect seen :to-equal (list value "epoch_s" (list "1d" addition) '("15m") "UTC"))
        (expect (json-field stdout "input") :to-equal value)
        (expect (json-field stdout "status") :to-equal "ok")
        (expect (json-field stdout "command") :to-equal "time convert")
        (expect (json-field stdout "input_format") :to-equal "iso8601")
        (expect (json-field stdout "to") :to-equal "epoch_s")
        (expect (json-field stdout "timezone") :to-equal "UTC")
        (expect (json-field stdout "result") :to-be 42)))))
(defun check-port-dispatch (port)
  (let* ((output (format nil "p123~%cworker~%f1~%tIPv4~%n*:~D~%" port))
         (host (make-fake-host :programs (list (cons "/usr/sbin/lsof" (exits-with output))))))
    (multiple-value-bind (code stdout)
        (dispatch-env (make-fake-env-boundaries :host host) "sys" "ports")
      (expect code :to-be 0)
      (expect (json-field stdout "total") :to-be 1)
      (expect (gethash "port" (aref (json-field stdout "items") 0)) :to-be port))))

(describe "aitools.env.presentation commands end to end"
  (describe "sys info dispatch"
    (cl-weave:it-property "reports generated disk capacity"
        ((available (cl-weave:gen-integer :min 0 :max 100000))
         (used (cl-weave:gen-integer :min 0 :max 100000)))
      (let ((total (+ available used)))
        (multiple-value-bind (code stdout)
            (dispatch-env (metrics-boundaries :space (list total available)) "sys" "info")
          (expect code :to-be 0)
          (expect (json-field stdout "command") :to-equal "sys info")
          (expect (json-field stdout "cpus") :to-be #+linux 2 #+darwin 16)
          (expect (gethash "total" (json-field stdout "disk")) :to-be total)
          (expect (gethash "available" (json-field stdout "disk")) :to-be available))))
    (it "reports zero, full, and the original disk capacities"
      (dolist (space '((0 0) (1 0) (1 1) (1000 400) (100000 0) (100000 100000)))
        (multiple-value-bind (code stdout)
            (dispatch-env (metrics-boundaries :space space) "sys" "info")
          (expect code :to-be 0)
          (expect (gethash "total" (json-field stdout "disk")) :to-be (first space))
          (expect (gethash "available" (json-field stdout "disk")) :to-be (second space))))))

  (describe "sys tools dispatch"
    (cl-weave:it-property "passes generated names and timeouts to the probe"
        ((name (cl-weave:gen-string :min-length 1 :max-length 12
                                    :alphabet "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789"))
         (milliseconds (cl-weave:gen-integer :min 1 :max 5000)))
      (check-tool-dispatch name milliseconds))
    (it "passes the minimum timeout, the original two-second case, and go version arguments"
      (check-tool-dispatch "git" 1)
      (check-tool-dispatch "git" 2000 "2s")
      (check-tool-dispatch "go" 1)))

  (describe "sys ports dispatch"
    (cl-weave:it-property "reports generated listening ports"
        ((port (cl-weave:gen-integer :min 1 :max 65535)))
      (check-port-dispatch port))
    (it "reports boundary ports and every port in the original fixture"
      (dolist (port '(1 32768 65535))
        (check-port-dispatch port))
      (multiple-value-bind (code stdout)
          (dispatch-env (make-fake-env-boundaries :host (darwin-host)) "sys" "ports")
        (expect code :to-be 0)
        (expect (json-field stdout "total") :to-be 4))))

  (it "reports partial ports and snapshot JSON for either missing Linux family"
    (dolist (case (list (list "/proc/net/tcp" *proc-net-tcp-text* "ipv6" "/proc/net/tcp6")
                        (list "/proc/net/tcp6" *proc-net-tcp6-text* "ipv4" "/proc/net/tcp")))
      (destructuring-bind (available text missing-family missing-path) case
        (let ((boundaries (make-fake-env-boundaries :identity *linux-identity*
                                                    :files (list (cons available text)))))
          (multiple-value-bind (code stdout stderr) (dispatch-env boundaries "sys" "ports")
            (expect code :to-be 3)
            (expect stderr :to-equal "")
            (expect (json-field stdout "status") :to-equal "partial")
            (expect (json-field stdout "total") :to-be 2)
            (expect (gethash missing-family (json-field stdout "coverage")) :to-equal "source_unavailable")
            (expect (aref (json-field stdout "source_unavailable") 0) :to-equal missing-path))
          (multiple-value-bind (code stdout) (dispatch-env boundaries "sys" "snapshot")
            (expect code :to-be 3)
            (expect (gethash "status" (gethash "ports" (json-field stdout "sections")))
                    :to-equal "partial"))))))

  (it "reports each whole-minute difference in the second hour"
    (loop for minute from 0 to 59
          for ending = (format nil "2026-03-08T01:~2,'0D:00Z" minute)
          do (multiple-value-bind (code stdout)
                 (dispatch-env (make-fake-env-boundaries) "time" "diff"
                               "2026-03-08T00:00:00Z" ending)
               (expect code :to-be 0)
               (expect (json-field stdout "diff_ms") :to-be (+ 3600000 (* minute 60000)))
               (expect (json-field stdout "human")
                       :to-equal (if (zerop minute) "1h" (format nil "1h~Dm" minute))))))

  (it "refuses to register a command whose schema data is missing"
    (expect (handler-case (aitools.env.presentation::%schema-data "sys.no-such-command")
              (error (condition) (princ-to-string condition)))
            :to-equal "no env schema data for \"sys.no-such-command\"")))

(describe "aitools.env.presentation flow adapters"
  (describe "time convert options"
    (it "forwards every January date and one through nine hours in order"
      (loop for day from 1 to 31
            do (loop for hours from 1 to 9
                     do (check-convert-options-dispatch day hours))))))
(describe "aitools.env.presentation command definition macro"
  (it "expands command names, groups, builders, and schemas"
    (let* ((expansion
             (macroexpand-1
              (quote (aitools.env.presentation::define-env-command
                      "sys.info" "sys"
                      (function aitools.env.presentation::%sys-info-command)))))
           (attributes (third expansion)))
      (expect (first expansion)
              :to-be (quote aitools.protocol.application:define-command))
      (expect (second expansion) :to-equal "sys.info")
      (expect (getf attributes :group) :to-equal "sys")
      (expect (getf attributes :command-builder)
              :to-equal (quote (function aitools.env.presentation::%sys-info-command)))
      (expect (first (getf attributes :schema))
              :to-be (quote aitools.env.presentation::%schema))
      (expect (second (getf attributes :schema)) :to-equal "sys.info"))))
