(in-package #:aitools.env.test)
(defun check-dst-convert-dispatch (minute)
  (multiple-value-bind (code stdout stderr)
      (dispatch-env (make-fake-env-boundaries) "time" "convert"
                    (format nil "2026-03-08T01:~2,'0D:00" minute)
                    "--tz" "America/New_York" "--add" "1h")
    (expect code :to-be 0)
    (expect stderr :to-equal "")
    (expect (json-field stdout "result")
            :to-equal (format nil "2026-03-08T03:~2,'0D:00-04:00" minute))
    (expect (json-field stdout "command") :to-equal "time convert")))

(describe "aitools.env.presentation commands"
  #+linux
  (it "reports each Linux network fixture limit"
    (loop for limit from 1 to 3
          do (multiple-value-bind (code stdout stderr)
                 (dispatch-env
                  (make-fake-env-boundaries
                   :identity (list "Linux" "test" "generic")
                   :files (list (cons "/proc/net/dev" *network-linux-text*)))
                  "sys" "network" "--limit" (write-to-string limit))
               (expect code :to-be (if (< limit 2) 3 0))
               (expect stderr :to-equal "")
               (expect (json-field stdout "source") :to-equal "/proc/net/dev")
               (expect (length (json-field stdout "items")) :to-be (min limit 2))
               (expect (gethash "rx_bytes" (aref (json-field stdout "items") 0)) :to-be 700))))
  #+darwin
  (it "reports each Darwin network fixture limit"
    (loop for limit from 1 to 3
          do (let ((host (make-fake-host
                          :programs (list (cons "/usr/sbin/netstat"
                                                (exits-with *network-darwin-text*))))))
               (multiple-value-bind (code stdout stderr)
                   (dispatch-env (make-fake-env-boundaries :host host)
                                 "sys" "network" "--limit" (write-to-string limit))
                 (expect code :to-be (if (< limit 2) 3 0))
                 (expect stderr :to-equal "")
                 (expect (json-field stdout "status") :to-equal (if (< limit 2) "partial" "ok"))
                 (expect (json-field stdout "source") :to-equal "netstat -ibn")
                 (expect (json-field stdout "total") :to-be 2)
                 (expect (length (json-field stdout "items")) :to-be (min limit 2))
                 (expect (gethash "name" (aref (json-field stdout "items") 0)) :to-equal "a0")
                 (expect (gethash "rx_bytes" (aref (json-field stdout "items") 0)) :to-be 700)
                 (expect (fake-host-runs host)
                         :to-equal (list (list "/usr/sbin/netstat" (list "-ibn"))))))))
  (cl-weave:it-property "emits generated disk paths and capacities"
      ((suffix (cl-weave:gen-string :min-length 1 :max-length 20 :alphabet "abc 漢012"))
       (available (cl-weave:gen-integer :min 0 :max 100000))
       (used (cl-weave:gen-integer :min 0 :max 100000)))
    (let ((path (concatenate 'string "/fixture/" suffix)))
      (multiple-value-bind (code stdout)
          (dispatch-env (make-fake-env-boundaries :space (list (+ available used) available))
                        "sys" "disk" path)
        (expect code :to-be 0)
        (expect (json-field stdout "path") :to-equal path)
        (expect (json-field stdout "units") :to-equal "bytes")
        (expect (json-field stdout "total_bytes") :to-be (+ available used))
        (expect (json-field stdout "available_bytes") :to-be available))))
  (it "reports metrics JSON at every fixture limit"
    (loop for limit from 1 to 4
          do (multiple-value-bind (code stdout stderr)
                 (dispatch-env (metrics-boundaries) "sys" "metrics" "--limit" (write-to-string limit))
               (expect code :to-be (if (< limit 3) 3 0))
               (expect stderr :to-equal "")
               (expect (json-field stdout "status")
                       :to-equal (if (< limit 3) "partial" "ok"))
               (expect (json-field stdout "sample_interval_ms") :to-be 1000)
               (expect (length (json-field stdout "items")) :to-be (min limit 3))
               (expect (gethash "rss_bytes" (aref (json-field stdout "items") 0)) :to-be 102400))))
  (it "rejects a zero metrics limit"
    (expect (dispatch-env (metrics-boundaries) "sys" "metrics" "--limit" "0") :to-be 1))
  (describe "snapshot timeout dispatch"
    (cl-weave:it-property "reports generated configured timeouts"
        ((milliseconds (cl-weave:gen-integer :min 1 :max 10000)))
      (multiple-value-bind (code stdout)
          (dispatch-env (make-fake-env-boundaries) "sys" "snapshot"
                        "--timeout" (format nil "~Dms" milliseconds))
        (expect code :to-be 3)
        (expect (json-field stdout "overall_timeout_ms") :to-be milliseconds)
        (expect (json-field stdout "deadline_reached") :to-be json-kit:+json-false+)))
    (it "accepts minimum, midpoint, maximum, and one-second timeouts"
      (dolist (case '(("1ms" 1) ("2ms" 2) ("1s" 1000) ("5000ms" 5000) ("10000ms" 10000)))
        (multiple-value-bind (code stdout)
            (dispatch-env (make-fake-env-boundaries) "sys" "snapshot" "--timeout" (first case))
          (expect code :to-be 3)
          (expect (json-field stdout "overall_timeout_ms") :to-be (second case)))))
    (it "uses the default timeout and rejects malformed durations"
      (multiple-value-bind (code stdout stderr)
          (dispatch-env (make-fake-env-boundaries) "sys" "snapshot" "--port-limit" "1")
        (expect code :to-be 3)
        (expect stderr :to-equal "")
        (expect (json-field stdout "scope") :to-equal "host")
        (expect (json-field stdout "overall_timeout_ms") :to-be 600000)
        (expect (json-field stdout "deadline_reached") :to-be json-kit:+json-false+)
        (expect (hash-table-p (json-field stdout "sections")) :to-be t))
      (expect (dispatch-env (make-fake-env-boundaries) "sys" "snapshot" "--timeout" "soon")
              :to-be 1)))
  (it "registers all sys and time commands with schemas"
    (let ((registry (aitools.protocol.application:make-command-registry)))
      (aitools.env.presentation:register-env-commands registry (make-fake-env-boundaries))
      (expect (mapcar #'aitools.protocol.domain:command-schema-name
                      (aitools.protocol.application:all-command-schemas registry))
              :to-equal '("sys.info" "sys.env" "sys.tools" "sys.procs" "sys.metrics" "sys.network" "sys.disk" "sys.ports" "sys.snapshot"
                          "time.now" "time.convert" "time.diff"))))

  (it "converts every minute across the DST boundary"
    (loop for minute from 0 to 59
          do (check-dst-convert-dispatch minute)))

  (describe "time now dispatch"
    (cl-weave:it-property "preserves generated clock values and the selected timezone"
        ((delta (cl-weave:gen-integer :min 0 :max 86400000)))
      (let ((now (+ *fake-epoch-milliseconds* delta)))
        (multiple-value-bind (code stdout)
            (dispatch-env (make-fake-env-boundaries :now now) "time" "now" "--tz" "Asia/Tokyo")
          (expect code :to-be 0)
          (expect (json-field stdout "timezone") :to-equal "Asia/Tokyo")
          (expect (json-field stdout "epoch_ms") :to-be now))))
    (it "preserves the baseline clock value"
      (multiple-value-bind (code stdout)
          (dispatch-env (make-fake-env-boundaries) "time" "now" "--tz" "Asia/Tokyo")
        (expect code :to-be 0)
        (expect (json-field stdout "timezone") :to-equal "Asia/Tokyo")
        (expect (json-field stdout "epoch_ms") :to-be *fake-epoch-milliseconds*))))

  (it "writes input.syntax-error to stderr with exit 1"
    (multiple-value-bind (code stdout stderr) (dispatch-env (make-fake-env-boundaries) "time" "convert" "not-a-time")
      (expect code :to-be 1)
      (expect stdout :to-equal "")
      (expect (gethash "code" (json-field stderr "error")) :to-equal "input.syntax-error")))
  (it "reports an out-of-range formatted year with exit 1"
    (multiple-value-bind (code stdout stderr)
        (dispatch-env (make-fake-env-boundaries) "time" "convert" "253402300799999" "--tz" "Asia/Tokyo")
      (expect code :to-be 1)
      (expect stdout :to-equal "")
      (expect (gethash "code" (json-field stderr "error")) :to-equal "input.syntax-error")
      (expect (gethash "message" (json-field stderr "error"))
              :to-equal "formatted time is outside years 0000-9999")))

  (it "rejects an unknown --to value as argument.invalid"
    (expect (dispatch-env (make-fake-env-boundaries) "time" "convert" "now" "--to" "rfc2822") :to-be 1))

  (progn
    (flet ((env-json-mask-p (suffix alter)
             (let ((secret (concatenate 'string "secretvalue" suffix))
                   (visible (concatenate 'string "editor" suffix)))
               (multiple-value-bind (code stdout)
                   (dispatch-env (make-fake-env-boundaries
                                  :environment (list (cons "API_TOKEN" secret) (cons "EDITOR" visible)))
                                 "sys" "env")
                 (let* ((actual (funcall alter stdout secret))
                        (items (json-field actual "items")))
                   (and (= code 0) (null (search secret actual))
                        (equal (gethash "value" (aref items 0)) "[REDACTED_SECRET]")
                        (equal (gethash "value" (aref items 1)) visible)))))))
      (cl-weave:it-property "masks generated secret values in sys env JSON"
          ((suffix (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "abc123")))
        (expect (env-json-mask-p suffix (lambda (stdout secret) (declare (ignore secret)) stdout)) :to-be-truthy))
      (it "masks generated secret values in sys env JSON broken emits original value"
        (let ((broken (env-json-mask-p "1"
                        (lambda (stdout secret)
                          (let ((mutant (json-kit:parse stdout)))
                            (setf (gethash "value" (aref (gethash "items" mutant) 0)) secret)
                            (json-kit:stringify mutant))))))
          (expect broken :to-be-falsy)))))

  (it "reports partial and complete process envelopes at each fixture limit"
    (loop for limit from 1 to 4
          do (multiple-value-bind (code stdout)
                 (dispatch-env (make-fake-env-boundaries :host (darwin-host))
                               "sys" "procs" "--limit" (write-to-string limit))
               (expect code :to-be (if (< limit 3) 3 0))
               (expect (json-field stdout "status")
                       :to-equal (if (< limit 3) "partial" "ok"))
               (expect (length (json-field stdout "items")) :to-be (min limit 3))))))
