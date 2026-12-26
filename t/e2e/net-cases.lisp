(in-package #:aitools.e2e.test)
(defvar *net-e2e-binary* nil)
(defparameter +net-e2e-timeout-seconds+ 1)
(defparameter +net-e2e-timeout-margin-seconds+ 1)
(defparameter +net-e2e-watchdog-seconds+ 4)

(defparameter +net-e2e-body-alphabet+
  "abcXYZ09 é日本"
  "Characters the row 42 property generates in each response-body line: ASCII,
spaces, and non-ASCII. LF only separates generated lines (no CR), so the
generated line list and NET GET's line split have one meaning.")

(defun net-e2e-binary ()
  (or *net-e2e-binary*
      (setf *net-e2e-binary* (build-net-e2e-binary))))

(defun build-net-e2e-binary ()
  (let* ((directory (scratch-path "net-e2e-build/"))
         (target (merge-pathnames "aitools-net-e2e" directory))
         (fasl-directory (merge-pathnames "fasl/" directory))
         (script
           (asdf:system-relative-pathname
            "aitools" "t/e2e/fixtures/net-cli-build.lisp"))
         (result
           (run-process (native sb-ext:*runtime-pathname*)
             (list "--non-interactive"
                   "--no-sysinit"
                   "--no-userinit"
                   "--disable-debugger"
                   "--load"
                   (native script))
             :environment
             (environment-with
              `(("AITOOLS_E2E_NET_CLI_OUTPUT" . ,(native target))
                ("AITOOLS_E2E_NET_CLI_FASL" . ,(native fasl-directory))))
             :timeout-seconds +build-timeout-seconds+)))
    (unless (and (eql (result-exit-code result) 0) (probe-file target))
      (fail "~A"
            (format nil "building the net e2e CLI failed (exit ~A): ~A~%~A"
                    (result-exit-code result)
                    (utf8 (result-stdout result))
                    (utf8 (result-stderr result)))))
    target))
(eval-when (:load-toplevel)
  ;; Keep the cold binary build outside the per-spec timeout.
  (unless (equal (uiop:getenv "AITOOLS_COVERAGE") "compile")
    (setf *net-e2e-binary* (build-net-e2e-binary))))

(defmacro define-net-row-case ((row name &key foreign) (workspace) &body body)
  (let ((title (format nil "row ~2,'0D: ~A" row name)))
    `(progn
       (note-row-case ,row ,title ',foreign)
       (describe ,(format nil "aitools e2e row ~2,'0D" row)
         (it ,title
           (with-progress (,title)
             (let ((*current-case* (list ,row ,title))
                   (*binary* (net-e2e-binary)))
               (aitools-binary)
               (call-with-workspace
                (lambda (,workspace)
                  (declare (ignorable ,workspace))
                  ,@body)))))))))

(defmacro define-net-row-property ((row name &key foreign) (workspace) trials
                                   bindings &body body)
  "Like DEFINE-NET-ROW-CASE, but a generated property over the fixture CLI.
TRIALS is the cl-weave property-test count this case's process cost allows."
  (let ((title (format nil "row ~2,'0D: ~A" row name)))
    `(progn
       (note-row-case ,row ,title ',foreign)
       (describe ,(format nil "aitools e2e row ~2,'0D" row)
         (cl-weave:around-each (next)
           (let ((cl-weave:*property-test-count* ,trials))
             (funcall next)))
         (cl-weave:it-property ,title ,bindings
           (let ((*current-case* (list ,row ,title))
                 (*oracle-log* '())
                 (*binary* (net-e2e-binary)))
             (aitools-binary)
             (call-with-workspace
              (lambda (,workspace)
                (declare (ignorable ,workspace))
                ,@body))))))))

(define-net-row-case (42 "net get and net head report the fixed fixture status and headers"
                         :foreign ("curl" "WebFetch")) (ws)
  (let ((url "https://fixture.invalid/resource"))
    (expect (jget (run-ok ws (list "net" "get" url)) "http_status") :to-be 200)
    (let ((head-envelope (run-ok ws (list "net" "head" url))))
      (expect (jget head-envelope "headers" 0 "name") :to-equal "Content-Type")
      (expect (jget head-envelope "headers" 0 "value") :to-equal "text/plain")
      (expect (jget head-envelope "http_status") :to-be 200))))

;; Each trial runs one aitools process (net get); the fixed-status case above
;; runs one net get and one net head. Twelve trials plus that case run 14 CLI
;; processes for this row.
(define-net-row-property (42 "curl and WebFetch GET and HEAD use net get and net head"
                             :foreign ("curl" "WebFetch")) (ws) 12
    ((lines (cl-weave:gen-list
             (cl-weave:gen-string :min-length 0 :max-length 16
                                  :alphabet +net-e2e-body-alphabet+)
             :min-length 0 :max-length 3))
     (trailing (cl-weave:gen-boolean)))
  (let* ((joined (format nil "~{~A~^~%~}" lines))
         ;; A final LF never starts another line, so the fixture appends one
         ;; only when the lines model needs it: an empty last line keeps its
         ;; place, and TRAILING supplies the final-LF shape.
         (final-newline (and lines
                             (or trailing
                                 (string= (car (last lines)) ""))))
         (url "https://fixture.invalid/resource")
         (envelope
           (run-ok ws (list "net" "get" url)
                   :env (list (cons "AITOOLS_E2E_NET_RESPONSE_MODE" "body")
                              (cons "AITOOLS_E2E_NET_RESPONSE_BODY" joined)
                              (cons "AITOOLS_E2E_NET_RESPONSE_NEWLINE"
                                    (if final-newline "1" "0"))))))
    (expect (jlist (jget envelope "lines")) :to-equal lines)
    (expect (jget envelope "total_lines") :to-be (length lines))
    (expect (jget envelope "truncated") :to-be nil)))

;; The old resolved fixture address pins the zero-heavy uncompressed AAAA text.
(define-net-row-case (43 "net resolve renders the old fixture AAAA uncompressed"
                         :foreign ("dig" "nslookup")) (ws)
  (let* ((envelope (run-ok ws '("net" "resolve" "fixture.example")
                           :env '(("AITOOLS_E2E_NET_LOOKUP_MODE" . "resolved"))))
         (record-values (mapcar (lambda (record) (jget record "value"))
                                (jlist (jget envelope "records")))))
    (expect record-values :to-equal '("192.0.2.7" "2001:db8:0:0:0:0:0:1"))))

;; The fixture's records mode returns the caller's host and A/AAAA values. The
;; product renders raw octets as eight lower-case groups without padding or
;; `::`; one net resolve per trial, plus the fixed case above.
(define-net-row-property (43 "dig and nslookup A and AAAA use net resolve"
                             :foreign ("dig" "nslookup")) (ws) 10
    ((label (cl-weave:gen-string :min-length 1 :max-length 12
                                 :alphabet "abcdefghijklmnopqrstuvwxyz0123456789"))
     (octet0 (cl-weave:gen-integer :min 0 :max 255))
     (octet1 (cl-weave:gen-integer :min 0 :max 255))
     (octet2 (cl-weave:gen-integer :min 0 :max 255))
     (octet3 (cl-weave:gen-integer :min 0 :max 255))
     (group0 (cl-weave:gen-integer :min 0 :max 65535))
     (group1 (cl-weave:gen-integer :min 0 :max 65535))
     (group2 (cl-weave:gen-integer :min 0 :max 65535))
     (group3 (cl-weave:gen-integer :min 0 :max 65535))
     (group4 (cl-weave:gen-integer :min 0 :max 65535))
     (group5 (cl-weave:gen-integer :min 0 :max 65535))
     (group6 (cl-weave:gen-integer :min 0 :max 65535))
     (group7 (cl-weave:gen-integer :min 0 :max 65535)))
  (let* ((host (format nil "e2e-~A.example" label))
         (a (format nil "~D.~D.~D.~D" octet0 octet1 octet2 octet3))
         ;; Zeros and 65535 occur; the renderer prints eight groups without `::`.
         (groups (list group0 group1 group2 group3 group4 group5 group6 group7))
         (aaaa (progn (setf (nth (mod octet0 8) groups) 0)
                      (setf (nth (mod (1+ octet0) 8) groups) 65535)
                      (format nil "~(~{~X~^:~}~)" groups)))
         (envelope
           (run-ok ws (list "net" "resolve" host)
                   :env (list (cons "AITOOLS_E2E_NET_LOOKUP_MODE" "records")
                              (cons "AITOOLS_E2E_NET_LOOKUP_HOST" host)
                              (cons "AITOOLS_E2E_NET_LOOKUP_A" a)
                              (cons "AITOOLS_E2E_NET_LOOKUP_AAAA" aaaa))))
         (records (jlist (jget envelope "records"))))
    (expect (mapcar (lambda (record) (jget record "type")) records)
            :to-equal '("A" "AAAA"))
    (expect (mapcar (lambda (record) (jget record "name")) records)
            :to-equal (list host host))
    (expect (mapcar (lambda (record) (jget record "value")) records)
            :to-equal (list a aaaa))))

;; A host/process fact, not an input shape: a one-second deadline against a
;; stalled loopback listener. Each trial costs seconds, so it stays one IT.
(describe "aitools net resolver process timeout"
  (it "reports the lookup deadline and exits within its timeout plus margin"
    (with-progress ("net resolve process timeout")
      (let* ((*current-case* (list 0 "net resolve process timeout"))
             (binary (net-e2e-binary)))
        (call-with-workspace
         (lambda (ws)
           (let* ((listener
                    (make-instance 'sb-bsd-sockets:inet-socket :type :stream :protocol :tcp))
                  (accepted (sb-thread:make-semaphore :count 0))
                  (release (sb-thread:make-semaphore :count 0))
                  (accepted-socket nil)
                  (accept-thread nil)
                  (marker
                    (scratch-path
                     (format nil "net-e2e-lookup-~D" (incf *invocation-counter*))))
                  (started (get-internal-real-time))
                  (result nil))
             (unwind-protect
                  (progn
                    (sb-bsd-sockets:socket-bind listener #(127 0 0 1) 0)
                    (sb-bsd-sockets:socket-listen listener 1)
                    (let ((port (nth-value 1 (sb-bsd-sockets:socket-name listener))))
                      (setf accept-thread
                            (sb-thread:make-thread
                             (lambda ()
                               (setf accepted-socket
                                     (sb-bsd-sockets:socket-accept listener))
                               (sb-thread:signal-semaphore accepted)
                               (sb-thread:wait-on-semaphore release))
                             :name "aitools e2e stalled loopback resolver"))
                      (setf result
                            (run-process
                             (native binary)
                             (list "net" "resolve" "stall.fixture.invalid"
                                   "--timeout" "1s")
                             :directory (workspace-root ws)
                             :environment
                             (workspace-environment
                              ws
                              `(("AITOOLS_E2E_NET_LOOKUP_MODE" . "stall")
                                ("AITOOLS_E2E_NET_LOOKUP_MARKER" . ,(native marker))
                                ("AITOOLS_E2E_NET_LOOKUP_PORT" . ,(princ-to-string port))))
                             :timeout-seconds +net-e2e-watchdog-seconds+)))
                    (let* ((elapsed-seconds
                             (/ (float (- (get-internal-real-time) started) 1d0)
                                internal-time-units-per-second))
                           (accepted-p
                             (sb-thread:wait-on-semaphore accepted :timeout 1d0))
                           (lookup-started-at
                             (and (probe-file marker)
                                  (with-open-file (stream marker)
                                    (read stream nil nil))))
                           (stderr (utf8 (result-stderr result)))
                           (envelope
                             (json-kit:parse stderr :false-value nil :null-value nil)))
                      (expect accepted-p :to-be-truthy)
                      (expect (integerp lookup-started-at) :to-be t)
                      (expect (result-exit-code result) :to-be 1)
                      (expect (length (result-stdout result)) :to-be 0)
                      (expect (jget envelope "status") :to-equal "error")
                      (expect (jget envelope "error" "code")
                              :to-equal "environment.timeout")
                      (expect (>= elapsed-seconds +net-e2e-timeout-seconds+) :to-be t)
                      (expect (<= elapsed-seconds
                                  (+ +net-e2e-timeout-seconds+
                                     +net-e2e-timeout-margin-seconds+))
                              :to-be t)))
               (sb-thread:signal-semaphore release)
               (when accept-thread
                 (when (eq (sb-thread:join-thread accept-thread
                                                  :timeout 1d0
                                                  :default :timeout)
                           :timeout)
                   (sb-thread:terminate-thread accept-thread)
                   (sb-thread:join-thread accept-thread)))
               (when accepted-socket
                 (sb-bsd-sockets:socket-close accepted-socket))
               (sb-bsd-sockets:socket-close listener)))))))))
