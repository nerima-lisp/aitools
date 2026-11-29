(in-package #:cl-user)

(defun net-commands-test-boundaries ()
  (let ((boundaries (cl-boundary-kit:make-boundary-context)))
    (setf boundaries
          (cl-boundary-kit:boundary-context-with
           boundaries :net-http-send
           (lambda (&rest ignored)
             (declare (ignore ignored))
             (error "HTTP requester is not used by command tests."))))
    (setf boundaries
          (cl-boundary-kit:boundary-context-with
           boundaries :net-resolve
           (lambda (&rest ignored)
             (declare (ignore ignored))
             (error "Resolver is not used by command tests."))))
    boundaries))
(defun net-commands-boundaries-p (boundaries)
  (and (functionp (cl-boundary-kit:boundary-context-require
                   boundaries :net-http-send))
       (functionp (cl-boundary-kit:boundary-context-require
                   boundaries :net-resolve))))
(defun net-commands-dispatch (&rest argv)
  (let* ((registry (aitools.protocol.application:make-command-registry))
         (boundaries (net-commands-test-boundaries)))
    (aitools.net.presentation:register-net-commands registry boundaries)
    (let ((app (cl-cli:make-app
                :name "aitools"
                :version "0.0.0"
                :require-command t
                :commands (aitools/cli:finalize-app-commands registry)))
          (stdout (make-string-output-stream))
          (stderr (make-string-output-stream)))
      (values (aitools/cli:dispatch app registry (cons "aitools" argv)
                                    :stdout stdout :stderr stderr)
              (get-output-stream-string stdout)
              (get-output-stream-string stderr)))))

(defun net-commands-json-get (text &rest keys)
  (let ((value (json-kit:parse text)))
    (dolist (key keys value)
      (setf value (if (integerp key)
                      (elt value key)
                      (gethash key value))))))

(defun net-commands-object (&rest pairs)
  (let ((object (make-hash-table :test #'equal)))
    (loop for (key value) on pairs by #'cddr
          do (setf (gethash key object) value))
    object))

(cl-weave:describe "aitools.net.presentation commands"
                   (cl-weave:it "registers the three schema-backed net commands"
                                (let ((registry (aitools.protocol.application:make-command-registry)))
                                  (aitools.net.presentation:register-net-commands registry (net-commands-test-boundaries))
                                  (let ((schemas (aitools.protocol.application:all-command-schemas registry)))
                                    (cl-weave:expect
                                     (mapcar #'aitools.protocol.domain:command-schema-name schemas)
                                     :to-equal '("net.get" "net.head" "net.resolve"))
                                    (cl-weave:expect
                                     (mapcar (lambda (arg) (getf arg :name))
                                             (aitools.protocol.domain:command-schema-args (first schemas)))
                                     :to-equal '("url" "--timeout" "--max-lines" "--range" "--line-offset")))))
                   (cl-weave:it "fails clearly when a command schema entry is missing"
                                (cl-weave:expect
                                 (handler-case
                                     (let ((aitools.data:*net-command-schemas* nil))
                                       (aitools.net.presentation::%schema "net.get")
                                       :missing-schema-was-accepted)
                                   (error () :missing-schema-rejected))
                                 :to-be :missing-schema-rejected))
                   (cl-weave:it-property
                    "passes get defaults and reports partial output"
                    ((label (cl-weave:gen-string :min-length 1 :max-length 20 :alphabet "abc012"))
                     (next-line (cl-weave:gen-integer :min 2 :max 99)))
                    (let* ((seen nil)
                           (url (format nil "https://fixture.invalid/~A" label))
                           (next-command (format nil "aitools net get ~A --range ~D:" url next-line)))
                      (cl-weave:with-mocked-functions
                       (((symbol-function (quote aitools.net.application:get/k))
                         (lambda (boundaries actual-url &key timeout max-lines range line-offset on-ok on-partial on-error)
                           (setf seen
                                 (list (net-commands-boundaries-p boundaries) actual-url timeout max-lines range line-offset
                                       (every (function functionp) (list on-ok on-partial on-error))))
                           (funcall on-partial
                                    (list (cons "start_line" 1)
                                          (cons "lines" (vector label))
                                          (cons "total_lines" next-line)
                                          (cons "truncated" t)
                                          (cons "encoding_errors" 0)
                                          (cons "next_commands" (vector next-command)))))))
                       (multiple-value-bind (code stdout stderr)
                           (net-commands-dispatch "net" "get" url)
                         (cl-weave:expect code :to-be 3)
                         (cl-weave:expect stderr :to-equal "")
                         (cl-weave:expect (net-commands-json-get stdout "status") :to-equal "partial")
                         (cl-weave:expect (net-commands-json-get stdout "lines" 0) :to-equal label)
                         (cl-weave:expect (net-commands-json-get stdout "next_commands" 0) :to-equal next-command)
                         (cl-weave:expect (second seen) :to-equal url)))))
                   (cl-weave:it "passes default options to net flows"
                                (let ((seen nil))
                                  (cl-weave:with-mocked-functions
                                   (((symbol-function 'aitools.net.application:get/k)
                                     (lambda (boundaries url &key timeout max-lines range line-offset on-ok on-partial on-error)
                                       (declare (ignore boundaries url on-partial on-error))
                                       (setf seen (list timeout max-lines range line-offset))
                                       (funcall on-ok nil)))
                                    ((symbol-function 'aitools.net.application:head/k)
                                     (lambda (boundaries url &key (timeout "30s") on-ok on-error)
                                       (declare (ignore boundaries url on-error))
                                       (setf seen timeout) (funcall on-ok nil)))
                                    ((symbol-function 'aitools.net.application:resolve/k)
                                     (lambda (boundaries host &key (timeout "30s") on-ok on-error)
                                       (declare (ignore boundaries host on-error))
                                       (setf seen timeout) (funcall on-ok nil))))
                                   (cl-weave:expect (net-commands-dispatch "net" "get" "https://fixture.invalid/") :to-be 0)
                                   (cl-weave:expect seen :to-equal (list "30s" 80 nil nil))
                                   (dolist (command '("head" "resolve"))
                                     (cl-weave:expect (net-commands-dispatch "net" command "fixture.invalid") :to-be 0)
                                     (cl-weave:expect seen :to-equal "30s")))))
                   (cl-weave:it-property
                    "passes generated get options to the flow"
                    ((seconds (cl-weave:gen-integer :min 1 :max 99))
                     (limit (cl-weave:gen-integer :min 1 :max 99))
                     (start (cl-weave:gen-integer :min 1 :max 99))
                     (offset (cl-weave:gen-integer :min 0 :max 99))
                     (label (cl-weave:gen-string :min-length 1 :max-length 16 :alphabet "abc012")))
                    (let* ((seen nil)
                           (url (format nil "https://fixture.invalid/~A" label))
                           (timeout (format nil "~Ds" seconds))
                           (range (format nil "~D:~D" start (+ start 1))))
                      (cl-weave:with-mocked-functions
                       (((symbol-function (quote aitools.net.application:get/k))
                         (lambda (boundaries actual-url &key timeout max-lines range line-offset on-ok on-partial on-error)
                           (declare (ignore on-partial on-error))
                           (setf seen (list (net-commands-boundaries-p boundaries) actual-url timeout max-lines range line-offset))
                           (funcall on-ok (list (cons "lines" (vector label)))))))
                       (multiple-value-bind (code stdout stderr)
                           (net-commands-dispatch "net" "get" url "--timeout" timeout
                                                  "--max-lines" (write-to-string limit)
                                                  "--range" range "--line-offset" (write-to-string offset))
                         (cl-weave:expect code :to-be 0)
                         (cl-weave:expect stderr :to-equal "")
                         (cl-weave:expect (net-commands-json-get stdout "lines" 0) :to-equal label)
                         (cl-weave:expect seen :to-equal (list t url timeout limit range offset))))))
                   (cl-weave:it-property
                    "routes get failures through on-error"
                    ((detail (cl-weave:gen-string :min-length 1 :max-length 30 :alphabet "abc漢é 012"))
                     (url (cl-weave:gen-string :min-length 1 :max-length 20 :alphabet "abc012")))
                    (cl-weave:with-mocked-functions
                     (((symbol-function (quote aitools.net.application:get/k))
                       (lambda (boundaries seen-url &key on-error &allow-other-keys)
                         (declare (ignore boundaries))
                         (cl-weave:expect seen-url :to-equal url)
                         (funcall on-error "argument.invalid" detail))))
                     (multiple-value-bind (code stdout stderr)
                         (net-commands-dispatch "net" "get" url)
                       (cl-weave:expect code :to-be 1)
                       (cl-weave:expect stdout :to-equal "")
                       (cl-weave:expect (net-commands-json-get stderr "error" "code") :to-equal "argument.invalid")
                       (cl-weave:expect (net-commands-json-get stderr "error" "message") :to-equal detail))))
                   (cl-weave:it-property
                    "keeps head header-only and forwards generated URLs and timeouts"
                    ((label (cl-weave:gen-string :min-length 1 :max-length 20 :alphabet "abc012"))
                     (seconds (cl-weave:gen-integer :min 1 :max 99)))
                    (let* ((url (format nil "https://fixture.invalid/~A" label))
                           (timeout (format nil "~Ds" seconds))
                           (seen nil))
                      (cl-weave:with-mocked-functions
                       (((symbol-function 'aitools.net.application:head/k)
                         (lambda (boundaries actual-url &key (timeout "30s") on-ok on-error)
                           (declare (ignore on-error))
                           (setf seen (list (net-commands-boundaries-p boundaries) actual-url timeout))
                           (funcall on-ok (list (cons "headers" (net-commands-object "Content-Type" label)))))))
                       (multiple-value-bind (code stdout stderr)
                           (net-commands-dispatch "net" "head" url "--timeout" timeout)
                         (cl-weave:expect code :to-be 0)
                         (cl-weave:expect stderr :to-equal "")
                         (cl-weave:expect (net-commands-json-get stdout "lines") :to-be nil)
                         (cl-weave:expect (net-commands-json-get stdout "headers" "Content-Type") :to-equal label)
                         (cl-weave:expect seen :to-equal (list t url timeout))))))
                   (cl-weave:it-property
                    "passes generated resolve hosts and timeouts and returns address records"
                    ((host (cl-weave:gen-string :min-length 1 :max-length 20 :alphabet "abc0123456789."))
                     (milliseconds (cl-weave:gen-integer :min 1 :max 9999)))
                    (let ((timeout (format nil "~Dms" milliseconds)) (seen nil))
                      (cl-weave:with-mocked-functions
                       (((symbol-function 'aitools.net.application:resolve/k)
                         (lambda (boundaries actual-host &key (timeout "30s") on-ok on-error)
                           (declare (ignore on-error))
                           (setf seen (list (net-commands-boundaries-p boundaries) actual-host timeout))
                           (funcall on-ok (list (cons "records" (vector (net-commands-object "name" actual-host "type" "A" "value" "192.0.2.7"))))))))
                       (multiple-value-bind (code stdout stderr)
                           (net-commands-dispatch "net" "resolve" host "--timeout" timeout)
                         (cl-weave:expect code :to-be 0)
                         (cl-weave:expect stderr :to-equal "")
                         (cl-weave:expect (net-commands-json-get stdout "records" 0 "name") :to-equal host)
                         (cl-weave:expect (net-commands-json-get stdout "records" 0 "type") :to-equal "A")
                         (cl-weave:expect seen :to-equal (list t host timeout))))))
                   (cl-weave:it-property
                    "routes resolver failures through on-error"
                    ((detail (cl-weave:gen-string :min-length 1 :max-length 30 :alphabet "abc漢é 012"))
                     (label (cl-weave:gen-string :min-length 1 :max-length 20 :alphabet "abc012")))
                    (let ((host (format nil "~A.invalid" label)))
                      (cl-weave:with-mocked-functions
                       (((symbol-function (quote aitools.net.application:resolve/k))
                         (lambda (boundaries seen-host &key on-error &allow-other-keys)
                           (declare (ignore boundaries))
                           (cl-weave:expect seen-host :to-equal host)
                           (funcall on-error "environment.timeout" detail))))
                       (multiple-value-bind (code stdout stderr)
                           (net-commands-dispatch "net" "resolve" host)
                         (cl-weave:expect code :to-be 1)
                         (cl-weave:expect stdout :to-equal "")
                         (cl-weave:expect (net-commands-json-get stderr "error" "code") :to-equal "environment.timeout")
                         (cl-weave:expect (net-commands-json-get stderr "error" "message") :to-equal detail)))))
                   (cl-weave:it "rejects invalid limits and authentication header options"
                                (dolist (option (list "--max-lines" "--line-offset"))
                                  (let ((minimum (if (string= option "--max-lines") 1 0)))
                                    (loop for value from (1- minimum) to minimum
                                          do (let ((called nil))
                                               (cl-weave:with-mocked-functions
                                                (((symbol-function (quote aitools.net.application:get/k))
                                                  (lambda (boundaries url &rest arguments)
                                                    (declare (ignore boundaries url))
                                                    (setf called t)
                                                    (funcall (getf arguments :on-ok) nil))))
                                                (cl-weave:expect
                                                 (net-commands-dispatch "net" "get" "https://fixture.invalid/" option (write-to-string value))
                                                 :to-be (if (= value minimum) 0 1))
                                                (cl-weave:expect called :to-be (= value minimum)))))))
                                (let ((called nil))
                                  (cl-weave:with-mocked-functions
                                   (((symbol-function (quote aitools.net.application:get/k))
                                     (lambda (boundaries url &rest arguments)
                                       (declare (ignore boundaries url arguments))
                                       (setf called t))))
                                   (cl-weave:expect
                                    (net-commands-dispatch "net" "get" "https://fixture.invalid/" "--auth-header" "unsupported")
                                    :to-be 1)
                                   (cl-weave:expect called :to-be nil)))))
