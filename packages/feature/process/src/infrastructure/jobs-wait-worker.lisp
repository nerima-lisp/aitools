(in-package #:aitools.process.infrastructure)

(sb-alien:define-alien-routine ("socketpair" %jobs-socketpair) sb-alien:int
  (domain sb-alien:int) (type sb-alien:int) (protocol sb-alien:int)
  (fds sb-alien:system-area-pointer))
(sb-alien:define-alien-routine ("shutdown" %jobs-shutdown) sb-alien:int
  (fd sb-alien:int) (how sb-alien:int))

(defun %jobs-query-timeout ()
  (aitools.process.application::%jobs-error "environment.timeout" "The jobs wait deadline elapsed."))

(defun %jobs-query-remaining (deadline)
  (let ((remaining (- deadline (%jobs-now))))
    (unless (plusp remaining) (%jobs-query-timeout))
    remaining))

(defun %jobs-query-text (deadline function)
  ;; Only transformations of already-owned memory may be interrupted here.
  (handler-case
      (sb-ext:with-timeout (/ (%jobs-query-remaining deadline) 1000d0)
        (funcall function))
    (sb-ext:timeout () (%jobs-query-timeout))))

(defun %jobs-query-pause (deadline)
  (sleep (/ (min 5 (%jobs-query-remaining deadline)) 1000)))

(defun %jobs-query-sockets ()
  (sb-alien:with-alien ((fds (array sb-alien:int 2)))
    (unless (zerop (%jobs-socketpair 1 1 0 (sb-alien:alien-sap fds)))
      (%jobs-errno "creating the jobs query socket" (sb-alien:get-errno)))
    (values (sb-alien:deref fds 0) (sb-alien:deref fds 1))))

(defun %jobs-query-send (fd bytes deadline)
  (sb-sys:with-pinned-objects (bytes)
    (loop with offset = 0 while (< offset (length bytes))
          do (%jobs-query-remaining deadline)
             (multiple-value-bind (count errno)
                 (sb-unix:unix-write fd (sb-sys:vector-sap bytes) offset (- (length bytes) offset))
               (cond ((and count (plusp count)) (incf offset count))
                     ((member errno (list sb-posix:eagain sb-posix:ewouldblock sb-posix:eintr))
                      (%jobs-query-pause deadline))
                     (t (%jobs-errno "sending the jobs query" errno))))))
  (unless (zerop (%jobs-shutdown fd 1))
    (%jobs-errno "ending the jobs query request" (sb-alien:get-errno))))

(defun %jobs-query-receive (fd deadline)
  (let ((buffer (make-array 65536 :element-type '(unsigned-byte 8)))
        (chunks nil) (size 0))
    (sb-sys:with-pinned-objects (buffer)
      (loop
        (%jobs-query-remaining deadline)
        (multiple-value-bind (count errno) (sb-unix:unix-read fd (sb-sys:vector-sap buffer) (length buffer))
          (cond ((eql count 0) (return))
                (count (push (subseq buffer 0 count) chunks) (incf size count))
                ((member errno (list sb-posix:eagain sb-posix:ewouldblock sb-posix:eintr))
                 (%jobs-query-pause deadline))
                (t (%jobs-errno "receiving the jobs query result" errno))))))
    (%jobs-query-text
     deadline
     (lambda ()
       (let ((bytes (make-array size :element-type '(unsigned-byte 8))))
         (loop with offset = 0 for chunk in (nreverse chunks)
               do (replace bytes chunk :start1 offset) (incf offset (length chunk)))
         (sb-ext:octets-to-string bytes :external-format :utf-8))))))

(defun %jobs-query-result (text deadline)
  (%jobs-query-text
   deadline
   (lambda ()
     (let* ((first (position #\Newline text))
            (second (and first (position #\Newline text :start (1+ first)))))
       (unless second (%jobs-io-error "The jobs query worker sent an incomplete result."))
       (let ((tag (subseq text 0 first))
             (field (subseq text (1+ first) second))
             (body (subseq text (1+ second))))
         (cond ((and (string= tag "ok") (plusp (length field)) (every #'digit-char-p field))
                (values body (parse-integer field)))
               ((and (string= tag "error")
                     (member field '("argument.invalid" "input.not-found" "input.syntax-error"
                                     "environment.io" "environment.busy" "environment.timeout")
                             :test #'string=))
                (values nil nil field body))
               (t (%jobs-io-error "The jobs query worker sent an invalid result."))))))))

(defun %jobs-query-cleanup (pid)
  (unless (%jobs-poll-child pid)
    (%jobs-stop-direct-child pid sb-unix:sigkill)
    (unless (%jobs-poll-child pid)
      ;; Only this thread now owns the unreaped direct child.
      (cl-concurrent-kit:make-thread (lambda () (%jobs-reap-owned-child pid))
                             :name "jobs query reaper"))))

(defun %jobs-await-query-worker (child deadline reaped)
  (loop
    (%jobs-query-remaining deadline)
    (multiple-value-bind (ended code signal) (%jobs-poll-child child)
      (when ended
        (funcall reaped)
        (unless (eql code 0)
          (%jobs-io-error (if signal "The jobs query worker was interrupted."
                              "The jobs query worker failed.")))
        (return)))))

(defun %jobs-wait-query (id pattern deadline)
  (%process-boundary-io ("running the jobs query worker")
    (let ((request (%jobs-query-text deadline (lambda () (sb-ext:string-to-octets pattern :external-format :utf-8))))
          (child nil)
          (null nil))
      (multiple-value-bind (parent peer) (%jobs-query-sockets)
        (unwind-protect
             (progn
               (mapc #'%jobs-close-on-exec (list parent peer))
               (sb-posix:fcntl parent sb-posix:f-setfl sb-posix:o-nonblock)
               (setf null (sb-posix:open "/dev/null" (logior sb-posix:o-wronly +jobs-close-on-exec+)))
               (%jobs-query-remaining deadline)
               (multiple-value-bind (pid errno)
                   (%jobs-spawn (list (uiop:native-namestring sb-ext:*runtime-pathname*)
                                      "--internal-jobs-query"
                                      (or (sb-posix:getenv "AITOOLS_JOBS_TEST_STATE") "")
                                      id (princ-to-string deadline))
                                (sb-ext:posix-environ)
                                (list (cons 0 peer) (cons 1 peer) (cons 2 null)) :isolated t)
                 (unless pid (%jobs-errno "starting the jobs query worker" errno))
                 (setf child pid))
               (sb-posix:close peer)
               (setf peer nil)
               (%jobs-query-send parent request deadline)
               (let ((response (%jobs-query-receive parent deadline)))
                 (%jobs-await-query-worker child deadline (lambda () (setf child nil)))
                 (%jobs-query-result response deadline)))
          (sb-posix:close parent)
          (when peer (sb-posix:close peer))
          (when null (sb-posix:close null))
          (when child (%jobs-query-cleanup child)))))))

(defun jobs-query-main (boundaries arguments)
  (destructuring-bind (expected-state id deadline &rest rest) arguments
    (let ((limit (parse-integer deadline :junk-allowed t)))
      (unless (and (null rest) limit (plusp limit)
                   (%jobs-state-matches-p expected-state))
        (return-from jobs-query-main 126))
      (with-open-stream (input (sb-sys:make-fd-stream 0 :input t :auto-close t :external-format :utf-8))
        (with-open-stream (output (sb-sys:make-fd-stream 1 :output t :auto-close t :external-format :utf-8))
          (flet ((write-result (result)
                   (format output "ok~%~D~%~A"
                           (cdr (assoc "redactions" result :test #'string=))
                           (cdr (assoc "line" result :test #'string=)))))
            (aitools.process.application:jobs-command/k
             boundaries :wait (list :id id :pattern (uiop:slurp-stream-string input) :scan-deadline limit)
             :on-ok #'write-result
             :on-partial #'write-result
             :on-error (lambda (code message &key repairs)
                         (declare (ignore repairs))
                         (format output "error~%~A~%~A" code message))))))))
  0)
