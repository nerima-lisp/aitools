;;;; These tests exercise production process boundary capabilities one at a time
;;;; on the real filesystem, signals, and sockets. They check failures exposed
;;;; to flows as PROCESS-PORT-ERROR. Package setup is in
;;;; t/support/process-test-support.lisp; shared directory helpers are in
;;;; t/support/workspace.lisp. Tests of run-program with a stdout target are in
;;;; t/integration/process-run-test.lisp and use boundary helpers here.
(in-package #:aitools.process.integration-test)

(defun production-boundaries (&optional state-directory)
  (aitools.process.composition::make-process-dependencies :state-directory-function (and state-directory
                                  (lambda () state-directory))))

(defun call-capability (boundaries key &rest arguments)
  (apply (cl-boundary-kit:boundary-context-require boundaries key)
         arguments))

(defun boundary-error-message (function)
  "Run FUNCTION and return a printed PROCESS-PORT-ERROR, or :NO-ERROR."
  (handler-case (progn (funcall function) :no-error)
    (aitools.process.application:process-port-error (condition)
      (princ-to-string condition))))

(defun starts-with-p (prefix text)
  (and (stringp text) (eql 0 (search prefix text))))

(defun write-file (path text)
  (with-open-file (out path :direction :output :if-exists :supersede)
    (write-string text out))
  path)

(defun file-mode (path)
  (logand #o777 (sb-posix:stat-mode (sb-posix:lstat (uiop:native-namestring path)))))

(describe "aitools process production boundaries: wait input (integration)"
  (it "reads a record from one descriptor despite unlink or replacement after open"
    (aitools.test.support:call-with-temporary-directory (lambda (directory)
      (dolist (replacement '(nil "different replacement"))
        (let* ((path (write-file (merge-pathnames "bg-1.json" directory) "original"))
               (original (symbol-function 'aitools.process.infrastructure::%open-input-file))
               (opens 0)
               (opened nil))
          (cl-weave:with-mocked-functions
              (((symbol-function 'aitools.process.infrastructure::%open-input-file)
                (lambda (input &rest arguments)
                  (let ((stream (apply original input arguments)))
                    (incf opens)
                    (when (= opens 1)
                      (setf opened stream)
                      (delete-file path)
                      (when replacement (write-file path replacement)))
                    stream))))
            (unwind-protect
                 (progn
                   (expect (call-capability (production-boundaries) :process-read-file-text path)
                           :to-equal "original")
                   (expect opens :to-be 1)
                   (expect (open-stream-p opened) :to-be nil))
              (when (and opened (open-stream-p opened)) (close opened)))))))
    :prefix "aitools-process"))

)
(describe "aitools process file boundary errors (integration)"
  (it "returns only bytes supplied by a short read"
    (aitools.test.support:call-with-temporary-directory
     (lambda (directory)
       (let* ((path (write-file (merge-pathnames "changing.log" directory) "before"))
              (boundaries (production-boundaries))
              (reader (quote aitools.process.infrastructure::%read-input-sequence))
              (read-short nil))
         (cl-weave:with-mocked-functions
             (((symbol-function reader)
               (lambda (sequence stream)
                 (declare (ignore stream))
                 (setf (aref sequence 0) 65 read-short t)
                 1)))
           (expect (call-capability boundaries :process-read-file-text path) :to-equal "A")
           (expect read-short :to-be t)))))
    :prefix "aitools-process"))

(describe "aitools process stream boundary errors (integration)"
  (it "turns a stream read failure into a process port error"
    (aitools.test.support:call-with-temporary-directory
     (lambda (directory)
       (let* ((path (write-file (merge-pathnames "broken.log" directory) "data"))
              (boundaries (production-boundaries))
              (reader (quote aitools.process.infrastructure::%read-input-sequence))
              (message
                (cl-weave:with-mocked-functions
                    (((symbol-function reader)
                      (lambda (sequence stream)
                        (declare (ignore sequence))
                        (error (quote stream-error) :stream stream))))
                  (boundary-error-message
                   (lambda () (call-capability boundaries :process-read-file-text path))))))
         (expect (starts-with-p (format nil "reading ~A failed: " path) message)
                 :to-be t))))
    :prefix "aitools-process"))

(describe "aitools process trace port outcomes (integration)"
  (it "preserves run values while mapping completion statuses"
    (aitools.test.support:call-with-temporary-directory (lambda (directory)
      (let* ((observed nil)
             (boundaries
               (aitools.process.composition::make-process-dependencies :with-span
                (lambda (kind name operation arguments &key outcome-function)
                  (let* ((values (multiple-value-list (apply operation arguments)))
                         (outcome (funcall outcome-function values)))
                    (push (list kind name outcome) observed)
                    (values-list values)))))
             (run-accessor :process-run-program))
        (multiple-value-bind (status outcome)
            (call-capability boundaries run-accessor
                       (list (program-on-path "sh") "-c" "printf child") 5000)
          (expect status :to-be :exited)
          (expect (aitools.process.domain:process-outcome-stdout outcome) :to-equal "child"))
        (multiple-value-bind (status outcome)
            (call-capability boundaries run-accessor (list (program-on-path "sleep") "2") 20)
          (expect status :to-be :timed-out)
          (expect (aitools.process.domain:process-outcome-timed-out outcome) :to-be t))
        (multiple-value-bind (status message program)
            (call-capability boundaries run-accessor (list "aitools-no-such-program-n3") 5000)
          (expect status :to-be :unavailable)
          (expect (starts-with-p "cannot start aitools-no-such-program-n3: " message) :to-be t)
          (expect program :to-equal "aitools-no-such-program-n3"))
        (let ((target (merge-pathnames "occupied.txt" directory)))
          (with-open-file (stream target :direction :output :if-exists :supersede)
            (write-string "existing" stream))
          (expect (multiple-value-list
                   (call-capability boundaries run-accessor (list (program-on-path "sh") "-c" "printf no")
                              5000 :stdout-path target))
                  :to-equal '(:exists)))
        (expect (reverse observed)
                :to-equal '((:child_process "process.run" :ok)
                            (:child_process "process.run" :timeout)
                            (:child_process "process.run" :unavailable)
                            (:child_process "process.run" :error)))))
    :prefix "aitools-process")))

(describe "aitools process host helpers (integration)"
  (it "reports a file it cannot remove as a port error"
    (aitools.test.support:call-with-temporary-directory
     (lambda (directory)
       (let ((occupied (merge-pathnames "occupied" directory)))
         (ensure-directories-exist (merge-pathnames "occupied/kept" directory))
         (expect (starts-with-p (format nil "removing ~A failed: " occupied)
                                (boundary-error-message
                                 (lambda () (aitools.process.infrastructure::%remove-file occupied))))
                 :to-be t)))
     :prefix "aitools-process"))

  (it "ignores a file that is already gone"
    (aitools.test.support:call-with-temporary-directory
     (lambda (directory)
       (expect (boundary-error-message
                (lambda ()
                  (aitools.process.infrastructure::%remove-file
                   (merge-pathnames "gone" directory))))
               :to-be :no-error))
     :prefix "aitools-process"))

  #+darwin
  (it "lists running processes and refuses a truncated listing"
    (expect (not (null (member (sb-posix:getpid)
                               (aitools.process.infrastructure::%host-list-pids))))
            :to-be t)
    ;; Room for no PID lists nothing; room for one is filled, so possibly truncated.
    (dolist (capacity '(0 1))
      (expect (boundary-error-message
               (lambda () (aitools.process.infrastructure::%host-list-pids capacity)))
              :to-equal "process list unavailable or truncated")))

  (it "keeps waiting on a quiet borrowed input until the command ends"
    (multiple-value-bind (read-fd write-fd) (sb-posix:pipe)
      (unwind-protect
           (with-open-stream (source (sb-sys:make-fd-stream read-fd :input t
                                                            :element-type '(unsigned-byte 8)))
             (let ((checks 0))
               (cl-weave:with-mocked-functions
                   (((symbol-function 'process-kit:process-alive-p)
                     (lambda (process)
                       (declare (ignore process))
                       (< (incf checks) 3))))
                 (expect (sb-gray:stream-read-byte
                          (make-instance 'aitools.process.infrastructure::%borrowed-binary-input
                                         :source source :process nil))
                         :to-be :eof))
               (expect checks :to-be 3)))
        (sb-posix:close write-fd)))))
