;;;;
;;;; File, signal, socket, and clock adapters installed in the process boundary
;;;; context. Every I/O failure leaves as AITOOLS.PROCESS.APPLICATION:PROCESS-PORT-ERROR.
(in-package #:aitools.process.infrastructure)

(defmacro %process-boundary-io ((description &rest arguments) &body body)
  (let ((condition (gensym "CONDITION")))
    `(handler-case (progn ,@body)
       ((or file-error stream-error sb-posix:syscall-error) (,condition)
         (error 'aitools.process.application:process-port-error
                :message (format nil "~? failed: ~A" ,description (list ,@arguments) ,condition))))))

;;; ---------------------------------------------------------------- files

(defun %read-input-sequence (sequence stream) (read-sequence sequence stream))

(defun %open-input-file (path &key (if-does-not-exist (values :error))) (let ((fd (handler-case (sb-posix:open (if (pathnamep path) (uiop:native-namestring path) path) (logior sb-posix:o-rdonly sb-posix:o-nonblock)) (sb-posix:syscall-error (condition) (if (and (null if-does-not-exist) (member (sb-posix:syscall-errno condition) (list sb-posix:enoent sb-posix:enotdir))) (return-from %open-input-file nil) (error condition)))))) (handler-case (if (sb-posix:s-isreg (sb-posix:stat-mode (sb-posix:fstat fd))) (sb-sys:make-fd-stream fd :input t :element-type (quote (unsigned-byte 8)) :auto-close t) (error "Input is not a regular file.")) (error (condition) (sb-posix:close fd) (error condition)))))

(defun %read-file-text (path)
  (%process-boundary-io ("reading ~A" path)
    (let ((stream (%open-input-file path :if-does-not-exist nil)))
      (when stream
        (with-open-stream (in stream)
          ;; Keep the same descriptor if the pathname disappears or is replaced.
          (let* ((octets (make-array (sb-posix:stat-size (sb-posix:fstat (sb-sys:fd-stream-fd in))) :element-type '(unsigned-byte 8)))
                 (count (%read-input-sequence octets in)))
            (aitools.process.domain:decode-output-octets
             (if (= count (length octets)) octets (subseq octets 0 count)))))))))

(defun %open-private-output-fd (path extra-flags)
  (let ((fd (sb-posix:open (uiop:native-namestring path)
                           (logior extra-flags sb-posix:o-wronly sb-posix:o-nofollow)
                           #o600)))
    (sb-sys:make-fd-stream fd :output t :element-type '(unsigned-byte 8) :name (namestring path))))

(defparameter +private-temp-attempts+ 8)

(defun %random-temp-suffix ()
  "An unpredictable name suffix from /dev/urandom, so a jobs state temp file
cannot be guessed and pre-created; falls back to pid and clock if unreadable."
  (handler-case
      (with-open-file (in "/dev/urandom" :element-type '(unsigned-byte 8))
        (let ((bytes (make-array 8 :element-type '(unsigned-byte 8))))
          (%read-input-sequence bytes in)
          (with-output-to-string (out)
            (loop for byte across bytes do (format out "~2,'0X" byte)))))
    (error () (format nil "~36R-~36R" (sb-posix:getpid) (get-internal-real-time)))))

(defun %remove-file (path)
  (%process-boundary-io ("removing ~A" path)
    (when (probe-file path)
      (delete-file path))))

;;; -------------------------------------------------------------- sockets

(defun %connectable-p (make-socket address port)
  (let ((socket (handler-case (funcall make-socket)
                  (sb-bsd-sockets:socket-error () nil))))
    (when socket
      (unwind-protect
           (handler-case (progn (sb-bsd-sockets:socket-connect socket address port) t)
             (sb-bsd-sockets:socket-error () nil))
        (sb-bsd-sockets:socket-close socket)))))

(defun %tcp-connectable-p (port)
  "True when something accepts TCP connections on PORT at 127.0.0.1 or ::1."
  (or (%connectable-p (lambda () (make-instance 'sb-bsd-sockets:inet-socket :type :stream :protocol :tcp))
                      #(127 0 0 1) port)
      (%connectable-p (lambda () (make-instance 'sb-bsd-sockets:inet6-socket :type :stream :protocol :tcp))
                      (let ((loopback (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0)))
                        (setf (aref loopback 15) 1)
                        loopback)
                      port)))
