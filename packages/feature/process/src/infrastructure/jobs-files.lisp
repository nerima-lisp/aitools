(in-package #:aitools.process.infrastructure)

(defun %jobs-open-log (path id)
  (let ((directory (%jobs-open-directory (or path (%jobs-state-directory)))))
    (unwind-protect
         (%jobs-open-file directory (concatenate 'string id ".log")
                          (logior sb-posix:o-wronly sb-posix:o-append sb-posix:o-creat sb-posix:o-excl))
      (sb-posix:close directory))))

(defun %jobs-read-log (path id function)
  (%process-boundary-io ("reading a jobs log")
    (let ((directory (%jobs-open-directory (or path (%jobs-state-directory)))))
      (unwind-protect
           (let ((fd (%jobs-open-file directory (concatenate 'string id ".log")
                                      sb-posix:o-rdonly :missing sb-posix:enoent)))
             (if fd
                 (with-open-stream (stream (sb-sys:make-fd-stream
                                            fd :input t :auto-close t :element-type '(unsigned-byte 8)))
                   (funcall function (sb-posix:stat-size (sb-posix:fstat fd))
                            (lambda (start end)
                              (sb-posix:lseek fd start sb-posix:seek-set)
                              (let* ((bytes (make-array (- end start) :element-type '(unsigned-byte 8)))
                                     (count (%read-input-sequence bytes stream)))
                                (if (= count (length bytes)) bytes (subseq bytes 0 count))))))
                 (funcall function 0 (lambda (start end)
                                       (declare (ignore start end))
                                       (make-array 0 :element-type '(unsigned-byte 8))))))
        (sb-posix:close directory)))))

(defun %jobs-log-observation (stat)
  (list (cons (sb-posix:stat-dev stat) (sb-posix:stat-ino stat))
        (sb-posix:stat-mtime stat) (sb-posix:stat-ctime stat)))

(defun %jobs-read-log-snapshot (path id function)
  (%process-boundary-io ("reading a jobs log snapshot")
    (let ((directory (%jobs-open-directory (or path (%jobs-state-directory))))
          (name (concatenate 'string id ".log")))
      (unwind-protect
           (let ((fd (%jobs-open-file directory name sb-posix:o-rdonly :missing sb-posix:enoent)))
             (if fd
                 (with-open-stream (stream (sb-sys:make-fd-stream fd :input t :auto-close t
                                                                        :element-type '(unsigned-byte 8)))
                   (let* ((stat (sb-posix:fstat fd))
                          (size (sb-posix:stat-size stat))
                          (observed (%jobs-log-observation stat)))
                     (multiple-value-prog1
                         (funcall function observed size
                                  (lambda (start end)
                                    (unless (file-position stream start)
                                      (%jobs-io-error "Could not seek within the jobs log."))
                                    (let ((bytes (make-array (- end start) :element-type '(unsigned-byte 8))))
                                      (unless (= (length bytes) (%read-input-sequence bytes stream))
                                        (%jobs-io-error "The jobs log changed while being read."))
                                      bytes)))
                       (let ((current (%jobs-open-file directory name sb-posix:o-rdonly)))
                         (unwind-protect
                              (let* ((actual (sb-posix:fstat current))
                                     (current-size (sb-posix:stat-size actual))
                                     (current-observation (%jobs-log-observation actual)))
                                (unless (and (equal (first observed) (first current-observation))
                                             (or (< size current-size)
                                                 (and (= size current-size)
                                                      (equal observed current-observation))))
                                  (%jobs-io-error "The jobs log changed while being read.")))
                           (sb-posix:close current))))))
                 (funcall function nil 0 nil)))
        (sb-posix:close directory)))))

(defun %jobs-inherited-token ()
  (let ((id (sb-posix:getenv "AITOOLS_JOB_ID"))
        (fd (sb-posix:getenv "AITOOLS_JOB_LIFETIME_FD")))
    (when (and (aitools.process.domain:job-id-number id)
               fd (<= 1 (length fd) 10) (every (lambda (char) (char<= #\0 char #\9)) fd))
      (let ((number (parse-integer fd)))
        (when (<= 3 number #x7fffffff)
          (values id number))))))

(defun %jobs-verify-inheritance (path id inherited)
  (let ((directory (%jobs-open-directory (or path (%jobs-state-directory)))))
    (unwind-protect
         (let ((opened (%jobs-open-file directory (concatenate 'string id ".alive")
                                        sb-posix:o-rdwr :missing sb-posix:enoent)))
           (when opened
             (unwind-protect
                  (handler-case
                      (let ((reference (sb-posix:fstat opened))
                            (actual (sb-posix:fstat inherited)))
                        (and (= (sb-posix:stat-dev actual) (sb-posix:stat-dev reference))
                             (= (sb-posix:stat-ino actual) (sb-posix:stat-ino reference))
                             (not (%jobs-try-lock opened))
                             (%jobs-try-lock inherited)))
                    (sb-posix:syscall-error () nil))
               (sb-posix:close opened))))
      (sb-posix:close directory))))

(defun %jobs-state-boundary (path)
  (lambda (deadline function)
    (%call-with-jobs-state
     (or path (%jobs-state-directory)) deadline
     (lambda (directory lock)
       (funcall function
                (lambda () (%jobs-read-state directory lock))
                (lambda (lines) (%jobs-write-state directory lock lines))
                (lambda (id) (%jobs-create-lifetime directory id))
                (lambda (id) (%jobs-lifetime-ended-p directory id)))))))

(defun %jobs-read-replaced-state (directory lock)
  "Read the state while writers may replace it. A replacement between open and
fstat leaves the opened file unlinked, so retry."
  (loop for retries downfrom 7
        do (handler-case (return (%jobs-read-state directory lock))
             (aitools.process.application:process-port-error (condition)
               (when (zerop retries)
                 (error condition))))))

(defun %jobs-peek-state (path)
  "Read the state without its lock. Each write replaces the file atomically, so
the reader sees one complete version."
  (lambda ()
    (%process-boundary-io ("observing jobs state")
      (let ((directory (%jobs-open-directory (or path (%jobs-state-directory)))))
        (unwind-protect
             (let ((lock (%jobs-open-file directory "lock" sb-posix:o-rdwr)))
               (unwind-protect (%jobs-read-replaced-state directory lock)
                 (sb-posix:close lock)))
          (sb-posix:close directory))))))

(defun %jobs-observe-state (path)
  (lambda (deadline function)
    (%process-boundary-io ("observing jobs state")
      (let* ((directory (%jobs-open-directory (or path (%jobs-state-directory)) t))
             (lock nil))
        (unwind-protect
             (progn
               (when directory
                 (setf lock (%jobs-open-file directory "lock" sb-posix:o-rdwr :missing sb-posix:enoent)))
               (if lock
                   (progn
                     (%jobs-acquire-lock lock deadline)
                     (funcall function (lambda () (%jobs-read-state directory lock)) nil nil
                              (lambda (id) (%jobs-lifetime-ended-p directory id))))
                   (funcall function (constantly nil) nil nil (constantly nil))))
          (when lock (sb-posix:close lock))
          (when directory (sb-posix:close directory)))))))
