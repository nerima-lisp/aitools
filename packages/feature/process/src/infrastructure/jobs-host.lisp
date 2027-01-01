(in-package #:aitools.process.infrastructure)

(defun %jobs-openat (directory name flags mode)
  (sb-alien:alien-funcall
   (sb-alien:extern-alien "openat"
     (function sb-alien:int sb-alien:int sb-alien:c-string sb-alien:int
               &optional sb-alien:unsigned-int))
   directory name flags mode))
(sb-alien:define-alien-routine ("renameat" %jobs-renameat) sb-alien:int
  (source-directory sb-alien:int) (source sb-alien:c-string)
  (target-directory sb-alien:int) (target sb-alien:c-string))
(sb-alien:define-alien-routine ("unlinkat" %jobs-unlinkat) sb-alien:int
  (directory sb-alien:int) (name sb-alien:c-string) (flags sb-alien:int))
(sb-alien:define-alien-routine ("flock" %jobs-flock) sb-alien:int
  (fd sb-alien:int) (operation sb-alien:int))
(sb-alien:define-alien-routine ("sysconf" %jobs-sysconf) sb-alien:long
  (name sb-alien:int))
(sb-alien:define-alien-type jobs-timespec
  (sb-alien:struct jobs-timespec (seconds sb-alien:long) (nanoseconds sb-alien:long)))
(sb-alien:define-alien-routine ("clock_gettime" %jobs-clock-gettime) sb-alien:int
  (clock sb-alien:int) (time (* jobs-timespec)))

#+darwin
(sb-alien:define-alien-routine ("sysctlbyname" %jobs-sysctlbyname) sb-alien:int
  (name sb-alien:c-string) (buffer sb-alien:system-area-pointer) (length (* sb-alien:unsigned-long))
  (new-value sb-alien:system-area-pointer) (new-length sb-alien:unsigned-long))

(defconstant +jobs-close-on-exec+ #+linux #o2000000 #+darwin #x01000000)
(defconstant +jobs-lock-exclusive+ 2)
(defconstant +jobs-lock-nonblocking+ 4)

(define-condition jobs-busy (aitools.process.application:process-port-error) ())

(defun %jobs-io-error (message)
  (error 'aitools.process.application:process-port-error :message message))

(defun %jobs-errno (operation errno)
  (%jobs-io-error (format nil "~A: ~A" operation (sb-int:strerror errno))))

(defun %jobs-now ()
  (sb-alien:with-alien ((time jobs-timespec))
    (unless (zerop (%jobs-clock-gettime #+linux 1 #+darwin 6 (sb-alien:addr time)))
      (%jobs-errno "reading the monotonic clock" (sb-alien:get-errno)))
    (+ (* 1000 (sb-alien:slot time 'seconds))
       (floor (sb-alien:slot time 'nanoseconds) 1000000))))

(defun %jobs-online-cpus ()
  (let ((count (%jobs-sysconf #+linux 84 #+darwin 58)))
    (unless (plusp count)
      (%jobs-io-error "The number of online CPUs is unavailable."))
    count))

(defun %jobs-boot-id ()
  (or
   #+linux
   (%process-boundary-io ("reading the jobs boot identifier")
     (with-open-file (stream "/proc/sys/kernel/random/boot_id")
       (let ((id (read-line stream nil)))
         (and id (= (length id) 36) id))))
   #+darwin
   (let ((bytes (make-array 37 :element-type '(unsigned-byte 8))))
     (sb-sys:with-pinned-objects (bytes)
       (sb-alien:with-alien ((length sb-alien:unsigned-long 37))
         (when (and (zerop (%jobs-sysctlbyname "kern.bootsessionuuid" (sb-sys:vector-sap bytes)
                                             (sb-alien:addr length) (sb-sys:int-sap 0) 0))
                    (= length 37)
                    (zerop (aref bytes 36)))
           (sb-ext:octets-to-string bytes :end 36 :external-format :ascii)))))
   (%jobs-io-error "The jobs boot identifier is unavailable.")))

(defun %jobs-self ()
  (let* ((pid (sb-posix:getpid))
         (info (%safe-process-info pid))
         (started (and info (aitools.process.domain:process-identity-start info))))
    (unless (and started (= (sb-posix:geteuid) (aitools.process.domain:process-identity-uid info)))
      (%jobs-io-error "The jobs supervisor identity is unavailable."))
    (values pid started (sb-posix:getpgid 0))))

(defun %jobs-absent-p (pid)
  (handler-case (progn (sb-posix:kill pid 0) nil)
    (sb-posix:syscall-error (condition)
      (= (sb-posix:syscall-errno condition) sb-posix:esrch))))

(defun %jobs-owner-ended-p (pid started)
  (let ((info (%safe-process-info pid)))
    (if info
        (or (/= (sb-posix:geteuid) (aitools.process.domain:process-identity-uid info))
            (let ((actual (aitools.process.domain:process-identity-start info)))
              (and actual (not (equal actual started)))))
        (%jobs-absent-p pid))))

(defun %jobs-owner-alive-p (pid started)
  (let ((info (%safe-process-info pid)))
    (and info
         (= (sb-posix:geteuid) (aitools.process.domain:process-identity-uid info))
         (equal started (aitools.process.domain:process-identity-start info)))))

(defun %jobs-state-directory ()
  (format nil "~A/aitools-jobs-~D" #+linux "/var/tmp" #+darwin "/private/var/tmp"
          (sb-posix:geteuid)))

(defun %jobs-check-fd (fd directory-p)
  (let* ((stat (sb-posix:fstat fd))
         (mode (sb-posix:stat-mode stat)))
    (unless (and (= (sb-posix:stat-uid stat) (sb-posix:geteuid))
                 (= (logand mode #o7777) (if directory-p #o700 #o600))
                 (if directory-p
                     (sb-posix:s-isdir mode)
                     (and (sb-posix:s-isreg mode) (= (sb-posix:stat-nlink stat) 1))))
      (%jobs-io-error "The jobs state has an unexpected owner, mode, or file type."))
    fd))

(defun %jobs-open-directory (path)
  (setf path (string-right-trim "/" path))
  (unless (and (plusp (length path)) (char= #\/ (char path 0)))
    (%jobs-io-error "The jobs state directory must be an absolute private directory."))
  (handler-case (sb-posix:mkdir path #o700)
    (sb-posix:syscall-error (condition)
      (unless (= (sb-posix:syscall-errno condition) sb-posix:eexist)
        (error condition))))
  (let ((fd (sb-posix:open path (logior sb-posix:o-rdonly sb-posix:o-nofollow
                                        sb-posix:o-directory +jobs-close-on-exec+))))
    (handler-case (%jobs-check-fd fd t)
      (error (condition)
        (sb-posix:close fd)
        (error condition)))))

(defun %jobs-open-file (directory name flags &key missing)
  (let ((fd (%jobs-openat directory name
                          (logior flags sb-posix:o-nofollow sb-posix:o-nonblock
                                  +jobs-close-on-exec+)
                          #o600)))
    (when (minusp fd)
      (let ((errno (sb-alien:get-errno)))
        (when (and missing (= errno missing))
          (return-from %jobs-open-file nil))
        (%jobs-errno "opening a jobs state file" errno)))
    (handler-case (%jobs-check-fd fd nil)
      (error (condition)
        (sb-posix:close fd)
        (error condition)))))

(defun %jobs-try-lock (fd)
  (or (zerop (%jobs-flock fd (logior +jobs-lock-exclusive+ +jobs-lock-nonblocking+)))
      (let ((errno (sb-alien:get-errno)))
        (unless (member errno (list sb-posix:eagain sb-posix:ewouldblock sb-posix:eintr))
          (%jobs-errno "locking jobs state" errno))
        nil)))

(defun %jobs-acquire-lock (fd deadline)
  (let ((limit (min (or deadline most-positive-fixnum) (+ (%jobs-now) 5000))))
    (loop
      (when (%jobs-try-lock fd)
        (return))
      (let ((remaining (- limit (%jobs-now))))
        (unless (plusp remaining)
          (error 'jobs-busy :message "The jobs state is busy."))
        (sleep (/ (min remaining 20) 1000))))))

(defun %call-with-jobs-state (path deadline function)
  (%process-boundary-io ("accessing jobs state")
    (let ((directory (%jobs-open-directory path)))
      (unwind-protect
           (let ((lock (%jobs-open-file directory "lock" (logior sb-posix:o-rdwr sb-posix:o-creat))))
             (unwind-protect
                  (progn
                    (%jobs-acquire-lock lock deadline)
                    (funcall function directory lock))
               (sb-posix:close lock)))
        (sb-posix:close directory)))))

(defun %jobs-read-state (directory lock)
  (let ((fd (%jobs-open-file directory "state" sb-posix:o-rdonly :missing sb-posix:enoent)))
    (cond
      (fd
       (with-open-stream (stream (sb-sys:make-fd-stream fd :input t :auto-close t
                                                       :external-format :utf-8))
         (values (loop for line = (read-line stream nil)
                       while line collect line)
                 t)))
      ((zerop (sb-posix:stat-size (sb-posix:fstat lock))) (values nil nil))
      (t (%jobs-io-error "The initialized jobs state is missing.")))))

(defun %jobs-mark-initialized (lock)
  (unless (plusp (sb-posix:stat-size (sb-posix:fstat lock)))
    (sb-posix:ftruncate lock 1)
    (sb-posix:fsync lock)))

(defun %jobs-write-state (directory lock lines)
  (loop repeat +private-temp-attempts+
        for name = (concatenate 'string ".state-" (%random-temp-suffix))
        for fd = (%jobs-open-file directory name
                                  (logior sb-posix:o-wronly sb-posix:o-creat sb-posix:o-excl)
                                  :missing sb-posix:eexist)
        when fd do
          (unwind-protect
               (progn
                 (with-open-stream (stream (sb-sys:make-fd-stream fd :output t :auto-close t
                                                                 :external-format :utf-8))
                   (dolist (line lines)
                     (write-line line stream))
                   (finish-output stream)
                   (sb-posix:fsync fd))
                 (unless (zerop (%jobs-renameat directory name directory "state"))
                   (%jobs-errno "replacing jobs state" (sb-alien:get-errno)))
                 (sb-posix:fsync directory)
                 (%jobs-mark-initialized lock)
                 (return-from %jobs-write-state t))
            (%jobs-unlinkat directory name 0)))
  (%jobs-io-error "Could not reserve a temporary jobs state file."))

(defun %jobs-create-lifetime (directory id)
  (let* ((file (concatenate 'string id ".alive"))
         (fd (%jobs-open-file directory file (logior sb-posix:o-rdwr sb-posix:o-creat
                                                    sb-posix:o-excl))))
    (unless (%jobs-try-lock fd)
      (sb-posix:close fd)
      (%jobs-io-error "Could not acquire the jobs lifetime lock."))
    fd))

(defun %jobs-lifetime-ended-p (directory id)
  (let ((fd (%jobs-open-file directory (concatenate 'string id ".alive")
                             sb-posix:o-rdwr :missing sb-posix:enoent)))
    (when fd
      (unwind-protect (%jobs-try-lock fd)
        (sb-posix:close fd)))))

(defun %jobs-open-log (path id)
  (let ((directory (%jobs-open-directory (or path (%jobs-state-directory)))))
    (unwind-protect
         (%jobs-open-file directory (concatenate 'string id ".log")
                          (logior sb-posix:o-wronly sb-posix:o-creat sb-posix:o-excl))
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
