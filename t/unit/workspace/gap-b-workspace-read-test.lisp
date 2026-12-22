(in-package #:aitools.workspace.test)

(defun gap-b-call-with-fifo-read (source errno thunk)
  (let* ((fifo (concatenate 'string source ".fifo"))
         (stat-object (sb-posix:stat source))
         (writer nil) (delivered nil))
    (sb-posix:mkfifo fifo #o600)
    (let ((probe (sb-posix:open fifo (logior sb-posix:o-rdonly sb-posix:o-nonblock))))
      (setf writer (sb-posix:open fifo (logior sb-posix:o-wronly sb-posix:o-nonblock)))
      (sb-posix:close probe))
    (unwind-protect
         (cl-weave:with-mocked-functions
             (((symbol-function 'sb-posix:fstat)
               (lambda (fd &optional stat)
                 (declare (ignore fd stat))
                 stat-object))
              ((symbol-function 'sb-posix:syscall-error)
               (lambda (&optional name)
                 (declare (ignore name))
                 (unless delivered
                   (setf delivered t)
                   (let ((payload (string-bytes "abcdef")))
                     (sb-sys:with-pinned-objects (payload)
                       (sb-posix:write writer (sb-sys:vector-sap payload) 6)))
                   (sb-posix:close writer)
                   (setf writer nil))
                 (error (make-condition 'sb-posix:syscall-error :errno errno)))))
           (funcall thunk fifo))
      (when writer (sb-posix:close writer)))))

(describe "coverage gap b workspace host regular file reads"
  (it "reads a regular file through the normal fstat and probe path"
    (aitools.test.support:call-with-temporary-directory
     (lambda (directory)
       (let ((path (gap-b-write-file directory "data" "abcdef")))
         (expect (gap-b-read-text
                  (aitools.workspace.infrastructure:read-regular-file-octets path))
                 :to-equal "abcdef")))))
  (it "retries a read interrupted by EINTR"
    (aitools.test.support:call-with-temporary-directory
     (lambda (directory)
       (let ((path (gap-b-write-file directory "data" "abcdef")))
         (expect (gap-b-read-text
                  (gap-b-call-with-fifo-read
                   path sb-posix:eintr
                   (function aitools.workspace.infrastructure:read-regular-file-octets)))
                 :to-equal "abcdef")))))
  (it "returns NIL for a non-EINTR read error"
    (aitools.test.support:call-with-temporary-directory
     (lambda (directory)
       (let ((path (gap-b-write-file directory "data" "abcdef")))
         (expect (gap-b-call-with-fifo-read
                  path sb-posix:eio
                  (function aitools.workspace.infrastructure:read-regular-file-octets))
                 :to-be nil)))))
  (it "returns the prefix when the file is shorter than its fstat size"
    (aitools.test.support:call-with-temporary-directory
     (lambda (directory)
       (let ((path (gap-b-write-file directory "data" "abc")))
         (cl-weave:with-mocked-functions
             (((symbol-function 'sb-posix:stat-size)
               (lambda (stat) (declare (ignore stat)) 6)))
           (expect (gap-b-read-text
                    (aitools.workspace.infrastructure:read-regular-file-octets path))
                   :to-equal "abc"))))))
  (it "grows the buffer when the file grows after fstat"
    (aitools.test.support:call-with-temporary-directory
     (lambda (directory)
       (let ((path (gap-b-write-file directory "data" "abcdef")))
         (cl-weave:with-mocked-functions
             (((symbol-function 'sb-posix:stat-size)
               (lambda (stat) (declare (ignore stat)) 1)))
           (expect (gap-b-read-text
                    (aitools.workspace.infrastructure:read-regular-file-octets path))
                   :to-equal "abcdef"))))))
  (it "reports too-large when growth reaches the max-bytes limit"
    (aitools.test.support:call-with-temporary-directory
     (lambda (directory)
       (let ((path (gap-b-write-file directory "data" "abcdef")))
         (cl-weave:with-mocked-functions
             (((symbol-function 'sb-posix:stat-size)
               (lambda (stat) (declare (ignore stat)) 1)))
           (expect (multiple-value-list
                    (aitools.workspace.infrastructure:read-regular-file-octets
                     path :max-bytes 3))
                   :to-equal '(nil :too-large)))))))
  (it "reads from a stream with the default read-sequence reader"
    (aitools.test.support:call-with-temporary-directory
     (lambda (directory)
       (let ((path (gap-b-write-file directory "data" "abcdef")))
         (with-open-file (stream (sb-ext:parse-native-namestring path)
                                 :element-type '(unsigned-byte 8))
           (multiple-value-bind (octets status)
               (aitools.workspace.infrastructure::%read-stream-octets stream 6 nil)
             (expect (gap-b-read-text octets) :to-equal "abcdef")
             (expect status :to-be nil))))))))

