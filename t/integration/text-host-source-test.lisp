;;;;
;;;; The production TEXT-SOURCE against a real filesystem, and the text read
;;;; flow over it.
(in-package #:aitools.text.integration-test)

(defun source () (aitools.text.infrastructure:make-host-text-source))

(describe "aitools text production source"
  (it "follows a symlink to a file and refuses directories, FIFOs, and missing paths"
    (call-with-scratch-directory (lambda (scratch)
      (write-file (concatenate 'string scratch "/target") "x")
      (make-symlink "target" (concatenate 'string scratch "/link"))
      (sb-posix:mkfifo (concatenate 'string scratch "/pipe") #o600)
      (expect (funcall (cl-boundary-kit:boundary-context-require (source) :text-file-size) (concatenate 'string scratch "/link")) :to-be 1)
      (expect (funcall (cl-boundary-kit:boundary-context-require (source) :text-read-octets) scratch) :to-be-falsy)
      (expect (funcall (cl-boundary-kit:boundary-context-require (source) :text-read-octets) (concatenate 'string scratch "/pipe")) :to-be-falsy)
      (expect (funcall (cl-boundary-kit:boundary-context-require (source) :text-file-size) (concatenate 'string scratch "/none")) :to-be-falsy))))

  (it "tells a file it may not open apart from a missing one"
    (call-with-scratch-directory (lambda (scratch)
      (let ((path (concatenate 'string scratch "/locked")))
        (write-file path "secret")
        (write-file (concatenate (quote string) scratch "/openable") "data")
        (sb-posix:chmod path 0)
        (unwind-protect
             (progn
               (expect (multiple-value-list (funcall (cl-boundary-kit:boundary-context-require (source) :text-file-size) path))
                       :to-equal '(nil :unreadable))
               (cl-weave:with-mocked-functions
                (((symbol-function (quote sb-posix:fstat))
                  (lambda (fd)
                    (declare (ignore fd))
                    (error (make-condition (quote sb-posix:syscall-error)
                                           :errno sb-posix:ebadf)))))
                (expect
                 (multiple-value-list
                  (funcall (cl-boundary-kit:boundary-context-require (source) :text-file-size)
                           (concatenate (quote string) scratch "/openable")))
                 :to-equal (quote (nil :unreadable))))
               (expect (multiple-value-list (funcall (cl-boundary-kit:boundary-context-require (source) :text-read-octets) path))
                       :to-equal '(nil :unreadable))
               (expect (multiple-value-list (funcall (cl-boundary-kit:boundary-context-require (source) :text-read-prefix) path 4))
                       :to-equal '(nil :unreadable))
               (expect (multiple-value-list (funcall (cl-boundary-kit:boundary-context-require (source) :text-call-with-chunks) path 4 (lambda (chunk) (declare (ignore chunk)) nil)))
                       :to-equal '(nil :unreadable))
               (dolist (missing (list (concatenate 'string scratch "/none")
                                      (concatenate 'string scratch "/locked/below")))
                 (expect (multiple-value-list (funcall (cl-boundary-kit:boundary-context-require (source) :text-file-size) missing))
                         :to-equal '(nil))
                 (expect (multiple-value-list (funcall (cl-boundary-kit:boundary-context-require (source) :text-read-prefix) missing 4))
                         :to-equal '(nil))
                 (expect (multiple-value-list (funcall (cl-boundary-kit:boundary-context-require (source) :text-read-octets) missing))
                         :to-equal '(nil)))
               (expect (aitools.text.application:call-with-text-file/k
                        (source) path
                        :on-text (lambda (octets layout) (declare (ignore octets layout)) :text)
                        :on-binary (lambda (prefix size) (declare (ignore prefix size)) :binary)
                        :on-missing (lambda (path) (declare (ignore path)) :missing)
                        :on-unreadable (lambda (path) (declare (ignore path)) :unreadable))
                       :to-be :unreadable))
          (sb-posix:chmod path #o600))))))

  (it "makes write --content-file of a file it may not open environment.io, not input.not-found"
    (call-with-scratch-directory (lambda (scratch)
      (let ((root (concatenate 'string scratch "/work"))
            (locked (concatenate 'string scratch "/locked"))
            (previous (sb-posix:getenv "XDG_STATE_HOME")))
        (make-directories root)
        (write-file locked "secret")
        (sb-posix:chmod locked 0)
        (sb-posix:setenv "XDG_STATE_HOME" (concatenate 'string scratch "/state") 1)
        (unwind-protect
             (multiple-value-bind (app registry) (aitools/cli:build-app)
               (let* ((out (make-string-output-stream))
                      (err (make-string-output-stream))
                      (code (aitools/cli:dispatch app registry
                                                  (list "aitools" "--root" root "write" "x" "--content-file" locked)
                                                  :stdout out :stderr err))
                      (output (get-output-stream-string out))
                      (envelope (json-kit:parse (if (plusp (length output)) output (get-output-stream-string err))))
                      (error-object (gethash "error" envelope)))
                 (expect (gethash "code" error-object) :to-equal "environment.io")
                 (expect (gethash "message" error-object) :to-equal (format nil "cannot read ~A" locked))
                 (expect code :to-be (gethash "exit_code" error-object))
                 (expect (probe-file (sb-ext:parse-native-namestring (concatenate 'string root "/x"))) :to-be-falsy)))
          (if previous
              (sb-posix:setenv "XDG_STATE_HOME" previous 1)
              (sb-posix:unsetenv "XDG_STATE_HOME"))
          (sb-posix:chmod locked #o600))))))

  (cl-weave:it-property "reads generated files larger than one buffer completely"
    ((size (cl-weave:gen-integer :min 65537 :max 200000))
     (factor (cl-weave:gen-integer :min 1 :max 255)))
    (call-with-scratch-directory
     (lambda (scratch)
       (let ((path (concatenate 'string scratch "/big"))
             (bytes (make-array size :element-type '(unsigned-byte 8))))
         (dotimes (i size) (setf (aref bytes i) (mod (* i factor) 256)))
         (write-file path bytes)
         (expect (funcall (cl-boundary-kit:boundary-context-require (source) :text-read-octets) path)
                 :to-equalp bytes)))))

  (cl-weave:it-property "reads generated prefixes and continuations on the same descriptor"
    ((size (cl-weave:gen-integer :min 8192 :max 200000))
     (count (cl-weave:gen-integer :min 1 :max 8192)))
    (call-with-scratch-directory
     (lambda (scratch)
       (let ((path (concatenate 'string scratch "/big"))
             (bytes (make-array size :element-type '(unsigned-byte 8)))
             (seen '()))
         (dotimes (i size) (setf (aref bytes i) (mod (* i 31) 256)))
         (write-file path bytes)
         (flet ((sniff (requested continue)
                  (funcall (cl-boundary-kit:boundary-context-require (source) :text-read-sniffed)
                           path requested
                           (lambda (prefix file-size)
                             (push (list (length prefix) file-size) seen)
                             continue))))
           (expect (sniff count nil) :to-equalp (subseq bytes 0 count))
           (expect (sniff count t) :to-equalp bytes)
           (expect (sniff (1+ size) t) :to-equalp bytes)
           (expect (reverse seen) :to-equal (list (list count size) (list count size) (list size size))))))))

  (it "names no file with a path holding NUL or a character the file system cannot encode"
    (call-with-scratch-directory (lambda (scratch)
      (let ((target (concatenate 'string scratch "/target")))
        (write-file target "bytes")
        (dolist (path (list (format nil "~A~Csuffix" target (code-char 0))
                            (format nil "~A~C" target (code-char #xD800))))
          (expect (multiple-value-list (funcall (cl-boundary-kit:boundary-context-require (source) :text-file-size) path)) :to-equal '(nil))
          (expect (multiple-value-list (funcall (cl-boundary-kit:boundary-context-require (source) :text-read-prefix) path 2)) :to-equal '(nil))
          (expect (multiple-value-list (funcall (cl-boundary-kit:boundary-context-require (source) :text-read-octets) path)) :to-equal '(nil))
          (expect (multiple-value-list (funcall (cl-boundary-kit:boundary-context-require (source) :text-read-sniffed) path 2 (constantly t)))
                  :to-equal '(nil)))))))

  (cl-weave:it-property "stops generated chunked reads when requested"
    ((input (cl-weave:gen-string :min-length 1 :max-length 100 :alphabet "abcdefgh"))
     (count (cl-weave:gen-integer :min 1 :max 16)))
    (call-with-scratch-directory
     (lambda (scratch)
       (let ((path (concatenate 'string scratch "/full"))
             (chunks '()))
         (write-file path input)
         (expect (funcall (cl-boundary-kit:boundary-context-require (source) :text-call-with-chunks)
                          path count (lambda (chunk) (push (text chunk) chunks) :stop))
                 :to-be t)
         (expect chunks :to-equal (list (subseq input 0 (min count (length input)))))
         (setf chunks '())
         (expect (funcall (cl-boundary-kit:boundary-context-require (source) :text-call-with-chunks)
                          path count (lambda (chunk) (push (text chunk) chunks) nil))
                 :to-be t)
         (expect (apply #'concatenate 'string (reverse chunks)) :to-equal input)))))

  (it "retries an interrupted read and propagates other syscall errors"
    (call-with-scratch-directory (lambda (scratch)
      (let* ((path (concatenate 'string scratch "/input"))
             (buffer (make-array 4 :element-type '(unsigned-byte 8)))
             (fd (progn
                   (write-file path "data")
                   (sb-posix:open path sb-posix:o-rdonly)))
             (original (symbol-function 'sb-posix:read))
             (calls 0))
        (unwind-protect
             (progn
               (expect
                (sb-sys:with-pinned-objects (buffer)
                  (aitools.text.infrastructure::%posix-read
                   fd
                   (sb-sys:vector-sap buffer)
                   4
                   (lambda (actual-fd sap count)
                     (incf calls)
                     (if (= calls 1)
                         (error (make-condition 'sb-posix:syscall-error
                                                :errno sb-posix:eintr))
                         (funcall original actual-fd sap count)))))
                :to-be 4)
               (expect (text buffer) :to-equal "data")
               (expect calls :to-be 2)
               (expect
                (handler-case
                    (sb-sys:with-pinned-objects (buffer)
                      (aitools.text.infrastructure::%posix-read
                       -1 (sb-sys:vector-sap buffer) 4))
                  (sb-posix:syscall-error (condition)
                    (sb-posix:syscall-errno condition)))
                :to-be sb-posix:ebadf))
          (sb-posix:close fd))))))

  (it "exposes all host text operations through a boundary context"
  (let ((context (source)))
    (dolist (key '(:text-file-size
                   :text-read-prefix
                   :text-read-octets
                   :text-call-with-chunks
                   :text-read-sniffed
                   :text-read-range))
      (expect (cl-boundary-kit:boundary-context-present-p context key) :to-be t)))))

