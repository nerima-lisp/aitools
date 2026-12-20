;;;;
;;;; Whole-file reads and writes through file descriptors, and in-place mode
;;;; and modification-time changes that refuse a symlink or a regular file
;;;; with other hard links.
(in-package #:aitools.store.infrastructure)

;;; Reading and writing whole files.

(defun %fd-stream (fd direction)
  (sb-sys:make-fd-stream fd direction t :element-type '(unsigned-byte 8) :buffering :full))

(defun %read-file (path &key max-bytes)
  (check-type max-bytes (or null (integer 0)))
  (let ((fd (%syscall ("open" path)
              (sb-posix:open path (logior sb-posix:o-rdonly sb-posix:o-nofollow
                                          sb-posix:o-nonblock +o-cloexec+)))))
    (unwind-protect
         (let* ((stat (%syscall ("fstat" path) (sb-posix:fstat fd)))
                (size (sb-posix:stat-size stat)))
           (unless (= (logand (sb-posix:stat-mode stat) sb-posix:s-ifmt) sb-posix:s-ifreg)
             (error 'store-io-error :operation "read" :path path :detail "not a regular file"))
           (when (and max-bytes (> size max-bytes))
             (error 'store-byte-limit-error :operation "read" :path path :detail "file exceeds byte limit"))
           (aitools.store.application::fault-point :after-read-stat path)
           (let ((buffer (make-array size :element-type '(unsigned-byte 8)))
                 (used 0))
             (labels ((read-into (vector start count)
                        (sb-sys:with-pinned-objects (vector)
                          (loop
                            (handler-case
                                (return (sb-posix:read fd (sb-sys:sap+ (sb-sys:vector-sap vector) start) count))
                              (sb-posix:syscall-error (condition)
                                (unless (= (sb-posix:syscall-errno condition) sb-posix:eintr)
                                  (%io-error "read" path condition))))))))
               (loop
                 (loop while (< used (length buffer))
                       for count = (read-into buffer used (- (length buffer) used))
                       do (when (zerop count) (return-from %read-file (subseq buffer 0 used)))
                          (incf used count))
                 (let ((probe (make-array 1 :element-type '(unsigned-byte 8))))
                   (when (zerop (read-into probe 0 1))
                     (return buffer))
                   (when (and max-bytes (>= used max-bytes))
                     (error 'store-byte-limit-error :operation "read" :path path :detail "file exceeds byte limit"))
                   (let* ((capacity (max (1+ used) (* 2 (max 1 used))))
                          (capacity (if max-bytes (min capacity max-bytes) capacity))
                          (next (make-array capacity :element-type '(unsigned-byte 8))))
                     (replace next buffer)
                     (setf (aref next used) (aref probe 0) buffer next)
                     (incf used)))))))
      (sb-posix:close fd))))

(defun %write-and-close (path fd octets sync)
  (let ((stream (%fd-stream fd :output))
        (written nil))
    (unwind-protect
         (%stream-errors ("write" path)
           (write-sequence octets stream)
           (finish-output stream)
           (when sync
             (%syscall ("fsync" path) (sb-posix:fsync fd)))
           (setf written t))
      ;; After a failed write the buffer still holds the bytes; a plain close
      ;; would try to flush them again and signal a second stream error.
      (close stream :abort (not written)))))

(defun %set-created-file-mode (fd mode path)
  (handler-case (sb-posix:fchmod fd mode)
    (sb-posix:syscall-error (condition)
      (%io-error "fchmod" path condition))))

(defun %create-file (root path octets &key mode sync)
  (let* ((mode (or mode #o600))
         (fd (%call-with-parent root path
                                (lambda (dirfd name)
                                  ;; The mode is given to open itself, so the file is never more
                                  ;; permissive than MODE, even for a moment.
                                  (%alien-call ("create" path) "openat"
                                               (function sb-alien:int sb-alien:int sb-alien:c-string sb-alien:int
                                                         &optional sb-alien:unsigned-int)
                                               dirfd name
                                               (logior sb-posix:o-wronly sb-posix:o-creat sb-posix:o-excl sb-posix:o-nofollow
                                                       +o-cloexec+)
                                               mode)))))
    ;; open applies the umask; a requested mode (a file `chmod` set) must
    ;; hold exactly.
    (handler-case (%set-created-file-mode fd mode path)
      (aitools.store.application:store-io-error (condition)
        (sb-posix:close fd)
        (error condition)))
    (%write-and-close path fd octets sync)))

(defun %append-file (root path octets &key sync)
  (let ((fd (%call-with-parent
             root path
             (lambda (dirfd name)
               (%openat dirfd name
                        (logior sb-posix:o-wronly sb-posix:o-append
                                sb-posix:o-nofollow +o-cloexec+)
                        path)))))
    (%write-and-close path fd octets sync)))

;;; Changes in place: mode and modification time.

(defun %open-in-place (dirfd name path)
  "A read-only descriptor of the entry NAME in DIRFD, never through a
symlink, or NIL when its permissions deny opening it (EACCES)."
  (let ((fd (sb-alien:alien-funcall
             (sb-alien:extern-alien "openat" (function sb-alien:int sb-alien:int sb-alien:c-string sb-alien:int
                                                       &optional sb-alien:unsigned-int))
             dirfd name
             (logior sb-posix:o-rdonly sb-posix:o-nofollow sb-posix:o-nonblock +o-cloexec+)
             0)))
    (if (minusp fd)
        (let ((errno (sb-alien:get-errno)))
          (if (= errno sb-posix:eacces)
              nil
              (%errno-error "open" path errno)))
        fd)))

(defun %refuse-shared-inode (operation path mode links &key require-file)
  "A mode or time change applies to the inode, so it would reach every other
hard link of a regular file, including one outside the workspace."
  (let ((type (logand mode sb-posix:s-ifmt)))
    (cond ((= type sb-posix:s-iflnk)
           (error 'store-io-error :operation operation :path path :detail "is a symlink"))
          ((and require-file (/= type sb-posix:s-ifreg))
           (error 'store-io-error :operation operation :path path :detail "not a regular file"))
          ((and (= type sb-posix:s-ifreg) (> links 1))
           (error 'store-io-error :operation operation :path path
                                  :detail (format nil "has ~D hard links" links))))))

(defun %call-in-place (root path operation require-file on-fd on-name)
  "Call ON-FD (fd stat) with an open descriptor of PATH, or, when its
permissions deny opening it, ON-NAME (dirfd name stat) after checking it by
lstat. Either way PATH is checked by %REFUSE-SHARED-INODE first."
  (declare (type function on-fd on-name))
  (%call-with-parent root path
                     (lambda (dirfd name)
                       (let ((fd (%open-in-place dirfd name path)))
                         (if fd
                             (unwind-protect
                                 (let ((stat (%syscall ("fstat" path) (sb-posix:fstat fd))))
                                   (%refuse-shared-inode operation path (sb-posix:stat-mode stat) (sb-posix:stat-nlink stat)
                                                         :require-file require-file)
                                   (funcall on-fd fd stat))
                               (sb-posix:close fd))
                           (let ((stat (%stat-entry-at dirfd name path)))
                             (%refuse-shared-inode operation path (sb-posix:stat-mode stat) (sb-posix:stat-nlink stat)
                                                   :require-file require-file)
                             (funcall on-name dirfd name stat)))))))

(defun %chmod-directory-identity (root path mode identity)
  ;; No permission-denied pathname fallback: only the verified descriptor
  ;; may be changed, even if its name is replaced after opening it.
  (%call-with-parent root path
                     (lambda (dirfd name)
                       (let ((fd (%open-directory-at dirfd name path)))
                         (unwind-protect
                             (let ((stat (%syscall ("fstat" path) (sb-posix:fstat fd))))
                               (unless (equal identity (cons (sb-posix:stat-dev stat) (sb-posix:stat-ino stat)))
                                 (error 'store-io-error :operation "chmod" :path path :detail "directory identity changed"))
                               (%syscall ("chmod" path) (sb-posix:fchmod fd mode))
                               (aitools.store.application::fault-point :after-directory-chmod path)
                               (%syscall ("fsync" path) (sb-posix:fsync fd)))
                           (sb-posix:close fd))))))

(defun %sync-directory (root path)
  (%call-with-parent root path
                     (lambda (dirfd name)
                       (let ((fd (%open-directory-at dirfd name path)))
                         (unwind-protect (%syscall ("fsync" path) (sb-posix:fsync fd))
                           (sb-posix:close fd))))))

(defun %chmod (root path mode)
  (%call-in-place root path "chmod" nil
                  (lambda (fd stat)
                    (declare (ignore stat))
                    (%syscall ("chmod" path) (sb-posix:fchmod fd mode)))
                  (lambda (dirfd name stat)
                    (declare (ignore stat))
                    (%alien-call ("chmod" path) "fchmodat" (function sb-alien:int sb-alien:int sb-alien:c-string sb-alien:unsigned-int
                                           sb-alien:int) dirfd name mode #+darwin #x20 #-darwin #x100))))

(defun %set-mtime (root path unix-seconds)
  "Set the regular file PATH's modification time, keeping its access time."
  (flet ((set-times (atime set)
           (sb-alien:with-alien ((times (array sb-alien:long 4)))
             ;; struct timeval[2]: {atime, 0 usec}, {mtime, 0 usec}. Darwin's
             ;; tv_usec is an int followed by padding, so writing a long 0 over
             ;; both is the same on little-endian machines.
             (setf (sb-alien:deref times 0) atime
                   (sb-alien:deref times 1) 0
                   (sb-alien:deref times 2) unix-seconds
                   (sb-alien:deref times 3) 0)
             (funcall set (sb-alien:addr times)))))
    (%call-in-place root path "utimes" t
                    (lambda (fd stat)
                      (set-times (sb-posix:stat-atime stat)
                                 (lambda (times)
                                   (%alien-call ("utimes" path) "futimes"
                                                (function sb-alien:int sb-alien:int (* (array sb-alien:long 4)))
                                                fd times))))
                    (lambda (dirfd name stat) (set-times (sb-posix:stat-atime stat) (lambda (times) (%alien-call ("utimes" path) "utimensat" (function sb-alien:int sb-alien:int sb-alien:c-string (* (array sb-alien:long 4)) sb-alien:int) dirfd name times #+darwin #x20 #-darwin #x100)))))))

(defun %stat-entry-at (dirfd name path) (sb-posix::with-alien-stat stat () (%alien-call ("fstatat" path) "fstatat" (function sb-alien:int sb-alien:int sb-alien:c-string (* sb-posix::alien-stat) sb-alien:int) dirfd name stat #+darwin #x20 #-darwin #x100) (sb-posix::alien-to-stat stat nil)))
