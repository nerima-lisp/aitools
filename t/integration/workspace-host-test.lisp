;;;;
;;;; The production workspace boundary context against a real filesystem: odd file
;;;; names, symlinks, FIFOs, the workspace boundary with real symlinks, the
;;;; CPU-sized ordered mapper, and direct cl-boundary-kit objects.
(in-package #:aitools.workspace.integration-test)

(defun host-for (directory)
  (aitools.workspace.infrastructure:make-host-workspace-boundaries :getenv
                                                                   (constantly nil)
                                                                   :home-directory
                                                                   (constantly directory)
                                                                   :current-directory
                                                                   (constantly directory)))

(defun root-for (host directory)
  (aitools.workspace.application:call-with-resolved-root/k host
                                                           :root
                                                           directory
                                                           :on-resolved
                                                           #'identity
                                                           :on-error
                                                           (lambda (reason path)
                                                             (error "root ~A ~A" reason path))))

(defun entry-kinds (host directory)
  (sort
   (mapcar
    (lambda (entry)
      (list (aitools.workspace.application:workspace-entry-name entry) (aitools.workspace.application:workspace-entry-kind entry)))
    (aitools.workspace.application:host-list-directory host directory))
   #'string<
   :key
   #'first))

(describe "aitools workspace production boundary operations" (it "answers NIL for what each reader cannot read"
    (call-with-scratch-directory (lambda (scratch)
      (let ((file (concatenate 'string scratch "/plain.txt"))
            (missing (concatenate 'string scratch "/missing"))
            (host (host-for scratch)))
        (write-file file "p")
        (expect (aitools.workspace.application:host-read-link host file) :to-be nil)
        (expect (aitools.workspace.application:host-read-octets host missing) :to-be nil)
        (expect (multiple-value-list
                 (aitools.workspace.application:host-list-directory host missing))
                :to-equal '(nil nil nil))
        (expect (multiple-value-list
                 (aitools.workspace.application:host-list-directory host file))
                :to-equal '(nil nil nil))))))

  (it "reports a FIFO and reads a file larger than one buffer"
    (call-with-scratch-directory
     (lambda (scratch)
       (let ((fifo (format nil "~A/pipe" scratch))
             (host (host-for scratch)))
         (sb-posix:mkfifo fifo #o600)
         (expect (aitools.workspace.application:workspace-entry-kind
                  (aitools.workspace.application:host-stat host fifo)) :to-be :other)
         (let ((byte #x7))
           (let ((big (format nil "~A/big-~D.bin" scratch byte)))
             (with-open-file (out (sb-ext:parse-native-namestring big) :direction :output
                                  :element-type '(unsigned-byte 8))
               (write-sequence (make-array 70000 :element-type '(unsigned-byte 8)
                                           :initial-element byte) out))
             (let ((octets (aitools.workspace.application:host-read-octets host big)))
               (expect (length octets) :to-be 70000)
               (expect (every (lambda (octet) (= octet byte)) octets) :to-be t))))))))

  (it
 "reports root and non-root working directories, preserving backslashes"
 (call-with-scratch-directory
  (lambda (scratch)
    (let* ((previous (sb-posix:getcwd))
           (backslash-directory (format nil "~A/back\\slash" scratch))
           (host
             (aitools.workspace.infrastructure:make-host-workspace-boundaries
              :getenv (constantly nil)))
           (pathname-host
             (aitools.workspace.infrastructure:make-host-workspace-boundaries
              :getenv (constantly nil)
              :current-directory (lambda () (sb-ext:parse-native-namestring backslash-directory)))))
      (make-directories backslash-directory)
      (unwind-protect
          (progn
            (sb-posix:chdir "/")
            (expect (aitools.workspace.application:host-current-directory host)
                    :to-equal "/")
            (sb-posix:chdir (format nil "~A/" scratch))
            (expect (aitools.workspace.application:host-current-directory host)
                    :to-equal scratch)
            (sb-posix:chdir backslash-directory)
            (expect (aitools.workspace.application:host-current-directory host)
                    :to-equal backslash-directory)
            (expect (aitools.workspace.application:host-current-directory pathname-host)
                    :to-equal backslash-directory))
        (sb-posix:chdir previous))))))

  (it "refuses a non-function workspace capability"
    (expect
     (handler-case
         (aitools.workspace.application:make-workspace-boundaries
          :list-directory #'identity :stat 42 :read-link #'identity :read-octets #'identity
          :environment (cl-boundary-kit:make-test-environment)
          :working-directory (cl-boundary-kit:make-working-directory :get-fn (lambda () "/"))
          :home-directory #'identity)
       (error (condition) (princ-to-string condition)))
     :to-equal "make-workspace-boundaries: STAT must be a function, got 42"))
  (it "reads independent octet boundary values"
    (call-with-scratch-directory
     (lambda (scratch)
       (let ((host (host-for scratch)))
         (dolist (byte '(0 1 255))
           (let ((path (format nil "~A/octet-~D" scratch byte)))
             (with-open-file (out (sb-ext:parse-native-namestring path)
                                  :direction :output :element-type '(unsigned-byte 8))
               (write-byte byte out))
             (expect (aitools.workspace.application:host-read-octets host path)
                     :to-equalp (vector byte))))))))
)

(describe "aitools workspace scan under a root reached through a symlink"
  (it "maps a start given by its real path into the root named through the link"
    ;; `--root /tmp/x` from the working directory /private/tmp/x on macOS:
    ;; the root is lexical, a start typed from the working directory is real.
    (call-with-scratch-directory (lambda (scratch)
      (let ((real-root (concatenate 'string scratch "/real/ws"))
            (linked-root (concatenate 'string scratch "/link/ws")))
        (write-file (concatenate 'string real-root "/a.txt") "a")
        (write-file (concatenate 'string real-root "/sub/b.txt") "b")
        (write-file (concatenate 'string scratch "/elsewhere/c.txt") "c")
        (make-symlink "real" (concatenate 'string scratch "/link"))
        (let* ((host (host-for scratch))
               (root (root-for host linked-root)))
          (flet ((scan (paths)
                   (let ((found '()))
                     (aitools.workspace.application:call-with-workspace-scan/k
                      host root
                      :paths paths
                      :emit (lambda (entry result)
                              (declare (ignore result))
                              (push (aitools.workspace.application:scan-entry-path entry) found)
                              nil)
                      :on-complete (lambda (source stopped)
                                     (declare (ignore source stopped))
                                     (sort found #'string<))
                      :on-error (lambda (reason path) (list reason path))))))
            (expect (aitools.workspace.application:workspace-root-path root) :to-equal linked-root)
            (expect (scan (list (concatenate 'string real-root "/a.txt") (concatenate 'string real-root "/sub")))
                    :to-equal '("a.txt" "sub/b.txt"))
            (expect (scan (list (format nil "~A/a.txt" linked-root))) :to-equal (list "a.txt"))
            (expect (scan (list (concatenate 'string scratch "/elsewhere/c.txt")))
                    :to-equal (list :outside-root (concatenate 'string scratch "/elsewhere/c.txt")))
            (expect (aitools.workspace.application:workspace-path-ignored-p
                     host root (concatenate 'string real-root "/.git/config"))
                    :to-be-truthy))))))))
