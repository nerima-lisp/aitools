;;;;
;;;; The env flows over the production boundary context on the machine running the
;;;; suite: real uname(2), statfs(2), /proc or sysctl/vm_stat/ps/lsof, and the
;;;; installed zoneinfo database. Field presence is asserted on Linux and
;;;; Darwin alike; a check whose source the host lacks
;;;; (no zoneinfo, no lsof in a build sandbox) is skipped, not passed.
(in-package #:aitools.env.test)

(defun host-boundaries ()
  "Create a fresh production context; construction performs no I/O."
  (aitools.env.infrastructure:make-production-env-boundaries :workspace-root (function aitools.workspace.infrastructure:workspace-marker-root)))

(defun host-zoneinfo-file (name)
  (find-if #'probe-file
           (mapcar (lambda (directory) (join-directory directory name))
                   (zoneinfo-directories (uiop:getenv "TZDIR")))))

(describe "aitools.env integration on this host"
  (it "fills sys info from the real host"
    (multiple-value-bind (kind fields) (run-flow #'sys-info/k (host-boundaries))
      (expect kind :to-be :ok)
      (expect (field fields "os") :to-equal (string-downcase (software-type)))
      (expect (plusp (length (field fields "arch"))) :to-be-truthy)
      (expect (plusp (field fields "cpus")) :to-be-truthy)
      (expect (field fields "uid") :to-be (sb-posix:getuid))
      (let ((memory (field fields "memory")) (disk (field fields "disk")))
        (expect (< 0 (object-field memory "available") (object-field memory "total")) :to-be-truthy)
        (expect (<= 0 (object-field disk "available") (object-field disk "total")) :to-be-truthy)
        (expect (plusp (object-field disk "total")) :to-be-truthy))))
  (it "lists this test process in sys procs without touching it"
    (multiple-value-bind (kind fields) (run-flow #'sys-procs/k (host-boundaries) :limit 100000)
      (expect kind :to-be :ok)
      (let ((self (find (sb-posix:getpid) (field fields "items") :key (lambda (item) (object-field item "pid")))))
        (expect self :to-be-truthy)
        (expect (object-field self "ppid") :to-be (sb-posix:getppid))
        (expect (stringp (object-field self "started")) :to-be-truthy))))

  (it "shows a socket this test is listening on, or skips when no source"
    (let ((socket (make-instance 'sb-bsd-sockets:inet-socket :type :stream :protocol :tcp)))
      (unwind-protect
           (progn
             (setf (sb-bsd-sockets:sockopt-reuse-address socket) t)
             (sb-bsd-sockets:socket-bind socket #(127 0 0 1) 0)
             (sb-bsd-sockets:socket-listen socket 1)
             (multiple-value-bind (address port) (sb-bsd-sockets:socket-name socket)
               (declare (ignore address))
               (multiple-value-bind (kind result) (run-flow #'sys-ports/k (host-boundaries))
                 ;; No /proc/net/tcp on Linux or no lsof on Darwin (a build
                 ;; sandbox) is a missing source: skip, never a hard failure.
                 (when (eq kind :error)
                   (expect (first result) :to-equal "environment.unavailable")
                   (cl-weave:skip "no listening-socket source on this host"))
                 (when (eq kind :partial)
                   (expect (object-field (field result "coverage") "ipv4") :to-equal "ok")
                   (expect (field result "source_unavailable") :to-equal '("/proc/net/tcp6")))
                 (expect (member kind '(:ok :partial)) :to-be-truthy)
                 (expect (field result "total") :to-be (length (field result "items")))
                 (expect (find port (field result "items")
                               :key (lambda (item) (object-field item "port")))
                         :to-be-truthy))))
        (sb-bsd-sockets:socket-close socket))))

  (it "reports path null for a command that is not installed"
    (multiple-value-bind (kind fields) (run-flow #'sys-tools/k (host-boundaries) :names '("aitools-no-such-command-9f3"))
      (expect kind :to-be :ok)
      (expect (json-null-p (object-field (first (field fields "items")) "path")) :to-be-truthy)))

  (it "reads the installed America/New_York exactly like the captured fixture"
    (let ((path (host-zoneinfo-file "America/New_York")))
      (unless path (cl-weave:skip "no zoneinfo database on this host"))
      (let ((host-zone (parse-tzif "America/New_York" (octets-from-latin-1 (uiop:read-file-string path :external-format :latin-1)))))
        (dolist (instant (list (utc-ms 2026 3 8 6 59 59) (utc-ms 2026 3 8 7 0 0)
                               (utc-ms 2026 11 1 6 0 0) (utc-ms 2040 7 1 0 0 0)))
          (expect (offset-at host-zone instant) :to-equal (offset-at *new-york* instant))))))

  (it "converts through the installed database for Asia/Tokyo"
    (unless (host-zoneinfo-file "Asia/Tokyo") (cl-weave:skip "no zoneinfo database on this host"))
    (multiple-value-bind (kind fields) (run-flow #'time-convert/k (host-boundaries) "2026-03-08T06:30:00Z" :tz "Asia/Tokyo")
      (expect kind :to-be :ok)
      (expect (field fields "result") :to-equal "2026-03-08T15:30:00+09:00"))))

(defun call-in-directory (directory thunk)
  "Call THUNK with the process working directory set to DIRECTORY."
  (let ((previous (uiop:getcwd)))
    (unwind-protect (progn (uiop:chdir directory) (funcall thunk))
      (uiop:chdir previous))))

(defun host-workspace-root ()
  (funcall (cl-boundary-kit:boundary-context-require
            (host-boundaries) :env-workspace-root)))

(defun git-ancestor-p (directory)
  (loop for current = (uiop:ensure-directory-pathname directory) then (uiop:pathname-parent-directory-pathname current)
        thereis (probe-file (merge-pathnames ".git" current))
        until (equal (namestring current) "/")))

(defun call-with-scratch-directory (function)
  "Call FUNCTION with a fresh directory's real namestring (trailing slash),
made under the first of $TMPDIR, /tmp and /var/tmp with no .git above it,
else under $TMPDIR; removed afterwards."
  (let* ((candidates (remove nil (list (uiop:getenv "TMPDIR") "/tmp" "/var/tmp")))
         (parent (or (find-if-not #'git-ancestor-p candidates) (first candidates)))
         (base (namestring (truename (uiop:ensure-directory-pathname
                                      (sb-posix:mkdtemp (format nil "~A/aitools-env-root-XXXXXX"
                                                                (string-right-trim "/" parent))))))))
    (unwind-protect (funcall function base)
      (uiop:delete-directory-tree (pathname base)
                                  :validate (lambda (path) (search "aitools-env-root-" (namestring path)))))))

(defun host-capability (key &rest arguments)
  (apply (cl-boundary-kit:boundary-context-require (host-boundaries) key)
         arguments))
(defun host-read-file (path external-format)
  (let ((filesystem (cl-boundary-kit:boundary-context-require
                     (host-boundaries) :env-filesystem)))
    (when (cl-boundary-kit:filesystem-path-exists-p filesystem path)
      (handler-case
          (cl-boundary-kit:filesystem-read-file
           filesystem path :external-format external-format)
        (file-error () nil)))))

(defun write-scratch-file (path content &key (mode #o644))
  (with-open-file (out path :direction :output :if-exists :supersede :external-format :utf-8)
    (write-string content out))
  (sb-posix:chmod path mode)
  path)

(describe "aitools.env production adapters"
  (describe "production file reads"
    (cl-weave:it-property "reads generated UTF-8 and Latin-1 bytes within the limit"
        ((content (cl-weave:gen-string :min-length 0 :max-length 20 :alphabet "ahé漢lo")))
      (call-with-scratch-directory
       (lambda (base)
         (let* ((path (write-scratch-file (concatenate 'string base "t.txt") content))
                (octets (sb-ext:string-to-octets content :external-format :utf-8))
                (latin (map 'string #'code-char octets)))
           (expect (host-read-file path :utf-8) :to-equal content)
           (expect (host-read-file path :latin-1) :to-equal latin)
           (when (plusp (length octets))
             (let ((aitools.env.infrastructure::*maximum-read-bytes* (length octets)))
               (expect (host-read-file path :latin-1) :to-equal latin)
               (expect (host-read-file path :utf-8) :to-equal content))
             (let ((aitools.env.infrastructure::*maximum-read-bytes* (1- (length octets))))
               (expect (host-read-file path :latin-1) :to-be nil)))
           (when (plusp (length content))
             (let ((aitools.env.infrastructure::*maximum-read-bytes* (1- (length content))))
               (expect (host-read-file path :utf-8) :to-be nil)))))))
    (it "handles empty files, UTF-8 and the one-byte limit, and missing paths"
      (call-with-scratch-directory
       (lambda (base)
         (let ((path (write-scratch-file (concatenate 'string base "t.txt") "")))
           (expect (host-read-file path :utf-8) :to-equal "")
           (write-scratch-file path "a")
           (let ((aitools.env.infrastructure::*maximum-read-bytes* 1))
             (expect (host-read-file path :utf-8) :to-equal "a"))
           (write-scratch-file path "héllo")
           (let ((aitools.env.infrastructure::*maximum-read-bytes* 3))
             (expect (host-read-file path :utf-8) :to-be nil))
           (expect (host-read-file (concatenate 'string base "missing.txt") :utf-8)
                   :to-be nil))))))

  (describe "production directory listing"
    (cl-weave:it-property "lists generated file and directory names"
        ((suffix (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "abcxyz")))
      (call-with-scratch-directory
       (lambda (base)
         (let ((file (concatenate 'string "a" suffix))
               (directory (concatenate 'string "d" suffix)))
           (write-scratch-file (concatenate 'string base file) "")
           (ensure-directories-exist (concatenate 'string base directory "/"))
           (expect (sort (host-capability :env-list-directory base) #'string<)
                   :to-equal (list file directory))
           (expect (host-capability :env-list-directory (concatenate 'string base "none"))
                   :to-be nil)))))
    (it "lists one-character file and directory names"
      (call-with-scratch-directory
       (lambda (base)
         (write-scratch-file (concatenate 'string base "a") "")
         (ensure-directories-exist (concatenate 'string base "d/"))
         (expect (sort (host-capability :env-list-directory base) #'string<)
                 :to-equal '("a" "d"))))))

  (cl-weave:it-property "reads generated symlink targets and rejects a non-link"
      ((suffix (cl-weave:gen-string :min-length 1 :max-length 24 :alphabet "abcxyz123")))
    (call-with-scratch-directory
     (lambda (base)
       (let ((target (concatenate 'string "target/" suffix))
             (path (concatenate 'string base "link")))
         (sb-posix:symlink target path)
         (expect (host-capability :env-read-link path) :to-equal target)
         (expect (host-capability :env-read-link base) :to-be nil)))))

  (it "checks representative executable file permission modes"
    (call-with-scratch-directory
     (lambda (base)
       (dolist (mode '(#o000 #o100 #o200 #o300 #o400 #o500 #o600 #o700 #o644 #o755))
         (let ((path (write-scratch-file (format nil "~Afile-~O" base mode) "x" :mode mode)))
           (expect (host-capability :env-executable-p path)
                   :to-be (if (logbitp 6 mode) t nil))))
       (expect (host-capability :env-executable-p base) :to-be nil)
       (expect (host-capability :env-executable-p (concatenate 'string base "none")) :to-be nil))))

  (it "runs a program to its exit, stops one at the timeout, and reports one that cannot start"
    (let ((sh (aitools.env.application:find-executable (host-boundaries) "sh"))
          (sleep (aitools.env.application:find-executable (host-boundaries) "sleep")))
      (unless (and sh sleep) (cl-weave:skip "sh or sleep is not on PATH"))
      (expect (multiple-value-list (host-capability :env-run-program sh '("-c" "printf out; printf err >&2; exit 3") :timeout 10))
              :to-equal '(:exited 3 "out" "err"))
      (expect (nth-value 0 (host-capability :env-run-program sleep '("5") :timeout 1/5)) :to-be :timeout)
      (expect (multiple-value-list (host-capability :env-run-program "/nonexistent/aitools-no-such-program" '() :timeout 1))
              :to-equal '(:not-started nil nil nil))))
  (it "uses the default child-process adapter when none is supplied"
    (let* ((boundaries
             (aitools.env.infrastructure:make-env-boundaries
              :clock (cl-boundary-kit:make-fake-clock :start 0)
              :environment (cl-boundary-kit:make-test-environment)
              :filesystem (cl-boundary-kit:make-test-filesystem)
              :host-info (cl-boundary-kit:make-test-host-info :hostname "fake-host" :username "tester")))
           (run-program (cl-boundary-kit:boundary-context-require boundaries :env-run-program)))
      (expect (multiple-value-list
               (funcall run-program "/bin/sh"
                        '("-c" "printf out; printf err >&2; exit 3")
                        :timeout 10))
              :to-equal '(:exited 3 "out" "err"))))

  (it "answers NIL for the space of a path that does not exist"
    (expect (host-capability :env-file-system-space "/nonexistent/aitools-no-such-directory") :to-be nil)))

(describe "aitools.env unsupported disk host"
  (it "reports unavailable filesystem capacity"
    (multiple-value-bind (kind error)
        (run-flow #'sys-disk/k (make-fake-env-boundaries :identity '("Other" "1" "generic")))
      (expect kind :to-be :error)
      (expect (first error) :to-equal "environment.unavailable"))))
