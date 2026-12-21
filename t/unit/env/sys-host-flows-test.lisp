(in-package #:aitools.env.test)

(defun null-or (value)
  (if (json-null-p value) nil value))

(defparameter *info-fields* (list "os" "os_version" "arch" "cpus" "user" "uid" "hostname" "uptime_seconds" "shell" "memory" "disk"))

(defun darwin-host ()
  (make-fake-host
   :programs (list (cons "/usr/sbin/sysctl" (exits-with (format nil "16~%137438953472~%")))
                   (cons "/usr/bin/vm_stat" (exits-with *vm-stat-text*))
                   (cons "/bin/ps" (exits-with *ps-text*))
                   (cons "/usr/sbin/lsof" (exits-with *lsof-text*)))))

(defun linux-proc-boundaries (&key (host (make-fake-host)))
  (make-fake-env-boundaries
   :identity *linux-identity*
   :environment '(("SHELL" . "/bin/bash"))
   :files (list (cons "/proc/cpuinfo" (format nil "processor	: 0~%~%processor	: 1~%")) (cons "/proc/uptime" "1234.5 600.0")
                (cons "/proc/meminfo" *meminfo-text*)
                (cons "/proc/stat" (format nil "cpu 1~%btime 1700000000~%"))
                (cons "/etc/passwd" (format nil "root:x:0:0::/root:/bin/sh~%take:x:1000:100::/home/take:/bin/sh~%"))
                (cons "/proc/1/stat" "1 (systemd) S 0 1 1 0 -1 4194560 1 0 0 0 1 1 0 0 20 0 1 0 5 1 1")
                (cons "/proc/1/status" (format nil "Uid:	0	0	0	0~%"))
                (cons "/proc/1/cmdline" (format nil "/sbin/init~C" (code-char 0)))
                (cons "/proc/1/comm" (format nil "systemd~%"))
                (cons "/proc/77/stat" "77 (python3) S 1 77 77 0 -1 4194560 1 0 0 0 1 1 0 0 20 0 1 0 250 1 1")
                (cons "/proc/77/status" (format nil "Uid:	1000	1000	1000	1000~%"))
                (cons "/proc/77/cmdline" (format nil "python3~C-m~Chttp.server~C" (code-char 0) (code-char 0) (code-char 0)))
                (cons "/proc/77/comm" (format nil "python3~%"))
                (cons "/proc/net/tcp" *proc-net-tcp-text*)
                (cons "/proc/net/tcp6" *proc-net-tcp6-text*))
   :directories '(("/proc" "1" "77" "self" "net") ("/proc/77/fd" "0" "3" "4") ("/proc/1/fd"))
   :links '(("/proc/77/fd/0" . "/dev/null") ("/proc/77/fd/3" . "socket:[55501]") ("/proc/77/fd/4" . "socket:[55502]"))
   :host host))

(describe "aitools.env.application sys info"
  #+darwin
  (cl-weave:it-property "fills Darwin sys info and preserves generated shell and disk capacity"
      ((shell (cl-weave:gen-string :min-length 1 :max-length 20 :alphabet "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789_-"))
       (available (cl-weave:gen-integer :min 0 :max 1000000))
       (used (cl-weave:gen-integer :min 0 :max 1000000)))
    (let ((host (darwin-host)) (shell-path (format nil "/bin/~A" shell)))
      (multiple-value-bind (kind fields)
          (run-flow (function sys-info/k)
                    (make-fake-env-boundaries
                     :host host :space (list (+ available used) available)
                     :environment (list (cons "SHELL" shell-path))))
        (expect kind :to-be :ok)
        (expect (mapcar (function car) fields) :to-equal *info-fields*)
        (expect (field fields "os") :to-equal "darwin")
        (expect (field fields "arch") :to-equal "arm64")
        (expect (field fields "shell") :to-equal shell-path)
        (expect (field fields "uptime_seconds") :to-equal 72951400.125d0)
        (expect (object-field (field fields "memory") "total") :to-be 137438953472)
        (expect (object-field (field fields "memory") "available") :to-be (* 16384 (+ 2508908 2336582 97304)))
        (expect (object-field (field fields "disk") "total") :to-be (+ available used))
        (expect (object-field (field fields "disk") "available") :to-be available))))

  #+linux
  (cl-weave:it-property "fills sys info from generated Linux proc values"
      ((cpus (cl-weave:gen-integer :min 1 :max 32))
       (uptime (cl-weave:gen-integer :min 0 :max 1000000))
       (available (cl-weave:gen-integer :min 0 :max 20000000)))
    (let ((cpuinfo (with-output-to-string (out)
                     (dotimes (index cpus) (format out "processor : ~D~%" index)))))
      (multiple-value-bind (kind fields)
          (run-flow (function sys-info/k)
                    (make-fake-env-boundaries
                     :identity *linux-identity*
                     :files (list (cons "/proc/cpuinfo" cpuinfo)
                                  (cons "/proc/uptime" (format nil "~D.~D 0.0" (floor uptime 10) (mod uptime 10)))
                                  (cons "/proc/meminfo" (format nil "MemTotal: 20000000 kB~%MemAvailable: ~D kB~%" available)))))
        (expect kind :to-be :ok)
        (expect (mapcar (function car) fields) :to-equal *info-fields*)
        (expect (field fields "os") :to-equal "linux")
        (expect (field fields "cpus") :to-be cpus)
        (expect (field fields "uptime_seconds") :to-equal (float (/ uptime 10) 1d0))
        (expect (object-field (field fields "memory") "available") :to-be (* available 1024)))))
  #+linux
  (it "preserves Linux sys info at CPU, uptime, and memory boundaries"
    (dolist (values (list (list 1 0 0) (list 2 1 1) (list 16 500000 10000000) (list 32 1000000 20000000)))
      (destructuring-bind (cpus uptime available) values
        (let ((cpuinfo (with-output-to-string (out)
                         (dotimes (index cpus) (format out "processor : ~D~%" index)))))
          (multiple-value-bind (kind fields)
              (run-flow (function sys-info/k)
                        (make-fake-env-boundaries
                         :identity *linux-identity*
                         :files (list (cons "/proc/cpuinfo" cpuinfo)
                                      (cons "/proc/uptime" (format nil "~D.0 0.0" uptime))
                                      (cons "/proc/meminfo" (format nil "MemTotal: 20000000 kB~%MemAvailable: ~D kB~%" available)))))
            (expect kind :to-be :ok)
            (expect (field fields "cpus") :to-be cpus)
            (expect (field fields "uptime_seconds") :to-equal (float uptime 1d0))
            (expect (object-field (field fields "memory") "available") :to-be (* available 1024)))))))

  (it "returns environment.unavailable when uptime is missing or unsupported"
    (dolist (boundaries
              (list (make-fake-env-boundaries :identity *linux-identity* :files nil)
                    #+darwin (make-fake-env-boundaries :sysctl-mibs nil)
                    (make-fake-env-boundaries
                     :identity (list "FreeBSD" "14.1" "amd64"))))
      (multiple-value-bind (kind error)
          (run-flow (function sys-info/k) boundaries)
        (expect kind :to-be :error)
        (expect (first error) :to-equal "environment.unavailable")))))

(describe "aitools.env.application sys env"
  (progn
    (flet ((env-filter-p (suffix value choose-prefix)
             (let* ((name (concatenate 'string "Pq" suffix))
                    (long-name (concatenate 'string name "Z"))
                    (environment (list (cons name value) (cons long-name value) (cons "P" "short")
                                       (cons "DB_PASSWORD" value) (cons "GITHUB_TOKEN" value)))
                    (boundaries (make-fake-env-boundaries :environment environment)))
               (multiple-value-bind (kind fields)
                   (run-flow #'sys-env/k boundaries :prefix (funcall choose-prefix name))
                 (and (eq kind :ok) (eql (field fields "total") 2)
                      (equal (mapcar (lambda (item) (object-field item "name")) (field fields "items"))
                             (list name long-name))
                      (equal (mapcar (lambda (item) (object-field item "value")) (field fields "items"))
                             (list value value))
                      (multiple-value-bind (all-kind all-fields) (run-flow #'sys-env/k boundaries)
                        (and (eq all-kind :ok) (eql (field all-fields "total") 5)
                             (eql (field all-fields "redactions") 2)
                             (every (lambda (item)
                                      (or (not (member (object-field item "name") '("DB_PASSWORD" "GITHUB_TOKEN") :test #'string=))
                                          (equal (object-field item "value") "[REDACTED_SECRET]")))
                                    (field all-fields "items")))))))))
      (cl-weave:it-property "filters generated names and masks secret values"
          ((suffix (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "ABCDEFGHIJKLMNOPQRSTUVWXYZ"))
           (value (cl-weave:gen-string :min-length 0 :max-length 20 :alphabet "plain 漢abc123")))
        (expect (env-filter-p suffix value #'identity) :to-be-truthy))
      (it "filters generated names and masks secret values broken omits prefix filtering"
        (let ((broken (env-filter-p "A" "value" (lambda (name) (subseq name 0 0)))))
          (expect broken :to-be-falsy)))))
  (it "checks empty, exact, partial, and longer prefixes including PATH and secret names"
    (let ((boundaries (make-fake-env-boundaries :environment '(("P" . "v") ("PATH" . "v") ("PASSWD" . "v") ("PASSWORD" . "v")))))
      (dolist (case '(("" 4 2) ("P" 4 2) ("PA" 3 2) ("PATH" 1 0) ("PATHS" 0 0) ("PP" 0 0) ("PASSWD" 1 1) ("PASSWORD" 1 1)))
        (multiple-value-bind (kind fields) (run-flow (function sys-env/k) boundaries :prefix (first case))
          (expect kind :to-be :ok)
          (expect (field fields "total") :to-be (second case))
          (expect (field fields "redactions") :to-be (third case)))))))

(describe "aitools.env.application sys tools"
  (cl-weave:it-property "finds generated tools on PATH and reports missing tools"
      ((suffix (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789"))
       (version (cl-weave:gen-string :min-length 1 :max-length 20 :alphabet "abcxyz123")))
    (let* ((name suffix)
           (path (concatenate 'string "/opt/bin/" name))
           (host (make-fake-host :programs (list (cons path (exits-with (format nil "~A~%" version)))))))
      (multiple-value-bind (kind fields)
          (run-flow #'sys-tools/k
                    (make-fake-env-boundaries :environment '(("PATH" . "/usr/bin:/opt/bin"))
                                              :executables (list path) :host host)
                    :names (list name "no-such-tool"))
        (expect kind :to-be :ok)
        (let ((items (field fields "items")))
          (expect (object-field (first items) "path") :to-equal path)
          (expect (object-field (first items) "version") :to-equal version)
          (expect (json-null-p (object-field (second items) "path")) :to-be-truthy)
          (expect (json-null-p (object-field (second items) "version")) :to-be-truthy))
        (expect (mapcar (function first) (fake-host-runs host)) :to-equal
                (list path)))))

  (progn
    (flet ((tool-timeout-p (milliseconds alter)
             (let* ((seen nil)
                    (host (make-fake-host
                           :programs (list (cons "/b/slow"
                             (lambda (arguments timeout) (declare (ignore arguments))
                               (setf seen (funcall alter timeout)) (values :timeout nil "" "")))))))
               (multiple-value-bind (kind fields)
                   (run-flow #'sys-tools/k (make-fake-env-boundaries :environment '(("PATH" . "/b"))
                                            :executables '("/b/slow") :host host)
                             :names '("slow") :timeout (format nil "~Dms" milliseconds))
                 (and (eq kind :ok) (equal seen (/ milliseconds 1000))
                      (json-null-p (object-field (first (field fields "items")) "version")))))))
      (cl-weave:it-property "passes generated per-command timeouts and reports null on timeout"
          ((milliseconds (cl-weave:gen-integer :min 1 :max 5000)))
        (expect (tool-timeout-p milliseconds #'identity) :to-be-truthy))
      (it "passes generated per-command timeouts and reports null on timeout broken truncates fractional seconds"
        (let ((broken (tool-timeout-p 1500 #'floor)))
          (expect broken :to-be-falsy)))))

  (it "probes the default list with its default timeout"
    (let* ((probe (first aitools.data:*env-default-tools*))
           (name (car probe))
           (path (concatenate 'string "/b/" name))
           (seen nil)
           (host
             (make-fake-host
              :programs
              (list
               (cons path
                     (lambda (arguments timeout)
                       (declare (ignore arguments))
                       (setf seen timeout)
                       (values :exited 0 "tool 1.0" "")))))))
      (multiple-value-bind (kind fields)
          (run-flow #'sys-tools/k
                    (make-fake-env-boundaries
                     :environment (list (cons "PATH" "/b"))
                     :executables (list path)
                     :host host))
        (expect kind :to-be :ok)
        (expect (field fields "total")
                :to-be (length aitools.data:*env-default-tools*))
        (expect seen :to-be 5))))

  (it "rejects a name with a directory part and a bad timeout"
    (expect (first (nth-value 1 (run-flow #'sys-tools/k (make-fake-env-boundaries) :names '("../git"))))
            :to-equal "argument.invalid")
    (expect (first (nth-value 1 (run-flow #'sys-tools/k (make-fake-env-boundaries) :names '("git") :timeout "soon")))
            :to-equal "argument.invalid")))

(describe "sys tools named probes"
  (it "uses each supported tool's version arguments and the unknown-tool default"
    (dolist (name '("git" "nix" "sbcl" "node" "npm" "cargo" "rustc" "go"
                    "python3" "make" "gcc" "clang" "docker" "rg" "jq" "other"))
      (let* ((path (concatenate 'string "/b/" name))
             (host (make-fake-host :programs (list (cons path (exits-with "version"))))))
        (multiple-value-bind (kind fields)
            (run-flow #'sys-tools/k
                      (make-fake-env-boundaries :environment '(("PATH" . "/b"))
                                                :executables (list path) :host host)
                      :names (list name))
          (expect kind :to-be :ok)
          (expect (object-field (first (field fields "items")) "name") :to-equal name)
          (expect (object-field (first (field fields "items")) "version") :to-equal "version")
          (expect (fake-host-runs host)
                  :to-equal (list (list path (if (string= name "go")
                                                '("version") '("--version"))))))))))
