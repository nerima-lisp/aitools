(in-package #:aitools.env.test)

#+darwin
(describe "aitools.env.application Darwin sys info"
  (it "reports the fixed Darwin fixture CPU count and UID"
    (multiple-value-bind (kind fields)
        (run-flow (function sys-info/k) (make-fake-env-boundaries :host (darwin-host)))
      (expect kind :to-be :ok)
      (expect (field fields "cpus") :to-be 16)
      (expect (field fields "uid") :to-be 1000))))

#+linux
(describe "aitools.env.application sys metrics Linux unavailable load average"
  (it "fails when load average is unavailable"
    (multiple-value-bind (kind error)
        (run-flow (function sys-metrics/k)
                  (linux-metrics-boundaries :load-average-text nil))
      (expect kind :to-be :error)
      (expect (first error) :to-equal "environment.unavailable"))))

(defun metrics-host ()
  (let ((host (darwin-host)))
    (push (cons "/bin/ps"
                (exits-with
                 (format nil
                         "20 25.0 200 /usr/bin/worker~%10 25.0 100 /usr/bin/worker~%30 0.0 0 idle~%")))
          (fake-host-programs host))
    (push (cons "/usr/sbin/netstat" (exits-with *network-darwin-text*))
          (fake-host-programs host))
    host))
(defun linux-metrics-boundaries (&key
     (space '(1000 400))
     (load-average-text "0.75 1.0 2.5 3/100 42")
     (process-output
       (format nil
               "20 25.0 200 /usr/bin/worker~%10 25.0 100 /usr/bin/worker~%30 0.0 0 idle~%")))
  (let ((stat-reads 0)
        (files
          (list (cons "/proc/uptime" "1234.5 600.0")
                (cons "/proc/loadavg" load-average-text)
                (cons "/proc/cpuinfo" (format nil "processor : 0~%processor : 1~%"))
                (cons "/proc/meminfo" (format nil "MemTotal: 16384000 kB~%MemAvailable: 12000000 kB~%"))
                (cons "/etc/passwd" (format nil "root:x:0:0::/root:/bin/sh~%take:x:1000:100::/home/take:/bin/sh~%"))
                (cons "/proc/1/stat" "1 (systemd) S 0 1 1 0 -1 4194560 1 0 0 0 1 1 0 0 20 0 1 0 5 1 1")
                (cons "/proc/1/status" (format nil "Uid:~C0~C0~C0~C0~%" #\Tab #\Tab #\Tab #\Tab))
                (cons "/proc/1/cmdline" (format nil "/sbin/init~C" (code-char 0)))
                (cons "/proc/1/comm" (format nil "systemd~%"))
                (cons "/proc/77/stat" "77 (python3) S 1 77 77 0 -1 4194560 1 0 0 0 1 1 0 0 20 0 1 0 250 1 1")
                (cons "/proc/77/status" (format nil "Uid:~C1000~C1000~C1000~C1000~%" #\Tab #\Tab #\Tab #\Tab))
                (cons "/proc/77/cmdline"
                      (format nil "python3~C-m~Chttp.server~C"
                              (code-char 0) (code-char 0) (code-char 0)))
                (cons "/proc/77/comm" (format nil "python3~%"))
                (cons "/proc/net/dev" *network-linux-text*)
                (cons "/proc/net/tcp" *proc-net-tcp-text*)
                (cons "/proc/net/tcp6" *proc-net-tcp6-text*)))
        (directories '(("/proc" "1" "77" "self" "net")
                       ("/proc/1/fd" "9" "10")
                       ("/proc/77/fd" "0" "3" "4" "5")))
        (links '(("/proc/77/fd/0" . "/dev/null")
                 ("/proc/77/fd/3" . "socket:[55501]")
                 ("/proc/77/fd/4" . "socket:[55502]")
                 ("/proc/77/fd/5" . "socket:[21343]")
                 ("/proc/1/fd/9" . "socket:[55501]")
                 ("/proc/1/fd/10" . "socket:[21342]"))))
    (aitools.env.infrastructure:make-env-boundaries
     :clock (cl-boundary-kit:make-fake-clock :start *fake-epoch-milliseconds*)
     :environment
     (cl-boundary-kit:make-test-environment
      :initial-values '(("PATH" . "/fixture/bin") ("SHELL" . "/bin/bash")))
     :filesystem
     (cl-boundary-kit:make-filesystem
      :read-file-fn
      (lambda (path &key external-format)
        (declare (ignore external-format))
        (if (equal path "/proc/stat")
            (let ((sample (incf stat-reads)))
              (format nil "cpu ~D 0 0 ~D 0 0 0 0~%btime 1700000000~%"
                      (* sample 10) (* sample 90)))
            (cdr (assoc path files :test #'string=))))
      :path-exists-p-fn
      (lambda (path)
        (or (equal path "/proc/stat") (assoc path files :test #'string=))))
     :host-info (cl-boundary-kit:make-test-host-info :hostname "fake-host" :username "tester")
     :list-directory (lambda (path &key check-deadline)
       (let ((entries (cdr (assoc path directories :test #'string=))))
         (when check-deadline
           (loop repeat (length entries) do (funcall check-deadline)))
         entries))
     :read-link (lambda (path) (cdr (assoc path links :test #'string=)))
     :executable-p (lambda (path) (equal path "/fixture/bin/ps"))
     :run-program
     (lambda (program arguments &key timeout)
       (declare (ignore arguments timeout))
       (cond
         ((equal program "/usr/bin/id") (values :exited 0 (format nil "tester~%") ""))
         ((equal program "/fixture/bin/ps") (values :exited 0 process-output ""))
         (t (values :not-started nil nil nil))))
     :file-system-space (lambda (path) (declare (ignore path)) (values-list space))
     :system-identity (lambda () (values "Linux" "6.8.0-45-generic" "x86_64"))
     :user-id (lambda () 1000)
     :workspace-root (lambda (&key check-deadline)
       (when check-deadline (funcall check-deadline))
       "/work")
     :sleep-seconds (lambda (seconds) (declare (ignore seconds))))))

(defun metrics-boundaries (&key (space '(1000 400)))
  #+linux (linux-metrics-boundaries :space space)
  #+darwin (make-fake-env-boundaries :host (metrics-host) :space space)
  #-(or linux darwin) (make-fake-env-boundaries :space space))

(describe "aitools.env.application Linux CPU and memory"
  (cl-weave:it-property "reads generated Linux CPU and memory values"
    ((count (cl-weave:gen-integer :min 1 :max 32))
     (total (cl-weave:gen-integer :min 0 :max 20000000))
     (available (cl-weave:gen-integer :min 0 :max 20000000)))
  (let* ((cpuinfo (with-output-to-string (out)
                    (dotimes (index count) (format out "processor : ~D~%" index))))
         (meminfo (format nil "MemTotal: ~D kB~%MemAvailable: ~D kB~%" total available))
         (boundaries (make-fake-env-boundaries :files (list (cons "/proc/cpuinfo" cpuinfo)
                                                            (cons "/proc/meminfo" meminfo)))))
    (expect (multiple-value-list (aitools.env.application::%cpus-and-memory boundaries :linux))
            :to-equal (list count (* total 1024) (* available 1024)))))
  (it "handles empty, one, and maximum CPU counts"
    (dolist (count (list 0 1 2 16 32))
      (let* ((text (with-output-to-string (out)
                     (dotimes (index count) (format out "processor : ~D~%" index))))
             (boundaries (make-fake-env-boundaries :files (list (cons "/proc/cpuinfo" text)))))
        (expect (multiple-value-list
                 (aitools.env.application::%cpus-and-memory boundaries :linux))
                :to-equal (list (and (plusp count) count) nil nil))))))

(describe "aitools.env.application disk capacity boundaries"
  (it "accepts zero and exact available capacity"
    (dolist (space '((0 0) (1 0) (1 1)))
      (multiple-value-bind (kind fields)
          (run-flow #'sys-disk/k (make-fake-env-boundaries :space space) :path "/fixture")
        (expect kind :to-be :ok)
        (expect (field fields "total_bytes") :to-be (first space))
        (expect (field fields "available_bytes") :to-be (second space))))))
#+linux
(describe "Linux uptime boundaries"
  (it "preserves zero, one, and the maximum generated uptime"
    (dolist (uptime '(0 1 1000000))
      (multiple-value-bind (kind fields)
          (run-flow #'sys-info/k
                    (make-fake-env-boundaries
                     :identity *linux-identity*
                     :files (list (cons "/proc/cpuinfo" "")
                                  (cons "/proc/uptime" (format nil "~D.0 3.0" uptime)))))
        (expect kind :to-be :ok)
        (expect (field fields "uptime_seconds") :to-equal (float uptime 1d0))))))
(describe "unknown process user boundaries"
  (it "preserves zero, one, and the maximum generated UID"
    (dolist (uid '(0 1 100000))
      (let ((boundaries
              (make-fake-env-boundaries
               :identity *linux-identity*
               :files (list (cons "/proc/5/stat" "5 (a) S 1 5 5 0 -1 0 1 0 0 0 1 1 0 0 20 0 1 0 5 1 1")
                            (cons "/proc/5/status" (format nil "Uid: ~D ~D ~D ~D~%" uid uid uid uid)))
               :directories (list (list "/proc" "5")))))
        (multiple-value-bind (kind fields) (run-flow #'sys-procs/k boundaries)
          (expect kind :to-be :ok)
          (expect (object-field (first (field fields "items")) "user")
                  :to-equal (write-to-string uid)))))))
