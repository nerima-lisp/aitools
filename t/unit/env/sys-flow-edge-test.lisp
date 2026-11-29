(in-package #:aitools.env.test)

(describe "aitools.env.application sys commands on an unsupported or sparse host"
  (it "rejects sys commands on an unknown OS"
    (let ((host (darwin-host)))
      (multiple-value-bind (kind error)
          (run-flow (function sys-info/k)
                    (make-fake-env-boundaries
                     :identity (list "FreeBSD" "14.1" "amd64")
                     :host host))
        (expect kind :to-be :error)
        (expect (first error) :to-equal "environment.unavailable")
        (expect (fake-host-runs host) :to-equal nil))
      (multiple-value-bind (kind error)
          (run-flow (function sys-disk/k)
                    (make-fake-env-boundaries
                     :identity (list "FreeBSD" "14.1" "amd64")))
        (expect kind :to-be :error)
        (expect (first error) :to-equal "environment.unavailable"))
      (multiple-value-bind (kind error)
          (run-flow (function sys-metrics/k)
                    (make-fake-env-boundaries
                     :identity (list "FreeBSD" "14.1" "amd64")
                     :host host))
        (expect kind :to-be :error)
        (expect (first error) :to-equal "environment.unavailable")
        (expect (fake-host-runs host) :to-equal nil))))
  #+darwin
  (it "rejects negative Darwin load averages"
    (multiple-value-bind (kind error)
        (run-flow (function sys-metrics/k)
                  (make-fake-env-boundaries :host (metrics-host)
                                   :sysctl-mibs (list (cons :vm-loadavg
                                                            (list -0.5d0 0.25d0 0.125d0)))))
      (expect kind :to-be :error)
      (expect (first error) :to-equal "environment.unavailable")))
  (cl-weave:it-property "preserves generated host identity while reporting unknown values as null"
    ((release (cl-weave:gen-string :min-length 1 :max-length 20 :alphabet "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789.-"))
     (arch (cl-weave:gen-string :min-length 1 :max-length 20 :alphabet "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789_-")))
  (multiple-value-bind (kind fields)
      (run-flow (function sys-info/k)
                (make-fake-env-boundaries
                 :identity (list #+darwin "Darwin" #+linux "Linux" release arch)
                 :files #+darwin *zoneinfo-files*
                        #+linux (list (cons "/proc/uptime" "1.0 0.0"))
                 :environment nil))
    (expect kind :to-be :ok)
    (expect (field fields "os_version") :to-equal release)
    (expect (field fields "arch") :to-equal arch)
    (expect (json-null-p (field fields "cpus")) :to-be-truthy)
    (expect (json-null-p (field fields "shell")) :to-be-truthy)))
  #+linux
  (it "rejects malformed Linux load averages and CPU counter data"
    (expect (aitools.env.application::%load-average
             (make-fake-env-boundaries :files (list (cons "/proc/loadavg" "0.75 bad 2.5 1/100 42")))
             :linux)
            :to-be nil)
    (expect (aitools.env.application::%load-average
             (make-fake-env-boundaries :files nil)
             :darwin)
            :to-be nil)
    (expect (aitools.env.application::%metrics-cpu
             (make-fake-env-boundaries :files nil)
             :linux)
            :to-be nil)
    (expect (aitools.env.application::%metrics-cpu
             (make-fake-env-boundaries :files nil)
             :darwin)
            :to-be nil))
  #+darwin
  (it "rejects a Darwin uptime derived from a future boot time"
    (multiple-value-bind (kind error)
        (run-flow (function sys-info/k)
                  (make-fake-env-boundaries
                   :now 0
                   :sysctl-mibs (list (cons :kern-boottime 1d0))))
      (expect kind :to-be :error)
      (expect (first error) :to-equal "environment.unavailable")))

  (it-each ((sys-procs/k "aitools sys tools ps") (sys-ports/k "aitools sys tools lsof"))
      "answers ~S on an unknown OS with environment.unavailable and `~A`"
      (flow repair)
    (multiple-value-bind (kind error)
        (run-flow (symbol-function flow) (make-fake-env-boundaries :identity '("FreeBSD" "14.1" "amd64") :host (darwin-host)))
      (expect kind :to-be :error)
      (expect (first error) :to-equal "environment.unavailable")
      (expect (getf (first (getf (cddr error) :repairs)) :command) :to-equal repair)))

  #+linux
  (cl-weave:it-property "reports null CPU and memory alongside generated uptime"
      ((uptime (cl-weave:gen-integer :min 0 :max 1000000)))
    (multiple-value-bind (kind fields)
        (run-flow (function sys-info/k)
                  (make-fake-env-boundaries
                   :identity *linux-identity*
                   :files (list (cons "/proc/cpuinfo" "")
                                (cons "/proc/uptime" (format nil "~D.0 3.0" uptime)))))
      (expect kind :to-be :ok)
      (expect (null-or (field fields "cpus")) :to-be nil)
      (expect (null-or (object-field (field fields "memory") "total")) :to-be nil)
      (expect (null-or (object-field (field fields "memory") "available")) :to-be nil)
      (expect (field fields "uptime_seconds") :to-equal (float uptime 1d0))))

  (cl-weave:it-property "takes generated version text from stderr when stdout is blank"
      ((suffix (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "0123456789.")))
    (let* ((version (concatenate 'string "openjdk " suffix))
           (host (make-fake-host
                  :programs (list (cons "/b/java"
                                        (exits-with (format nil "~%  ~%")
                                                    :stderr (format nil "~A~%" version)))))))
      (multiple-value-bind (kind fields)
          (run-flow #'sys-tools/k
                    (make-fake-env-boundaries :environment '(("PATH" . "/b"))
                                              :executables '("/b/java") :host host)
                    :names '("java"))
        (expect kind :to-be :ok)
        (expect (object-field (first (field fields "items")) "version") :to-equal version))))

  (cl-weave:it-property "keeps generated unknown UIDs and null process metadata"
    ((uid (cl-weave:gen-integer :min 0 :max 100000))
     (effective (cl-weave:gen-integer :min 0 :max 100000))
     (saved (cl-weave:gen-integer :min 0 :max 100000))
     (filesystem (cl-weave:gen-integer :min 0 :max 100000)))
  (multiple-value-bind (kind fields)
      (run-flow (function sys-procs/k)
                (make-fake-env-boundaries
                 :identity *linux-identity*
                 :files (list (cons "/proc/5/stat" "5 (a) S 1 5 5 0 -1 0 1 0 0 0 1 1 0 0 20 0 1 0 5 1 1")
                              (cons "/proc/5/status" (format nil "Uid: ~D ~D ~D ~D~%" uid (+ uid 1 effective) (+ uid 2 effective saved) (+ uid 3 effective saved filesystem)))
                              (cons "/proc/6/stat" "6 (b) S 1 6 6 0 -1 0 1 0 0 0 1 1 0 0 20 0 1 0 5 1 1")
                              (cons "/proc/8/stat" "garbage"))
                 :directories (list (list "/proc" "5" "6" "7" "8" "self"))))
    (expect kind :to-be :ok)
    (expect (mapcar (lambda (item)
                      (list (object-field item "pid") (null-or (object-field item "user"))
                            (object-field item "command") (null-or (object-field item "started"))))
                    (field fields "items"))
            :to-equal (list (list 5 (format nil "~D" uid) "[a]" nil)
                            (list 6 nil "[b]" nil)))))
  (cl-weave:it-property "retains a generated process when another PID disappears"
    ((pid (cl-weave:gen-integer :min 1 :max 99998)))
  (let* ((present-path (format nil "/proc/~D/stat" pid))
         (missing-path (format nil "/proc/~D/stat" (1+ pid)))
         (files (list (cons "/proc/stat" (format nil "cpu 1 2 3~%btime 1700000000~%"))
                      (cons present-path (format nil "~D (worker) S 1 5 5 0 -1 0 1 0 0 0 1 1 0 0 20 0 1 0 5 1 1" pid))))
         (filesystem
           (cl-boundary-kit:make-filesystem
            :read-file-fn (lambda (path &key external-format)
                            (declare (ignore external-format))
                            (if (equal path missing-path) (error (quote file-error) :pathname path)
                                (cdr (assoc path files :test (function equal)))))
            :path-exists-p-fn (lambda (path) (or (equal path missing-path)
                                                  (assoc path files :test (function equal))))))
         (boundaries (cl-boundary-kit:boundary-context-with
                      (make-fake-env-boundaries
                       :identity *linux-identity* :files files
                       :directories (list (list "/proc" (format nil "~D" pid) (format nil "~D" (1+ pid)))))
                      :env-filesystem filesystem)))
    (multiple-value-bind (kind fields) (run-flow (function sys-procs/k) boundaries)
      (expect kind :to-be :ok)
      (expect (mapcar (lambda (item) (object-field item "pid")) (field fields "items"))
              :to-equal (list pid)))))
  #+linux
  (cl-weave:it-property "keeps generated metrics when another ps row is incomplete"
      ((pid (cl-weave:gen-integer :min 1 :max 99999))
       (name (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789")))
    (let ((boundaries
            (cl-boundary-kit:boundary-context-with
             (linux-metrics-boundaries)
             :env-run-program
             (lambda (program arguments &key timeout)
               (declare (ignore program arguments timeout))
               (values :exited 0 (format nil "~D 120.0 100 ~A~%11 50.0~%" pid name) "")))))
      (multiple-value-bind (kind fields) (run-flow (function sys-metrics/k) boundaries)
        (expect kind :to-be :ok)
        (expect (mapcar (lambda (item) (list (object-field item "pid") (object-field item "command")))
                        (field fields "items"))
                :to-equal (list (list pid name))))))

  (cl-weave:it-property "attributes a shared socket to the first generated process"
    ((pid (cl-weave:gen-integer :min 1 :max 99998))
     (name (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789")))
  (let* ((first-dir (format nil "/proc/~D/fd" pid))
         (second-dir (format nil "/proc/~D/fd" (1+ pid)))
         (boundaries
           (make-fake-env-boundaries
            :identity *linux-identity*
            :files (list (cons "/proc/net/tcp" *proc-net-tcp-text*)
                         (cons "/proc/net/tcp6" "")
                         (cons (format nil "/proc/~D/comm" pid) (format nil "~A~%" name))
                         (cons (format nil "/proc/~D/comm" (1+ pid)) (format nil "other~%")))
            :directories (list (list "/proc" (format nil "~D" pid) (format nil "~D" (1+ pid)))
                               (list first-dir "9") (list second-dir "3" "4"))
            :links (list (cons (format nil "~A/9" first-dir) "socket:[55501]")
                         (cons (format nil "~A/3" second-dir) "socket:[55501]")
                         (cons (format nil "~A/4" second-dir) "socket:[55501]")))))
    (multiple-value-bind (kind fields) (run-flow (function sys-ports/k) boundaries)
      (expect kind :to-be :ok)
      (expect (mapcar (lambda (item)
                        (list (object-field item "port") (null-or (object-field item "pid"))
                              (null-or (object-field item "command"))))
                      (field fields "items"))
              :to-equal (list (list 631 nil nil) (list 8080 pid name))))))

  (it "is environment.unavailable on Linux without /proc/net/tcp or tcp6"
    (multiple-value-bind (kind error) (run-flow #'sys-ports/k (make-fake-env-boundaries :identity *linux-identity*))
      (expect kind :to-be :error)
      (expect (first error) :to-equal "environment.unavailable")))

  (it-each ((1 "p1") (2 "") (0 nil))
      "treats lsof exit ~D with output ~S as no usable listener source"
      (exit-code stdout)
    (let ((host (make-fake-host :programs (list (cons "/usr/sbin/lsof"
                                                      (if stdout
                                                          (exits-with stdout :exit-code exit-code)
                                                          (lambda (arguments timeout)
                                                            (declare (ignore arguments timeout))
                                                            (values :timeout nil nil nil))))))))
      (expect (first (nth-value 1 (run-flow #'sys-ports/k (make-fake-env-boundaries :host host))))
              :to-equal "environment.unavailable"))))
(describe "aitools.env.application boundary helper contracts"
  (it "expands and invokes an operation with its declared boundary and arguments"
    (let* ((expansion
             (macroexpand-1
              (quote (aitools.env.application::define-env-operation
                      %env-test-file-space :env-file-system-space (path)))))
           (boundaries (make-fake-env-boundaries)))
      (eval expansion)
      (expect (multiple-value-list
               (funcall (fdefinition (quote %env-test-file-space)) boundaries "/work"))
              :to-equal (quote (1000 400)))))
  (it "returns nil when an existing file raises file-error"
    (let* ((filesystem
             (cl-boundary-kit:make-filesystem
              :read-file-fn
              (lambda (path &key external-format)
                (declare (ignore external-format))
                (error (quote file-error) :pathname path))
              :path-exists-p-fn (lambda (path) (string= path "/fixture"))))
           (boundaries
             (cl-boundary-kit:boundary-context-with
              (make-fake-env-boundaries :files nil)
              :env-filesystem filesystem)))
      (expect (aitools.env.application::%read-text boundaries "/fixture")
              :to-be nil))))
