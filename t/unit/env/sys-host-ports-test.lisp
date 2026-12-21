(in-package #:aitools.env.test)

(describe "aitools.env.application sys ports"
  (it-each (("/proc/net/tcp" "ipv4" "ipv6")
            ("/proc/net/tcp6" "ipv6" "ipv4"))
      "preserves listeners and reports missing family beside ~A" (path available missing)
    (let* ((text (if (string= available "ipv4") *proc-net-tcp-text* *proc-net-tcp6-text*))
           (boundaries (make-fake-env-boundaries :identity *linux-identity* :files (list (cons path text)))))
      (multiple-value-bind (kind fields) (run-flow #'sys-ports/k boundaries)
        (expect kind :to-be :partial)
        (expect (field fields "total") :to-be 2)
        (expect (length (field fields "items")) :to-be 2)
        (expect (object-field (field fields "coverage") available) :to-equal "ok")
        (expect (object-field (field fields "coverage") missing) :to-equal "source_unavailable")
        (expect (field fields "source_unavailable")
                :to-equal (list (if (string= missing "ipv4") "/proc/net/tcp" "/proc/net/tcp6"))))
      (multiple-value-bind (kind fields) (run-flow #'sys-snapshot/k boundaries :port-limit 1)
        (let* ((section (object-field (field fields "sections") "ports"))
               (data (object-field section "data")))
          (expect kind :to-be :partial)
          (expect (object-field section "status") :to-equal "partial")
          (expect (object-field (object-field section "reason") "source_unavailable")
                  :to-equal (object-field data "source_unavailable"))
          (expect (length (object-field data "items")) :to-be 1)
          (expect (object-field data "truncated") :to-be t)))))
  (it "does not turn a single empty available table into complete coverage"
    (multiple-value-bind (kind fields)
        (run-flow #'sys-ports/k (make-fake-env-boundaries :identity *linux-identity*
                                              :files '(("/proc/net/tcp" . ""))))
      (expect kind :to-be :partial)
      (expect (field fields "total") :to-be 0)))
  (progn
    (flet ((linux-listeners-p (pid port inode name alter)
             (let* ((pid-text (format nil "~D" pid))
                    (fd-dir (format nil "/proc/~D/fd" pid))
                    (fd-path (format nil "~A/3" fd-dir))
                    (comm-path (format nil "/proc/~D/comm" pid))
                    (inode-text (format nil "~D" inode))
                    (orphan (format nil "~D" (1+ inode)))
                    (local4 (format nil "00000000:~4,'0X" port))
                    (local6 (format nil "00000000000000000000000000000000:~4,'0X" port))
                    (boundaries
                      (make-fake-env-boundaries
                       :identity *linux-identity*
                       :files (list (cons "/proc/net/tcp" (tcp-table (tcp-row "0100007F:0000" :inode orphan)
                                                                      (tcp-row local4 :inode inode-text)))
                                    (cons "/proc/net/tcp6" (tcp-table (tcp-row "00000000000000000000000001000000:0000" :inode orphan)
                                                                       (tcp-row local6 :inode inode-text)))
                                    (cons comm-path (format nil "~A~%" name)))
                       :directories (list (list "/proc" pid-text) (list fd-dir "3"))
                       :links (list (cons fd-path (format nil "socket:[~D]" inode))))))
               (multiple-value-bind (kind fields) (run-flow #'sys-ports/k boundaries)
                 (and (eq kind :ok)
                      (equal (mapcar (lambda (item)
                                       (funcall alter
                                         (list (object-field item "port") (object-field item "address")
                                               (null-or (object-field item "pid")) (null-or (object-field item "command")))))
                                     (field fields "items"))
                             (list (list 0 "127.0.0.1" nil nil) (list 0 "::1" nil nil)
                                   (list port "0.0.0.0" pid name) (list port "::" pid name))))))))
      (cl-weave:it-property "maps generated Linux listeners to their owning process"
          ((pid (cl-weave:gen-integer :min 1 :max 99999))
           (port (cl-weave:gen-integer :min 1 :max 65535))
           (inode (cl-weave:gen-integer :min 1 :max 1000000))
           (name (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "abcdefghijklmnopqrstuvwxyz0123456789")))
        (expect (linux-listeners-p pid port inode name #'identity) :to-be-truthy))
      (it "maps generated Linux listeners to their owning process broken increments process id"
        (let ((broken (linux-listeners-p 42 8080 77 "worker"
                        (lambda (row)
                          (list (first row) (second row) (and (third row) (1+ (third row))) (fourth row))))))
          (expect broken :to-be-falsy)))))

  (progn
    (flet ((darwin-listener-p (pid port name item-pid)
             (let* ((text (format nil "p~D~%c~A~%f3~%tIPv4~%n127.0.0.1:~D~%" pid name port))
                    (host (make-fake-host :programs (list (cons "/usr/sbin/lsof" (exits-with text))))))
               (multiple-value-bind (kind fields) (run-flow #'sys-ports/k (make-fake-env-boundaries :host host))
                 (let ((item (first (field fields "items"))))
                   (and (eq kind :ok)
                        (equal (mapcar #'car (aitools.protocol.domain:json-object-members item))
                               '("port" "address" "protocol" "pid" "command"))
                        (eql (object-field item "port") port)
                        (eql (funcall item-pid item) pid)
                        (equal (object-field item "command") name)
                        (equal (object-field item "address") "127.0.0.1")))))))
      (cl-weave:it-property "reads generated Darwin listener fields from lsof"
          ((pid (cl-weave:gen-integer :min 1 :max 99999))
           (port (cl-weave:gen-integer :min 0 :max 65535))
           (name (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "abcdefghijklmnopqrstuvwxyz0123456789")))
        (expect (darwin-listener-p pid port name (lambda (item) (object-field item "pid"))) :to-be-truthy))
      (it "reads generated Darwin listener fields from lsof broken confuses port with pid"
        (let ((broken (darwin-listener-p 42 8080 "app" (lambda (item) (object-field item "port")))))
          (expect broken :to-be-falsy)))))

  (it "treats lsof's exit 1 with no output as no listeners"
    (let ((host (make-fake-host :programs (list (cons "/usr/sbin/lsof" (exits-with "" :exit-code 1))))))
      (multiple-value-bind (kind fields) (run-flow #'sys-ports/k (make-fake-env-boundaries :host host))
        (expect kind :to-be :ok)
        (expect (field fields "total") :to-be 0))))

  (it "is environment.unavailable with a sys tools repair when lsof is missing"
    (multiple-value-bind (kind error) (run-flow #'sys-ports/k (make-fake-env-boundaries))
      (expect kind :to-be :error)
      (expect (first error) :to-equal "environment.unavailable")
      (expect (getf (first (getf (cddr error) :repairs)) :command) :to-equal "aitools sys tools lsof"))))
(describe "sys ports boundary values"
  (it "preserves port 0, 1, and 65535 on both supported host formats"
    (dolist (port '(0 1 65535))
      (let* ((local (format nil "00000000:~4,'0X" port))
             (linux (make-fake-env-boundaries
                     :identity *linux-identity*
                     :files (list (cons "/proc/net/tcp" (tcp-table (tcp-row local)))
                                  (cons "/proc/net/tcp6" ""))))
             (output (format nil "p123~%cworker~%f3~%tIPv4~%n127.0.0.1:~D~%" port))
             (host (make-fake-host
                    :programs (list (cons "/usr/sbin/lsof" (exits-with output)))))
             (darwin (make-fake-env-boundaries :host host)))
        (dolist (boundaries (list linux darwin))
          (multiple-value-bind (kind fields) (run-flow #'sys-ports/k boundaries)
            (expect kind :to-be :ok)
            (expect (field fields "total") :to-be 1)
            (expect (object-field (first (field fields "items")) "port") :to-be port)))))))
