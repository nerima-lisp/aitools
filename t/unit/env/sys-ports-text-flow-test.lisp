(in-package #:aitools.env.test)

(in-package #:aitools.env.test)

(describe "aitools.env.application sys commands on an unsupported or sparse host" (progn
    (flet ((socket-owner-p (pid name alter)
             (let* ((first-dir (format nil "/proc/~D/fd" pid))
                    (second-dir (format nil "/proc/~D/fd" (1+ pid)))
                    (boundaries (make-fake-env-boundaries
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
               (multiple-value-bind (kind fields) (run-flow #'sys-ports/k boundaries)
                 (and (eq kind :ok)
                      (equal (funcall alter (mapcar (lambda (item)
                                                      (list (object-field item "port") (null-or (object-field item "pid"))
                                                            (null-or (object-field item "command"))))
                                                    (field fields "items")))
                             (list (list 631 nil nil) (list 8080 pid name))))))))
      (cl-weave:it-property "attributes a shared socket to the first generated process"
          ((pid (cl-weave:gen-integer :min 1 :max 99998))
           (name (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789")))
        (expect (socket-owner-p pid name #'identity) :to-be-truthy))
      (it "attributes a shared socket to the first generated process broken chooses last owner"
        (let ((broken (socket-owner-p 42 "worker"
                        (lambda (rows)
                          (mapcar (lambda (row) (if (eql (first row) 8080) (list 8080 43 "other") row)) rows)))))
          (expect broken :to-be-falsy)))))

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
