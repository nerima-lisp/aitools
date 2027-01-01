(in-package #:aitools.process.test)

(describe "aitools.process.application stdout target gap coverage"
  (it "refuses --stdout-to when only the workspace host is wired"
    (aitools.test.support:call-with-workspace
     (lambda (root state)
       (declare (ignore root state))
       (let* ((world (make-fake-world))
              (host (aitools.workspace.infrastructure:make-host-workspace-boundaries))
              (boundaries (cl-boundary-kit:boundary-context-with
                           (make-fake-process-boundaries world)
                           :workspace-host host))
              (result nil))
         (aitools.process.application::%call-with-stdout-target
          boundaries nil "out.txt"
          :on-resolved (lambda (&rest arguments)
                         (declare (ignore arguments))
                         (setf result :resolved))
          :on-error (lambda (code message &key repairs)
                      (declare (ignore repairs))
                      (setf result (list code message))))
         (expect (first result) :to-equal "environment.unavailable")
         (expect (search "state boundary" (second result)) :to-be-truthy)
         (expect (fake-world-run-calls world) :to-equal '())))
     :chdir t)))

(describe "aitools.process.infrastructure read input gap coverage"
  (it "fails on a directory instead of opening it as a regular file"
    (aitools.test.support:call-with-temporary-directory
     (lambda (directory)
       (let ((condition (handler-case
                            (progn
                              (with-open-stream (stream (aitools.process.infrastructure::%open-input-file directory))
                                (read-byte stream nil))
                              nil)
                          (error (condition) condition))))
         (expect condition :to-be-truthy)
         (expect (search "not a regular file" (format nil "~A" condition))
                 :to-be-truthy))))))

(describe "aitools.process boundary extra gap coverage"
  (it "opens a regular file with the default missing-file policy"
    (aitools.test.support:call-with-temporary-directory
     (lambda (directory)
       (let ((path (make-pathname :name "input" :type "txt" :defaults directory)))
         (with-open-file (out path :direction :output :if-exists :supersede)
           (write-string "x" out))
         (let ((stream (aitools.process.infrastructure::%open-input-file path)))
           (expect (read-byte stream) :to-be (char-code #\x))
           (close stream)))))))

(describe "aitools.process.application run-request default gap coverage"
  (it "uses the documented defaults when fields are omitted"
    (let ((request (aitools.process.application:make-run-request)))
      (expect (list (aitools.process.application::run-request-timeout request)
                    (aitools.process.application::run-request-head request)
                    (aitools.process.application::run-request-tail request)
                    (aitools.process.application::run-request-grep-limit request)
                    (aitools.process.application::run-request-strip-ansi request))
              :to-equal '("120s" 50 150 50 t)))))

(describe "aitools.process.infrastructure open input default gap coverage"
  (it "uses the error policy by default when the file is missing"
    (aitools.test.support:call-with-temporary-directory
     (lambda (directory)
       (let ((path (make-pathname :name "missing" :type "txt" :defaults directory)))
         (let ((condition (handler-case
                              (progn
                                (aitools.process.infrastructure::%open-input-file path)
                                nil)
                            (sb-posix:syscall-error (condition) condition))))
           (expect condition :to-be-truthy)
           (expect (sb-posix:syscall-errno condition) :to-be sb-posix:enoent)))))))

