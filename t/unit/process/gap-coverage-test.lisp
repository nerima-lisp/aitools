(in-package #:aitools.process.test)

(describe "aitools.process.domain bg record start_time gap coverage"
  (it "accepts null, string, and positive integer process start times"
    (flet ((parse (start-time)
             (let ((text (format nil "{\"id\":\"bg-1\",\"name\":null,\"argv\":[\"a\"],\"pid\":10,\"started\":\"x\",\"start_time\":~A,\"stop_signal\":null}" start-time)))
               (handler-case (progn (aitools.process.domain:parse-bg-record text "bg-1") :ok)
                 (aitools.process.domain:invalid-bg-record () :rejected)))))
      (dolist (case '(("null" :ok) ("\"10\"" :ok) ("10" :ok)
                      ("0" :rejected) ("-1" :rejected) ("1.5" :rejected) ("true" :rejected)))
        (expect (parse (first case)) :to-equal (second case))))))

(describe "aitools.process.application bg stop signal gap coverage"
  (it "does not signal a group whose process exited after the record was read"
    (let ((world (make-fake-world)))
      (bg-start world)
      (%process-exit world 1001 0)
      (let* ((boundaries (make-fake-process-boundaries world))
             (directory (fake-world-bg-directory world))
             (record (aitools.process.domain:parse-bg-record
                      (fake-file world (bg-path "bg-1.json")) "bg-1"))
             (updated (aitools.process.application::%send-stop-signal
                       boundaries directory record 15)))
        (expect (aitools.process.domain:bg-record-stop-signal updated) :to-be 15)
        (expect (fake-world-signals world) :to-equal '())))))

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
                              (aitools.process.infrastructure::%file-size directory)
                              nil)
                          (error (condition) condition))))
         (expect condition :to-be-truthy)
         (expect (search "not a regular file" (format nil "~A" condition))
                 :to-be-truthy))))))

(describe "aitools.process.infrastructure private directory gap coverage"
  (it "accepts a directory that already exists"
    (aitools.test.support:call-with-temporary-directory
     (lambda (directory)
       (expect (progn
                 (aitools.process.infrastructure::%ensure-private-directory directory)
                 :called)
               :to-be :called)
       (expect (uiop:directory-exists-p directory) :to-be-truthy))))

  (it "tolerates a directory created concurrently by another caller"
    (aitools.test.support:call-with-temporary-directory
     (lambda (directory)
       (let ((target (concatenate 'string (namestring directory) "fresh"))
             (mkdir (symbol-function 'sb-posix:mkdir)))
         (cl-weave:with-mocked-functions
             (((symbol-function 'sb-posix:mkdir)
               (lambda (path mode)
                 (funcall mkdir path mode)
                 (error 'sb-posix:syscall-error
                        :errno sb-posix:eexist :name 'mkdir))))
           (expect (progn
                     (aitools.process.infrastructure::%ensure-private-directory target)
                     :ok)
                   :to-be :ok)
           (expect (uiop:directory-exists-p target) :to-be-truthy))))))

  (it "stops walking parents when the parent is the directory itself"
    (let ((original (symbol-function 'uiop:directory-exists-p)))
      (cl-weave:with-mocked-functions
          (((symbol-function 'uiop:directory-exists-p)
            (lambda (path)
              (unless (equal (namestring path) "/")
                (funcall original path)))))
        (expect (handler-case
                    (progn
                      (aitools.process.infrastructure::%ensure-private-directory #P"/")
                      nil)
                  (error () :raised))
                :to-be :raised)))))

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

(describe "aitools.process.infrastructure private directory missing-race gap coverage"
  (it "re-signals a mkdir failure when the path exists but is not a directory"
    (aitools.test.support:call-with-temporary-directory
     (lambda (directory)
       (let ((target (concatenate 'string (namestring directory) "blocker")))
         (with-open-file (out target :direction :output :if-exists :supersede)
           (write-string "x" out))
         (let ((condition (handler-case
                              (progn
                                (aitools.process.infrastructure::%ensure-private-directory target)
                                nil)
                            (sb-posix:syscall-error (condition) condition))))
           (expect condition :to-be-truthy)
           (expect (sb-posix:syscall-errno condition) :to-be sb-posix:eexist)))))))

(describe "aitools.process.infrastructure private directory creation race gap coverage"
  (it "accepts a directory that appears after the initial existence check"
    (aitools.test.support:call-with-temporary-directory
     (lambda (directory)
       (let* ((target (concatenate 'string (namestring directory) "raced"))
              (exists (symbol-function 'uiop:directory-exists-p))
              (calls 0))
         (cl-weave:with-mocked-functions
             (((symbol-function 'uiop:directory-exists-p)
               (lambda (path)
                 (if (and (zerop calls)
                          (string= (namestring path) target))
                     (progn
                       (incf calls)
                       (sb-posix:mkdir target #o700)
                       nil)
                     (funcall exists path)))))
           (expect (progn
                     (aitools.process.infrastructure::%ensure-private-directory target)
                     :ok)
                   :to-be :ok)
           (expect (uiop:directory-exists-p target) :to-be-truthy)))))))
