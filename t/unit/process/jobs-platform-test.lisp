(in-package #:aitools.process.test)

(defun boot-id-from (content)
  (uiop:with-temporary-file (:stream stream :pathname path)
    (write-string content stream)
    :close-stream
    (aitools.process.infrastructure::%jobs-read-boot-id path)))

(defun listed-group-lingering-p (pids group-of)
  (aitools.process.infrastructure::%jobs-listed-group-lingering-p
   42 (lambda () pids) group-of))

(describe "jobs boot identifier"
  (it "reads a first line of 36 characters, with or without a newline"
    (let ((id (make-string 36 :initial-element #\a)))
      (expect (boot-id-from (format nil "~A~%" id)) :to-equal id)
      (expect (boot-id-from id) :to-equal id)))
  (it-each ((0) (35) (37)) "rejects a first line of ~D characters"
      (length)
    (expect (boot-id-from (make-string length :initial-element #\a)) :to-be nil))
  (it "maps an unreadable source to a port error"
    (cl-weave:signals aitools.process.application:process-port-error
      (aitools.process.infrastructure::%jobs-read-boot-id "/nonexistent/aitools-boot-id")))
  (it "refuses to continue without an identifier"
    (expect (aitools.process.infrastructure::%jobs-require-boot-id "id") :to-equal "id")
    (cl-weave:signals aitools.process.application:process-port-error
      (aitools.process.infrastructure::%jobs-require-boot-id nil)))
  (it "reads this host's identifier"
    (expect (length (aitools.process.infrastructure::%jobs-boot-id)) :to-equal 36)))

(describe "jobs state directory"
  (it "uses each platform's temporary directory by default"
    (expect (aitools.process.infrastructure::%jobs-default-state-directory :linux 1000)
            :to-equal "/var/tmp/aitools-jobs-1000")
    (expect (aitools.process.infrastructure::%jobs-default-state-directory :darwin 501)
            :to-equal "/private/var/tmp/aitools-jobs-501"))
  ;; Only the strings are compared; nothing is created there.
  (it "takes the default only without the test override"
    (expect (aitools.process.infrastructure::%jobs-state-directory (constantly nil))
            :to-equal (aitools.process.infrastructure::%jobs-default-state-directory
                       #+linux :linux #+darwin :darwin (sb-posix:geteuid)))
    (expect (aitools.process.infrastructure::%jobs-state-directory (constantly "/override"))
            :to-equal "/override")))

(describe "jobs dumpable attribute"
  (it "asks prctl to clear it"
    (let ((arguments nil))
      (aitools.process.infrastructure::%jobs-require-undumpable
       (lambda (&rest received) (setf arguments received) 0))
      (expect arguments :to-equal '(4 0 0 0 0))))
  (it "maps a prctl failure to a port error"
    (cl-weave:signals aitools.process.application:process-port-error
      (aitools.process.infrastructure::%jobs-require-undumpable (constantly -1))))
  #+linux
  (it "reaches the real prctl"
    ;; PR_GET_DUMPABLE is 3 and changes nothing.
    (expect (member (aitools.process.infrastructure::%jobs-prctl 3 0 0 0 0) '(0 1 2))
            :to-be-truthy)))

(describe "jobs listed process group"
  (it "is released when the listing holds no other member"
    (expect (listed-group-lingering-p '(42) (constantly 42)) :to-be nil)
    (expect (listed-group-lingering-p '(42 43) (constantly 7)) :to-be nil))
  (it "stays in use while another member is listed"
    (expect (listed-group-lingering-p '(42 43) (constantly 42)) :to-be t))
  (it "stays in use when a listed process is gone"
    (expect (listed-group-lingering-p
             '(43)
             (lambda (pid)
               (declare (ignore pid))
               (sb-posix:getpgid #x7fffffff)))
            :to-be t))
  (it "stays in use when the listing fails"
    (expect (aitools.process.infrastructure::%jobs-listed-group-lingering-p
             42
             (lambda ()
               (error 'aitools.process.application:process-port-error :message "listing"))
             (constantly 7))
            :to-be t)))

(describe "jobs first unmapped descriptor"
  (it "follows the standard descriptors and every mapped target"
    (flet ((first-unmapped (mappings)
             (aitools.process.infrastructure::%jobs-first-unmapped-descriptor mappings)))
      (expect (first-unmapped nil) :to-equal 3)
      (expect (first-unmapped '((0 . 9))) :to-equal 3)
      (expect (first-unmapped '((3 . 9) (5 . 8))) :to-equal 6))))
