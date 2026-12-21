(in-package #:aitools.env.test)

(in-package #:aitools.env.test)

(describe "aitools.env.domain host parsers" (it "accepts leading spaces and tabs before ps fields"
    (dolist (prefix (list " " (string #\Tab) (format nil " ~C " #\Tab)))
      (let ((row (first (parse-ps-output (format nil "~A42 1 user 00:05 /bin/tool~%" prefix)))))
        (expect (getf row :pid) :to-be 42)
        (expect (getf row :ppid) :to-be 1)
        (expect (getf row :command) :to-equal "/bin/tool"))))

  (it "reads the first of four distinct UID fields at real-ID boundaries"
    (dolist (real (list 0 1 99999))
      (expect (parse-proc-status-uid
               (format nil "Uid: ~D ~D ~D ~D~%" real (+ real 1) (+ real 2) (+ real 3)))
              :to-be real))))
