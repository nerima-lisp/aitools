(in-package #:aitools.env.test)

(describe "aitools.env.application sys procs"
  (cl-weave:it-property "lists generated Darwin processes and derives their start time"
    ((pid (cl-weave:gen-integer :min 1 :max 99999))
     (name (cl-weave:gen-string :min-length 1 :max-length 20 :alphabet "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789")))
  (let ((host (make-fake-host
               :programs (list (cons "/bin/ps" (exits-with (format nil "~D 1 tester 05:07 ~A~%" pid name)))))))
    (multiple-value-bind (kind fields) (run-flow (function sys-procs/k) (make-fake-env-boundaries :host host))
      (expect kind :to-be :ok)
      (expect (fake-host-runs host)
              :to-equal (list (list "/bin/ps" (list "-axww" "-o" "pid=,ppid=,user=,etime=,command="))))
      (let ((item (first (field fields "items"))))
        (expect (object-field item "pid") :to-be pid)
        (expect (object-field item "command") :to-equal name)
        (expect (object-field item "started") :to-equal "2026-03-08T06:24:53Z")))))
  (it "accepts small and large Darwin process IDs"
    (dolist (pid (list 1 2 50000 99999))
      (let ((host (make-fake-host
                   :programs (list (cons "/bin/ps" (exits-with (format nil "~D 1 tester 05:07 a~%" pid)))))))
        (multiple-value-bind (kind fields)
            (run-flow (function sys-procs/k) (make-fake-env-boundaries :host host))
          (expect kind :to-be :ok)
          (expect (object-field (first (field fields "items")) "pid") :to-be pid)
          (expect (object-field (first (field fields "items")) "command") :to-equal "a")))))

  (cl-weave:it-property "filters generated Linux commands and retains process fields"
    ((pid (cl-weave:gen-integer :min 1 :max 99999))
     (suffix (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "abcdefghijklmnopqrstuvwxyz0123456789")))
  (let* ((pid-text (format nil "~D" pid))
         (command suffix)
         (prefix (format nil "/proc/~D/" pid))
         (files (list (cons "/proc/stat" (format nil "cpu 1~%btime 1700000000~%"))
                      (cons "/etc/passwd" (format nil "take:x:1000:100::/home/take:/bin/sh~%"))
                      (cons (concatenate (quote string) prefix "stat")
                            (format nil "~D (~A) S 1 ~D ~D 0 -1 0 1 0 0 0 1 1 0 0 20 0 1 0 250 1 1"
                                    pid command pid pid))
                      (cons (concatenate (quote string) prefix "status") (format nil "Uid: 1000~%"))
                      (cons (concatenate (quote string) prefix "cmdline")
                            (format nil "~A~C-m~Chttp.server~C" command (code-char 0) (code-char 0) (code-char 0)))))
         (boundaries (make-fake-env-boundaries :identity *linux-identity* :files files
                                                :directories (list (list "/proc" pid-text)))))
    (multiple-value-bind (kind fields)
        (run-flow (function sys-procs/k) boundaries :pattern (string-upcase suffix))
      (expect kind :to-be :ok)
      (expect (field fields "total") :to-be 1)
      (let ((item (first (field fields "items"))))
        (expect (mapcar (function car) (aitools.protocol.domain:json-object-members item))
                :to-equal (list "pid" "ppid" "user" "command" "started"))
        (expect (object-field item "pid") :to-be pid)
        (expect (object-field item "user") :to-equal "take")
        (expect (object-field item "command") :to-equal (format nil "~A -m http.server" command))
        (expect (object-field item "started") :to-equal "2023-11-14T22:13:22.500Z")))))

  (it "runs no command at all on Linux"
    (let ((host (make-fake-host)))
      (run-flow #'sys-procs/k (linux-proc-boundaries :host host))
      (expect (fake-host-runs host) :to-equal nil)))

  (describe "process limits"
    (cl-weave:it-property "bounds generated process lists and preserves their order"
        ((count (cl-weave:gen-integer :min 1 :max 60))
         (limit (cl-weave:gen-integer :min 1 :max 70)))
      (let* ((output (with-output-to-string (stream)
                       (loop for pid from count downto 1
                             do (format stream "~D 1 tester 00:01 worker~D~%" pid pid))))
             (host (make-fake-host :programs (list (cons "/bin/ps" (exits-with output))))))
        (multiple-value-bind (kind fields)
            (run-flow #'sys-procs/k (make-fake-env-boundaries :host host) :limit limit)
          (expect kind :to-be (if (> count limit) :partial :ok))
          (expect (field fields "total") :to-be count)
          (expect (mapcar (lambda (item) (object-field item "pid")) (field fields "items"))
                  :to-equal (loop for pid from 1 to (min count limit) collect pid))
          (when (> count limit)
            (expect (field fields "truncated") :to-be t)
            (expect (field fields "next_commands")
                    :to-equal (list (format nil "aitools sys procs --limit ~D" count)))))))
    (it "accepts exact limits and truncates below the count"
      (dolist (limit '(1 2 3 4))
        (multiple-value-bind (kind fields)
            (run-flow #'sys-procs/k (make-fake-env-boundaries :host (darwin-host)) :limit limit)
          (expect kind :to-be (if (< limit 3) :partial :ok))
          (expect (length (field fields "items")) :to-be (min limit 3))
          (expect (field fields "total") :to-be 3))))
    (it "uses the default process limit"
      (let* ((output (with-output-to-string (stream)
                       (loop for pid from 1 to 51
                             do (format stream "~D 1 tester 00:01 worker~D~%" pid pid))))
             (host (make-fake-host :programs (list (cons "/bin/ps" (exits-with output))))))
        (multiple-value-bind (kind fields)
            (run-flow #'sys-procs/k (make-fake-env-boundaries :host host))
          (expect kind :to-be :partial)
          (expect (field fields "total") :to-be 51)
          (expect (length (field fields "items")) :to-be 50)
          (expect (field fields "truncated") :to-be t)
          (expect (field fields "next_commands")
                  :to-equal (list "aitools sys procs --limit 51"))))))

  (it "is environment.unavailable without a source"
    (expect (first (nth-value 1 (run-flow #'sys-procs/k (make-fake-env-boundaries))))
            :to-equal "environment.unavailable")))
(describe "process continuation commands"
  (cl-weave:it-property "preserves the generated filter in a partial result"
      ((suffix (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "abcxyz")))
    (let* ((pattern (concatenate 'string "/" suffix))
           (output (format nil "1 1 tester 00:01 ~A-one~%2 1 tester 00:01 ~A-two~%3 1 tester 00:01 other~%" pattern pattern))
           (host (make-fake-host :programs (list (cons "/bin/ps" (exits-with output))))))
      (multiple-value-bind (kind fields)
          (run-flow #'sys-procs/k (make-fake-env-boundaries :host host) :pattern pattern :limit 1)
        (expect kind :to-be :partial)
        (expect (field fields "total") :to-be 2)
        (expect (field fields "next_commands")
                :to-equal (list (format nil "aitools sys procs ~A --limit 2" pattern))))))
  (it "preserves a one-character filter"
    (multiple-value-bind (kind fields)
        (run-flow #'sys-procs/k (make-fake-env-boundaries :host (darwin-host)) :pattern "/" :limit 1)
      (expect kind :to-be :partial)
      (expect (field fields "total") :to-be 2)
      (expect (field fields "next_commands") :to-equal '("aitools sys procs / --limit 2")))))
(describe "process list size boundaries"
  (it "bounds empty, single, small, and maximum generated-size lists"
    (dolist (count '(0 1 2 60))
      (dolist (limit '(1 2 60 70))
        (let* ((output (with-output-to-string (stream)
                         (loop for pid from count downto 1
                               do (format stream "~D 1 tester 00:01 worker~D~%" pid pid))))
               (host (make-fake-host :programs (list (cons "/bin/ps" (exits-with output))))))
          (multiple-value-bind (kind fields)
              (run-flow #'sys-procs/k (make-fake-env-boundaries :host host) :limit limit)
            (expect kind :to-be (if (> count limit) :partial :ok))
            (expect (field fields "total") :to-be count)
            (expect (mapcar (lambda (item) (object-field item "pid")) (field fields "items"))
                    :to-equal (loop for pid from 1 to (min count limit) collect pid))))))))
