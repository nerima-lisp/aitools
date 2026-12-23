(in-package #:aitools.process.test)

(defun world-with-legacy-record (&key (log ""))
  "A world whose bg-1 record predates `start_time`, its process still alive."
  (let ((world (make-fake-world)))
    (bg-start world)
    (setf (fake-file world (bg-path "bg-1.json"))
          "{\"id\":\"bg-1\",\"name\":null,\"argv\":[\"a\"],\"pid\":1001,\"started\":\"x\",\"stop_signal\":null}"
          (fake-file world (bg-path "bg-1.log")) log)
    world))

(describe "aitools.process.application bg records without start_time"
  (it "parses a record written before start_time, and no other shortened record"
    (let ((record (aitools.process.domain:parse-bg-record
                   (fake-file (world-with-legacy-record) (bg-path "bg-1.json")) "bg-1")))
      (expect (aitools.process.domain:bg-record-start-time record) :to-be nil)
      (expect (aitools.process.domain:bg-record-pid record) :to-be 1001))
    (expect (typep (nth-value 1 (ignore-errors
                                 (aitools.process.domain:parse-bg-record
                                  "{\"id\":\"bg-1\",\"name\":null,\"argv\":[\"a\"],\"pid\":1001,\"started\":\"x\",\"other\":null}"
                                  "bg-1")))
                   'aitools.process.domain:invalid-bg-record)
            :to-be t))

  (it "reports running as null while its group is alive, false once it has ended"
    (flet ((running-values (world)
             (multiple-value-bind (kind fields) (bg-status world)
               (expect kind :to-be :ok)
               (expect (field fields "omitted") :to-be nil)
               (list (json-alist-value (first (field fields "items")) "running")
                     (field (nth-value 1 (bg-logs world "bg-1")) "running")))))
      (expect (running-values (world-with-legacy-record))
              :to-equal (list json-kit:+json-null+ json-kit:+json-null+))
      (dolist (status '(nil 3))
        (let ((world (world-with-legacy-record)))
          (%process-exit world 1001 status)
          (expect (running-values world)
                  :to-equal (list json-kit:+json-false+ json-kit:+json-false+))))))

  (it "reads its log, leaving a partial last line while the group is alive"
    (let ((world (world-with-legacy-record :log (format nil "done~%par"))))
      (multiple-value-bind (kind fields) (bg-logs world "bg-1")
        (expect kind :to-be :ok)
        (expect (field fields "lines") :to-equal '("done"))
        (expect (field fields "next_offset") :to-be 5))
      (%process-exit world 1001 nil)
      (expect (field (nth-value 1 (bg-logs world "bg-1")) "lines") :to-equal '("done" "par"))))

  (it "refuses to stop it, naming the pid, and sends no signal"
    (let ((world (world-with-legacy-record)))
      (multiple-value-bind (kind fields) (bg-stop world "bg-1")
        (expect kind :to-be :error)
        (expect (field fields :code) :to-equal "refusal.target-changed")
        (expect (search "(pid 1001) has no recorded start time" (field fields :message)) :to-be-truthy)
        (expect (repair-commands fields) :to-equal '("aitools bg logs bg-1")))
      (expect (fake-world-signals world) :to-equal '())))

  (it "reports it as already ended once its group or its exit file says so"
    (dolist (status '(nil 3))
      (let ((world (world-with-legacy-record)))
        (%process-exit world 1001 status)
        (multiple-value-bind (kind fields) (bg-stop world "bg-1")
          (expect kind :to-be :ok)
          (expect (field fields "stopped") :to-be json-kit:+json-false+))
        (expect (fake-world-signals world) :to-equal '())))))
