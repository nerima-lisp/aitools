(in-package #:aitools.process.test)

(defun bg-repairs-under-root (flow boundaries &rest arguments)
  "The repair commands of FLOW run on ARGUMENTS with --root /w."
  (repair-commands
   (nth-value 1 (apply #'run-flow flow boundaries (append arguments '(:root "/w"))))))

(defun boundaries-without (world key value)
  (cl-boundary-kit:boundary-context-with (make-fake-process-boundaries world) key value))

(describe "aitools.process.application bg commands under --root"
  (it "keeps --root in the bg logs continuation and past-the-end repair"
    (let ((world (world-with-log (format nil "abc~%"))))
      (expect (field (nth-value 1 (bg-logs world "bg-1" :root "/w")) "next_commands")
              :to-equal '("aitools --root /w bg logs bg-1 --from 4"))
      (expect (bg-repairs-under-root #'aitools.process.application:bg-logs/k
                                     (make-fake-process-boundaries world) "bg-1" :from 99)
              :to-equal '("aitools --root /w bg logs bg-1 --from 4"))))

  (it-each ((aitools.process.application:bg-logs/k)
            (aitools.process.application:bg-status/k)
            (aitools.process.application:bg-stop/k))
      "keeps --root in the list repair of ~A for a missing or invalid record"
      (flow)
    (let ((world (world-with-log "")))
      (expect (bg-repairs-under-root flow (make-fake-process-boundaries world) "bg-9")
              :to-equal '("aitools --root /w bg status"))
      (setf (fake-file world (bg-path "bg-1.json")) "{}")
      (expect (bg-repairs-under-root flow (make-fake-process-boundaries world) "bg-1")
              :to-equal '("aitools --root /w bg status"))))

  (it "keeps --root in the bg stop repairs"
    (let ((world (make-fake-world :launch-behavior :ignore-kill)))
      (bg-start world)
      (expect (bg-repairs-under-root #'aitools.process.application:bg-stop/k
                                     (make-fake-process-boundaries world) "bg-1" :grace "100ms")
              :to-equal '("aitools --root /w bg status bg-1")))
    (let ((world (make-fake-world)))
      (run-flow #'aitools.process.application:bg-start/k
                (boundaries-without world :process-process-info (constantly nil)) '("sleep" "60") nil)
      (expect (bg-repairs-under-root #'aitools.process.application:bg-stop/k
                                     (make-fake-process-boundaries world) "bg-1")
              :to-equal '("aitools --root /w bg logs bg-1"))))

  (it "keeps --root in the list repair when bg start cannot record the process"
    (expect (bg-repairs-under-root
             #'aitools.process.application:bg-start/k
             (boundaries-without (make-fake-world) :process-replace-file
                                 (lambda (&rest arguments)
                                   (declare (ignore arguments))
                                   (error 'aitools.process.application:process-port-error :message "full")))
             '("sleep" "60") nil)
            :to-equal '("aitools --root /w bg status")))

  (it "keeps --root in the wait repairs only for a bg condition"
    (let ((world (world-with-log "")))
      (expect (repair-commands
               (nth-value 1 (wait-on world :bg "bg-1" :pattern "never" :timeout "200ms" :root "/w")))
              :to-equal '("aitools --root /w wait --bg bg-1 --pattern never --timeout 400ms"
                          "aitools --root /w bg logs bg-1"))
      (expect (repair-commands (nth-value 1 (wait-on world :bg "bg-9" :exit t :root "/w")))
              :to-equal '("aitools --root /w bg status"))
      (expect (repair-commands (nth-value 1 (wait-on world :port 9 :timeout "1s" :root "/w")))
              :to-equal '("aitools wait --port 9 --timeout 2000ms")))))

(describe "aitools.process.application bg start retry under --root"
  (it "keeps --root in the retry repair when no bg ID can be claimed"
    (let ((boundaries (boundaries-without (make-fake-world) :process-create-file-exclusive
                                          (constantly nil))))
      (expect (bg-repairs-under-root #'aitools.process.application:bg-start/k
                                     boundaries '("sleep" "60") nil)
              :to-equal '("aitools --root /w bg start -- sleep 60"))
      (expect (repair-commands
               (nth-value 1 (run-flow #'aitools.process.application:bg-start/k
                                      boundaries '("sleep" "60") nil)))
              :to-equal '("aitools bg start -- sleep 60")))))

(describe "aitools.process.application bg-start/k under --root"
  (it "keeps --root in next_commands, which select the state directory"
    (multiple-value-bind (kind fields)
        (run-flow #'aitools.process.application:bg-start/k
                  (make-fake-process-boundaries (make-fake-world)) '("sleep" "60") nil :root "/w")
      (expect kind :to-be :ok)
      (expect (field fields "next_commands")
              :to-equal '("aitools --root /w bg logs bg-1" "aitools --root /w bg stop bg-1")))))
