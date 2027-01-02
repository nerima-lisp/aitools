(in-package #:aitools.process.test)

(defun codec-entry ()
  (let ((request (aitools.process.domain:make-queued-job 1 1 2 1000)))
    (aitools.process.application::make-job-entry
     :request request :state (aitools.process.domain::%make-job-reservation :running 1)
     :boot (make-string 36 :initial-element #\b) :owner 2 :owner-start 5 :group 3 :enqueued 1
     :mode :background)))

(defun codec-record (&rest changes)
  "The record of CODEC-ENTRY with each (INDEX VALUE) of CHANGES applied."
  (let ((fields (aitools.process.domain::decode-job-record
                 (aitools.process.application::%job-record (codec-entry)) '(21))))
    (dolist (change changes)
      (setf (nth (first change) fields) (second change)))
    (aitools.process.domain::encode-job-record fields)))

(defun codec-header (&rest fields)
  (aitools.process.domain::encode-job-record fields))

(describe "jobs record decoding"
  (it "reads back a record it wrote, with a refused stop only on an unsettled job"
    (expect (aitools.process.application::%job-kind
             (aitools.process.application::%parse-job-record (codec-record)))
            :to-be :running)
    (expect (aitools.process.application::job-entry-stop-refused
             (aitools.process.application::%parse-job-record
              (codec-record '(4 "unknown") '(19 "target-changed") '(20 "dedicated"))))
            :to-be t))
  (it-each ((9 1) (11 1) (11 0))
      "reads back field ~D holding ~D, as written under an init process"
      (index value)
    (expect (aitools.process.application::%parse-job-record (codec-record (list index value)))
            :to-be-truthy))
  (it-each ((((0 0))) (((1 0))) (((2 0))) (((1 3))) (((3 -1))) (((12 -1))) (((12 1000)))
            (((4 "paused"))) (((4 7))) (((6 "batch"))) (((7 ""))) (((8 "short"))) (((8 7)))
            (((9 0))) (((10 -1))) (((11 -1))) (((11 1) (20 "dedicated"))) (((20 "shared"))) (((13 -1))) (((14 -1)))
            (((15 -1))) (((16 256))) (((17 0))) (((16 0) (17 1))) (((18 0)))
            (((19 "other"))) (((19 "target-changed"))) (((5 3))))
      "rejects a record changed by ~S"
      (changes)
    (expect (aitools.process.application::%parse-job-record (apply (function codec-record) changes))
            :to-be nil))
  (it "rejects a line that is not a record"
    (dolist (line '("" "{" "\"text\"" "[1]"))
      (expect (aitools.process.application::%parse-job-record line) :to-be nil))))

(describe "jobs ledger decoding"
  (it "reads an absent state as an empty ledger"
    (expect (aitools.process.application::job-ledger-entries
             (aitools.process.application::%decode-job-ledger nil nil))
            :to-be nil))
  (it-each ((nil) ("{") ((2 2 1 0)) ((1 -1 1 0)) ((1 2 -1 0)) ((1 2 1 -1)) ((1 2 1 2))
            ((1 "2" 1 0)) ((1 2 "1" 0)) ((1 2 1 "0")))
      "rejects the ledger header ~S"
      (header)
    (signals aitools.process.application:process-port-error
      (aitools.process.application::%decode-job-ledger
       (cond ((null header) nil)
             ((stringp header) (list header))
             (t (list (apply (function codec-header) header))))
       t)))
  (it "counts every entry it cannot keep"
    (flet ((omitted (header &rest records)
             (aitools.process.application::job-ledger-omitted
              (aitools.process.application::%decode-job-ledger
               (cons (apply (function codec-header) header) records) t))))
      (expect (omitted '(1 2 1 1) (codec-record)) :to-be 0)
      (expect (omitted '(1 2 2 2) (codec-record)) :to-be 1)
      (expect (omitted '(1 2 1 0) (codec-record)) :to-be 1)
      (expect (omitted '(1 2 2 1) (codec-record) "bad") :to-be 1)
      (expect (omitted '(1 2 2 2) (codec-record) (codec-record)) :to-be 1)
      (expect (omitted '(1 2 1 1) (codec-record '(0 2))) :to-be 1)
      (expect (omitted '(1 1 1 1) (codec-record)) :to-be 1)
      (expect (omitted '(1 1 1 1) (codec-record '(4 "exited") '(5 0))) :to-be 0)))
  (it "accepts only short printable text as a job label"
    (loop for (label accepted) in (list (list "build" t) (list nil nil) (list "" nil)
                                        (list (make-string 65 :initial-element #\a) nil)
                                        (list (string (code-char 10)) nil)
                                        (list (string (code-char 133)) nil))
          do (expect (not (null (aitools.process.application::%job-label-p label)))
                     :to-be accepted))
    (expect (aitools.process.application::%job-keyword 5 '(:held)) :to-be nil))
  (it "requires the request and state of an entry"
    (let ((job (aitools.process.domain:make-queued-job 1 1 1 10)))
      (dolist (arguments (list (list :request job) (list :state job)))
        (signals error
          (apply (function aitools.process.application::make-job-entry) arguments))))))

(describe "jobs state restoration and refused transitions"
  (it-each (((:queued 1)) ((:running 0)) ((:running 3)) ((:held nil)) ((:exited 1)) ((:paused 0)))
      "restores no state from ~S"
      (case-entry)
    (destructuring-bind (kind cpus) case-entry
      (expect (aitools.process.domain:restore-job-state
               (aitools.process.domain:make-queued-job 1 1 2 10) kind cpus)
              :to-be nil)))
  (it "keeps a state when an event does not apply or is unconfirmed"
    (let ((queued (aitools.process.domain:make-queued-job 1 1 2 10)))
      (flet ((reservation (kind)
               (aitools.process.domain::%make-job-reservation kind 1)))
        (loop for (state event confirmed)
                in (list (list queued :permit t) (list queued :owner-gone nil)
                         (list (reservation :held) :cancel nil)
                         (list (reservation :held) :finished t)
                         (list (reservation :held) :launch-failed nil)
                         (list (reservation :running) :finished nil)
                         (list (reservation :running) :permit t)
                         (list (reservation :unknown) :owner-gone nil)
                         (list (reservation :unknown) :cancel t)
                         (list (reservation :running) :unknown-event t)
                         (list (aitools.process.domain::%make-job-terminal :lost) :cancel t))
              do (expect (nth-value 1 (aitools.process.domain:advance-job
                                       state event :confirmed confirmed))
                         :to-be nil)))))
  (it "bounds CPU requests and refuses an inverted range"
    (expect (aitools.process.domain:job-cpu-limits 0 nil nil) :to-be nil)
    (expect (aitools.process.domain:job-cpu-limits 4 0 nil) :to-be nil)
    (expect (aitools.process.domain:job-cpu-limits 4 1 0) :to-be nil)
    (expect (aitools.process.domain:job-cpu-limits 4 3 2) :to-be nil)
    (signals error (aitools.process.domain:make-queued-job 1 3 2 10))))
