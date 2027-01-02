(in-package #:aitools.process.test)

(defun valid-job-entry-arguments ()
  (let ((job (aitools.process.domain:make-queued-job 1 1 2 10)))
    (list :request job :state job)))

(describe "jobs record slot types"
  (it "accepts a job entry with every optional field set"
    (let ((entry (apply (function aitools.process.application::make-job-entry)
                        (append (list :mode :background :name "label" :boot "boot" :owner 2
                                      :owner-start 5 :group 3 :dedicated-group t :enqueued 1
                                      :started 2 :wait-ms 1 :run-ms 3 :exit-code 255 :signal 64
                                      :cancel-grace 1 :stop-refused t)
                                (valid-job-entry-arguments)))))
      (expect (aitools.process.application::job-entry-name entry) :to-equal "label")))
  (it-each (((:request 1)) ((:state 1)) ((:mode :batch)) ((:name 1)) ((:boot 1)) ((:owner 0))
            ((:owner-start -1)) ((:group -1)) ((:dedicated-group 1)) ((:enqueued -1))
            ((:started -1)) ((:wait-ms -1)) ((:run-ms -1)) ((:exit-code 256)) ((:signal 0))
            ((:signal 65)) ((:cancel-grace 0)) ((:stop-refused 1)))
      "rejects invalid job entry fields ~S"
      (arguments)
    (signals type-error
      (apply (function aitools.process.application::make-job-entry)
             (append arguments (valid-job-entry-arguments)))))
  (it "accepts a job ledger with every field set"
    (let ((ledger (aitools.process.application::make-job-ledger
                   :capacity 4 :last 2 :entries (list nil) :omitted 1)))
      (expect (list (aitools.process.application::job-ledger-capacity ledger)
                    (aitools.process.application::job-ledger-last ledger))
              :to-equal '(4 2))))
  (it-each (((:capacity -1)) ((:last -1)) ((:entries 1)) ((:omitted -1)))
      "rejects invalid job ledger fields ~S"
      (arguments)
    (signals type-error
      (apply (function aitools.process.application::make-job-ledger) arguments)))
  (it-each (((:number 0)) ((:min-cpu 0)) ((:max-cpu 0)) ((:deadline -1)))
      "rejects invalid queued job fields ~S"
      (arguments)
    (signals type-error
      (apply (function aitools.process.domain::%make-queued-job) arguments)))
  (it-each (((:queued 1)) ((:held 0)))
      "rejects the invalid reservation ~S"
      (arguments)
    (signals type-error
      (apply (function aitools.process.domain::%make-job-reservation) arguments)))
  (it-each (((:running)) ((:held)))
      "rejects the invalid terminal kind ~S"
      (arguments)
    (signals type-error
      (apply (function aitools.process.domain::%make-job-terminal) arguments))))
