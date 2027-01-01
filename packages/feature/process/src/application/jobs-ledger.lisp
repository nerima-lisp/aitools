(in-package #:aitools.process.application)

(defstruct job-entry
  (request (error "Job request is required.") :type aitools.process.domain:queued-job)
  (state (error "Job state is required.")
   :type (or aitools.process.domain:queued-job aitools.process.domain:job-reservation
             aitools.process.domain:job-terminal))
  (mode :foreground :type (member :foreground :background))
  (name nil :type (or null string))
  (boot "" :type string)
  (owner 2 :type (integer 2 *))
  (owner-start "" :type (or string (integer 0 *)))
  (group 2 :type (integer 2 *))
  (dedicated-group nil :type boolean)
  (enqueued 0 :type (integer 0 *))
  (started nil :type (or null (integer 0 *)))
  (wait-ms nil :type (or null (integer 0 *)))
  (run-ms nil :type (or null (integer 0 *)))
  (exit-code nil :type (or null (integer 0 255)))
  (signal nil :type (or null (integer 1 64)))
  (cancel-grace nil :type (or null (integer 1 *)))
  (stop-refused nil :type boolean))

(defstruct job-ledger
  (capacity 0 :type (integer 0 *))
  (last 0 :type (integer 0 *))
  (entries nil :type list)
  (omitted 0 :type (integer 0 *)))

(defun %job-number (entry)
  (aitools.process.domain:queued-job-number (job-entry-request entry)))

(defun %job-kind (entry)
  (aitools.process.domain:job-state-kind (job-entry-state entry)))

(defun %job-cpus (entry)
  (aitools.process.domain:job-state-cpus (job-entry-state entry)))

(defun %job-id (entry)
  (aitools.process.domain:make-job-id (%job-number entry)))

(defun %jobs-corrupt ()
  (error 'process-port-error :message "Jobs state is missing or corrupt."))

(defun %job-label-p (label)
  (and (stringp label) (<= 1 (length label) 64)
       (every (lambda (char) (not (or (< (char-code char) 32) (<= 127 (char-code char) 159))))
              label)))

(defun %job-array (line size)
  (let ((value (handler-case (json-kit:parse line :max-input-length 16384)
                 (json-kit:json-kit-error () nil))))
    (when (and (vectorp value) (not (stringp value)) (= (length value) size))
      (map 'list (lambda (field) (unless (json-kit:json-null-p field) field))
           value))))

(defun %job-keyword (text keys)
  (find text keys :test (lambda (value key) (and (stringp value) (string-equal value key)))))

(defun %job-record (entry)
  (let ((request (job-entry-request entry)))
    (json-kit:stringify
     (map 'vector #'aitools.protocol.domain:json-or-null
          (list (%job-number entry) (aitools.process.domain:queued-job-min-cpu request)
                (aitools.process.domain:queued-job-max-cpu request)
                (aitools.process.domain:queued-job-deadline request)
                (string-downcase (%job-kind entry)) (%job-cpus entry)
                (string-downcase (job-entry-mode entry)) (job-entry-name entry)
                (job-entry-boot entry) (job-entry-owner entry) (job-entry-owner-start entry)
                (job-entry-group entry) (job-entry-enqueued entry) (job-entry-started entry)
                (job-entry-wait-ms entry) (job-entry-run-ms entry)
                (job-entry-exit-code entry) (job-entry-signal entry)
                (job-entry-cancel-grace entry)
                (when (job-entry-stop-refused entry) "target-changed")
                (when (job-entry-dedicated-group entry) "dedicated"))))))

(defun %parse-job-record (line)
  (let ((fields (or (%job-array line 21) (%job-array line 20) (%job-array line 19))))
    (when fields
      (destructuring-bind (number lower upper deadline kind cpus mode name boot owner owner-start
                           group enqueued started wait-ms run-ms exit-code signal cancel-grace
                           &optional stop-error group-kind) fields
        (let ((kind (%job-keyword kind '(:queued :held :running :stopping :unknown
                                        :cancelled :expired :failed :exited :lost)))
              (mode (%job-keyword mode '(:foreground :background))))
          (when (and kind mode
                     (typep number '(integer 1 *))
                     (typep lower '(integer 1 *)) (typep upper '(integer 1 *)) (<= lower upper)
                     (typep deadline '(integer 0 *)) (typep enqueued '(integer 0 *))
                     (< enqueued deadline)
                     (or (null name) (%job-label-p name))
                     (stringp boot) (= (length boot) 36)
                     (typep owner '(integer 2 *)) (typep owner-start '(or string (integer 0 *)))
                     (typep group '(integer 2 *))
                     (or (null group-kind) (equal group-kind "dedicated"))
                     (typep started '(or null (integer 0 *)))
                     (typep wait-ms '(or null (integer 0 *))) (typep run-ms '(or null (integer 0 *)))
                     (typep exit-code '(or null (integer 0 255))) (typep signal '(or null (integer 1 64)))
                     (not (and exit-code signal))
                     (typep cancel-grace '(or null (integer 1 *)))
                     (or (null stop-error)
                         (and (equal stop-error "target-changed") (member kind '(:unknown :lost)))))
            (let* ((request (aitools.process.domain:make-queued-job number lower upper deadline))
                   (state (aitools.process.domain:restore-job-state request kind cpus)))
              (when state
                (make-job-entry :request request :state state :mode mode :name name :boot boot
                                :owner owner :owner-start owner-start :group group :enqueued enqueued
                                :dedicated-group (not (null group-kind))
                                :started started :wait-ms wait-ms :run-ms run-ms
                                :exit-code exit-code :signal signal :cancel-grace cancel-grace
                                :stop-refused (not (null stop-error)))))))))))

(defun %decode-job-ledger (lines present)
  (unless present
    (return-from %decode-job-ledger (make-job-ledger)))
  (let ((header (when lines (%job-array (first lines) 4))))
    (unless header (%jobs-corrupt))
    (destructuring-bind (version capacity last count) header
      (unless (and (eql version 1)
                   (typep capacity '(integer 0 *))
                   (typep last '(integer 0 *))
                   (typep count '(integer 0 *)) (<= count last))
        (%jobs-corrupt))
      (let ((ledger (make-job-ledger :capacity capacity :last last))
            (last-number 0)
            (seen 0))
        (dolist (line (rest lines))
          (incf seen)
          (let* ((entry (%parse-job-record line))
                 (number (and entry (%job-number entry))))
            (if (and entry (< last-number number) (<= number last)
                     (or (typep (job-entry-state entry) 'aitools.process.domain:job-terminal)
                         (<= (aitools.process.domain:queued-job-max-cpu (job-entry-request entry))
                             capacity)))
                (progn
                  (push entry (job-ledger-entries ledger))
                  (setf last-number number))
                (incf (job-ledger-omitted ledger)))))
        (setf (job-ledger-omitted ledger)
              (if (< seen count)
                  (+ (job-ledger-omitted ledger) (- count seen))
                  (max (job-ledger-omitted ledger) (- seen count))))
        (setf (job-ledger-entries ledger) (nreverse (job-ledger-entries ledger)))
        ledger))))

(defun %encode-job-ledger (ledger)
  (cons (json-kit:stringify
         (vector 1 (job-ledger-capacity ledger) (job-ledger-last ledger)
                 (length (job-ledger-entries ledger))))
        (mapcar #'%job-record (job-ledger-entries ledger))))
