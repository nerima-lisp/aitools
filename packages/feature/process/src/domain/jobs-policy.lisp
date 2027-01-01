(in-package #:aitools.process.domain)

(deftype positive-job-integer () '(integer 1 *))
(deftype job-time () '(integer 0 *))

(defstruct (queued-job (:constructor %make-queued-job) (:copier nil) (:predicate nil))
  (number 1 :type positive-job-integer :read-only t)
  (min-cpu 1 :type positive-job-integer :read-only t)
  (max-cpu 1 :type positive-job-integer :read-only t)
  (deadline 0 :type job-time :read-only t))

(defstruct (job-reservation (:constructor %make-job-reservation (kind cpus)) (:copier nil))
  (kind :held :type (member :held :running :stopping :unknown) :read-only t)
  (cpus 1 :type positive-job-integer :read-only t))

(defstruct (job-terminal (:constructor %make-job-terminal (kind)) (:copier nil) (:predicate nil))
  (kind :lost :type (member :cancelled :expired :failed :exited :lost) :read-only t))

(defun job-state-kind (state)
  (etypecase state
    (queued-job :queued)
    (job-reservation (job-reservation-kind state))
    (job-terminal (job-terminal-kind state))))

(defun job-state-cpus (state)
  (if (job-reservation-p state) (job-reservation-cpus state) 0))

(defun restore-job-state (request kind cpus)
  (case kind
    (:queued (when (eql cpus 0) request))
    ((:held :running :stopping :unknown)
     (when (and (typep cpus 'positive-job-integer)
                (<= (queued-job-min-cpu request) cpus (queued-job-max-cpu request)))
       (%make-job-reservation kind cpus)))
    ((:cancelled :expired :failed :exited :lost)
     (when (eql cpus 0) (%make-job-terminal kind)))))

(defun job-id-number (id)
  (when (and (stringp id) (< 4 (length id))
             (string= id "job-" :end1 4)
             (char<= #\1 (char id 4) #\9)
             (every (lambda (char) (char<= #\0 char #\9)) (subseq id 5)))
    (parse-integer id :start 4)))

(defun make-job-id (number)
  (check-type number positive-job-integer)
  (format nil "job-~D" number))

(defun job-cpu-limits (capacity minimum maximum)
  (let ((lower (or minimum 1)))
    (when (and (typep capacity 'positive-job-integer)
               (typep lower 'positive-job-integer))
      (let ((upper (or maximum (max lower (floor capacity 2)))))
        (when (and (typep upper 'positive-job-integer)
                   (<= lower upper capacity))
          (values lower upper))))))

(defun make-queued-job (number lower upper deadline)
  (check-type number positive-job-integer)
  (check-type lower positive-job-integer)
  (check-type upper positive-job-integer)
  (check-type deadline job-time)
  (unless (<= lower upper)
    (error "The minimum CPU count exceeds the maximum."))
  (%make-queued-job :number number :min-cpu lower :max-cpu upper :deadline deadline))

(defun job-queue-head (queue now)
  (let ((head nil))
    (dolist (candidate queue head)
      (when (and (< now (queued-job-deadline candidate))
                 (or (null head) (< (queued-job-number candidate) (queued-job-number head))))
        (setf head candidate)))))

(defun reserve-job (job queue capacity used reservations now)
  "Return the next state and a decision. QUEUE includes JOB, and aggregate inputs
describe the same snapshot."
  (let ((free (- capacity used)))
    (cond
      ((>= now (queued-job-deadline job))
       (values (%make-job-terminal :expired) :expired))
      ((not (eq job (job-queue-head queue now)))
       (values job :not-head))
      ((< free (queued-job-min-cpu job))
       (values job :insufficient-cpu))
      (t
       (let ((share (ceiling capacity (1+ reservations))))
         (values (%make-job-reservation
                  :held (min free (queued-job-max-cpu job) (max (queued-job-min-cpu job) share)))
                 :reserved))))))

(defun advance-job (job event &key confirmed)
  "Return the next state and whether it changed. CONFIRMED witnesses that no
managed child can start or remains live for a transition releasing a reservation."
  (etypecase job
    (queued-job
     (case event
       (:cancel (values (%make-job-terminal :cancelled) t))
       (:expire (values (%make-job-terminal :expired) t))
       (:owner-gone
        (if confirmed (values (%make-job-terminal :lost) t) (values job nil)))
       (otherwise (values job nil))))
    (job-reservation
     (let* ((kind (job-reservation-kind job))
            (cpus (job-reservation-cpus job))
            (next
              (case event
                (:permit (when (eq kind :held) (%make-job-reservation :running cpus)))
                (:cancel (case kind
                           (:held (when confirmed (%make-job-terminal :cancelled)))
                           (:running (%make-job-reservation :stopping cpus))))
                (:launch-failed
                 (when (and confirmed (member kind '(:held :running :stopping)))
                   (%make-job-terminal (if (eq kind :stopping) :cancelled :failed))))
                (:finished
                 (when confirmed
                   (case kind
                     (:running (%make-job-terminal :exited))
                     (:stopping (%make-job-terminal :cancelled)))))
                (:owner-gone
                 (cond (confirmed (%make-job-terminal :lost))
                       ((not (eq kind :unknown)) (%make-job-reservation :unknown cpus)))))))
       (values (or next job) (not (null next)))))
    (job-terminal (values job nil))))
