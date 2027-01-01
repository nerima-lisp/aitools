;;;;
;;;; In-memory process boundary context for the application flows: a file table keyed by
;;;; namestring, a clock that only moves when a flow sleeps, and a process
;;;; table whose members react to signals the way a scenario says.
(in-package #:aitools.process.test)

(defstruct (fake-world (:constructor %make-fake-world))
  (files (make-hash-table :test 'equal))
  (clock 0)
  ;; pid -> (:alive BOOLEAN :on-term KEYWORD :on-kill KEYWORD :exit-path STRING
  ;;         [:exit-on-probe STATUS] [:start START-TIME])
  (processes (make-hash-table))
  (signals '())
  (next-pid 1000)
  (launches '())
  (run-calls '())
  (run-options '())
  (reads '())
  run-behavior
  (launch-behavior :start)
  ;; True: every exclusive create finds the path taken, as if concurrent
  ;; starts kept claiming each ID first.
  (create-fails nil)
  ;; True: REPLACE-FILE signals PROCESS-PORT-ERROR, as a full disk would.
  (replace-fails nil)
  (bg-directory #p"/state/ws/bg/")
  (open-ports '())
  ;; (TIME . PATH/TEXT): files that appear once the clock reaches TIME.
  (scheduled-files '()))

(defun make-fake-world (&rest initargs)
  (apply #'%make-fake-world initargs))

(defun fake-file (world path)
  (gethash (namestring path) (fake-world-files world)))

(defun (setf fake-file) (text world path)
  (setf (gethash (namestring path) (fake-world-files world)) text))

(defun %materialize-scheduled (world)
  (setf (fake-world-scheduled-files world)
        (remove-if (lambda (entry)
                     (destructuring-bind (time path . text) entry
                       (when (<= time (fake-world-clock world))
                         (setf (fake-file world path) text)
                         t)))
                   (fake-world-scheduled-files world))))

(defun make-test-process-boundaries (&rest capabilities)
  (let ((context (cl-boundary-kit:make-boundary-context)))
    (loop for (key value) on capabilities by #'cddr
          do (setf context
                   (cl-boundary-kit:boundary-context-with context key value)))
    context))

(defun make-fake-process-boundaries (world)
  (labels ((missing-capability (&rest arguments)
             (declare (ignore arguments))
             (error "process capability not supplied")))
    (make-test-process-boundaries
     :process-run-program
     (lambda (argv timeout-ms &key stdout-path stdin stdin-data stdin-file cwd env)
       (declare (ignore stdout-path))
       (push (list argv timeout-ms) (fake-world-run-calls world))
       (push (list :stdin stdin :stdin-data stdin-data :stdin-file stdin-file :cwd cwd :env env)
             (fake-world-run-options world))
       (destructuring-bind (kind &rest arguments) (fake-world-run-behavior world)
         (ecase kind
           (:exited
            (values :exited
                    (apply #'aitools.process.domain:make-process-outcome arguments)))
           (:timed-out
            (values :timed-out
                    (apply #'aitools.process.domain:make-process-outcome
                           :timed-out t arguments)))
           (:unavailable (values :unavailable "not found" (first argv)))
           (:exists (values :exists)))))
     :process-read-file-text
     (lambda (path)
       (push (namestring path) (fake-world-reads world))
       (fake-file world path))
     :process-list-pids #'missing-capability
     :process-process-info #'missing-capability
     :process-safe-target-p #'missing-capability
     :process-signal-process #'missing-capability
     :process-tcp-connectable-p
     (lambda (port) (member port (fake-world-open-ports world)))
     :clock (make-millisecond-clock (lambda () (fake-world-clock world)))
     :sleeper
     (make-millisecond-sleeper
      (lambda (milliseconds)
        (incf (fake-world-clock world) milliseconds)
        (%materialize-scheduled world)))
     :workspace-host nil
     :process-temporary-directory (constantly nil))))

(defun run-flow (flow &rest arguments)
  "Run FLOW through the command-result contract; return (VALUES KIND FIELDS)."
  (let ((result (aitools.protocol.application:call-with-command-result/k
                 (lambda (&rest continuations) (apply flow (append arguments continuations))))))
    (values (aitools.protocol.application:command-result-kind result)
            (aitools.protocol.application:command-result-fields result))))

(defun field (fields key)
  "KEY's value in an :OK/:PARTIAL alist, or in an :ERROR plist when KEY is a
keyword."
  (if (keywordp key)
      (getf fields key)
      (cdr (assoc key fields :test #'string=))))

(defun repair-commands (fields)
  (mapcar (lambda (repair) (getf repair :command)) (getf fields :repairs)))

(progn
  (defclass fake-binary-input (sb-gray:fundamental-binary-input-stream)
    ((octets :initarg :octets :reader fake-binary-input-octets)
     (position :initform 0 :accessor fake-binary-input-position)))
  (defmethod stream-element-type ((input fake-binary-input))
    (declare (ignore input))
    (quote (unsigned-byte 8)))
  (defmethod sb-gray:stream-listen ((input fake-binary-input))
    (< (fake-binary-input-position input)
       (length (fake-binary-input-octets input))))
  (defmethod sb-gray:stream-read-byte ((input fake-binary-input))
    (let ((position (fake-binary-input-position input)))
      (if (< position (length (fake-binary-input-octets input)))
          (prog1 (aref (fake-binary-input-octets input) position)
            (incf (fake-binary-input-position input)))
          :eof)))
  (defun make-fake-binary-input (octets)
    (make-instance
     (find-class (find-symbol "FAKE-BINARY-INPUT" "AITOOLS.PROCESS.TEST"))
     :octets octets)))

(defun call-signal-port (target)
  #+darwin
  (let ((boundaries (aitools.process.composition::make-process-dependencies)))
    (funcall (cl-boundary-kit:boundary-context-require
              boundaries :process-signal-process)
             target 15))
  #+linux
  (let ((fd (sb-posix:open "/dev/null" sb-posix:o-rdonly)))
    (unwind-protect
         (let* ((boundaries
                  (make-test-process-boundaries
                   :process-pidfd-open (lambda (pid)
                                         (declare (ignore pid))
                                         (values fd nil))
                   :process-pidfd-send-signal (lambda (opened-fd signal)
                                                (declare (ignore opened-fd signal))
                                                (values t nil))))
                (signal-process
                  (aitools.process.infrastructure::%make-signal-process-boundary boundaries)))
           (funcall signal-process target 15))
      (ignore-errors (sb-posix:close fd)))))
