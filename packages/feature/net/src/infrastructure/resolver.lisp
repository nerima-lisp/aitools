(in-package #:aitools.net.infrastructure)
(defparameter +default-resolver-timeout-seconds+ 30d0)
(defun %resolver-deadline (timeout deadline clock-function)
  (unless (and (or (null timeout)
                   (and (%finite-real-p timeout) (> timeout 0)))
               (or (null deadline) (%finite-real-p deadline)))
    (%raise-net-error "argument.invalid" "Resolver time values must be finite and positive."))
  (let ((now (funcall clock-function)))
    (unless (%finite-real-p now)
      (%raise-net-error "environment.io" "The monotonic clock is unavailable."))
    (let ((deadline (or deadline
                        (+ now (or timeout +default-resolver-timeout-seconds+)))))
      (unless (%finite-real-p deadline)
        (%raise-net-error "argument.invalid" "Resolver time values must be finite and positive."))
      deadline)))
(defun %default-os-lookup (host)
  (loop for host-ent in (multiple-value-list
                         (sb-bsd-sockets:get-host-by-name host))
        for family in '(:inet :inet6)
        when host-ent
        append (mapcar (lambda (octets) (cons family octets))
                       (sb-bsd-sockets:host-ent-addresses host-ent))))
(defun %lookup-result (lookup-function host)
  (handler-case
      (funcall lookup-function host)
    (sb-bsd-sockets:name-service-error (condition)
                                       (if (typep condition 'sb-bsd-sockets::host-not-found-error)
                                           nil
                                         (%raise-net-error "environment.io" "The operating system resolver failed.")))
    (net-error (condition)
               (error condition))
    (error ()
           (%raise-net-error "environment.io" "The operating system resolver failed."))))

;; A stalled OS lookup cannot be interrupted. Keep only one outstanding worker,
;; then let UIOP flush output and skip waiting for it during process exit.
(defparameter *resolver-worker-semaphore*
  (sb-thread:make-semaphore :count 1))
(defun %resolver-timeout (&optional abandoned-worker-p)
  (when abandoned-worker-p
    (setf sb-ext:*exit-timeout* 0))
  (%raise-net-error "environment.timeout" "Name resolution exceeded its deadline."))
(defun %timed-lookup (lookup-function host deadline clock-function thread-function)
  (let ((remaining (- deadline (funcall clock-function))))
    (when (<= remaining 0)
      (%resolver-timeout))
    (unless (sb-thread:wait-on-semaphore *resolver-worker-semaphore* :timeout remaining)
      (%resolver-timeout))
    (let ((thread nil)
          (worker-started-p nil))
      (unwind-protect
          (progn
            (when (<= (- deadline (funcall clock-function)) 0)
              (%resolver-timeout))
            (setf thread
                  (handler-case
                      (funcall thread-function
                               (lambda ()
                                 (unwind-protect
                                     (handler-case
                                         (list :ok (%lookup-result lookup-function host))
                                       (error (condition) (list :error condition)))
                                   (sb-thread:signal-semaphore *resolver-worker-semaphore*)))
                               :name "aitools OS resolver")
                    (error ()
                           (%raise-net-error "environment.unavailable" "A resolver worker thread is unavailable."))))
            (setf worker-started-p t))
        (unless worker-started-p
          (sb-thread:signal-semaphore *resolver-worker-semaphore*)))
      (let ((remaining-after-start (- deadline (funcall clock-function))))
        (when (<= remaining-after-start 0) (%resolver-timeout t))
        (let ((outcome
               (sb-thread:join-thread thread
                                      :timeout remaining-after-start
                                      :default :timed-out)))
          (when (eq outcome :timed-out)
            (%resolver-timeout t))
          (when (>= (funcall clock-function) deadline)
            (%resolver-timeout))
          (if (eq (first outcome) :ok)
              (second outcome)
            (error (second outcome))))))))
(defun %address-type-and-size (family)
  (case family
    (:inet (values "A" 4))
    (:inet6 (values "AAAA" 16))
    (otherwise
     (%raise-net-error "environment.io" "The resolver returned an unsupported address family."))))
(defun %format-address (family octets)
  (case family
    (:inet
     (format nil "~D.~D.~D.~D"
             (aref octets 0) (aref octets 1)
             (aref octets 2) (aref octets 3)))
    (:inet6
     (format nil "~(~{~X~^:~}~)"
             (loop for index from 0 below 16 by 2
                   collect (+ (ash (aref octets index) 8)
                              (aref octets (1+ index))))))))
(defun %net-address (family octets)
  (multiple-value-bind (type expected-size)
      (%address-type-and-size family)
    (unless (and (vectorp octets)
                 (= (length octets) expected-size)
                 (every (lambda (octet)
                          (and (integerp octet) (<= 0 octet 255)))
                        octets))
      (%raise-net-error "environment.io" "The resolver returned an invalid address."))
    (let ((copy (copy-seq octets)))
      (make-net-address :type type
                        :value (%format-address family copy)
                        :family family
                        :octets copy))))
(defun %same-net-address-p (left right)
  (and (eq (aitools.net.domain:net-address-family left)
           (aitools.net.domain:net-address-family right))
       (equalp (aitools.net.domain:net-address-octets left)
               (aitools.net.domain:net-address-octets right))))
(defun %net-addresses (entries)
  (unless (listp entries)
    (%raise-net-error "environment.io" "The resolver returned an invalid address list."))
  (remove-duplicates
   (mapcar (lambda (entry)
             (unless (consp entry)
               (%raise-net-error "environment.io" "The resolver returned an invalid address."))
             (%net-address (car entry) (cdr entry)))
           entries)
   :test (function %same-net-address-p)
   :from-end t))
(defun make-os-resolver (&key lookup-function clock-function thread-function)
  (let* ((lookup-function (or lookup-function (function %default-os-lookup)))
         (clock-function (or clock-function (function %monotonic-time)))
         (thread-function (or thread-function (function sb-thread:make-thread))))
    (unless (and (functionp lookup-function)
                 (functionp clock-function)
                 (functionp thread-function))
      (%raise-net-error "argument.invalid" "Resolver dependencies must be functions."))
    (lambda (host &key timeout deadline)
      (unless (valid-host-p host)
        (%raise-net-error "argument.invalid" "The host must be a valid DNS name or numeric address."))
      (let ((deadline (%resolver-deadline timeout deadline clock-function)))
        (%net-addresses
         (%timed-lookup lookup-function host deadline clock-function thread-function))))))
