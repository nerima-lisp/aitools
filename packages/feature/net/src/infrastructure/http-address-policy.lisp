(in-package #:aitools.net.infrastructure)
(declaim (ftype (function () double-float) %monotonic-time))

(defvar *clock* (cl-boundary-kit:make-clock))

(defun %monotonic-time ()
  (/ (float (cl-boundary-kit:clock-monotonic *clock*) 1d0)
     (float internal-time-units-per-second 1d0)))

(defun %raise-net-error (code detail)
  (error 'net-error :code code :detail detail))

(defun %finite-real-p (value)
  (and (realp value)
       (handler-case
           (let ((number (float value 1d0)))
             (and (> number most-negative-double-float)
                  (< number most-positive-double-float)
                  (= number number)))
         (error () nil))))

(defun %request-deadline (timeout)
  (unless (and (%finite-real-p timeout) (> timeout 0))
    (%raise-net-error "argument.invalid" "The request timeout is invalid."))
  (let* ((now (%monotonic-time))
         (deadline (+ now (float timeout 1d0))))
    (unless (%finite-real-p deadline)
      (%raise-net-error "argument.invalid" "The request timeout is invalid."))
    deadline))

(defun %resolve-addresses (resolver uri deadline)
  (let* ((host (http-kit:http-uri-host uri))
         (remaining (- deadline (%monotonic-time))))
    (when (<= remaining 0)
      (%raise-net-error "environment.timeout" "The request deadline expired."))
    (let ((addresses
           (funcall resolver host :timeout remaining :deadline deadline)))
      (unless (and (listp addresses) (every #'valid-net-address-p addresses))
        (%raise-net-error "environment.io"
                          "The host resolver returned invalid address data."))
      (when (some #'metadata-address-p addresses)
        (%raise-net-error "environment.io" "The request address is forbidden."))
      addresses)))
