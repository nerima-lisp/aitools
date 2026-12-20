(in-package #:aitools.text.infrastructure)

(defun %read-stdin-stream (stream limit)
  (let ((buffer (make-array 0 :element-type (quote (unsigned-byte 8)) :adjustable t :fill-pointer 0))
        (chunk (make-array 4096 :element-type (quote (unsigned-byte 8)))))
    (loop for count = (read-sequence chunk stream :end (min (length chunk) (- (1+ limit) (length buffer))))
          until (zerop count)
          do (loop for i below count do (vector-push-extend (aref chunk i) buffer))
             (when (> (length buffer) limit) (return-from %read-stdin-stream (values nil t))))
    (values (coerce buffer (quote (simple-array (unsigned-byte 8) (*)))) nil)))

(defun read-stdin-octets (limit)
  (handler-case
      (let ((fd (sb-posix:dup 0)) (stream nil))
        (unwind-protect
             (progn
               (setf stream (sb-sys:make-fd-stream fd :input t :element-type (quote (unsigned-byte 8)) :auto-close t))
               (multiple-value-bind (octets too-large) (%read-stdin-stream stream limit)
                 (if too-large (values :too-large) (values :octets octets))))
          (if stream (close stream) (sb-posix:close fd))))
    (error (condition) (values :failure (princ-to-string condition)))))
