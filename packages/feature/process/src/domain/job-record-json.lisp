(in-package #:aitools.process.domain)

(defun encode-job-record (fields)
  (json-kit:stringify (map 'vector #'aitools.protocol.domain:json-or-null fields)))

(defun decode-job-record (line field-counts)
  (let ((value (handler-case (json-kit:parse line :max-input-length 16384)
                 (json-kit:json-kit-error () nil))))
    (when (and (vectorp value) (not (stringp value))
               (member (length value) field-counts))
      (map 'list (lambda (field) (unless (json-kit:json-null-p field) field))
           value))))
