;;;;
;;;; Streaming output: write directly to a buffered stream, never assemble the whole
;;;; output as a string first. This is why WRITE-ENVELOPE takes an actual
;;;; STREAM rather than going through cl-boundary-kit's string-oriented
;;;; console port (CONSOLE-WRITE takes a whole string, which is exactly the
;;;; "build it, then print it" shape this rules out) -- see
;;;; docs/src/reference/architecture.org (Placement decisions) for why the
;;;; infrastructure layer may call json-kit here.
;;;;
;;;; STREAM defaults to *STANDARD-OUTPUT*/*ERROR-OUTPUT* so a caller never has
;;;; to pass one for the ordinary case, and a test can bind
;;;; *STANDARD-OUTPUT*/*ERROR-OUTPUT* to a string stream instead of injecting
;;;; a port -- there is no meaningful "fake" for a byte-identical JSON
;;;; serializer to inject other than a real stream.
;;;;
;;;; Streaming must not leave a partial envelope behind when the writer
;;;; refuses a value halfway: output is buffered in chunks before it is published.
;;;; If the output limit is exceeded, a discarding pass preserves value errors.
(in-package #:aitools.protocol.infrastructure)

(defun %with-redaction-count (envelope count)
  "The `redactions` count: appended to the top-level object only when COUNT is
positive, so an output with nothing masked spends no tokens on it. A flow
that masked text itself (`run`, `bg logs`, `sys env`) already put its own
count there; COUNT is added to that member instead of writing a second one."
  (if (and (plusp count) (aitools.protocol.domain:json-object-p envelope))
      (let* ((members (aitools.protocol.domain:json-object-members envelope))
             (existing (assoc "redactions" members :test #'equal)))
        (aitools.protocol.domain:json-object-from-alist
         (if (and existing (integerp (cdr existing)))
             (mapcar (lambda (member)
                       (if (eq member existing) (cons "redactions" (+ (cdr existing) count)) member))
                     members)
             (append members (list (cons "redactions" count))))))
      envelope))

(defconstant +envelope-max-length+ 16777216
  "The most characters one envelope may serialize to: json-kit's default
MAX-OUTPUT-LENGTH, passed explicitly so the check and the write agree.")

(define-condition envelope-too-large (error)
  ((limit :initarg :limit :reader envelope-too-large-limit))
  (:report (lambda (condition stream)
             (format stream "the output would exceed the ~D-character JSON output limit"
                     (envelope-too-large-limit condition)))))

;;; json-kit writes only to a stream whose element type is CHARACTER. An
;;; empty broadcast stream discards everything but reports T; paired with a
;;; string input stream in a two-way stream it reports CHARACTER, and its
;;; output still goes to the broadcast stream.
(defun %discarding-character-stream ()
  (make-two-way-stream (make-string-input-stream "") (make-broadcast-stream)))

(progn
  (defclass envelope-buffer (sb-gray:fundamental-character-output-stream)
    ((chunks :initform nil :accessor envelope-buffer-chunks)
     (current :initform nil :accessor envelope-buffer-current)
     (used :initform 0 :accessor envelope-buffer-used)
     (total :initform 0 :accessor envelope-buffer-total)))
  (defmethod sb-gray:stream-write-char ((stream envelope-buffer) character)
    (when (< (envelope-buffer-total stream) +envelope-max-length+)
      (when (or (null (envelope-buffer-current stream))
                (= (envelope-buffer-used stream) 65536))
        (let ((chunk (make-string 65536)))
          (push chunk (envelope-buffer-chunks stream))
          (setf (envelope-buffer-current stream) chunk
                (envelope-buffer-used stream) 0)))
      (setf (char (envelope-buffer-current stream) (envelope-buffer-used stream)) character)
      (incf (envelope-buffer-used stream)))
    (incf (envelope-buffer-total stream))
    character)
  (progn
  (defmethod sb-gray:stream-write-string ((stream envelope-buffer) string &optional (start 0) end)
    (let* ((end (or end (length string)))
           (length (- end start))
           (keep (min length (max 0 (- +envelope-max-length+ (envelope-buffer-total stream))))))
      (incf (envelope-buffer-total stream) length)
      (loop with cursor = start
            with limit = (+ start keep)
            while (< cursor limit)
            do (when (or (null (envelope-buffer-current stream))
                         (= (envelope-buffer-used stream) 65536))
                 (let ((chunk (make-string 65536)))
                   (push chunk (envelope-buffer-chunks stream))
                   (setf (envelope-buffer-current stream) chunk
                         (envelope-buffer-used stream) 0)))
               (let* ((used (envelope-buffer-used stream))
                      (size (min (- limit cursor) (- 65536 used))))
                 (replace (envelope-buffer-current stream) string
                          :start1 used :start2 cursor :end2 (+ cursor size))
                 (incf (envelope-buffer-used stream) size)
                 (incf cursor size))))
    string)
  (defun flush-envelope-buffer (buffer stream)
    (when (> (envelope-buffer-total buffer) +envelope-max-length+)
      (error (quote envelope-too-large) :limit +envelope-max-length+))
    (let ((chunks (reverse (envelope-buffer-chunks buffer))))
      (loop for chunk in chunks
            for tail on chunks
            do (write-string chunk stream :end (if (cdr tail) 65536 (envelope-buffer-used buffer))))))))

(define-condition envelope-deadline (error) ())

(defun %ensure-envelope-budget (budget)
  (let ((remaining (funcall budget)))
    (unless (plusp remaining) (error 'envelope-deadline))
    remaining))

(defun call-with-envelope-budget (budget function)
  "Prepare a response before its absolute deadline. FUNCTION must not publish
any output. BUDGET returns the seconds remaining or a non-positive value."
  (if budget
      (unwind-protect
           (handler-case
               (sb-ext:with-timeout (%ensure-envelope-budget budget) (funcall function))
             (sb-ext:timeout () (error 'envelope-deadline)))
        (%ensure-envelope-budget budget))
      (funcall function)))

(defun write-envelope (value stream &key budget)
  "Redact VALUE and write one complete JSON envelope to STREAM. BUDGET, when
present, covers preparation before any output is published."
  (multiple-value-bind (buffer count)
      (call-with-envelope-budget
       budget
       (lambda ()
         (multiple-value-bind (redacted count) (aitools.protocol.application:redact-json-value value)
           (let ((buffer (make-instance 'envelope-buffer))
                 (envelope (%with-redaction-count redacted count)))
             (handler-case
                 (json-kit:write-json envelope buffer :max-output-length +envelope-max-length+)
               (json-kit:json-serialization-error ()
                 (json-kit:write-json envelope (%discarding-character-stream) :max-output-length nil)
                 (error 'envelope-too-large :limit +envelope-max-length+)))
             (values buffer count)))))
    (flush-envelope-buffer buffer stream)
    (terpri stream)
    (finish-output stream)
    count))
