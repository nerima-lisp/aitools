;;;;
;;;; `wait` takes exactly one condition -- `--file P --pattern RE`,
;;;; `--port N`, or `--duration D`.
(in-package #:aitools.process.domain)

(defstruct (wait-condition (:constructor %make-wait-condition) (:copier nil))
  (kind nil :type (member :file-pattern :port :duration) :read-only t)
  (path nil :type (or null string) :read-only t)
  (pattern nil :type (or null string) :read-only t)
  (port nil :type (or null (integer 1 65535)) :read-only t)
  ;; The `--duration` text as given, echoed back in repair commands.
  (duration-text nil :type (or null string) :read-only t)
  (duration-ms nil :type (or null (integer 0)) :read-only t))

(defun make-wait-condition (&key file pattern port duration-text duration-ms)
  "(VALUES CONDITION NIL) for a valid option combination, else (VALUES NIL
MESSAGE). DURATION-MS is DURATION-TEXT already parsed by the caller."
  (let ((kinds (remove nil (list file port duration-text))))
    (flet ((reject (message) (return-from make-wait-condition (values nil message))))
      (cond
        ((null kinds)
         (reject "wait needs one condition: --file with --pattern, --port, or --duration"))
        ((rest kinds)
         (reject "wait accepts exactly one of --file, --port, and --duration"))
        ((and pattern (not file)) (reject "--pattern only applies to --file"))
        ((and file (not pattern)) (reject "--file needs --pattern"))
        (file (values (%make-wait-condition :kind :file-pattern :path file :pattern pattern) nil))
        (port (values (%make-wait-condition :kind :port :port port) nil))
        (t (values (%make-wait-condition :kind :duration :duration-text duration-text
                                         :duration-ms duration-ms)
                   nil))))))

(defun wait-condition-arguments (condition)
  "CONDITION as the `wait` flags that express it, for repair commands."
  (ecase (wait-condition-kind condition)
    (:file-pattern (list "--file" (wait-condition-path condition) "--pattern" (wait-condition-pattern condition)))
    (:port (list "--port" (princ-to-string (wait-condition-port condition))))
    (:duration (list "--duration" (wait-condition-duration-text condition)))))

(defun first-matching-line (text pattern strip-p)
  "(VALUES LINE REDACTIONS): the first line of TEXT that PATTERN matches,
after normalization and redaction, or NIL."
  (let ((boundaries (make-hash-table :test (function eq))))
    (multiple-value-bind (lines line-blocks)
        (aitools.protocol.domain:redact-pem-lines
         (mapcar (lambda (raw) (%reported-line raw strip-p boundaries)) (split-output-lines text)))
      (loop for pem-masked in lines
            for blocks in line-blocks
            do (multiple-value-bind (line count) (%redact-reported-line pem-masked boundaries)
                 (when (line-pattern-matches-p pattern line)
                   (return (values line (+ count (length blocks))))))
            finally (return (values nil 0))))))
