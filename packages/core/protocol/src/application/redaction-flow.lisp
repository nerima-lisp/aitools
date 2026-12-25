;;;;
;;;; Streaming output and redaction together: json-kit's WRITE-JSON has no per-string
;;;; hook to mask a string as it is written, so
;;;; masking has to happen as a pre-pass over the value tree, strictly before
;;;; that tree reaches the streaming JSON writer -- never as a second pass
;;;; over already-written text, which would defeat the streaming rule, "write directly
;;;; to a buffered stream, never assemble the whole output as one string."
(in-package #:aitools.protocol.application)

(defvar *redaction-count* 0)

(progn
(defvar *redacted-subtrees* nil)
(defun call-with-redaction-scope (thunk) (if *redacted-subtrees* (funcall thunk) (let ((*redacted-subtrees* (make-hash-table :test #'eq))) (funcall thunk))))
(defun redact-envelope-value (value)
  (multiple-value-bind (redacted count) (redact-json-value value)
    (let ((envelope
            (if (and (plusp count) (aitools.protocol.domain:json-object-p redacted))
                (let* ((members (aitools.protocol.domain:json-object-members redacted))
                       (existing (assoc "redactions" members :test #'equal)))
                  (aitools.protocol.domain:json-object-from-alist
                   (if (and existing (integerp (cdr existing)))
                       (mapcar (lambda (member)
                                 (if (eq member existing)
                                     (cons "redactions" (+ (cdr existing) count))
                                     member))
                               members)
                       (append members (list (cons "redactions" count))))))
                redacted)))
      (when *redacted-subtrees* (setf (gethash envelope *redacted-subtrees*) t))
      (values envelope count))))
(defun inherit-redaction (source derived)
  "Return DERIVED, a value built only from parts of SOURCE. When SOURCE is
already masked in the current redaction scope, DERIVED is not masked again."
  (when (and *redacted-subtrees* (gethash source *redacted-subtrees*))
    (setf (gethash derived *redacted-subtrees*) t))
  derived)
(defun redact-json-value (value)
  "Return (VALUES REDACTED-VALUE TOTAL-COUNT). REDACTED-VALUE is VALUE with
string values masked by AITOOLS.PROTOCOL.DOMAIN:REDACT-SECRET-SEQUENCE and
every object key masked by REDACT-SECRETS on its own. The string elements of
one array are one sequence, so a PEM key returned one line per element is
caught; every other string is a sequence by itself. A PEM block never
continues from one array or field into another: an unterminated block in a
search block's `lines` must not mask a later file's block or a scalar field.
TOTAL-COUNT is the number of masked regions."
  (let ((*redaction-count* 0))
    (values (%redact-value value) *redaction-count*)))
)

(defun %redact-sequence (strings)
  (multiple-value-bind (redacted count) (aitools.protocol.domain:redact-secret-sequence strings)
    (incf *redaction-count* count)
    redacted))

(defun %redact-elements (elements)
  "The list ELEMENTS with its strings masked as one sequence and every other
element redacted on its own."
  (let* ((redacted (%redact-sequence (remove-if-not #'stringp elements))) (mapped (mapcar (lambda (element) (if (stringp element) (pop redacted) (%redact-value element))) elements))) (if (every (function eq) elements mapped) elements mapped)))

(defun %redact-key (key)
  (if (aitools.protocol.domain:redaction-safe-lowercase-key-p key) key (multiple-value-bind (text count) (aitools.protocol.domain:redact-secrets key) (incf *redaction-count* count)
    text)))

(defun %redact-value (value)
  (if (and *redacted-subtrees* (gethash value *redacted-subtrees*)) value (typecase value
    (string (first (%redact-sequence (list value))))
    ((satisfies aitools.protocol.domain:json-object-p)
     (let* ((premasked (aitools.protocol.domain:premasked-count value)) (before (incf *redaction-count* premasked)) (original (aitools.protocol.domain:json-object-members value)) (members (mapcar (lambda (pair) (cons (%redact-key (car pair)) (%redact-value (cdr pair)))) (aitools.protocol.domain:json-object-members value)))) (if (and (zerop premasked) (= before *redaction-count*) (every (lambda (old new) (eq (cdr old) (cdr new))) original members)) value (aitools.protocol.domain:json-object-from-alist members))))
    (hash-table
     (let ((copy (make-hash-table :test (hash-table-test value) :size (hash-table-count value))))
       (maphash (lambda (key entry)
                  (setf (gethash (if (stringp key) (%redact-key key) key) copy) (%redact-value entry)))
                value)
       copy))
    (cons (%redact-elements value))
    (vector (let* ((elements (coerce value 'list)) (redacted (%redact-elements elements))) (if (eq elements redacted) value (coerce redacted 'vector))))
    (t value))))
