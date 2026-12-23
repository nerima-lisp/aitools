;;;;
(in-package #:aitools.protocol.domain)

(defun redact-secret-lines (texts)
  "Like REDACT-SECRET-SEQUENCE, but keeps apart what each string holds:
return (VALUES REDACTED-TEXTS COUNTS LINE-BLOCKS BLOCKS). COUNTS is a vector
of the regions masked in each string outside PEM private keys. LINE-BLOCKS is a
vector of the numbers of the key blocks each string is part of, out of BLOCKS."
  (let ((vector (coerce texts 'simple-vector)))
    (multiple-value-bind (pem-spans blocks line-blocks) (%pem-private-key-spans vector)
      (loop for text across vector
            for spans across pem-spans
            for (redacted count) = (multiple-value-list
                                    (%redact-patterns (if spans
                                                          (%replace-spans text (%merge-pem-spans text spans))
                                                          text)))
            collect redacted into redacted-texts
            collect count into counts
            finally (return (values redacted-texts (coerce counts 'vector) line-blocks blocks))))))

(defun redact-secret-sequence (texts)
  "Return (VALUES REDACTED-TEXTS COUNT) for TEXTS, a list of the strings of
one text in order (e.g. the lines of one file). Each string is masked as by REDACT-SECRETS,
and a PEM private key split across several strings is masked in all of them
and counted once."
  (multiple-value-bind (redacted counts line-blocks blocks) (redact-secret-lines texts)
    (declare (ignore line-blocks))
    (values redacted (reduce #'+ counts :initial-value blocks))))

(defvar *premasked-counts*
  (make-hash-table :test #'eq :weakness :key :synchronized t)
  "Masked regions of JSON objects whose strings were masked before the
envelope writer saw them, which the writer cannot count again.")

(defun note-premasked (object count)
  "OBJECT, remembered as already holding COUNT masked regions."
  (when (plusp count)
    (setf (gethash object *premasked-counts*) count))
  object)

(defun premasked-count (object)
  (values (gethash object *premasked-counts* 0)))

(defun redact-secrets (text)
  "Return (VALUES REDACTED-TEXT COUNT). COUNT is the number of masked regions,
each replaced by the literal string \"[REDACTED_SECRET]\"."
  (multiple-value-bind (texts count) (redact-secret-sequence (list text))
    (values (first texts) count)))

(defun secret-key-name-p (name)
  "True when NAME contains one of the redacted secret key names as a whole word,
case-insensitively; `_` and other non-alphanumerics separate words, so
GITHUB_TOKEN and DB_PASSWORD match and TOKENIZER_PATH does not."
  (loop for key in (append aitools.data:*redaction-secret-key-names* aitools.data:*redaction-extra-key-names*) thereis (and (plusp (length key))
                     (loop with start = 0
                           for found = (search key name :start2 start :test #'char-equal)
                           while found
                           thereis (%word-boundary-match-p name found (length key))
                           do (setf start (1+ found))))))
