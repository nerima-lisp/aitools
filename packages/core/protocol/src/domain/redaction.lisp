;;;;
(in-package #:aitools.protocol.domain)

(defun redact-secret-sequence (texts)
  "Return (VALUES REDACTED-TEXTS COUNT) for TEXTS, a list of the strings of
one text in order (e.g. the lines of one file). Each string is masked as by REDACT-SECRETS,
and a PEM private key split across several strings is masked in all of them
and counted once."
  (let ((vector (coerce texts 'simple-vector)))
    (multiple-value-bind (pem-spans total) (%pem-private-key-spans vector)
      (values (loop for text across vector
                    for spans across pem-spans
                    collect (multiple-value-bind (redacted count)
                                (%redact-patterns (if spans
                                                      (%replace-spans text (%merge-pem-spans text spans))
                                                      text))
                              (incf total count)
                              redacted))
              total))))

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

(defun %short-pem-line-p (text)
  (and (not (search "-----" text)) (< (%pem-body-length text 0 (length text)) 16)))

(defun pem-line-masks (&rest documents)
  "A table from each line that belongs to a PEM private key to its masked
text, or NIL when there is none. Each of DOCUMENTS is the sequence of all
lines of one file. Output that shows only part of a file must look its lines
up here, because that part may hold neither marker line of the key. A line of
under 16 base64 characters needs a line of the key directly before it: a marker
constant in source code must not mask every later `else`."
  (let ((masks (make-hash-table :test #'equal)))
    (dolist (lines documents)
      (let ((vector (coerce lines 'simple-vector)))
        (loop for text across vector
              for spans across (%pem-private-key-spans vector)
              for kept = (and spans (or kept (not (%short-pem-line-p text))))
              when kept
                do (setf (gethash text masks)
                         (%replace-spans text (%merge-pem-spans text spans))))))
    (and (plusp (hash-table-count masks)) masks)))

(defun mask-pem-lines (lines masks)
  "(VALUES MASKED-LINES COUNT) of the list LINES under MASKS, a
PEM-LINE-MASKS result. Consecutive masked lines count once."
  (let ((count 0) (in-region nil))
    (values (if masks
                (loop for line in lines
                      for masked = (gethash line masks)
                      when (and masked (not in-region)) do (incf count)
                      do (setf in-region masked)
                      collect (or masked line))
                lines)
            count)))

(defun mask-pem-diff (diff masks)
  "(VALUES MASKED-DIFF COUNT) of DIFF, newline-terminated unified diff lines
of the files MASKS was made from. Signs are kept, and a deleted region
followed by an inserted one counts as two."
  (if (null masks)
      (values diff 0)
      (let ((count 0) (previous nil) (start 0))
        (values
         (with-output-to-string (out)
           (loop for end = (position #\Newline diff :start start)
                 while end
                 do (let* ((sign (char diff start))
                           (line (subseq diff (1+ start) end))
                           (masked (gethash line masks)))
                      (when (and masked
                                 (or (null previous) (and (char= previous #\-) (char= sign #\+))))
                        (incf count))
                      (setf previous (and masked sign)
                            start (1+ end))
                      (format out "~C~A~%" sign (or masked line)))))
         count))))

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
