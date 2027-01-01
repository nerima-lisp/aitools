;;;;
(in-package #:aitools.protocol.domain)

(defun redact-secret-lines (texts &optional contexts)
  "Like REDACT-SECRET-SEQUENCE, but keeps apart what each string holds:
return (VALUES REDACTED-TEXTS COUNTS LINE-BLOCKS BLOCKS). COUNTS is a vector
of the regions masked in each string outside PEM private keys. LINE-BLOCKS is a
vector of the numbers of the key blocks each string is part of, out of BLOCKS.
CONTEXTS lists for each string, as far as it goes, the text right before it: a
secret that starts there or is named there is masked in the string."
  (let ((vector (coerce texts 'simple-vector)))
    (multiple-value-bind (pem-spans blocks line-blocks) (%pem-private-key-spans vector)
      (loop for text across vector
            for spans across pem-spans
            for context = (or (pop contexts) "")
            for (redacted count) = (multiple-value-list
                                    (%redact-patterns (if spans
                                                          (%replace-spans text (%merge-pem-spans text spans))
                                                          text)
                                                      context))
            collect redacted into redacted-texts
            collect count into counts
            finally (return (values redacted-texts (coerce counts 'vector) line-blocks blocks))))))

(defun redact-secret-sequence (texts &optional contexts)
  "Return (VALUES REDACTED-TEXTS COUNT) for TEXTS, a list of the strings of
one text in order (e.g. the lines of one file). Each string is masked as by REDACT-SECRETS,
and a PEM private key split across several strings is masked in all of them
and counted once. CONTEXTS is as for REDACT-SECRET-LINES."
  (multiple-value-bind (redacted counts line-blocks blocks) (redact-secret-lines texts contexts)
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

(defun %pem-reported-line (text spans numbers key-text kept)
  (let ((keep (and spans (or kept key-text))))
    (values (if keep (%replace-spans text (%merge-pem-spans text spans)) text)
            (and keep numbers)
            (or keep (and kept (every #'%pem-blank-p text))))))

(defstruct (%pem-stream-line (:copier nil) (:predicate nil))
  index text spans numbers key-text)

(defun make-pem-line-filter ()
  "Return a function of LINE and EMIT for one log. EMIT receives a resolved
line and its key-block numbers, in order. Pass NIL at confirmed EOF. A line
that could be masked by a later END marker stays buffered until resolved."
  (let ((state (make-%pem-closed)) (index 0) (blocks 0) (kept nil)
        (lines (make-hash-table)) (head nil) (tail nil))
    (lambda (line emit)
      (when line
        (let* ((record (make-%pem-stream-line :index index :text line))
               (node (list record)))
          (setf (gethash index lines) record)
          (if tail (setf (cdr tail) node) (setf head node))
          (setf tail node
                state (%scan-pem-line
                       state index line 0 (length line)
                       (lambda () (incf blocks))
                       (lambda (masked from to header)
                         (let ((target (gethash masked lines)))
                           (push (cons from to) (%pem-stream-line-spans target))
                           (pushnew blocks (%pem-stream-line-numbers target))
                           (unless header (setf (%pem-stream-line-key-text target) t))))))
          (incf index)))
      (loop with first-pending = (and line (typep state '%pem-closed)
                                     (%pem-closed-first-pending state))
            for record = (first head)
            while (and record (or (null first-pending) (< (%pem-stream-line-index record) first-pending)))
            do (pop head)
               (unless head (setf tail nil))
               (remhash (%pem-stream-line-index record) lines)
               (multiple-value-bind (masked numbers next-kept)
                   (%pem-reported-line (%pem-stream-line-text record) (%pem-stream-line-spans record)
                                       (%pem-stream-line-numbers record) (%pem-stream-line-key-text record)
                                       kept)
                 (setf kept next-kept)
                 (funcall emit masked numbers))))))

(defun redact-pem-lines (lines)
  "(VALUES MASKED-LINES LINE-BLOCKS) of LINES, all lines of one text in order.
MASKED-LINES is a list, and LINE-BLOCKS lists for each line the numbers of the
PEM private keys masked in it. Lines are masked as by REDACT-SECRET-SEQUENCE,
except that a header line such as `error: ...` is masked only when the line
before it, not counting blank ones, is."
  (let ((vector (coerce lines 'simple-vector)) (kept nil))
    (multiple-value-bind (spans blocks line-blocks key-texts) (%pem-private-key-spans vector)
      (declare (ignore blocks))
      (loop for text across vector
            for line-spans across spans
            for numbers across line-blocks
            for key-text across key-texts
            for (reported numbers-kept next-kept)
              = (multiple-value-list (%pem-reported-line text line-spans numbers key-text kept))
            do (setf kept next-kept)
            collect reported into masked
            collect numbers-kept into kept-numbers
            finally (return (values masked kept-numbers))))))

(defun count-pem-blocks (line-blocks)
  "The number of different keys in LINE-BLOCKS, a list or part of one from
REDACT-PEM-LINES. Numbers never fall from one line to the next."
  (let ((last 0))
    (loop for numbers in line-blocks
          sum (count-if (lambda (number) (> number last)) numbers)
          do (setf last (reduce #'max numbers :initial-value last)))))

(defun pem-line-masks (&rest documents)
  "A table from each line that belongs to a PEM private key to its masked
text, or NIL when there is none. Each of DOCUMENTS is the sequence of all
lines of one file, masked as by REDACT-PEM-LINES. Output that shows only part of
a file must look its lines up here, because that part may hold neither marker
line of the key."
  (let ((masks (make-hash-table :test #'equal)))
    (dolist (lines documents)
      (multiple-value-bind (masked line-blocks) (redact-pem-lines lines)
        (loop for text in (coerce lines 'list)
              for masked-text in masked
              for numbers in line-blocks
              when numbers
                do (setf (gethash text masks) masked-text))))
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

(defun redact-secrets (text &key removed-boundaries)
  "Return (VALUES REDACTED-TEXT COUNT). COUNT is the number of masked regions,
each replaced by the literal string \"[REDACTED_SECRET]\". REMOVED-BOUNDARIES
is an optional bit vector marking word starts left by removed control sequences."
  (let ((*removed-boundaries* removed-boundaries))
    (multiple-value-bind (texts count) (redact-secret-sequence (list text))
      (values (first texts) count))))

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
