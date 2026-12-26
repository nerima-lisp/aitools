;;;;
;;;; Masking of secrets in the raw bytes that `read --as hex` and
;;;; `archive read --as hex` show.
(in-package #:aitools.inspect.domain)

(defconstant +hex-mask-byte+ #x2A
  "The byte (`*`) a secret's bytes are shown as in `read --as hex` rows.")

(defun %latin1-line (octets start end)
  "OCTETS[START,END) as a string, one char per byte (latin-1), so char
offsets are byte offsets and the ASCII-anchored secret patterns match
the bytes exactly."
  (let ((string (make-string (- end start))))
    (loop for index from start below end
          for out from 0
          do (setf (char string out) (code-char (aref octets index))))
    string))

(defun %line-widen (octets start end)
  "(VALUES wide-start wide-end): [START,END) grown to whole lines of OCTETS,
so a secret straddling the window edge is still seen whole."
  (let ((wide-start start) (wide-end end) (length (length octets)))
    (loop while (and (plusp wide-start) (/= (aref octets (1- wide-start)) 10)) do (decf wide-start))
    (loop while (and (< wide-end length) (/= (aref octets wide-end) 10)) do (incf wide-end))
    (values wide-start wide-end)))

(defun %redacted-span (original redacted)
  "(VALUES start end) of the region of ORIGINAL that REDACTED changed (the
common prefix and suffix bound it), or NIL when they are equal. Needs no
knowledge of the mask marker; several secrets on one line collapse to one
span, which over-masks the literal text between them (safe for a hex dump)."
  (unless (string= original redacted)
    (let* ((olen (length original))
           (rlen (length redacted))
           (prefix (loop for index from 0 below (min olen rlen)
                         while (char= (char original index) (char redacted index))
                         finally (return index)))
           (suffix (loop for index from 0
                         while (and (< (+ prefix index) olen) (< (+ prefix index) rlen)
                                    (char= (char original (- olen 1 index)) (char redacted (- rlen 1 index))))
                         finally (return index))))
      (values prefix (- olen suffix)))))

(defconstant +hex-key-context+ 65536
  "Bytes looked at on each side of the shown ones for the marker lines of a PEM
private key, well past the longest key in use.")

(defun %line-ranges (octets start end)
  "The (START . END) bounds of the lines of OCTETS[START,END), without the LF."
  (loop with from = start
        while (< from end)
        collect (let ((line-end (or (position 10 octets :start from :end end) end)))
                  (prog1 (cons from line-end)
                    (setf from (1+ line-end))))))

(defun %base64-run-p (line length)
  "True when LINE holds LENGTH base64 letters or digits in a row."
  (loop with run = 0
        for char across line
          thereis (= run length)
        do (setf run (if (or (and (char< char (code-char 128)) (alphanumericp char)) (find char "+/"))
                         (1+ run)
                         0))
        finally (return (= run length))))

(defun %code-unit-octets (octets start end high)
  "The 16-bit code units of OCTETS[START,END), whose byte HIGH (0 or 1) is the
high one, as one octet each. A unit over #xFF becomes #xFF, or the octet that
stands for the same separator: `:`, `=` or a no-break space."
  (let ((units (make-array (floor (- end start) 2) :element-type '(unsigned-byte 8))))
    (dotimes (index (length units) units)
      (let ((at (+ start (* 2 index))))
        (setf (aref units index)
              (if (zerop (aref octets (+ at high))) (aref octets (+ at (- 1 high)))
                  (case (aitools.protocol.domain:separator-character
                         (code-char (+ (* 256 (aref octets (+ at high)))
                                       (aref octets (+ at (- 1 high))))))
                    (#\: #x3A)
                    (#\= #x3D)
                    (#\Space #xA0)
                    (t #xFF))))))))

(defparameter *code-unit-readings* '((0 0) (0 1) (1 0) (1 1))
  "The (PHASE HIGH) ways to read octets as UTF-16: from an even or an odd offset,
the high byte of a unit being its first or its second.")

(defun %key-text-lines-p (octets)
  "KEY-TEXT-IN-P for text of one byte per ASCII character."
  (loop for (start . end) in (%line-ranges octets 0 (length octets))
        for line = (%latin1-line octets start end)
          thereis (or (aitools.protocol.domain:pem-body-line-p line)
                      (%base64-run-p line 40))))

(defun key-text-in-p (octets)
  "True when a line of OCTETS can be, or hold, body text of a PEM private key,
in UTF-16 as well when OCTETS hold a NUL byte. Octets cut out of a file may start
inside a quoted string, so a long run of base64 is enough."
  (or (%key-text-lines-p octets)
      (and (find 0 octets)
           (loop for (phase high) in *code-unit-readings*
                   thereis (%key-text-lines-p
                            (%code-unit-octets octets phase (length octets) high))))))

(defun %redact-octet-lines (octets start end)
  "REDACT-HEX-OCTETS for text of one byte per ASCII character."
  (multiple-value-bind (wide-start wide-end) (%line-widen octets start end)
    (let* ((ranges (multiple-value-call #'%line-ranges octets
                     (%line-widen octets
                                  (max 0 (- wide-start +hex-key-context+))
                                  (min (length octets) (+ wide-end +hex-key-context+)))))
           (originals (loop for (from . to) in ranges collect (%latin1-line octets from to)))
           (copy nil)
           (total 0)
           (blocks '()))
      (multiple-value-bind (redacted counts line-blocks)
          (aitools.protocol.domain:redact-secret-lines originals)
        (loop for (line-start . nil) in ranges
              for original in originals
              for masked in redacted
              for count across counts
              for numbers across line-blocks
              when (and (<= wide-start line-start) (< line-start wide-end))
                do (incf total count)
                   (setf blocks (union numbers blocks))
                   (multiple-value-bind (span-start span-end) (%redacted-span original masked)
                     (when span-start
                       (unless copy (setf copy (copy-seq octets)))
                       (fill copy +hex-mask-byte+
                             :start (+ line-start span-start) :end (+ line-start span-end))))))
      (values (or copy octets) (+ total (length blocks))))))

(defun %redact-code-units (octets masked start end from limit high)
  "Overwrite in MASKED, a copy of OCTETS, the secrets that the code units of
OCTETS[FROM,LIMIT) hold on the lines of [START,END), and return their number."
  (let ((units (%code-unit-octets octets from limit high)))
    (multiple-value-bind (masked-units count)
        (%redact-octet-lines units
                             (max 0 (floor (- start from) 2))
                             (min (length units) (ceiling (- end from) 2)))
      (loop for unit across units
            for masked-unit across masked-units
            for at from from by 2
            unless (= unit masked-unit)
              do (fill masked +hex-mask-byte+ :start at :end (+ at 2)))
      count)))

(defun redact-hex-octets (octets start end)
  "(VALUES MASKED COUNT). MASKED is a copy of OCTETS with the bytes of any
redactable secret overlapping the lines of [START,END) overwritten with
+HEX-MASK-BYTE+, or OCTETS unchanged when there is none; COUNT is the number of
those secrets. `read --as hex` shows raw bytes the per-string envelope
redaction never sees, so it masks them here. Lines up to +HEX-KEY-CONTEXT+
characters away are read with them as one sequence, so the body of a PEM key is
masked although its marker lines are not shown. Around a NUL byte the octets are
also read as UTF-16 in either byte order from an even and an odd offset, since a
window may start anywhere; the same text can match in two of these readings, so
COUNT takes the largest number found in one."
  (multiple-value-bind (masked count) (%redact-octet-lines octets start end)
    (let ((low (max 0 (- start (* 2 +hex-key-context+))))
          (limit (min (length octets) (+ end (* 2 +hex-key-context+)))))
      (if (find 0 octets :start low :end limit)
          (let* ((copy (copy-seq masked))
                 (wide-count (loop for (phase high) in *code-unit-readings*
                                   maximize (%redact-code-units octets copy start end
                                                                (+ low phase) limit high))))
            (values (if (plusp wide-count) copy masked) (+ count wide-count)))
          (values masked count)))))
