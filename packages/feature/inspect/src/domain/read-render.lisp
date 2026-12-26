;;;;
;;;; The alternative views `read` gives of a file: `--escape-invisible` (the `cat -A`
;;;; replacement), `--as hex` rows, and `--as strings` runs.
(in-package #:aitools.inspect.domain)

(defun invisible-char-p (char)
  "Characters `--escape-invisible` spells out: C0 and C1 controls (tab
included, as `cat -A` shows it), DEL, NBSP, soft hyphen, zero-width and
bidirectional format characters, the BOM, and the ideographic space."
  (let ((code (char-code char)))
    (or (< code #x20) (<= #x7F code #x9F)
        (= code #xA0) (= code #xAD)
        (<= #x200B code #x200F) (<= #x202A code #x202E) (<= #x2060 code #x2064)
        (<= #x2066 code #x2069) (= code #xFEFF) (= code #x3000))))

(defun escape-invisible (line)
  "LINE with each invisible character written as `\\u{XXXX}`. A CR kept at
the end of LINE (a CRLF terminator) is shown the same way."
  (if (notany #'invisible-char-p line)
      line
      (with-output-to-string (out)
        (loop for char across line
              do (if (invisible-char-p char)
                     (format out "\\u{~4,'0X}" (char-code char))
                     (write-char char out))))))

(defconstant +hex-row-bytes+ 16)

(defun hex-rows (octets start end &key (base 0))
  "OCTETS[START,END) as {offset,hex} objects of 16 bytes each, HEX being
space-separated lowercase byte pairs. OCTETS[0] is byte BASE of the file, so
each offset is BASE plus the row's index."
  (declare (type octet-vector octets))
  (loop for row-start from start below end by +hex-row-bytes+
        collect (json-object "offset" (+ base row-start)
                             "hex" (with-output-to-string (out)
                                     (loop for index from row-start below (min end (+ row-start +hex-row-bytes+))
                                           for first = t then nil
                                           do (unless first (write-char #\Space out))
                                              (format out "~(~2,'0X~)" (aref octets index)))))))

(defun %utf8-sequence (octets index end)
  "(VALUES char length) for a well-formed UTF-8 sequence at INDEX, or NIL."
  (let* ((lead (aref octets index))
         (length (cond ((< lead #x80) 1) ((<= #xC2 lead #xDF) 2) ((<= #xE0 lead #xEF) 3)
                       ((<= #xF0 lead #xF4) 4) (t 0))))
    (when (and (plusp length) (<= (+ index length) end)
               (loop for offset from 1 below length
                     always (= (logand (aref octets (+ index offset)) #xC0) #x80)))
      (let ((code (if (= length 1)
                      lead
                      (let ((value (logand lead (ash #xFF (- (1+ length))))))
                        (loop for offset from 1 below length
                              do (setf value (logior (ash value 6) (logand (aref octets (+ index offset)) #x3F))))
                        value))))
        (when (and (< code char-code-limit)
                   (not (<= #xD800 code #xDFFF))
                   (> code (case length (2 #x7F) (3 #x7FF) (4 #xFFFF) (t -1))))
          (values (code-char code) length))))))

(defun %printable-for-strings-p (char)
  (or (char= char #\Tab)
      (and (not (invisible-char-p char)) (graphic-char-p char))))

(defconstant +strings-context-octets+ 64
  "How far back STRINGS-SCAN-CONTEXT looks.")

(defstruct (strings-scan (:constructor make-strings-scan (&key (min-length 4) max-text-length emit))
                         (:copier nil) (:predicate nil))
  "An `--as strings` walk carried across successive chunks of one file. EMIT
is called with (offset text cut-offset) for each run of at least MIN-LENGTH
printable characters; a run longer than MAX-TEXT-LENGTH characters keeps only
its first MAX-TEXT-LENGTH, and CUT-OFFSET is then the byte offset where the
kept text stops (else NIL). EMIT returning :STOP ends the walk.
OCTETS, OCTETS-START and OCTETS-BASE are the arguments of the current
SCAN-STRINGS-CHUNK call, BEFORE holds the last octets consumed before them, and
LEAD those before a run that began in an earlier chunk."
  (min-length 4 :read-only t)
  (max-text-length nil :read-only t)
  (emit nil :type function :read-only t)
  (run-start nil)
  (run (make-string-output-stream) :read-only t)
  (run-length 0)
  (cut-offset nil)
  (octets nil)
  (octets-start 0)
  (octets-base 0)
  (before (make-array 0 :element-type '(unsigned-byte 8)) :type octet-vector)
  (lead nil))

(defun %octets-before (scan at)
  "Up to +STRINGS-CONTEXT-OCTETS+ octets before index AT of the current octets of SCAN."
  (let* ((from (max (strings-scan-octets-start scan) (- at +strings-context-octets+)))
         (before (strings-scan-before scan))
         (missing (- +strings-context-octets+ (- at from))))
    (concatenate 'octet-vector
                 (subseq before (max 0 (- (length before) missing)))
                 (subseq (strings-scan-octets scan) from at))))

(defun %run-lead (scan)
  "The octets before the open run of SCAN."
  (or (strings-scan-lead scan)
      (%octets-before scan (- (strings-scan-run-start scan) (strings-scan-octets-base scan)))))

(defun strings-scan-context (scan)
  "The text right before the run EMIT is being called for, decoded as UTF-8 from
up to +STRINGS-CONTEXT-OCTETS+ octets. It starts after the last control
character among them, since a NUL or a line break separates strings, and not
inside a character."
  (let* ((lead (%run-lead scan))
         (control (position-if (lambda (octet) (or (< octet #x20) (= octet #x7F))) lead :from-end t))
         (start (cond (control (1+ control))
                      ((< (length lead) +strings-context-octets+) 0)
                      (t (or (position-if-not (lambda (octet) (<= #x80 octet #xBF)) lead :end 3) 3)))))
    (values (decode-utf8 lead :start start))))

(defun scan-strings-chunk (scan octets base &key (start 0) end final)
  "Continue SCAN over OCTETS[START,END), OCTETS[0] being byte BASE of the
file. Returns the index of the first byte not consumed: END when FINAL, which
also ends the last run; otherwise up to three trailing bytes that may begin a
character the next chunk completes are left for the caller to pass again at
the head of the next chunk. Returns NIL once EMIT has returned :STOP."
  (declare (type octet-vector octets))
  (let* ((end (or end (length octets)))
         (limit (if final end (max start (- end 3))))
         (index start)
         (max-text-length (strings-scan-max-text-length scan)))
    (setf (strings-scan-octets scan) octets
          (strings-scan-octets-start scan) start
          (strings-scan-octets-base scan) base)
    (flet ((flush ()
             (let ((text (get-output-stream-string (strings-scan-run scan)))
                   (run-start (strings-scan-run-start scan)))
               (when (and run-start (>= (strings-scan-run-length scan) (strings-scan-min-length scan)))
                 (when (eq (funcall (strings-scan-emit scan) run-start text (strings-scan-cut-offset scan)) :stop)
                   (return-from scan-strings-chunk nil))))
             (setf (strings-scan-run-start scan) nil
                   (strings-scan-run-length scan) 0
                   (strings-scan-lead scan) nil
                   (strings-scan-cut-offset scan) nil)))
      (loop while (< index limit)
            do (multiple-value-bind (char length) (%utf8-sequence octets index end)
                 (if (and char (%printable-for-strings-p char))
                     (progn (unless (strings-scan-run-start scan)
                              (setf (strings-scan-run-start scan) (+ base index)))
                            (cond ((or (null max-text-length) (< (strings-scan-run-length scan) max-text-length))
                                   (write-char char (strings-scan-run scan)))
                                  ((null (strings-scan-cut-offset scan))
                                   (setf (strings-scan-cut-offset scan) (+ base index))))
                            (incf (strings-scan-run-length scan))
                            (incf index length))
                     (progn (flush) (incf index)))))
      (when final (flush))
      (setf (strings-scan-lead scan) (and (strings-scan-run-start scan) (%run-lead scan))
            (strings-scan-before scan) (%octets-before scan index)
            (strings-scan-octets scan) nil)
      index)))

(defun extract-strings (octets &key (min-length 4) (start 0) end emit)
  "Call EMIT (offset text) for each run of at least MIN-LENGTH printable
characters (ASCII or well-formed UTF-8) in OCTETS[START,END), the `strings`
replacement. EMIT returning :STOP ends the walk."
  (declare (type octet-vector octets) (type function emit))
  (scan-strings-chunk (make-strings-scan :min-length min-length
                                         :emit (lambda (offset text cut-offset)
                                                 (declare (ignore cut-offset))
                                                 (funcall emit offset text)))
                      octets 0 :start start :end end :final t)
  nil)
