;;;;
;;;; `jobs logs`: the caller holds the read position (a
;;;; server-side cursor loses data across agents and context resets), so
;;;; every slice reports `next_offset`, the byte position the next `--from`
;;;; should start at.
(in-package #:aitools.process.domain)

(defstruct (log-slice (:copier nil))
  (lines nil :type list :read-only t)
  (next-offset 0 :type (integer 0) :read-only t)
  (truncated nil :type boolean :read-only t)
  (redactions 0 :type (integer 0) :read-only t))

(defun %line-spans (octets final-p skip-first-partial-p &key (start 0) (end (length octets)))
  "(VALUES SPANS CONSUMED). SPANS lists (START END NEXT) per line: bytes
[START,END) without the LF, NEXT the index after it, for the lines of OCTETS
between the arguments START and END. A trailing line with
no LF is only a line when FINAL-P (the writer has stopped); otherwise it may
still grow and is left for the next read. CONSUMED is the NEXT of the last
span, or where the skipped prefix ended."
  (let ((length end) (spans '()))
    (when skip-first-partial-p
      (let ((newline (position 10 octets :start start :end length)))
        (setf start (if newline (1+ newline) length))))
    (let ((consumed start))
      (loop while (< start length)
            do (let ((newline (position 10 octets :start start :end length)))
                 (cond (newline
                        (push (list start newline (1+ newline)) spans)
                        (setf start (1+ newline) consumed start))
                       (final-p
                        (push (list start length length) spans)
                        (setf start length consumed length))
                       (t (return)))))
      (values (nreverse spans) consumed))))

(defun %pem-masked-spans (octets context spans strip-p boundaries)
  "(VALUES LINES LINE-BLOCKS): the text of the lines SPANS of OCTETS with PEM
private keys masked, given the CONTEXT bytes before the first of them. When
CONTEXT ends inside a line that is part of a key, all of that line is masked."
  (let* ((line-start (if (plusp context)
                         (1+ (or (position 10 octets :end context :from-end t) -1))
                         0))
         (before (%line-spans octets t nil :end line-start)))
    (flet ((line-text (start end)
             (%reported-line (decode-output-octets octets :start start :end end) strip-p boundaries)))
      (multiple-value-bind (masked line-blocks)
          (aitools.protocol.domain:redact-pem-lines
           (append (loop for (start end) in before collect (line-text start end))
                   (loop for (start end) in spans
                         collect (line-text (if (= start context) line-start start) end))))
        (let ((lines (nthcdr (length before) masked))
              (line-blocks (nthcdr (length before) line-blocks)))
          (values (if (and spans (< line-start context) (= (first (first spans)) context))
                      (cons (if (first line-blocks)
                                aitools.protocol.domain:+redacted-secret+
                                (line-text context (second (first spans))))
                            (rest lines))
                      lines)
                  line-blocks))))))

(defun slice-log (octets base-offset &key (context 0) count from-p final-p strip-p pattern
                                          omitted-before-p more-after-p)
  "Slice OCTETS, the log bytes starting at file offset BASE-OFFSET, into at
most COUNT reported lines. The first CONTEXT bytes of OCTETS come before
BASE-OFFSET and only tell whether the lines belong to a PEM private key. Without FROM-P (tail mode) the last COUNT lines
are kept; with FROM-P (paging forward from `--from`) the first COUNT, and
NEXT-OFFSET stops right after the last one kept so no line is skipped.
PATTERN, when given, keeps only matching lines (after normalization and
redaction). OMITTED-BEFORE-P says the caller skipped earlier bytes, and
MORE-AFTER-P that it did not read to the end of the file; either marks the
slice truncated. OMITTED-BEFORE-P also drops the first, partial line."
  (multiple-value-bind (spans consumed) (%line-spans octets final-p omitted-before-p :start context)
    (let ((kept '()) (boundaries (make-hash-table :test #'eq)))
      ;; Each kept entry is (TEXT NEXT REDACTION-COUNT PEM-BLOCKS).
      (multiple-value-bind (lines line-blocks)
          (%pem-masked-spans octets context spans strip-p boundaries)
        (loop for (nil nil next) in spans
              for line in lines
              for blocks in line-blocks
              do (multiple-value-bind (text redaction-count) (%redact-reported-line line boundaries)
                   (when (or (null pattern) (line-pattern-matches-p pattern text))
                     (push (list text next redaction-count blocks) kept)))))
      (setf kept (nreverse kept))
      (let* ((excess (> (length kept) count))
             (selected (cond ((not excess) kept)
                             (from-p (subseq kept 0 count))
                             (t (last kept count)))))
        (make-log-slice :lines (mapcar #'first selected)
                        :next-offset (+ (- base-offset context)
                                        (if (and from-p excess) (second (car (last selected))) consumed))
                        :truncated (or excess omitted-before-p more-after-p)
                        :redactions (+ (reduce #'+ selected :key #'third)
                                       (aitools.protocol.domain:count-pem-blocks
                                        (mapcar #'fourth selected))))))))

(defun make-log-line-filter ()
  "Return a filter for complete UTF-8 log lines and end-of-log (NIL octets)."
  (let ((pem (aitools.protocol.domain:make-pem-line-filter))
        (removed (make-hash-table :test #'eq :weakness :key)))
    (lambda (octets start end emit)
      (funcall pem (when octets (%reported-line
                                 (decode-output-octets octets :start start :end end)
                                 t removed))
               (lambda (line blocks)
                 (multiple-value-bind (text count) (%redact-reported-line line removed)
                   (funcall emit text (+ count (length blocks)))))))))
