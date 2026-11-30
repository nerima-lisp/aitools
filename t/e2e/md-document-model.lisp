(in-package #:aitools.e2e.test)

;;; The generated documents are modelled here rather than parsed: the source
;;; layout, ordinals, lines and section spans are what the properties expect md
;;; headings and md read to report. Every shape of t/e2e/md-fixture.md is
;;; produced: a YAML front matter with a quoted '#', ATX and Setext headings, a
;;; table and a fenced block whose text looks like a heading. A section runs to
;;; the next heading of the same or a higher level.

(defun md-model-document (levels titles bodies newline)
  "SOURCE of the modelled document and one (SECTION TITLE LEVEL LINE START END) per heading.
TITLES and BODIES hold eight entries. LEVELS holds the six ATX levels in
document order; the third and fifth headings are Setext with levels 2 and 1.
A front matter precedes the first heading; the second section's body is
followed by a table and the third's by a fenced block repeating TITLES[0], so a
parser that listed the fenced text reports a heading this model does not."
  (let ((stream (make-string-output-stream))
        (starts '())
        (heading-levels '())
        (lines '())
        (position 0)
        (line 1)
        (atx-levels (copy-list levels)))
    (labels ((put (text)
               (write-string text stream)
               (incf position (length text))
               (incf line (count #\Newline text)))
             (table ()
               ;; The separator row starts with '|', so it is no Setext underline.
               (put (format nil "| section | title |~A| --- | --- |~A| 1 | ~A |~A| 2 | ~A |~A~A"
                            newline newline (first titles) newline (second titles) newline newline)))
             (fence ()
               (put (format nil "```markdown~A# ~A~A```~A~A" newline (first titles) newline newline newline))))
      (put (format nil "---~Atitle: \"~A # ~A\"~A---~A~A"
                   newline (first titles) (second titles) newline newline newline))
      (loop for title in titles
            for body in bodies
            for index from 0
            for setext-level = (case index (2 2) (4 1))
            for level = (or setext-level (pop atx-levels))
            do (push position starts)
               (push line lines)
               (push level heading-levels)
               (put (if setext-level
                        (format nil "~A~A~A~A~A~A~A" title newline
                                (if (eql level 1) "======" "------") newline body newline newline)
                        (format nil "~A ~A~A~A~A~A" (make-string level :initial-element #\#)
                                title newline body newline newline)))
               (case index (1 (table)) (2 (fence))))
      (setf starts (nreverse starts)
            lines (nreverse lines)
            heading-levels (nreverse heading-levels))
      (let ((source (get-output-stream-string stream)))
        (values source
                (loop for start in starts
                      for line in lines
                      for index from 0
                      for level = (nth index heading-levels)
                      for end = (or (loop for later from (1+ index) below (length starts)
                                          when (<= (nth later heading-levels) level)
                                            return (nth later starts))
                                    (length source))
                      collect (list (1+ index) (nth index titles) level line start end)))))))

(defun md-alternating-titles (title-a title-b)
  "Eight titles that repeat, so every generated document has duplicate headings."
  (loop for index below 8 collect (if (evenp index) title-a title-b)))

(defun md-generated-write (levels titles bodies newline replacement-title replacement-body section)
  (multiple-value-bind (source model) (md-model-document levels titles bodies newline)
    (let ((heading (nth (1- section) model)))
      (values source heading
              (format nil "~A ~A~A~A~A~A" (make-string (third heading) :initial-element #\#)
                      replacement-title newline replacement-body newline newline)))))

(defun md-spliced-octets (source heading replacement)
  (octets (concatenate 'string (subseq source 0 (fifth heading)) replacement
                       (subseq source (sixth heading)))))

(defun md-spaces (size)
  (make-array size :element-type '(unsigned-byte 8) :initial-element 32))

;;; The files at the byte limit are written one chunk at a time and read back by
;;; range, so this image never holds a 16 MiB document or its octet vector.

(defun md-put-spaces (workspace relative size)
  (let ((chunk (make-array (* 1024 1024) :element-type '(unsigned-byte 8) :initial-element 32)))
    (with-open-file (stream (ws-path workspace relative) :direction :output
                            :element-type '(unsigned-byte 8) :if-exists :supersede)
      (loop for remaining = size then (- remaining (length chunk))
            while (plusp remaining)
            do (write-sequence chunk stream :end (min remaining (length chunk)))))))

(defun md-put-padded-section (workspace relative size section)
  "Write SIZE octets: blank space-filled lines, then a line break and SECTION.
Padding precedes SECTION so a read of it stays small, and every line is short so
the diff a write reports stays small, unlike one 16 MiB line."
  (let* ((section-octets (octets section))
         (line (octets (format nil "~{~A~}~%" (make-list 64 :initial-element #\Space))))
         (remaining (- size (1+ (length section-octets)))))
    (with-open-file (stream (ws-path workspace relative) :direction :output
                            :element-type '(unsigned-byte 8) :if-exists :supersede)
      (loop while (>= remaining (length line))
            do (write-sequence line stream)
               (decf remaining (length line)))
      (write-sequence (md-spaces remaining) stream)
      (write-sequence (octets (string #\Newline)) stream)
      (write-sequence section-octets stream))))

(defun md-file-range (workspace relative start end)
  "The octets of RELATIVE from START up to END."
  (with-open-file (stream (ws-path workspace relative) :element-type '(unsigned-byte 8))
    (file-position stream start)
    (let ((buffer (md-spaces (- end start))))
      (expect (read-sequence buffer stream) :to-be (length buffer))
      buffer)))

(defun md-expect-unchanged-spaces (workspace relative size)
  (with-open-file (stream (ws-path workspace relative) :element-type '(unsigned-byte 8))
    (expect (file-length stream) :to-be size))
  (dolist (start (list 0 (- size 8)))
    (expect (md-file-range workspace relative start (+ start 8)) :to-equalp (md-spaces 8))))
