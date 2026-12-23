(in-package #:aitools.protocol.domain)

;;; PEM private keys. A command that returns a file one line per string
;;; (`read`, search blocks, `run` output, diff hunks) splits a key block
;;; across strings, so these are found by one pass over every line of every
;;; string of one sequence rather than string by string. A caller passes one
;;; sequence per text (one JSON array of lines, or one string): block state
;;; must not run on into an unrelated field or another file's lines.

(defun %pem-body-line-p (text start end)
  (flet ((blank-p (char) (member char '(#\Space #\Tab #\Return))))
    (let ((first (position-if-not #'blank-p text :start start :end end))
          (last (position-if-not #'blank-p text :start start :end end :from-end t)))
      (and first
           (loop for index from first to last
                 always (let ((char (char text index)))
                          (or (char<= #\A char #\Z) (char<= #\a char #\z) (char<= #\0 char #\9)
                              (find char "+/="))))))))

(defun %pem-header-line-p (text start end)
  "True for an RFC 1421 header such as `Proc-Type: 4,ENCRYPTED`."
  (let ((colon (position #\: text :start start :end end)))
    (and colon (> colon start)
         (loop for index from start below colon
               always (let ((char (char text index))) (or (alphanumericp char) (char= char #\-)))))))

(defun %pem-private-key-spans (texts) "(VALUES SPANS BLOCKS LINE-BLOCKS). LINE-BLOCKS holds, for each string, the
numbers (1 to BLOCKS) of the blocks that mask part of it. SPANS holds, for each string of the vector TEXTS,
the (START . END) line spans that belong to a PEM private key. A BEGIN line
opens a block that runs to its END line, or to the end of TEXTS when the END
line is not in the output; inside it, base64 and header lines are masked and
other lines (a path between two search blocks) are kept. An END line with no
BEGIN before it takes the base64 lines immediately preceding it, from the
first one of 16 or more characters; shorter lines before that one may be
ordinary words and are kept. BLOCKS
counts each block once however many strings it spans."
  (unless (some (lambda (text) (search "-----" text)) texts)
    (return-from %pem-private-key-spans
      (values (make-array (length texts) :initial-element (quote ())) 0
              (make-array (length texts) :initial-element (quote ())))))
  (let ((spans (make-array (length texts) :initial-element '()))
        (line-blocks (make-array (length texts) :initial-element '()))
        (blocks 0)
        (open nil)
        (pending '()))
    (labels ((mask (index start end)
             (push (cons start end) (aref spans index))
             (pushnew blocks (aref line-blocks index)))
           (visit-line (index text start end) (when (and (= start end) (not open)) (setf pending (quote ()))) (loop with position = start while (< position end) do (let ((dashes (search "-----" text :start2 position :end2 end))) (multiple-value-bind (begin-start begin-end) (and dashes (%find-pem-private-key-marker "BEGIN" text dashes end)) (multiple-value-bind (end-start end-end) (and dashes (%find-pem-private-key-marker "END" text dashes end)) (cond (open (if end-start (progn (mask index position end-end) (setf open nil position end-end)) (progn (when (or (%pem-body-line-p text position end) (%pem-header-line-p text position end)) (mask index position end)) (setf position end)))) ((and begin-start (or (null end-start) (< begin-start end-start))) (incf blocks) (setf pending (quote ())) (multiple-value-bind (close-start close-end) (%find-pem-private-key-marker "END" text begin-end end) (mask index begin-start (or close-end end)) (setf open (not close-start) position (or close-end end)))) (end-start (incf blocks) (dolist (line pending) (apply (function mask) line)) (setf pending (quote ())) (mask index position end-end) (setf position end-end)) (t (if (and (%pem-body-line-p text position end) (or pending (>= (length (string-trim (quote (#\Space #\Tab #\Return)) (subseq text position end))) 16))) (push (list index position end) pending) (setf pending (quote ()))) (setf position end)))))))))
      (loop for text across texts
            for index from 0
            do (loop with start = 0
                     for newline = (position #\Newline text :start start)
                     do (visit-line index text start (or newline (length text)))
                     while newline
                     do (setf start (1+ newline)))))
    (values spans blocks line-blocks)))

(defun %merge-pem-spans (text spans)
  "SPANS (line spans of TEXT, any order) sorted, with lines separated only by
line breaks joined, so a block inside one string becomes one marker."
  (let ((merged '()))
    (dolist (span (sort (copy-list spans) #'< :key #'car) (nreverse merged))
      (let ((top (first merged)))
        (if (and top (loop for index from (cdr top) below (car span)
                           always (member (char text index) '(#\Newline #\Return))))
            (setf (cdr top) (cdr span))
            (push (cons (car span) (cdr span)) merged))))))

(defun pem-private-key-marker-p (text)
  "True when TEXT holds a BEGIN or END line marker of a PEM private key."
  (or (%find-pem-private-key-marker "BEGIN" text 0 (length text))
      (%find-pem-private-key-marker "END" text 0 (length text))))
