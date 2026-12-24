;;;; The PEM rules of origin/main 6ef09dd5e8e4, copied so that the property
;;;; tests compare against code that shares nothing with what they test.
(in-package #:aitools.protocol.test)

(defun %main-find-pem-private-key-marker (kind text start end)
  "(VALUES MARKER-START MARKER-END) of the first `-----KIND <label>PRIVATE
KEY-----` (or OpenPGP's `-----KIND PGP PRIVATE KEY BLOCK-----`) in
TEXT[START,END), KIND being \"BEGIN\" or \"END\", or NIL."
  (let ((opener (concatenate 'string "-----" kind " "))
        (from start))
    (loop
      (let ((found (search opener text :start2 from :end2 end)))
        (unless found (return nil))
        (let* ((label-start (+ found (length opener)))
               (close (search "-----" text :start2 label-start :end2 end)))
          (flet ((label-ends-with-p (suffix)
                   (and (>= (- close label-start) (length suffix))
                        (string= suffix text :start2 (- close (length suffix)) :end2 close))))
            (when (and close (or (label-ends-with-p "PRIVATE KEY") (label-ends-with-p "PRIVATE KEY BLOCK")))
              (return (values found (+ close 5)))))
          (setf from (1+ found)))))))

(defun %main-pem-body-line-p (text start end)
  (flet ((blank-p (char) (member char '(#\Space #\Tab #\Return))))
    (let ((first (position-if-not #'blank-p text :start start :end end))
          (last (position-if-not #'blank-p text :start start :end end :from-end t)))
      (and first
           (loop for index from first to last
                 always (let ((char (char text index)))
                          (or (char<= #\A char #\Z) (char<= #\a char #\z) (char<= #\0 char #\9)
                              (find char "+/="))))))))

(defun %main-pem-header-line-p (text start end)
  "True for an RFC 1421 header such as `Proc-Type: 4,ENCRYPTED`."
  (let ((colon (position #\: text :start start :end end)))
    (and colon (> colon start)
         (loop for index from start below colon
               always (let ((char (char text index))) (or (alphanumericp char) (char= char #\-)))))))

(defun %main-pem-private-key-spans (texts)
  "(VALUES SPANS BLOCKS). SPANS holds, for each string of the vector TEXTS,
the (START . END) line spans that belong to a PEM private key. A BEGIN line
opens a block that runs to its END line, or to the end of TEXTS when the END
line is not in the output; inside it, base64 and header lines are masked and
other lines (a path between two search blocks) are kept. An END line with no
BEGIN before it takes the base64 lines immediately preceding it. BLOCKS
counts each block once however many strings it spans."
  (let ((spans (make-array (length texts) :initial-element '()))
        (blocks 0)
        (open nil)
        (pending '()))
    (labels ((mask (index start end)
             (push (cons start end) (aref spans index)))
           (visit-line (index text start end)
             (let ((dashes (search "-----" text :start2 start :end2 end)))
               (multiple-value-bind (begin-start begin-end)
                   (and dashes (%main-find-pem-private-key-marker "BEGIN" text dashes end))
                 (cond
                   (begin-start
                    (incf blocks)
                    (setf pending '()
                          open (not (%main-find-pem-private-key-marker "END" text begin-end end)))
                    (mask index begin-start end))
                   (open
                    (cond ((and dashes (%main-find-pem-private-key-marker "END" text dashes end))
                           (mask index start end)
                           (setf open nil))
                          ((or (%main-pem-body-line-p text start end) (%main-pem-header-line-p text start end))
                           (mask index start end))))
                   ((and dashes (%main-find-pem-private-key-marker "END" text dashes end))
                    (incf blocks)
                    (dolist (line pending) (apply #'mask line))
                    (setf pending '())
                    (mask index start end))
                   ((%main-pem-body-line-p text start end) (push (list index start end) pending))
                   (t (setf pending '())))))))
      (loop for text across texts
            for index from 0
            do (loop with start = 0
                     for newline = (position #\Newline text :start start)
                     do (visit-line index text start (or newline (length text)))
                     while newline
                     do (setf start (1+ newline)))))
    (values spans blocks)))
