(in-package #:aitools.protocol.domain)

;;; PEM private keys. A command that returns a file one line per string
;;; (`read`, search blocks, `run` output, diff hunks) splits a key block
;;; across strings, so these are found by one pass over every line of every
;;; string of one sequence rather than string by string. A caller passes one
;;; sequence per text (one JSON array of lines, or one string): block state
;;; must not run on into an unrelated field or another file's lines.

;;; The state between two lines. AFTER is the STATE of %PEM-BODY-LINE-P.
;;; PENDING holds the masks an END line without a BEGIN line will take, and
;;; EVIDENCE is true when one of those lines is unlikely to be an identifier.
(defstruct (%pem-closed (:copier nil) (:predicate nil))
  (after nil :type (member nil :short :candidate :anchored) :read-only t)
  (pending nil :type list :read-only t)
  (first-pending nil :type (or null (integer 0 *)) :read-only t)
  (evidence nil :type boolean :read-only t))

(defstruct (%pem-open (:copier nil) (:predicate nil))
  (after nil :type (member nil :short :candidate :anchored) :read-only t))

;;; A step consumes TEXT[START,END) of string INDEX up to the first marker or
;;; the end of the line, and returns (VALUES STATE POSITION MASKS NEW-BLOCK).
;;; POSITION is past START unless the line is empty. MASKS holds
;;; (INDEX START END HEADER) lists.

(defun %pem-closed-step (state index text start end)
  (multiple-value-bind (begin-start begin-end) (%find-pem-private-key-marker "BEGIN" text start end)
    (multiple-value-bind (end-start end-end) (%find-pem-private-key-marker "END" text start end)
      (cond ((and begin-start (or (null end-start) (< begin-start end-start)))
             (let* ((close (nth-value 1 (%find-pem-private-key-marker "END" text begin-end end)))
                    (stop (or close end)))
               (values (if close (make-%pem-closed) (make-%pem-open))
                       stop (list (list index begin-start stop nil)) t)))
            (end-start
             (values (make-%pem-closed) end-end
                     (cons (list index start end-end nil)
                           (and (%pem-closed-evidence state) (%pem-closed-pending state)))
                     t))
            (t (values (%pem-closed-line state index text start end) end '() nil))))))

(defun %pem-closed-line (state index text start end)
  "The state after a line without a marker, outside a block."
  (multiple-value-bind (kind after evidence)
      (%pem-line-kind text start end :after (%pem-closed-after state))
    (ecase kind
      ((:plain :decorated)
       (make-%pem-closed :after after
                         :pending (cons (list index start end nil) (%pem-closed-pending state))
                         :first-pending (or (%pem-closed-first-pending state) index)
                         :evidence (or evidence (%pem-closed-evidence state))))
      (:held (if (%pem-closed-after state) state (make-%pem-closed)))
      ((:header :blank :other) (make-%pem-closed)))))

(defun %pem-open-step (state index text start end)
  (let ((begin (%find-pem-private-key-marker "BEGIN" text start end))
        (end-end (nth-value 1 (%find-pem-private-key-marker "END" text start end))))
    (cond (end-end
           (values (make-%pem-closed) end-end (list (list index start end-end nil))
                   (and begin (< begin end-end))))
          (begin
           (multiple-value-bind (body-p after)
               (%pem-body-line-p text start end :open t :after-body (%pem-open-after state))
             (values (make-%pem-open :after after) end
                     (list (list index
                                 (if (or body-p (%pem-header-line-p text start end)) start begin)
                                 end nil))
                     t)))
          ((= start end) (values state end '() nil))
          (t (multiple-value-bind (next header-or-body) (%pem-open-line state text start end)
               (values next end
                       (and header-or-body (list (list index start end (eq header-or-body :header))))
                       nil))))))

(defun %pem-open-line (state text start end)
  "(VALUES STATE MASK) after a line without a marker, inside a block. MASK is
:KEY, :HEADER or NIL."
  (multiple-value-bind (kind after)
      (%pem-line-kind text start end :open t :after (%pem-open-after state))
    (ecase kind
      ((:plain :decorated) (values (make-%pem-open :after after) :key))
      (:held (values state (and (%pem-header-line-p text start end) :header)))
      (:header (values (make-%pem-open) :header))
      ((:blank :other) (values (make-%pem-open) nil)))))

(defun %pem-step (state index text start end)
  (etypecase state
    (%pem-closed (%pem-closed-step state index text start end))
    (%pem-open (%pem-open-step state index text start end))))

(defun %scan-pem-line (state index text start end new-block add-mask)
  (loop with position = start
        do (multiple-value-bind (next stop masks opens-block)
               (%pem-step state index text position end)
             (when opens-block (funcall new-block))
             (dolist (mask masks) (apply add-mask mask))
             (setf state next position stop))
        while (< position end))
  state)

(defun %pem-private-key-spans (texts)
  "(VALUES SPANS BLOCKS LINE-BLOCKS KEY-TEXTS). SPANS holds, for each string of
the vector TEXTS, the (START . END) line spans that belong to a PEM private key,
and LINE-BLOCKS the numbers (1 to BLOCKS) of the blocks they are part of.
KEY-TEXTS is true for a string unless only header lines are masked in it. A
BEGIN line opens a block that runs to its END line, or to the end of TEXTS when
the END line is not in the output; inside it, base64 and header lines are masked
and other lines (a path between two search blocks) are kept. An END line with no
BEGIN before it takes the base64 lines immediately preceding it, unless all of
them are under 16 characters without `+`, `/` or `=`. BLOCKS counts each block
once however many strings it spans."
  (let ((spans (make-array (length texts) :initial-element '()))
        (line-blocks (make-array (length texts) :initial-element '()))
        (key-texts (make-array (length texts) :initial-element nil))
        (blocks 0)
        (state (make-%pem-closed)))
    (flet ((scan-line (index text start end)
             (setf state
                   (%scan-pem-line state index text start end
                                   (lambda () (incf blocks))
                                   (lambda (line from to header)
                                     (push (cons from to) (aref spans line))
                                     (pushnew blocks (aref line-blocks line))
                                     (unless header (setf (aref key-texts line) t)))))))
      (when (some (lambda (text) (search "-----" text)) texts)
        (loop for text across texts
              for index from 0
              do (loop with start = 0
                       for newline = (position #\Newline text :start start)
                       do (scan-line index text start (or newline (length text)))
                       while newline
                       do (setf start (1+ newline))))))
    (values spans blocks line-blocks key-texts)))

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
