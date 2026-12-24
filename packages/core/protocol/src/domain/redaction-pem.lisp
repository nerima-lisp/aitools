(in-package #:aitools.protocol.domain)

;;; PEM private keys. A command that returns a file one line per string
;;; (`read`, search blocks, `run` output, diff hunks) splits a key block
;;; across strings, so these are found by one pass over every line of every
;;; string of one sequence rather than string by string. A caller passes one
;;; sequence per text (one JSON array of lines, or one string): block state
;;; must not run on into an unrelated field or another file's lines.

(defun %pem-blank-p (char)
  (member char '(#\Space #\Tab #\Return)))

(defun %pem-quoted-parts (text start end)
  "The (FIRST . LAST) bounds of each quoted literal of the line TEXT[START,END)."
  (loop with from = start
        for quote = (position-if (lambda (char) (find char "\"'`")) text :start from :end end)
        while quote
        collect (let ((close (or (position (char text quote) text :start (1+ quote) :end end) end)))
                  (setf from (min end (1+ close)))
                  (cons (1+ quote) close))))

(defun %pem-line-parts (text start end)
  "(VALUES PARTS DECORATED PLUS-LINE). PARTS holds the (FIRST . LAST) bounds of
what can be key text in the line TEXT[START,END): its quoted literals, as in a
key embedded in source code, or else the line without indentation and one diff
sign. DECORATED is :QUOTED, the sign left out, or NIL. PLUS-LINE holds the
bounds with the sign kept when a `+` has text right after it, or nothing at all:
base64 can start with `+`."
  (flet ((skip-blanks (from)
           (or (position-if-not #'%pem-blank-p text :start from :end end) end)))
    (let ((quoted (%pem-quoted-parts text start end))
          (first (skip-blanks start)))
      (if quoted
          (values quoted :quoted nil)
          (let* ((sign (and (< first end) (find (char text first) "+-")))
                 (rest (if sign (skip-blanks (1+ first)) first))
                 (last (position-if-not #'%pem-blank-p text :start rest :end end :from-end t))
                 (stop (if last (1+ last) rest)))
            (values (list (cons rest stop))
                    sign
                    (and (eql sign #\+)
                         (or (null last) (= rest (1+ first)))
                         (cons first (if last stop (1+ first))))))))))

(defun %pem-escape-p (text index last)
  "True for an escaped line break or a line continuation at INDEX."
  (and (char= (char text index) #\\)
       (or (= (1+ index) last) (find (char text (1+ index)) "nr\\"))))

(defun %pem-body-length (text start end)
  "The count of base64 characters in TEXT[START,END), or 0 when that holds
anything else."
  (loop with count = 0
        with index = start
        while (< index end)
        do (let ((char (char text index)))
             (cond ((or (char<= #\A char #\Z) (char<= #\a char #\z) (char<= #\0 char #\9)
                        (find char "+/="))
                    (incf count)
                    (incf index))
                   ((%pem-escape-p text index end) (incf index 2))
                   (t (return 0))))
        finally (return count)))

(defun %pem-words-p (text start end)
  "True when TEXT[START,END) reads as names joined by slashes, such as
`application/json` or `components/UserMenu`. About 1 in 3,000 random base64
strings of 16 characters does, and practically none as long as a full body
line."
  (flet ((lower-at-p (index)
           (and (< index end) (char<= #\a (char text index) #\z))))
    (and (< (- end start) 64)
         (loop with capitals = (find-if #'upper-case-p text :start start :end end)
               for index from start below end
               for char = (char text index)
               always (or (lower-at-p index)
                          (char= char #\/)
                          (and (digit-char-p char) (not capitals))
                          (and (upper-case-p char) (lower-at-p (+ index 1)) (lower-at-p (+ index 2))))))))

(defun %pem-quoted-literal-p (text start end)
  "True when a quoted literal of the line TEXT[START,END) holds only base64 text."
  (loop for (first . last) in (%pem-quoted-parts text start end)
          thereis (plusp (%pem-body-length text first last))))

(defun %pem-body-line-p (text start end &key open after-body)
  "(VALUES BODY-P STATE). BODY-P is true when the line TEXT[START,END) can be a
body line of a key. After any body line, an unquoted line of base64 text can, and
so can an undecorated line of an OPEN block; a `+` may belong to the key there.
Elsewhere it takes 16 characters, and a signed line must not read as words.

Only quoted literals are held back further, as they may be ordinary source code
after a marker constant: unless the line before is :ANCHORED they must not read
as words. AFTER-BODY is the STATE of the line before. STATE is :ANCHORED after an
undecorated line of 16 characters, any line of 40, or two lines of 16 in a row.
Else it is :CANDIDATE for a line of 16 to 39 characters and :SHORT for a shorter
one. It is NIL where the key ends; a quoted literal held back as words does not
end it, so STATE stays AFTER-BODY."
  (multiple-value-bind (parts decorated plus-line) (%pem-line-parts text start end)
    (let* ((anchored (eq after-body :anchored))
           (length (loop for (first . last) in parts
                         for length = (%pem-body-length text first last)
                         when (and (>= length (if (or after-body (and open (not decorated))) 1 16))
                                   (or (if (eq decorated :quoted)
                                           anchored
                                           (or after-body (not decorated)))
                                       (not (%pem-words-p text first last))))
                           maximize length))
           (body-p (or (plusp length)
                       (and plus-line
                            (>= (%pem-body-length text (car plus-line) (cdr plus-line))
                                (if (or open after-body) 1 16))))))
      (values body-p
              (cond ((not body-p)
                     (and (%pem-quoted-literal-p text start end) after-body))
                    ((or anchored (>= length 40)) :anchored)
                    ((< length 16) :short)
                    ((or (not decorated) (eq after-body :candidate)) :anchored)
                    (t :candidate))))))

(defun pem-body-line-p (line)
  "True when LINE alone, outside any key block, can be a body line of a key."
  (%pem-body-line-p line 0 (length line)))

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
        (after-body nil)
        (pending '()))
    (labels ((mask (index start end)
             (push (cons start end) (aref spans index))
             (pushnew blocks (aref line-blocks index)))
           (visit-open (index text start end)
             "Mask inside a block; return where to go on."
             (let ((end-end (nth-value 1 (%find-pem-private-key-marker "END" text start end))))
               (cond (end-end (mask index start end-end)
                              (setf open nil after-body nil))
                     (t (multiple-value-bind (body-p state)
                            (%pem-body-line-p text start end :open t :after-body after-body)
                          (setf after-body state)
                          (when (or body-p (%pem-header-line-p text start end))
                            (mask index start end)))))
               (or end-end end)))
           (visit-begin (index text start marker-end end)
             (let ((close-end (nth-value 1 (%find-pem-private-key-marker "END" text marker-end end))))
               (incf blocks)
               (mask index start (or close-end end))
               (setf pending '() open (not close-end) after-body nil)
               (or close-end end)))
           (visit-closed (index text start end)
             "Mask from a marker, or note a line that a later END can close;
return where to go on."
             (multiple-value-bind (begin-start begin-end) (%find-pem-private-key-marker "BEGIN" text start end)
               (multiple-value-bind (end-start end-end) (%find-pem-private-key-marker "END" text start end)
                 (cond ((and begin-start (or (null end-start) (< begin-start end-start)))
                        (visit-begin index text begin-start begin-end end))
                       (end-start
                        (incf blocks)
                        (dolist (line pending) (apply #'mask line))
                        (mask index start end-end)
                        (setf pending '() after-body nil)
                        end-end)
                       (t (multiple-value-bind (body-p state)
                              (%pem-body-line-p text start end :after-body after-body)
                            (cond (body-p (push (list index start end) pending))
                                  ((not state) (setf pending '())))
                            (setf after-body state))
                          end)))))
           (visit-line (index text start end)
             (when (and (= start end) (not open)) (setf pending '() after-body nil))
             (loop with position = start
                   while (< position end)
                   do (setf position (if open
                                         (visit-open index text position end)
                                         (visit-closed index text position end))))))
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
