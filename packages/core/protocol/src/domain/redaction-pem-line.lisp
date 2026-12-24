;;;; What one line of a PEM private key block looks like.
(in-package #:aitools.protocol.domain)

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
  "(VALUES BODY-P STATE LENGTH). LENGTH is that of the longest accepted part or
plus line. BODY-P is true when the line TEXT[START,END) can be a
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
           (plus (let ((count (if plus-line
                                  (%pem-body-length text (car plus-line) (cdr plus-line))
                                  0)))
                   (if (>= count (if (or open after-body) 1 16)) count 0)))
           (body-p (plusp (max length plus))))
      (values body-p
              (cond ((not body-p)
                     (and (%pem-quoted-literal-p text start end) after-body))
                    ((or anchored (>= length 40)) :anchored)
                    ((< length 16) :short)
                    ((or (not decorated) (eq after-body :candidate)) :anchored)
                    (t :candidate))
              (max length plus)))))

(defun pem-body-line-p (line)
  "True when LINE alone, outside any key block, can be a body line of a key."
  (%pem-body-line-p line 0 (length line)))

(defun %pem-header-line-p (text start end)
  "True for an RFC 1421 header such as `Proc-Type: 4,ENCRYPTED`."
  (let ((colon (position #\: text :start start :end end)))
    (and colon (> colon start)
         (loop for index from start below colon
               always (let ((char (char text index))) (or (alphanumericp char) (char= char #\-)))))))

(defun %pem-plain-length (text start end)
  "The count of characters of the line TEXT[START,END) without blanks around it
when all of them are base64 ones, and the position of the first; else NIL."
  (let ((first (position-if-not #'%pem-blank-p text :start start :end end)))
    (when first
      (let ((stop (1+ (position-if-not #'%pem-blank-p text :start start :end end :from-end t))))
        (loop for index from first below stop
              always (let ((char (char text index)))
                       (or (char<= #\A char #\Z) (char<= #\a char #\z) (char<= #\0 char #\9)
                           (find char "+/=")))
              finally (return (values (- stop first) first)))))))

(defun %pem-plain-state (text first length after)
  "The STATE of %PEM-BODY-LINE-P after a plain line, never asking whether it
reads as words. A leading `+` is counted as a diff sign."
  (let* ((signed (char= (char text first) #\+))
         (length (if signed (1- length) length)))
    (cond ((or (eq after :anchored) (>= length 40)) :anchored)
          ((< length 16) :short)
          ((or (not signed) (eq after :candidate)) :anchored)
          (t :candidate))))

(defun %pem-line-kind (text start end &key open after)
  "(VALUES KIND NEXT-AFTER EVIDENCE) of the line TEXT[START,END). KIND is
:BLANK, :PLAIN (only base64 text), :DECORATED (a body line behind quotes, a diff
sign or an escape), :HELD (quoted base64 held back as words), :HEADER or :OTHER.
NEXT-AFTER is meaningful for :PLAIN and :DECORATED. EVIDENCE is true when the
line is unlikely to be an ordinary identifier."
  (when (loop for index from start below end always (%pem-blank-p (char text index)))
    (return-from %pem-line-kind :blank))
  (multiple-value-bind (length first) (%pem-plain-length text start end)
    (when length
      (return-from %pem-line-kind
        (values :plain
                (%pem-plain-state text first length after)
                (or (>= length 16)
                    (and (find-if (lambda (char) (find char "+/=")) text :start first :end (+ first length)) t))))))
  (multiple-value-bind (body-p state length) (%pem-body-line-p text start end :open open :after-body after)
    (cond (body-p (values :decorated state (>= length 16)))
          ((%pem-quoted-literal-p text start end) :held)
          ((%pem-header-line-p text start end) :header)
          (t :other))))
