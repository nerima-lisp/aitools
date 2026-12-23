;;;; Redaction matches known secret formats, not strings selected by entropy.
;;;; Entropy matching can mask a git SHA or UUID. These matchers use literal
;;;; prefixes or named keys.
(in-package #:aitools.protocol.domain)

;; DEFPARAMETER, not DEFCONSTANT: a string literal is not EQL-comparable, and
;; DEFCONSTANT of a non-EQL value signals on every recompile that finds the
;; symbol already bound to an EQUAL-but-not-EQL string.
(defparameter +redacted-secret+ "[REDACTED_SECRET]")

(declaim (inline %token-char-p %boundary-before-p))

(defun %token-char-p (char)
  (or (alphanumericp char) (find char "_-./+=")))

(defun %boundary-before-p (text index)
  "True when INDEX is the string start or not preceded by an alphanumeric
character -- the guard that keeps a short prefix like `sk-` from matching
inside an ordinary word such as \"desk-lamp\" or \"task-1\"."
  (or (zerop index) (not (alphanumericp (char text (1- index))))))

(defun %scan-token-run-end (text start)
  (let ((end start))
    (loop while (and (< end (length text)) (%token-char-p (char text end)))
          do (incf end))
    end))

(defun %aws-key-body-char-p (char)
  (or (char<= #\A char #\Z) (char<= #\0 char #\9)))

(defun %word-boundary-match-p (text start length)
  (and (or (zerop start) (not (alphanumericp (char text (1- start)))))
       (let ((end (+ start length)))
         (or (= end (length text)) (not (alphanumericp (char text end)))))))

(defun %string-at-p (needle text start test)
  "True when TEXT[START, START+|NEEDLE|) lies inside TEXT and matches NEEDLE
character by character under TEST."
  (declare (type string needle) (type simple-string text) (type fixnum start)
           (type function test))
  (let ((len (length needle)) (n (length text)))
    (declare (type fixnum len n))
    (and (<= (+ start len) n)
         (loop for k fixnum below len
               always (funcall test (char needle k) (schar text (+ start k)))))))

(defun %collect-token-spans (text spans)
  "Collect spans for literal/Slack prefixes, AWS access-key IDs, Bearer tokens,
and values assigned to configured secret keys. TEXT must be a simple string;
return the extended SPANS list."
  (declare (type simple-string text))
  (let* ((defaultp (%redaction-default-patterns-p))
       (n (length text))
       (literals (if defaultp (first *redaction-defaults*) (append aitools.data:*redaction-literal-prefixes* aitools.data:*redaction-slack-prefixes* aitools.data:*redaction-extra-prefixes*)))
       (aws-prefixes (if defaultp (second *redaction-defaults*) aitools.data:*redaction-aws-key-prefixes*))
       (key-names (if defaultp (third *redaction-defaults*) (append aitools.data:*redaction-secret-key-names* aitools.data:*redaction-extra-key-names*)))
       (aws-body aitools.data:*redaction-aws-key-body-length*)
       (table (if defaultp (fourth *redaction-defaults*)
                  (%redaction-candidate-table literals aws-prefixes key-names))))
  (declare (type fixnum n aws-body) (type (simple-array (unsigned-byte 8) (128)) table))
    (labels ((try-literal (j)
               (dolist (prefix literals)
                 (when (and (plusp (length prefix))
                            (%string-at-p prefix text j #'char=)
                            (%boundary-before-p text j))
                   (let* ((body (+ j (length prefix)))
                          (end (%scan-token-run-end text body)))
                     (when (> end body) (push (cons j end) spans))))))
             (try-aws (j)
               (dolist (prefix aws-prefixes)
                 (when (and (plusp (length prefix))
                            (%string-at-p prefix text j #'char=)
                            (%boundary-before-p text j))
                   (let* ((body-start (+ j (length prefix)))
                          (end (+ body-start aws-body)))
                     (declare (type fixnum body-start end))
                     (when (and (<= end n)
                                (loop for k fixnum from body-start below end
                                      always (%aws-key-body-char-p (schar text k)))
                                (or (= end n) (not (alphanumericp (schar text end)))))
                       (push (cons j end) spans))))))
             (try-bearer (j)
               (when (and (%string-at-p "Bearer " text j #'char-equal)
                          (%boundary-before-p text j))
                 (let* ((token-start (+ j 7))
                        (end (%scan-token-run-end text token-start)))
                   (when (> end token-start) (push (cons token-start end) spans)))))
             (try-assignment (j c)
               (dolist (key-name key-names)
                 (when (and (plusp (length key-name))
                            (char-equal (char key-name 0) c)
                            (%string-at-p key-name text j #'char-equal)
                            (%word-boundary-match-p text j (length key-name)))
                   (let ((index (+ j (length key-name))))
                     ;; Skip whitespace/quotes, require `=` or `:`, skip spaces/tabs.
                     (loop while (and (< index n) (or (char= (schar text index) #\\) (member (schar text index) '(#\Space #\Tab #\" #\'))))
                           do (incf index))
                     (when (and (< index n) (find (schar text index) "=:"))
                       (incf index)
                       (loop while (and (< index n) (or (char= (schar text index) #\\) (member (schar text index) '(#\Space #\Tab))))
                             do (incf index))
                       (multiple-value-bind (value-start value-end) (%assignment-value-bounds text index)
                         (when (> value-end value-start)
                           (push (cons value-start value-end) spans)))))))))
      (loop with i fixnum = 0
            while (< i n)
            do (let* ((c (schar text i))
                      (kind (if (< (char-code c) 128) (aref table (char-code c)) (%redaction-nonascii-kind c literals aws-prefixes key-names))))
                 (when (logtest +literal-candidate+ kind) (try-literal i))
                 (when (logtest +aws-candidate+ kind) (try-aws i))
                 (when (logtest +bearer-candidate+ kind) (try-bearer i))
                 (when (logtest +assignment-candidate+ kind) (try-assignment i c))
                 (incf i))))
    spans))

(defun %assignment-value-bounds (text index)
  "Return the value bounds at INDEX. Quoted values end at the first matching
quote or newline; backslash escapes are not interpreted, except the quotes of
JSON inside a string and those inside a word SHELL-QUOTE wrapped. Unquoted
values end at whitespace or the end of line."
  (let ((char (and (< index (length text)) (char text index))))
    (flet ((end-from (start stops)
             (or (position-if (lambda (char) (member char stops)) text :start start)
                 (length text))))
      (cond ((and (eql char #\") (> index 0) (char= (char text (1- index)) #\\))
             (%escaped-value-bounds text index))
            ((%string-at-p "'\\''" text index #'char=)
             (let* ((start (+ index 4))
                    (line-end (end-from start '(#\Newline))))
               (values start (or (search "'\\''" text :start2 start :end2 line-end) line-end))))
            ((find char "\"'")
             (values (1+ index) (end-from (1+ index) (list char #\Newline))))
            (t (values index (end-from index '(#\Space #\Tab #\Return #\Newline))))))))

(defun %marker-at-p (text start end)
  "True when TEXT[START,END) is the redaction marker from an earlier call, alone
or with the quote that closes the word SHELL-QUOTE wrapped it in."
  (let ((marker-end (+ start (length +redacted-secret+))))
    (and (or (= end marker-end)
             (and (= end (1+ marker-end)) (char= (char text marker-end) #\')))
         (string= +redacted-secret+ text :start2 start :end2 marker-end))))

(defun %merge-spans (spans)
  "Sort SPANS by start and merge any that touch or overlap, so a value that
happens to satisfy two matchers (e.g. a `sk-...` token assigned to
`api_key`) counts and masks as one redaction."
  (let ((sorted (sort (copy-list spans) #'< :key #'car)) merged)
    (dolist (span sorted (nreverse merged))
      (let ((top (first merged)))
        (if (and top (<= (car span) (cdr top)))
            (setf (cdr top) (max (cdr top) (cdr span)))
            (push (cons (car span) (cdr span)) merged))))))

(defun %replace-spans (text spans)
  (with-output-to-string (out)
    (let ((cursor 0))
      (dolist (span spans)
        (write-string text out :start cursor :end (car span))
        (write-string +redacted-secret+ out)
        (setf cursor (cdr span)))
      (write-string text out :start cursor))))

(defun %redact-patterns (text)
  ;; Coerce once so the token scan can use SCHAR.
  (let* ((simple (coerce text 'simple-string))
         (spans (%merge-spans
                 ;; A mask from an earlier pass is not a second secret.
                 (remove-if (lambda (span) (%marker-at-p simple (car span) (cdr span)))
                            (%extra-token-spans simple (%collect-token-spans simple nil))))))
    (if (null spans)
        (values text 0)
        (values (%replace-spans simple spans) (length spans)))))

(defun %find-pem-private-key-marker (kind text start end)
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

(defun %quote-closes-json-string-p (text index)
  "True when the double quote at INDEX is followed by what can follow a JSON
string: the next member or element, or the end of the enclosing object or
array. A URL password may hold a quote, even before `,` or `}`, so the
character after the quote alone does not decide."
  (labels ((next (from)
             (position-if-not (lambda (char) (member char '(#\Space #\Tab #\Return #\Newline))) text :start from))
           (value-start-p (from)
             (and from
                  (or (find (char text from) "\"\\{[")
                      (let ((end (position-if-not (lambda (char) (or (alphanumericp char) (find char "+-."))) text :start from)))
                        (and end (> end from) (find (char text end) ",}]")
                             (let ((word (subseq text from end)))
                               (or (member word '("true" "false" "null") :test #'string=)
                                   (every (lambda (char) (find char "0123456789+-.eE")) word)))))))))
    (let* ((at (next (1+ index)))
           (char (and at (char text at))))
      (case char
        ((#\, #\:) (value-start-p (next (1+ at))))
        ((#\} #\])
         (let ((after (next (1+ at))))
           (or (null after) (find (char text after) ",}]"))))))))

(defun %extra-token-spans (text spans) (let ((length (length text))) (loop for pos = (search "://" text) then (search "://" text :start2 (+ pos 3)) while pos do (let* ((start (+ pos 3)) (end (or (loop for index from start below length for c = (char text index) when (or (find c "/?#") (member c (list #\Space #\Tab #\Return #\Newline)) (and (char= c #\") (%quote-closes-json-string-p text index))) return index) length)) (at (position #\@ text :start start :end end :from-end t)) (colon (and at (position #\: text :start start :end at)))) (when (and colon (< (1+ colon) at)) (push (cons (1+ colon) at) spans)))) (loop for pos = (search "Authorization: Basic " text :test (function char-equal)) then (search "Authorization: Basic " text :start2 (1+ pos) :test (function char-equal)) while pos do (let* ((start (+ pos 21)) (end (%scan-token-run-end text start))) (when (> end start) (push (cons start end) spans)))) spans))

(defun %escaped-value-bounds (text index) (let ((start (1+ index))) (values start (loop for quote = (position #\" text :start start) then (position #\" text :start (1+ quote)) while quote do (let ((slash-start (loop for i downfrom (1- quote) to start while (char= (char text i) #\\) finally (return (1+ i))))) (when (= (- quote slash-start) 1) (return slash-start))) finally (return (length text))))))
