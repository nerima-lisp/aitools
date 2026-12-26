;;;; Redaction matches known secret formats, not strings selected by entropy.
;;;; Entropy matching can mask a git SHA or UUID. These matchers use literal
;;;; prefixes or named keys.
(in-package #:aitools.protocol.domain)

;; DEFPARAMETER, not DEFCONSTANT: a string literal is not EQL-comparable, and
;; DEFCONSTANT of a non-EQL value signals on every recompile that finds the
;; symbol already bound to an EQUAL-but-not-EQL string.
(defparameter +redacted-secret+ "[REDACTED_SECRET]")

(declaim (inline %word-char-p %token-char-p))

(defun %word-char-p (char)
  "True for an ASCII letter or digit. ALPHANUMERICP is also true for kanji and
kana, which text puts right next to a secret without a space."
  (and (< (char-code char) 128) (alphanumericp char)))

(defun %token-char-p (char)
  "True for a character of a token. Tokens are ASCII, so kanji and kana end one."
  (or (%word-char-p char) (find char "_-./+=")))

(defvar *removed-boundaries* nil)

(defun %boundary-before-p (text index &optional (garbled-p #'%garbled-text-p))
  "True when INDEX is the string start, is not preceded by an ASCII letter or
digit, or follows an escape such as `\\n` or `ESC[32m` or a garbled Shift_JIS
character -- the guard that keeps a short prefix like `sk-` from matching inside
an ordinary word such as \"desk-lamp\" or \"task-1\"."
  (or (zerop index)
      (not (%word-char-p (char text (1- index))))
      (and *removed-boundaries* (= 1 (bit *removed-boundaries* index)))
      (%escape-before-p text index)
      (%after-garbled-letter-p text index garbled-p)))

(defun %scan-token-run-end (text start)
  (let ((end start))
    (loop while (and (< end (length text)) (%token-char-p (char text end)))
          do (incf end))
    end))

(defun %aws-key-body-char-p (char)
  (or (char<= #\A char #\Z) (char<= #\0 char #\9)))

(defun %word-boundary-match-p (text start length &optional (garbled-p #'%garbled-text-p))
  (and (or (%boundary-before-p text start garbled-p)
           (and (%ambiguous-escape-before-p text start)
                (let ((end (+ start length)))
                  (not (and (<= (+ end 2) (length text))
                            (char= (char text end) #\=)
                            (char= (char text (1+ end)) #\\))))))
       (let ((end (+ start length)))
         (or (= end (length text)) (not (%word-char-p (char text end)))))))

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
                  (%redaction-candidate-table literals aws-prefixes key-names)))
       (reading :unread)
       (garbled :unread)
       (assigned nil))
  (declare (type fixnum n aws-body) (type (simple-array (unsigned-byte 8) (128)) table))
    (labels ((reading ()
               (when (eq reading :unread) (setf reading (%separator-reading text)))
               reading)
             (garbled-p (text)
               (when (eq garbled :unread) (setf garbled (%garbled-text-p text)))
               garbled)
             (try-literal (j)
               (dolist (prefix literals)
                 (when (and (plusp (length prefix))
                            (%string-at-p prefix text j #'char=)
                            (or (%boundary-before-p text j #'garbled-p)
                                (and (%ambiguous-escape-before-p text j)
                                     (or (not (string= prefix "sk-"))
                                         (let ((end (%scan-token-run-end text (+ j 3))))
                                           (or (= end n) (char/= (char text end) #\[)))))))
                   (let* ((body (+ j (length prefix)))
                          (end (%scan-token-run-end text body)))
                     (when (> end body) (push (cons j end) spans))))))
             (try-aws (j)
               (dolist (prefix aws-prefixes)
                 (when (and (plusp (length prefix))
                            (%string-at-p prefix text j #'char=)
                            (or (%boundary-before-p text j #'garbled-p)
                                (%ambiguous-escape-before-p text j)))
                   (let* ((body-start (+ j (length prefix)))
                          (end (+ body-start aws-body)))
                     (declare (type fixnum body-start end))
                     (when (and (<= end n)
                                (loop for k fixnum from body-start below end
                                      always (%aws-key-body-char-p (schar text k)))
                                (or (= end n) (not (%word-char-p (schar text end)))))
                       (push (cons j end) spans))))))
             (try-bearer (j)
               (when (and (%string-at-p "Bearer" text j #'char-equal)
                          (or (%boundary-before-p text j #'garbled-p)
                              (%ambiguous-escape-before-p text j)))
                 (dolist (line (list text (reading)))
                   (let ((span (and line (%scheme-token-span text line (+ j 6)))))
                     (when span (push span spans))))))
             (try-assignment (j c)
               (dolist (key-name key-names)
                 (when (and (plusp (length key-name))
                            (char-equal (char key-name 0) c)
                            (%string-at-p key-name text j #'char-equal)
                            (%word-boundary-match-p text j (length key-name) #'garbled-p))
                   (let ((span (%assigned-value-span text (reading) #'garbled-p
                                                     (+ j (length key-name)) assigned)))
                     (when span
                       (setf assigned span)
                       (push span spans)))))))
      (declare (dynamic-extent #'garbled-p))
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

(defun %secret-spans (text)
  (%extra-token-spans text (%collect-token-spans text nil)))

(defun %spans-after-context (context text)
  "The spans of the secrets in CONTEXT followed by TEXT, cut to those parts that
lie in TEXT."
  (loop with cut = (length context)
        for (start . end) in (%secret-spans (concatenate 'string context text))
        when (> end cut)
          collect (cons (max 0 (- start cut)) (- end cut))))

(defun %redact-patterns (text &optional (context ""))
  "(VALUES MASKED COUNT) of TEXT, which stands right after CONTEXT."
  ;; Coerce once so the token scan can use SCHAR.
  (let* ((simple (coerce text 'simple-string))
         (found (%secret-spans simple))
         (spans (%merge-spans
                 ;; A mask from an earlier pass is not a second secret.
                 (remove-if (lambda (span) (%marker-at-p simple (car span) (cdr span)))
                            (if (string= context "")
                                found
                                (append found (%spans-after-context context simple)))))))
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

(defun %extra-token-spans (text spans)
  "Add the spans of URL passwords and Basic credentials in TEXT to SPANS."
  (let ((spans (%collect-url-password-spans text spans))
        (lines nil))
    (loop for pos = (search "Authorization" text :test #'char-equal)
            then (search "Authorization" text :start2 (1+ pos) :test #'char-equal)
          while pos
          do (unless lines (setf lines (remove nil (list text (%separator-reading text)))))
             (dolist (line lines)
               (let ((span (%basic-credentials-span text line (+ pos 13))))
                 (when span (push span spans)))))
    spans))

(defun %escaped-value-bounds (text index) (let ((start (1+ index))) (values start (loop for quote = (position #\" text :start start) then (position #\" text :start (1+ quote)) while quote do (let ((slash-start (loop for i downfrom (1- quote) to start while (char= (char text i) #\\) finally (return (1+ i))))) (when (= (- quote slash-start) 1) (return slash-start))) finally (return (length text))))))
