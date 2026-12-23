(in-package #:aitools.text.domain)

(defvar *shell-case-tracking-p* t
  "NIL while a command substitution is rescanned by counting parentheses alone.")

(defun %shell-delimiter-byte-p (byte)
  (find byte '(9 10 32 34 38 39 40 41 59 60 62 92 96 124)))

(defun %shell-comment-start-p (octets position)
  "True when the `#` at POSITION starts a word, unlike the one in `$#`."
  (or (zerop position)
      (find (aref octets (1- position)) '(9 10 32 38 40 41 59 96 124))))

(defun %shell-heredoc-end (octets start)
  "Offset of the last byte of the terminator line of the here-document whose
`<<` is at START, or NIL when no such document follows."
  (let* ((length (length octets))
         (tabs-p (%starts-with-p octets start "<<-"))
         (word (or (position-if-not (lambda (byte) (find byte '(9 32 34 39 92))) octets
                                    :start (+ start (if tabs-p 3 2)))
                   length))
         (word-end (or (position-if #'%shell-delimiter-byte-p octets :start word) length)))
    (when (< word word-end)
      (loop for line = (next-line-start octets word-end) then (next-line-start octets line)
            while (< line length)
            do (let ((text (if tabs-p (or (position 9 octets :start line :test #'/=) length) line))
                     (end (line-content-end octets line)))
                 (unless (mismatch octets octets :start1 text :end1 end
                                                 :start2 word :end2 word-end)
                   (return (1- (next-line-start octets line)))))))))

(defun %shell-word-p (octets start end words)
  "True when the bytes of OCTETS from START to END are one of WORDS."
  (some (lambda (word)
          (and (= (length word) (- end start)) (%starts-with-p octets start word)))
        words))

(defun %shell-escaped-p (octets position)
  "True when an odd number of backslashes precedes POSITION."
  (let ((before (position 92 octets :end position :from-end t :test #'/=)))
    (oddp (- position 1 (or before -1)))))

(defun %shell-function-parens-p (octets close)
  "True when the `)` at CLOSE ends the `()` of a function header."
  (flet ((previous (end)
           (position-if-not (lambda (byte) (find byte '(9 32))) octets
                            :end end :from-end t)))
    (let ((open (previous close)))
      (and open
           (= (aref octets open) 40)
           (let ((name (previous open)))
             (and name (not (find (aref octets name) '(36 61)))))))))

(defun %shell-command-position-p (octets position group-end openers)
  "True when the word at POSITION starts a command: it follows a separator, an
adjacent backquote, the `)` at GROUP-END or of a function header, or one of the
reserved words OPENERS that starts a command. The `(` of `a=(` and `((` opens
words, not a command."
  (let ((end (position-if-not (lambda (byte) (find byte '(9 32))) octets
                              :end position :from-end t)))
    (when (null end) (return-from %shell-command-position-p t))
    (case (aref octets end)
      (10 (or (not (%shell-escaped-p octets end))
              (%shell-command-position-p octets (1- end) group-end openers)))
      ((38 59 124) (not (%shell-escaped-p octets end)))
      (40 (not (or (%shell-escaped-p octets end)
                   (and (plusp end) (find (aref octets (1- end)) '(40 61))))))
      (96 (and (= (1+ end) position) (not (%shell-escaped-p octets end))))
      (41 (or (eql end group-end) (%shell-function-parens-p octets end)))
      (t (let ((start (1+ (or (position-if #'%shell-delimiter-byte-p octets
                                           :end end :from-end t)
                              -1))))
           (and (< (1+ end) position)
                (%shell-word-p octets start (1+ end) openers)
                (%shell-command-position-p octets start group-end openers)))))))

(defun %shell-case-p (octets position group-end)
  "True when the reserved word `case` is at POSITION."
  (let ((end (+ position 4)))
    (and (%starts-with-p octets position "case")
         (< end (length octets))
         (find (aref octets end) '(9 10 32 92))
         (%shell-command-position-p octets position group-end
                                    '("!" "{" "do" "elif" "else" "if" "then" "time"
                                      "until" "while")))))

(defun %shell-after-in-p (octets position)
  "True when only blanks separate POSITION from the word `in` before it."
  (let ((end (position-if-not (lambda (byte) (find byte '(9 32))) octets
                              :end position :from-end t)))
    (and end
         (< 1 end (1- position))
         (%starts-with-p octets (1- end) "in")
         (%shell-delimiter-byte-p (aref octets (- end 2))))))

(defun %shell-esac-p (octets position group-end)
  "True when the reserved word `esac` is at POSITION."
  (let ((end (+ position 4)))
    (and (%starts-with-p octets position "esac")
         (or (= end (length octets)) (%shell-delimiter-byte-p (aref octets end)))
         (or (%shell-command-position-p octets position group-end
                                        '("}" "done" "esac" "fi"))
             (%shell-after-in-p octets position)))))
