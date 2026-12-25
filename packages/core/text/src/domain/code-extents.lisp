(in-package #:aitools.text.domain)

(defun %skip-quoted-literal (octets start quote escapes-p newline-ends-p
                             &optional interpolating)
  "Offset of the QUOTE closing the literal at START, of the newline that ends
it, or of the last byte. INTERPOLATING is the language whose `${...}`, or
`$(...)` in shell, it holds."
  (let* ((i (1+ start)) (length (length octets))
         (name (and interpolating (language-name interpolating)))
         (nix-p (equal name "nix"))
         (shell-p (equal name "shell")))
    (loop while (< i length)
          do (let ((byte (aref octets i)))
               (cond
                 ((and escapes-p (= byte 92)) (incf i 2))
                 ((and nix-p (%starts-with-p octets i "$$")) (incf i 2))
                 ((and interpolating (%starts-with-p octets i (if shell-p "$(" "${")))
                  (setf i (1+ (%brace-end octets (1+ i) interpolating
                                          (if shell-p 40 123) (if shell-p 41 125)))))
                 ((= byte quote) (return-from %skip-quoted-literal i))
                 ((and newline-ends-p (= byte 10))
                  (return-from %skip-quoted-literal i))
                 (t (incf i)))))
    (max start (1- length))))

(defun %nix-indented-string-end (octets start language)
  "Offset of the last byte of the `''...''` string at START."
  (let ((i (+ start 2)) (length (length octets)))
    (loop while (< i length)
          do (cond
               ((%starts-with-p octets i "'''") (incf i 3))
               ((%starts-with-p octets i "''$") (incf i 3))
               ((%starts-with-p octets i "''\\") (incf i 4))
               ((%starts-with-p octets i "''")
                (return-from %nix-indented-string-end (1+ i)))
               ((%starts-with-p octets i "$$") (incf i 2))
               ((%starts-with-p octets i "${")
                (setf i (1+ (%brace-end octets (1+ i) language 123 125))))
               (t (incf i))))
    (1- length)))

(defun %rust-unicode-escape-end (octets position)
  "End of a Unicode escape on this line, using the line end when unclosed."
  (let* ((line-end (line-content-end octets position))
         (brace (1+ position)))
    (when (and (< brace line-end) (= (aref octets brace) 123))
      (let ((close (position 125 octets :start (1+ brace) :end line-end)))
        (if close (1+ close) line-end)))))

(defun %rust-raw-string-end (octets start)
  (let* ((length (length octets))
         (prefix start))
    (when (and (= (aref octets start) 98)
               (< (1+ start) length)
               (= (aref octets (1+ start)) 114))
      (incf prefix))
    (unless (= (aref octets prefix) 114)
      (return-from %rust-raw-string-end nil))
    (incf prefix)
    (let ((hashes 0))
      (loop while (and (< prefix length) (= (aref octets prefix) 35))
            do (incf hashes)
               (incf prefix))
      (unless (and (< prefix length) (= (aref octets prefix) 34))
        (return-from %rust-raw-string-end nil))
      (loop for quote from (1+ prefix) below length
            when (= (aref octets quote) 34)
              do (let ((after (1+ quote)))
                   (loop repeat hashes
                         while (and (< after length) (= (aref octets after) 35))
                         do (incf after))
                   (when (= (- after (1+ quote)) hashes)
                     (return-from %rust-raw-string-end (1- after))))
            finally (return (1- length))))))

(defun %rust-char-escape-end (octets position)
  (let ((length (length octets)))
    (cond
      ((>= position length) position)
      ((= (aref octets position) 117)
       (or (%rust-unicode-escape-end octets position) position))
      ((= (aref octets position) 120) (+ position 3))
      (t (1+ position)))))

(defun %rust-char-literal-end (octets start)
  "Return the closing quote, or the line end when a candidate runs out of line."
  (let ((i (1+ start)) (length (length octets))
        (line-end (line-content-end octets start)))
    (when (< i length)
      (cond
        ((= (aref octets i) 92)
         (setf i (%rust-char-escape-end octets (1+ i))))
        ((= (aref octets i) 10)
         (return-from %rust-char-literal-end nil))
        (t (setf i (next-char-boundary octets i)))))
    (if (>= i line-end)
        line-end
        (and (< i length) (= (aref octets i) 39) i))))

(defun %literal-end (octets i language)
  "Offset of the last byte of the string, character, or escape at I, or NIL
when LANGUAGE has none there."
  (flet ((in-p (&rest names)
           (member (language-name language) names :test #'string=)))
    (case (aref octets i)
      (34 (%skip-quoted-literal octets i 34 t (in-p "go" "javascript" "typescript")
                                (and (in-p "nix" "shell") language)))
      (39 (cond
            ((in-p "go" "javascript" "typescript") (%skip-quoted-literal octets i 39 t t))
            ((in-p "shell") (%skip-quoted-literal octets i 39 nil nil))
            ((in-p "rust") (%rust-char-literal-end octets i))
            ((%starts-with-p octets i "''") (%nix-indented-string-end octets i language))))
      (60 (and (in-p "shell") (%starts-with-p octets i "<<<") (+ i 2)))
      (92 (and (in-p "shell") (1+ i)))
      (96 (cond
            ((in-p "javascript" "typescript")
             (%skip-quoted-literal octets i 96 t nil language))
            ((in-p "go") (%skip-quoted-literal octets i 96 nil nil))))
      ((98 114) (and (in-p "rust") (%rust-raw-string-end octets i))))))

(defun %next-content-byte (octets position)
  "The first byte after the line of POSITION that is neither blank nor on a
line starting with a closing brace."
  (loop for line = (next-line-start octets position) then (next-line-start octets line)
        while (< line (length octets))
        do (let ((byte (%first-content-byte octets line (line-content-end octets line))))
             (unless (member byte '(nil 125))
               (return byte)))))

(defun %brace-end (octets start language open close)
  "Offset ending a definition that starts at START and is delimited by the
bytes OPEN and CLOSE: its closing delimiter, or a semicolon or line end before
any opening one. OCTETS ends its lines with LF alone. CASES holds the depth of
each open shell `case`, where a `)` ends a pattern, and GROUP-END the last `)`
that ended a pattern or a subshell, but not a `$(...)`, there. A shell
substitution that stays open after a `case` or `${...}` was read is rescanned
without them, so a misreading cannot stretch it to the end."
  (let* ((length (length octets))
         (line-comment (language-line-comment language))
         (block-comment (language-block-comment language))
         (rust-p (string= (language-name language) "rust"))
         (shell-p (string= (language-name language) "shell"))
         (substitution-p (and shell-p (= open 40) *shell-case-tracking-p*))
         (rescan-p nil)
         (depth 0) (brackets 0) (opened nil) (heredoc nil) (cases '()) (group-end nil)
         (opens '()) (i start))
    (loop while (< i length)
          do (let ((byte (aref octets i))
                   (literal (%literal-end octets i language)))
               (cond
                 (literal (setf i literal))
                 ((and shell-p (%starts-with-p octets i "<<"))
                  (setf heredoc (or (%shell-heredoc-end octets i) heredoc))
                  (incf i))
                 ((and heredoc (= byte 10))
                  (setf i (max i heredoc) heredoc nil))
                 ((and (%starts-with-p octets i line-comment)
                       (or (not shell-p) (%shell-comment-start-p octets i)))
                  (setf i (max i (or heredoc (1- (next-line-start octets i)))) heredoc nil))
                 ((%starts-with-p octets i (first block-comment))
                  (setf i (%block-comment-end octets i block-comment rust-p)))
                 ((and substitution-p (%starts-with-p octets i "${"))
                  (setf i (%brace-end octets (1+ i) language 123 125) rescan-p t))
                 ((and substitution-p (%shell-case-p octets i group-end))
                  (push depth cases)
                  (setf rescan-p t))
                 ((and (eql depth (first cases)) (%shell-esac-p octets i group-end))
                  (pop cases))
                 ((= byte open) (setf opened t) (incf depth) (push i opens))
                 ((and (= byte close) (eql depth (first cases))) (setf group-end i))
                 ((= byte close)
                  (when opened (decf depth))
                  (let ((group-start (pop opens)))
                    (when (and (eql depth (first cases))
                               (%shell-comment-start-p octets group-start))
                      (setf group-end i)))
                  (when (and opened (<= depth 0)) (return-from %brace-end i)))
                 ((member byte '(40 91)) (incf brackets))
                 ((member byte '(41 93)) (decf brackets))
                 ((and (not opened) (= byte 59) (<= brackets 0))
                  (return-from %brace-end i))
                 ((and (not opened) (= byte 10) (<= brackets 0)
                       (not (eql open (%next-content-byte octets i))))
                  (return-from %brace-end (max start (1- i)))))
               (incf i)))
    (if rescan-p
        (let ((*shell-case-tracking-p* nil))
          (%brace-end octets start language open close))
        (max start (1- length)))))

(defun %lf-octets (octets)
  "OCTETS with the CR of every CRLF removed; OCTETS itself when it has no CR."
  (if (not (find 13 octets))
      octets
      (let ((result (make-array (length octets) :element-type '(unsigned-byte 8)))
            (end 0))
        (loop for byte across octets
              for next from 1
              unless (and (= byte 13) (< next (length octets)) (= (aref octets next) 10))
                do (setf (aref result end) byte)
                   (incf end))
        (subseq result 0 end))))

(defun brace-end-line-function (octets language)
  "A function from the 1-based line where a definition of the brace LANGUAGE
starts in OCTETS (BOM removed) to the 1-based line where it ends."
  (let* ((text (%lf-octets octets))
         (starts (line-index-starts (build-line-index text))))
    (lambda (line)
      (let ((start (aref starts (1- line))))
        (+ line (count-newlines text start (%brace-end text start language 123 125)))))))

(defun indentation-width (line &key (start 0) (end (length line)))
  "Width of the blanks that open LINE between START and END, a tab counting to
the next multiple of 8 as Python reads it. LINE holds characters or UTF-8
octets."
  (let ((width 0))
    (loop for i from start below end
          do (case (aref line i)
               ((#\Space 32) (incf width))
               ((#\Tab 9) (setf width (* 8 (1+ (floor width 8)))))
               (t (return))))
    width))

(defvar *indent-string-lines* nil)

(defun %fence-lines (octets) "Line numbers inside Markdown fenced code blocks (``` or ~~~), fences
included: headings there are not headings." (let ((lines (make-hash-table)) (opening nil) (number 0) (pos 0) (length (length octets))) (loop while (< pos length) do (incf number) (let ((end (line-content-end octets pos))) (multiple-value-bind (next fenced) (aitools.text.domain:markdown-fence-step (map (quote string) (function code-char) (subseq octets pos end)) opening) (setf opening next) (when fenced (setf (gethash number lines) t))) (setf pos (next-line-start octets pos)))) lines))

(defun %indent-end-line (octets line line-start) "The last non-blank line of the block that LINE (starting at LINE-START)
opens: lines after it until one indented no deeper than LINE." (let ((indent (indentation-width octets :start line-start :end (line-content-end octets line-start))) (last line) (number line) (pos (next-line-start octets line-start)) (length (length octets)) (strings (or *indent-string-lines* (aitools.text.domain:python-triple-string-lines (aitools.text.domain:decode-text-lines octets))))) (loop while (< pos length) do (incf number) (let ((end (line-content-end octets pos))) (cond ((and (<= number (length strings)) (aref strings (1- number))) (setf last number)) ((not (%blank-line-p octets pos end)) (when (<= (indentation-width octets :start pos :end end) indent) (return)) (setf last number))) (setf pos (next-line-start octets pos)))) last))
