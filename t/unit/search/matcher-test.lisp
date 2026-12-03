;;;;
;;;; The byte-level matcher (regex semantics, literal prefilter): which
;;;; lines are selected, and where matches start, for single files.
(in-package #:aitools.search.test)

(defun matcher (patterns &rest options)
  (apply #'build-matcher/k patterns
         :on-built #'identity
         :on-syntax-error (lambda (index pattern message)
                            (fail (format nil "pattern ~D ~S rejected: ~A" index pattern message)))
         options))

(defun selected-lines (patterns text &rest options)
  "Line numbers the matcher selects in TEXT."
  (let ((outcome (search-file (apply #'matcher patterns options) (%bytes text) :blocks 1000)))
    (mapcar #'aitools.search.domain::selected-line-number (file-outcome-selected outcome))))

(defun match-spans (patterns text &rest options)
  "(pattern-index line start end) for every match in TEXT."
  (let ((outcome (search-file (apply #'matcher patterns options) (%bytes text) :matches 1000)))
    (mapcar (lambda (match)
              (list (aitools.search.domain::found-match-pattern-index match)
                    (aitools.search.domain::found-match-line match)
                    (aitools.search.domain::found-match-start match)
                    (aitools.search.domain::found-match-end match)))
            (file-outcome-matches outcome))))

(describe "aitools.search.domain matcher: regex semantics"
  (cl-weave:it-property
   "matches one non-ASCII character with a dot rather than one byte"
   ((character (cl-weave:gen-string :min-length 1 :max-length 1 :alphabet "あé漢🚀")))
   (let* ((line (format nil "a~Ab" character))
          (text (format nil "~A~%axyb~%" line)))
     (expect (match-spans (list "^a.b$") text)
             :to-equal (list (list 0 1 0 (length (string-bytes line)))))))

  (cl-weave:it-property
   "keeps a UTF-8 BOM out of the first anchored line"
   ((word (cl-weave:gen-string :min-length 1 :max-length 20 :alphabet "abcXYZ"))
    (count (cl-weave:gen-integer :min 1 :max 20)))
   (let ((text (concatenate (quote (vector (unsigned-byte 8))) #(#xEF #xBB #xBF)
                            (string-bytes (format nil "~{~A~%~}" (make-list count :initial-element word))))))
     (expect (selected-lines (list (format nil "^~A$" word)) text)
             :to-equal (loop for line from 1 to count collect line))))

  (cl-weave:it-property
   "ends matches before CR LF and LF line terminators"
   ((prefix (cl-weave:gen-string :min-length 1 :max-length 20 :alphabet "a")))
   (let* ((line (concatenate (quote string) prefix "b"))
          (spans (match-spans (list "b[^x]*")
                              (format nil "~A~C~%~A~%" line #\Return line)))
          (length (length line)))
     (expect (mapcar (function fourth) spans)
             :to-equal (list length (+ (* 2 length) 2)))))

  (cl-weave:it-property
   "does not let a match cross a line end without --multiline"
   ((left (cl-weave:gen-string :min-length 1 :max-length 10 :alphabet "abc"))
    (right (cl-weave:gen-string :min-length 1 :max-length 10 :alphabet "bxyz")))
   (let* ((start (+ (length left) (length right) 2))
          (end (+ start (length left) (length right) 1)))
     (expect (match-spans (list (format nil "~A\\s~A" left right))
                          (format nil "~A~%~A~%~A ~A~%" left right left right))
             :to-equal (list (list 0 3 start end)))))

  (cl-weave:it-property
   "selects every line spanned by a --multiline match"
   ((left (cl-weave:gen-string :min-length 1 :max-length 10 :alphabet "abc"))
    (right (cl-weave:gen-string :min-length 1 :max-length 10 :alphabet "bxyz")))
   (let ((pattern (list (format nil "~A\\n~A" left right)))
         (text (format nil "x~%~A~%~A~%y~%" left right)))
     (expect (selected-lines pattern text :multiline t) :to-equal (list 2 3))
     (expect (match-spans pattern text :multiline t)
             :to-equal (list (list 0 2 2 (+ 3 (length left) (length right)))))))

  (cl-weave:it-property
   "selects exactly the nonmatching lines with --invert"
   ((contents (cl-weave:gen-string :min-length 0 :max-length 30 :alphabet "xyz")))
   (let ((text (format nil "~{~A~^~%~}" (coerce contents (quote list))))
         (expected (loop for ch across contents
                         for line from 1
                         unless (char= ch #\x) collect line)))
     (expect (selected-lines (list "x") text :invert t) :to-equal expected)))

  (cl-weave:it-property
   "restricts --word to whole words and --line-regexp to whole lines"
   ((word (cl-weave:gen-string :min-length 1 :max-length 10 :alphabet "cat")))
   (let* ((text (format nil "~A~%con~A~%~A food~%" word word word))
          (length (length word)) (third-start (+ (* 2 length) 5)))
     (expect (selected-lines (list word) text :line-regexp t) :to-equal (list 1))
     (expect (match-spans (list word) text :word t)
             :to-equal (list (list 0 1 0 length)
                             (list 0 3 third-start (+ third-start length))))))

  (cl-weave:it-property
   "treats generated --fixed patterns literally"
   ((left (cl-weave:gen-string :min-length 1 :max-length 10 :alphabet "abc"))
    (right (cl-weave:gen-string :min-length 1 :max-length 10 :alphabet "abc")))
   (let* ((pattern (format nil "~A.~A" left right))
          (text (format nil "~Ax~A~%~A~%" left right pattern))
          (start (+ 2 (length left) (length right))))
     (expect (match-spans (list pattern) text :fixed t)
             :to-equal (list (list 0 2 start (+ start (length pattern)))))))

  (cl-weave:it-property
   "selects each line and nothing past the final newline for an empty pattern"
   ((contents (cl-weave:gen-string :min-length 0 :max-length 30 :alphabet "ab")))
   (let ((text (format nil "~{~A~%~}" (coerce contents (quote list)))))
     (expect (selected-lines (list "") text)
             :to-equal (loop for line from 1 to (length contents) collect line))))

  (cl-weave:it-property
   "merges generated matches leftmost-first and tags their patterns"
   ((text (cl-weave:gen-string :min-length 0 :max-length 30 :alphabet "ab ")))
   (expect (match-spans (list "b" "a") text)
           :to-equal (loop for ch across text
                           for offset from 0
                           when (find ch "ab")
                             collect (list (if (char= ch #\a) 1 0)
                                           1 offset (1+ offset))))))

(describe "aitools.search.domain matcher: literal prefilter"
  (cl-weave:it-property
   "derives the required literal from a generated regex prefix"
   ((prefix (cl-weave:gen-string :min-length 3 :max-length 10 :alphabet "fo")))
   (let* ((pattern (format nil "~A[0-9]+bar" prefix))
          (program (svref (matcher-programs (matcher (list pattern))) 0)))
     (expect (map (quote string) (function code-char)
                  (aitools.search.domain::program-literal program))
             :to-equal prefix)))

  (cl-weave:it-property
 "chooses a fold-safe literal and finds its case-folded pattern"
 ((middle (cl-weave:gen-string :min-length 3 :max-length 12 :alphabet "IP_TH")))
 (let* ((pattern (concatenate (quote string) "SK" middle "S"))
        (program (svref (matcher-programs (matcher (list pattern) :ignore-case t)) 0))
        (mixed (map (quote string) (lambda (char index)
                                    (if (evenp index) (char-downcase char) char))
                    pattern (coerce (loop for i below (length pattern) collect i) (quote vector))))
        (text (format nil "a ~A~%no~%~A~%" (string-downcase pattern) mixed))
        (second-start (+ 6 (length pattern))))
   (expect (map (quote string) (function code-char) (aitools.search.domain::program-literal program))
           :to-equal (string-downcase middle))
   (expect (aitools.search.domain::program-fold program) :to-be t)
   (expect (match-spans (list pattern) text :ignore-case t)
           :to-equal (list (list 0 1 2 (+ 2 (length pattern)))
                           (list 0 3 second-start (+ second-start (length pattern)))))))

  (cl-weave:it-property
   "finds Unicode-folded matches that literal search would miss"
   ((suffix (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "it")))
   ;; U+212A KELVIN SIGN folds to k; k is excluded from the folded literal.
   (expect (match-spans (list (concatenate (quote string) "k" suffix))
                        (format nil "~C~A~%" (code-char #x212A) suffix)
                        :ignore-case t)
           :to-equal (list (list 0 1 0 (+ 3 (length suffix))))))

  (cl-weave:it-property
   "finds matches that start before the literal on the same line"
   ((digits (cl-weave:gen-string :min-length 1 :max-length 20 :alphabet "0123456789")))
   (expect (match-spans (list "[0-9]+needle")
                        (format nil "x~%~Aneedle~%needle~%" digits))
           :to-equal (list (list 0 2 2 (+ 8 (length digits)))))))

(defun %within-seconds (seconds thunk)
  "THUNK's value, or :TIMEOUT when it has not returned after SECONDS, so a
walk that never ends fails the spec instead of hanging the suite."
  (let ((thread (sb-thread:make-thread thunk :name "matcher-test watchdog")))
    (let ((value (sb-thread:join-thread thread :timeout seconds :default :timeout)))
      (when (eq value :timeout) (sb-thread:terminate-thread thread))
      value)))

(describe "aitools.search.domain matcher: empty matches and line ends"
  ;; A pattern that can match the empty string finds a match at the buffer
  ;; end of a file whose last line has no LF; the walk must end there.
  (describe "empty matches at character boundaries"
 (it "does not report an empty match in an empty buffer"
   (expect (%within-seconds 5 (lambda () (match-spans (list "x*") ""))) :to-equal nil))
 (cl-weave:it-property "reports empty matches at each UTF-8 boundary once"
  ((text (cl-weave:gen-string :min-length 1 :max-length 20 :alphabet "abé")))
  (let ((offset 0) (expected nil))
    (loop for char across text
          do (push (list 0 1 offset offset) expected)
             (incf offset (length (string-bytes (string char)))))
    (push (list 0 1 offset offset) expected)
    (expect (%within-seconds 5 (lambda () (match-spans (list "x*") text)))
            :to-equal (nreverse expected))))
 (cl-weave:it-property "reports an empty match followed by a repeated match"
  ((count (cl-weave:gen-integer :min 1 :max 20)))
  (expect (%within-seconds 5 (lambda () (match-spans (list "a*")
                                                       (concatenate (quote string) "b" (make-string count :initial-element #\a)))))
          :to-equal (list (list 0 1 0 0) (list 0 1 1 (1+ count))))))

  (describe "selection for patterns matching the empty string"
 (cl-weave:it-property "selects every existing line for an empty pattern"
  ((text (cl-weave:gen-string :min-length 0 :max-length 20 :alphabet (format nil "ab~%"))))
  (let ((lines (if (zerop (length text)) 0
                   (+ (count #\Newline text) (if (char= (char text (1- (length text))) #\Newline) 0 1)))))
    (expect (%within-seconds 5 (lambda () (selected-lines (list "") text)))
            :to-equal (loop for n from 1 to lines collect n))))
 (cl-weave:it-property "selects every existing line for an optional character"
  ((text (cl-weave:gen-string :min-length 0 :max-length 20 :alphabet (format nil "ab~%"))))
  (let ((lines (if (zerop (length text)) 0
                   (+ (count #\Newline text) (if (char= (char text (1- (length text))) #\Newline) 0 1)))))
    (expect (%within-seconds 5 (lambda () (selected-lines (list "b?") text)))
            :to-equal (loop for n from 1 to lines collect n)))))

  (cl-weave:it-property
   "never reports the CR of CR LF as a match without a required literal"
   ((prefix (cl-weave:gen-string :min-length 1 :max-length 20 :alphabet "a")))
   (let ((offset (+ (length prefix) 3)))
     (expect (match-spans (list "\\r|\\t") (format nil "~A~C~%b~Cc" prefix #\Return #\Tab))
             :to-equal (list (list 0 2 offset (1+ offset)))))))

(describe "aitools.search.domain octets-find"
  (describe "octet search positions"
    (it "handles the empty-needle boundary and an out-of-range start"
      (expect (octets-find (%bytes "") (%bytes "abc") 1) :to-be 1)
      (expect (octets-find (%bytes "") (%bytes "abc") 3) :to-be 3)
      (expect (octets-find (%bytes "") (%bytes "abc") 4) :to-be nil)
      (expect (octets-find (%bytes "c") (%bytes "abc") 0) :to-be 2)
      (expect (octets-find (%bytes "bc") (%bytes "abc") 2) :to-be nil))
    (cl-weave:it-property
     "agrees with sequence search for generated ASCII needles and starts"
     ((needle (cl-weave:gen-string :min-length 0 :max-length 8 :alphabet "abc"))
      (haystack (cl-weave:gen-string :min-length 0 :max-length 20 :alphabet "abc"))
      (offset (cl-weave:gen-integer :min 0 :max 20)))
     (let ((start (mod offset (1+ (length haystack)))))
       (expect (octets-find (%bytes needle) (%bytes haystack) start)
               :to-be (search needle haystack :start2 start)))))

  (cl-weave:it-property
   "folds ASCII case when the needle starts with a non-letter"
   ((prefix (cl-weave:gen-string :min-length 1 :max-length 20 :alphabet "A")))
   (expect (octets-find (%bytes "_x") (%bytes (concatenate (quote string) prefix "_X")) 0 :fold t)
           :to-be (length prefix))
   (expect (octets-find (%bytes "_x") (%bytes (concatenate (quote string) prefix "_Y")) 0 :fold t)
           :to-be nil)))

