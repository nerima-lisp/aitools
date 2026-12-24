;;;; The three PEM entry points against each other and against the rules of
;;;; origin/main. Every key here is made up.
(in-package #:aitools.protocol.test)

(defparameter *pem-begin* "-----BEGIN PRIVATE KEY-----")
(defparameter *pem-end* "-----END PRIVATE KEY-----")

(defparameter *pem-alphabet-lines*
  (let ((body "MIIEvQIBADANBgkqhkiG9w0BAQEFAASCBKcwggSjAgEAAoIBAQC7VJTUt9Us8cKj"))
    (vector *pem-begin* *pem-end* body "Qx9=" "abcd" "+Qx9=" "-Qx9=" (format nil "-~A" body)
            "-Zm9vYmFyMTIzNDU2Nzg5" "\"utf8\"," "\"application/json\"," (format nil "\"~A\\n\"" body)
            "" "@@ -5 +5 @@" "Proc-Type: 4,ENCRYPTED" "x();"
            (format nil "~A Zm9v=" *pem-begin*) (format nil "~A Zm9v= ~A tail" *pem-begin* *pem-end*)
            (format nil "x = \"AAAA\" + \"~A\"" *pem-begin*) "k: \"utf8\""
            "+Zm9vYmFyMTIzNDU\\n")))

(defun pem-entries ()
  (list (lambda (lines) (values (redact-secret-sequence lines)))
        (lambda (lines) (values (aitools.protocol.domain:redact-secret-lines lines)))
        (lambda (lines) (values (redact-pem-lines lines)))))

(defun %pem-plain-oracle-p (line)
  (%main-pem-body-line-p line 0 (length line)))

(defun %pem-marker-in-p (kind line)
  (and (%main-find-pem-private-key-marker kind line 0 (length line)) t))

(defun %pem-evidence-p (line)
  (let ((text (string-trim '(#\Space #\Tab #\Return) line)))
    (or (>= (length text) 16) (and (find-if (lambda (char) (find char "+/=")) text) t))))

(defun %pem-exception-p (lines index)
  "True when the plain line INDEX of the vector LINES is in a run of plain
lines before an END line without a BEGIN line, and no line of the run is evidence."
  (let ((open nil))
    (loop for line across (subseq lines 0 index)
          do (cond ((%pem-marker-in-p "BEGIN" line) (setf open (not (%pem-marker-in-p "END" line))))
                   ((%pem-marker-in-p "END" line) (setf open nil))))
    (let ((from (1+ (or (position-if-not #'%pem-plain-oracle-p lines :end index :from-end t) -1)))
          (to (position-if-not #'%pem-plain-oracle-p lines :start index)))
      (and (not open)
           to
           (%pem-marker-in-p "END" (aref lines to))
           (not (%pem-marker-in-p "BEGIN" (aref lines to)))
           (notany #'%pem-evidence-p (coerce (subseq lines from to) 'list))))))

(defun pem-violations (lines entries)
  "(VALUES VIOLATIONS PLAIN-COUNT EXCEPTION-COUNT) for the vector LINES."
  (let* ((list (coerce lines 'list))
         (outputs (mapcar (lambda (entry) (coerce (funcall entry list) 'simple-vector)) entries))
         (main-spans (%main-pem-private-key-spans lines))
         (marked (some (lambda (line) (search "-----" line)) list))
         (violations '())
         (plain-count 0)
         (exception-count 0))
    (flet ((fail-on (invariant index) (push (list invariant index list) violations)))
      (loop for line across lines
            for index from 0
            for shown = (mapcar (lambda (output) (aref output index)) outputs)
            for main = (aref main-spans index)
            do (when (and main (%pem-plain-oracle-p line))
                 (incf plain-count)
                 (cond ((%pem-exception-p lines index) (incf exception-count))
                       ((notevery (lambda (text) (string= text "[REDACTED_SECRET]")) shown)
                        (fail-on :i1 index))))
               (when (and main (search "Zm9v=" line) (some (lambda (text) (search "Zm9v=" text)) shown))
                 (fail-on :i1-begin index))
               (unless (or (%main-pem-header-line-p line 0 (length line))
                           (every (lambda (text) (string= text (first shown))) shown))
                 (fail-on :i3 index))
               (unless (or marked (every (lambda (text) (string= text line)) shown))
                 (fail-on :i5 index))
               ;; A later END line without a BEGIN line may still take the rest.
               (when (and (search " tail" line)
                          (notany (lambda (later)
                                    (and (%pem-marker-in-p "END" later) (not (%pem-marker-in-p "BEGIN" later))))
                                  (nthcdr (1+ index) list))
                          (notevery (lambda (text) (search " tail" text)) shown))
                 (fail-on :i5-end index))))
    (values violations plain-count exception-count)))

(defun map-pem-exhaustive (first function)
  "Call FUNCTION on each vector of 1 to 4 alphabet lines that starts with FIRST."
  (labels ((extend (lines room)
             (funcall function (coerce (reverse lines) 'simple-vector))
             (when (plusp room)
               (loop for line across *pem-alphabet-lines*
                     do (extend (cons line lines) (1- room))))))
    (extend (list (aref *pem-alphabet-lines* first)) 3)))

(defun random-pem-document (state)
  (let ((alphabet "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/")
        (lines '()))
    (labels ((pick (choices) (elt choices (random (length choices) state)))
             (text (length)
               (map-into (make-string length) (lambda () (char alphabet (random 64 state)))))
             (noise ()
               (loop repeat (random 3 state)
                     do (push (pick (list "" "@@ -1 +1 @@" "x();" "else" "\"utf8\"," "note: x" "=======" "k: \"utf8\""
                                          (format nil "x = \"AAAA\" + \"~A\"" *pem-begin*)))
                              lines)))
             (key-line (length)
               (push (format nil (pick (list "~A" "    ~A" "-~A" "+~A" "\"~A\\n\"" "+~A\\n" "-~A\\n" (format nil "~~A~C" #\Return)))
                             (text length))
                     lines)))
      (let ((width (pick '(16 20 48 64 70 76))))
        (noise)
        (when (zerop (random 2 state)) (push *pem-begin* lines))
        (loop repeat (random 4 state) do (noise) (key-line width))
        (noise)
        (key-line (1+ (random width state)))
        (noise)
        (when (zerop (random 2 state)) (push *pem-end* lines))
        (noise)))
    (coerce (nreverse lines) 'simple-vector)))

(defun pem-reachable-states ()
  "(VALUES DEPTHS KINDS) of the state machine over the alphabet: DEPTHS maps each
(TYPE AFTER EVIDENCE) reached to the fewest lines that reach it."
  (let ((depths (make-hash-table :test #'equal))
        (kinds '())
        (frontier (list (aitools.protocol.domain::make-%pem-closed))))
    (flet ((signature (state)
             (if (typep state 'aitools.protocol.domain::%pem-open)
                 (list :open (aitools.protocol.domain::%pem-open-after state) nil)
                 (list :closed (aitools.protocol.domain::%pem-closed-after state)
                       (aitools.protocol.domain::%pem-closed-evidence state))))
           (after (state line)
             (loop with position = 0
                   do (multiple-value-bind (next stop)
                          (aitools.protocol.domain::%pem-step state 0 line position (length line))
                        (setf state next position stop))
                   while (< position (length line)))
             state))
      (setf (gethash (signature (first frontier)) depths) 0)
      (loop for depth from 1
            while frontier
            do (setf frontier
                     (loop for state in frontier
                           nconc (loop for line across *pem-alphabet-lines*
                                       for next = (after state line)
                                       do (pushnew (aitools.protocol.domain::%pem-line-kind
                                                    line 0 (length line)
                                                    :open (eq (first (signature state)) :open)
                                                    :after (second (signature state)))
                                                   kinds)
                                       unless (gethash (signature next) depths)
                                         do (setf (gethash (signature next) depths) depth)
                                         and collect next)))))
    (values depths kinds)))

(describe "aitools.protocol.domain PEM rules over every short sequence"
  (it "reaches 9 states within 2 lines, and every kind of line"
    (multiple-value-bind (depths kinds) (pem-reachable-states)
      (expect (hash-table-count depths) :to-be 9)
      (expect (loop for depth being the hash-values of depths maximize depth) :to-satisfy (lambda (depth) (<= depth 2)))
      (expect (length kinds) :to-be 6)))

  (it-each ((0) (1) (2) (3) (4) (5) (6) (7) (8) (9) (10) (11) (12) (13) (14) (15) (16) (17) (18) (19) (20))
      "holds I1, I3 and I5 for every sequence that starts with line ~A"
      (first)
    (let ((found '()) (plain 0) (exceptions 0))
      (map-pem-exhaustive first (lambda (lines)
                                  (multiple-value-bind (violations plain-count exception-count)
                                      (pem-violations lines (pem-entries))
                                    (setf found (nconc violations found))
                                    (incf plain plain-count)
                                    (incf exceptions exception-count))))
      (expect (subseq found 0 (min 3 (length found))) :to-equal nil)
      (expect (plusp plain) :to-be t)
      (expect (plusp exceptions) :to-be t))))

(describe "aitools.protocol.domain PEM rules over random documents"
  (it-each ((1) (2) (3))
      "holds I1, I3 and I5 for 10000 documents from seed ~A"
      (seed)
    (let ((state (sb-ext:seed-random-state (+ 20261224 seed))) (found '()) (plain 0) (exceptions 0))
      (loop repeat 10000
            do (multiple-value-bind (violations plain-count exception-count)
                   (pem-violations (random-pem-document state) (pem-entries))
                 (setf found (nconc violations found))
                 (incf plain plain-count)
                 (incf exceptions exception-count)))
      (expect (subseq found 0 (min 3 (length found))) :to-equal nil)
      (expect (plusp plain) :to-be t)
      (expect (plusp exceptions) :to-be t))))
