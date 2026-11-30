;;;;
;;;; Correspondence table rows 17-21: line edits, match deletes, inserts,
;;;; writes, and patches. The helpers and generators come from edit-cases.lisp,
;;;; which must load first (the edit system registers it first).
;;;;
;;;; Each property trial runs the delivered binary plus one oracle shell, and
;;;; so does each extra command it compares, so the around-each is 6 trials.
(in-package #:aitools.e2e.test)

(defparameter +bytes+
  (cl-weave:gen-vector (cl-weave:gen-integer :min 0 :max 255) :min-length 0 :max-length 20))

;;; Row 21's patch fixtures

(defparameter +patch-before+ (format nil "one~%two~%three~%"))
(defparameter +patch-after+ (format nil "one~%TWO~%three~%"))

(defun unified-patch (old new)
  (format nil "--- ~A~%+++ ~A~%@@ -1,3 +1,3 @@~% one~%-two~%+TWO~% three~%" old new))

(defun expect-same-patch (workspace tool script patch arguments start expected-fixed)
  (put workspace "a.txt" start)
  (put workspace "o/a.txt" start)
  (put workspace "p.diff" patch)
  (let ((expected (oracle workspace (list tool) (format nil "cd o && ~A && cat a.txt" script) expected-fixed)))
    (run-ok workspace arguments :stdin patch)
    (expect (file-text workspace "a.txt") :to-equal expected)))

(describe "aitools e2e rows 17-21 generated edits and writes"
  (cl-weave:around-each (next)
    (let ((cl-weave:*property-test-count* 6))
      (funcall next)))

  (define-row-property (17 "sed -i 'Nd' and 'Nc text' are edit --range N" :foreign ("sed")) (ws)
    ((lines +lines+) (at (cl-weave:gen-integer :min 0 :max 4))
     (text (cl-weave:gen-string :min-length 1 :max-length 6 :alphabet "ABCDEF09")))
    (let* ((line (1+ (mod at (length lines))))
           (arguments (list "edit" "a.txt" "--range" (princ-to-string line)
                            "--expect-hash" :hash)))
      (expect-sed-edit ws (joined lines) (format nil "'~Dd'" line)
                       (append arguments (list "--new" "")))
      (expect-sed-edit ws (joined lines) (format nil "'~Dc\\~%~A~%'" line text)
                       (append arguments (list "--new" text)))))

  (define-row-property (18 "sed -i '/re/d' and grep -v re are edit --match re --new ''" :foreign ("sed" "grep" "mv")) (ws)
    ((lines +lines+) (indexes +indexes+)
     (token (cl-weave:gen-string :min-length 1 :max-length 2 :alphabet "AEIOU")))
    (let* ((hits (marked-indexes indexes (length lines) :keep-one t))
           (content (joined (marked-lines lines token hits)))
           (arguments (list "edit" "a.txt" "--match" token "--new" ""
                            "--expect-count" (princ-to-string (length hits)))))
      (expect-sed-edit ws content (format nil "'/~A/d'" token) arguments)
      (expect-same-edit ws content '("grep" "mv")
                        (format nil "grep -v ~A o.txt > tmp && mv tmp o.txt && cat o.txt" token)
                        nil arguments)))

  (define-row-property (19 "sed -i '/re/a|i text' and '1i text' are insert" :foreign ("sed")) (ws)
    ((lines +lines+) (indexes +indexes+)
     (token (cl-weave:gen-string :min-length 1 :max-length 2 :alphabet "AEIOU"))
     (inserted (cl-weave:gen-string :min-length 1 :max-length 5 :alphabet "PQRUVW")))
    (let* ((hits (marked-indexes indexes (length lines)))
           (content (joined (marked-lines lines token hits)))
           (arguments (list "a.txt" "--match" token "--content" inserted
                            "--expect-count" (princ-to-string (length hits)))))
      (expect-sed-edit ws content (format nil "'/~A/a\\~%~A~%'" token inserted)
                       (list* "insert" "--after" arguments))
      (expect-sed-edit ws content (format nil "'/~A/i\\~%~A~%'" token inserted)
                       (list* "insert" "--before" arguments))
      (expect-sed-edit ws content (format nil "'1i\\~%~A~%'" inserted)
                       (list "insert" "a.txt" "--at" "start" "--content" inserted))))

  (define-row-property (20 "cat > file and tee are write --stdin" :foreign ("cat" "tee")) (ws)
    ((lines (cl-weave:gen-list (cl-weave:gen-string
                                :min-length 0 :max-length 8
                                :alphabet (format nil "abq$1\"\\` é日~C~C" #\Tab #\Return))
                               :min-length 0 :max-length 4))
     (final-newline (cl-weave:gen-boolean)))
    (let* ((content (joined lines :final-newline final-newline))
           (expected-cat (progn (put ws "o.txt" content)
                                (oracle ws '("cat") "cat o.txt" nil :octets t)))
           (expected-tee (oracle ws '("tee") "tee t.txt > /dev/null && cat t.txt" nil
                                 :stdin content :octets t)))
      (run-ok ws '("write" "a.txt" "--stdin") :stdin content)
      (run-ok ws '("write" "b.txt" "--stdin") :stdin content)
      (expect (file-octets ws "a.txt") :to-equalp expected-cat)
      (expect (file-octets ws "b.txt") :to-equalp expected-tee)))

  (define-row-property (20 "echo >> file is insert --at end" :foreign ("echo")) (ws)
    ((lines +lines+)
     (tail (cl-weave:gen-string :min-length 1 :max-length 6 :alphabet "DEFUVW09")))
    ;; --at end terminates a last line lacking a newline before appending
    ;; (command-spec-data.lisp:27), which echo does not, so the generated
    ;; content keeps its final newline.
    (expect-same-edit ws (joined lines) '()
                      (format nil "echo ~A >> o.txt && cat o.txt" tail)
                      nil
                      (list "insert" "a.txt" "--at" "end" "--content" tail)))

  (define-row-property (20 "cat a b > c is write --content-file a --content-file b" :foreign ("cat")) (ws)
    ((first-bytes +bytes+) (second-bytes +bytes+))
    (put ws "p1" first-bytes)
    ;; A NUL and 0xFF, a byte no UTF-8 sequence can start with, are always present.
    (put ws "p2" (concatenate '(vector (unsigned-byte 8)) second-bytes #(0 255)))
    (let ((expected (oracle ws '("cat") "cat p1 p2 > o.bin && cat o.bin" nil :octets t)))
      (run-ok ws '("write" "c.bin" "--content-file" "p1" "--content-file" "p2"))
      (expect (file-octets ws "c.bin") :to-equalp expected))))

(describe "aitools e2e apply boundaries"
  (it "apply --strip accepts 0 and 1 and refuses a non-integer"
    (aitools-binary)
    (call-with-workspace
     (lambda (ws)
       (expect-same-patch ws "patch" "patch -s -p0 < ../p.diff"
                          (unified-patch "a.txt" "a.txt")
                          '("apply" "--strip" "0" "--stdin") +patch-before+ nil)
       (expect-same-patch ws "patch" "patch -s -p1 < ../p.diff"
                          (unified-patch "a/a.txt" "b/a.txt")
                          '("apply" "--strip" "1" "--stdin") +patch-before+ nil)
       (dolist (strip '("x" "-1"))
         (expect-edit-error ws (list "apply" "--strip" strip "--stdin")
                            "argument.invalid"
                            :stdin (unified-patch "a.txt" "a.txt")))))))

;;; Row 21's four-point patch domain: the tool, the header prefix, and the
;;; direction are the whole finite domain, so each point is its own spec. An
;;; it-each registers plain specs rather than row cases, so the row itself is
;;; registered here; the meta spec only needs row 21 to have a case.
(note-row-case 21 "row 21: patch, git apply, patch -R and patch -p1" '("patch" "git"))
(ensure-binary-resolved)

(describe "aitools e2e row 21 patch domain"
  (cl-weave:it-each
   (("patch -p0 is apply" "patch" "patch -s -p0 < ../p.diff" "a.txt" "a.txt"
      ("apply" "--stdin") nil)
     ("git apply is apply --strip 1" "git" "git apply ../p.diff" "a/a.txt" "b/a.txt"
      ("apply" "--strip" "1" "--stdin") nil)
     ("patch -R is apply --reverse" "patch" "patch -s -R -p0 < ../p.diff" "a.txt" "a.txt"
      ("apply" "--reverse" "--stdin") t)
     ("patch -p1 is apply --strip 1" "patch" "patch -s -p1 < ../p.diff" "a/a.txt" "b/a.txt"
      ("apply" "--strip" "1" "--stdin") nil))
    "row 21: ~A"
    (label tool script old new arguments reverse-p)
    (declare (ignore label))
    (let ((start (if reverse-p +patch-after+ +patch-before+))
          (expected (if reverse-p +patch-before+ +patch-after+)))
      (aitools-binary)
      (call-with-workspace
       (lambda (ws)
         (expect-same-patch ws tool script (unified-patch old new) arguments
                            start expected))))))
