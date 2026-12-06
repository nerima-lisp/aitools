;;;;
;;;; Correspondence table rows 17-21: line edits, match deletes, inserts,
;;;; writes, and patches. The helpers come from edit-cases.lisp, which must
;;;; load first (the edit system registers it first).
(in-package #:aitools.e2e.test)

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

(describe "aitools e2e rows 17-20 fixed edits and writes"
  (define-row-case (17 "sed -i 'Nd' and 'Nc text' are edit --range N" :foreign ("sed")) (ws)
    (dolist (entry (list (list (list "a" "b") 1 "X")
                         (list (list "a" "" "c") 2 "X")
                         (list (list "abcdef" "b" "c" "d" "e") 5 "ABCDEF")))
      (destructuring-bind (lines line text) entry
        (let ((arguments (list "edit" "a.txt" "--range" (princ-to-string line)
                               "--expect-hash" :hash)))
          (expect-sed-edit ws (joined lines) (format nil "'~Dd'" line)
                           (append arguments (list "--new" "")))
          (expect-sed-edit ws (joined lines) (format nil "'~Dc\\~%~A~%'" line text)
                           (append arguments (list "--new" text)))))))

  (define-row-case (18 "sed -i '/re/d' and grep -v re are edit --match re --new ''"
                       :foreign ("sed" "grep" "mv")) (ws)
    (dolist (entry (list (list (list "a" "b") (list 0) "A")
                         (list (list "a" "b" "c" "d" "e") (list 0 1 2 3 4) "A")
                         (list (list "a b" "c") (list 1) "AB")))
      (destructuring-bind (lines indexes token) entry
        (let* ((hits (marked-indexes indexes (length lines) :keep-one t))
               (content (joined (marked-lines lines token hits)))
               (arguments (list "edit" "a.txt" "--match" token "--new" ""
                                "--expect-count" (princ-to-string (length hits)))))
          (expect-sed-edit ws content (format nil "'/~A/d'" token) arguments)
          (expect-same-edit ws content (list "grep" "mv")
                            (format nil "grep -v ~A o.txt > tmp && mv tmp o.txt && cat o.txt" token)
                            nil arguments)))))

  (define-row-case (19 "sed -i '/re/a|i text' and '1i text' are insert" :foreign ("sed")) (ws)
    (dolist (entry (list (list (list "a" "b") (list 0) "A" "X")
                         (list (list "a" "b" "c") (list 0 1 2) "A" "XYZ")
                         (list (list "a" "b" "c" "d" "e") (list 0 4) "AB" "PQRUV")))
      (destructuring-bind (lines indexes token inserted) entry
        (let* ((hits (marked-indexes indexes (length lines)))
               (content (joined (marked-lines lines token hits)))
               (arguments (list "a.txt" "--match" token "--content" inserted
                                "--expect-count" (princ-to-string (length hits)))))
          (expect-sed-edit ws content (format nil "'/~A/a\\~%~A~%'" token inserted)
                           (list* "insert" "--after" arguments))
          (expect-sed-edit ws content (format nil "'/~A/i\\~%~A~%'" token inserted)
                           (list* "insert" "--before" arguments))
          (expect-sed-edit ws content (format nil "'1i\\~%~A~%'" inserted)
                           (list "insert" "a.txt" "--at" "start" "--content" inserted)))))

  (define-row-case (20 "cat > file and tee are write --stdin" :foreign ("cat" "tee")) (ws)
    (dolist (content (list "" "a" (joined (list "abcdefgh"))
                           (format nil "é日~C~C~%" #\Tab #\Return)))
      (dolist (name (list "a.txt" "b.txt"))
        (let ((path (ws-path ws name)))
          (when (probe-file path)
            (delete-file path))))
      (put ws "o.txt" content)
      (let ((expected-cat (oracle ws (list "cat") "cat o.txt" nil :octets t))
            (expected-tee (oracle ws (list "tee") "tee t.txt > /dev/null && cat t.txt" nil
                                  :stdin content :octets t)))
        (run-ok ws (list "write" "a.txt" "--stdin") :stdin content)
        (run-ok ws (list "write" "b.txt" "--stdin") :stdin content)
        (expect (file-octets ws "a.txt") :to-equalp expected-cat)
        (expect (file-octets ws "b.txt") :to-equalp expected-tee))))

  (define-row-case (20 "echo >> file is insert --at end" :foreign ("echo")) (ws)
    (dolist (entry (list (list (list "" "a") "X")
                         (list (list "a" "b" "c" "d" "e") "ABCDEF")
                         (list (list "abcdef" "b") "Z")))
      (destructuring-bind (lines tail) entry
        (expect-same-edit ws (joined lines) nil
                          (format nil "echo ~A >> o.txt && cat o.txt" tail)
                          nil
                          (list "insert" "a.txt" "--at" "end" "--content" tail)))))

  (define-row-case (20 "cat a b > c is write --content-file a --content-file b" :foreign ("cat")) (ws)
    (dolist (entry (list (list #() #())
                         (list #(1) #(2))
                         (list #(65 66 67 68 69 70 71 72 73 74 75 76 77 78 79 80 81 82 83 84)
                               #(0 128 200 255 65 66 67 68 69 70 71 72 73 74 75 76 77 78 79 80))))
      (destructuring-bind (first-bytes second-bytes) entry
        (put ws "p1" first-bytes)
        (let ((bytes (make-array (+ (length second-bytes) 2))))
          (replace bytes second-bytes)
          (setf (aref bytes (length second-bytes)) 0
                (aref bytes (1+ (length second-bytes))) 255)
          (put ws "p2" bytes))
        (let ((path (ws-path ws "c.bin")))
          (when (probe-file path)
            (delete-file path)))
        (let ((expected (oracle ws (list "cat") "cat p1 p2 > o.bin && cat o.bin" nil :octets t)))
          (run-ok ws (list "write" "c.bin" "--content-file" "p1" "--content-file" "p2"))
          (expect (file-octets ws "c.bin") :to-equalp expected)))))))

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
