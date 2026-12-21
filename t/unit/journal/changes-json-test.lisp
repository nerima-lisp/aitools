;;;;
;;;; The shared write-output renderer in AITOOLS.STORE.DOMAIN (changes-json.lisp),
;;;; which the journal writer owns: `changes[]`, per-change diff truncation,
;;;; the op_id / tx / dry_run variants and `next_commands`.
(in-package #:aitools.journal.test)

(defun %result (path action before-text after-text &key from binary)
  "A CHANGE-RESULT from BEFORE-TEXT to AFTER-TEXT (NIL = absent)."
  (flet ((octets (text) (and text (if binary (concatenate 'aitools.store.domain:octets (bytes text) #(0)) (bytes text))))
         (state (octets) (if octets
                             (aitools.store.domain:file-state (aitools.kernel.domain:content-hash octets) #o644)
                             (aitools.store.domain:absent-state))))
    (let ((before (octets before-text)) (after (octets after-text)))
      (aitools.store.domain:make-change-result
       :path path :action action :from from
       :before (state before) :after (state after)
       :before-content before :after-content after))))

(defun %lines (count)
  (format nil "~{line ~D~%~}" (loop for i from 1 to count collect i)))
(defun %change-hashes-p (change before after)
  (and (equal (member-value change "hash_before") (aitools.kernel.domain:content-hash (bytes before)))
       (equal (member-value change "hash_after") (aitools.kernel.domain:content-hash (bytes after)))))
(defun %diff-matches-p (actual expected) (equal actual expected))
(defun %diff-crlf-p (diff text)
  (not (null (search (format nil "+~A~C" text #\Return) diff))))

(describe "aitools.store changes->json"
  (progn (cl-weave:it-property "renders generated text changes with hashes and hunks" ((path (cl-weave:gen-string :min-length 1 :max-length 30 :alphabet "ab.txt漢é"))
       (old (cl-weave:gen-string :min-length 1 :max-length 20 :alphabet (format nil "two2漢é~C~C" #\Return #\Tab)))
       (new (cl-weave:gen-string :min-length 1 :max-length 20 :alphabet (format nil "two2漢é~C~C" #\Return #\Tab)))) (let* ((before (format nil "one~%~A~%" old))
           (after (format nil "one~%~A~%" new))
           (change (first (aitools.store.domain:changes->json
                           (list (%result path :modified before after))))))
      (expect (member-value change "path") :to-equal path)
      (expect (%change-hashes-p change before after) :to-be t)
      (expect (member-value change "hash_after") :to-equal (aitools.kernel.domain:content-hash (bytes after)))
      (expect (member-value change "diff")
              :to-equal (if (equal old new) ""
                            (format nil "@@ -1,2 +1,2 @@~% one~%-~A~%+~A~%" old new))))) (it "renders generated text changes with hashes and hunks broken reverses before and after hashes"
    (let ((render (lambda (before after)
                    (first (aitools.store.domain:changes->json (list (%result "a" :modified before after))))))
          (broken (lambda (before after)
                    (first (aitools.store.domain:changes->json (list (%result "a" :modified after before)))))))
      (dolist (pair '(("old" "new") ("one" "two")))
        (let ((before (first pair)) (after (second pair)))
          (expect (%change-hashes-p (funcall render before after) before after) :to-be t)
          (expect (%change-hashes-p (funcall broken before after) before after) :to-be-falsy))))))
  (it "orders the fields, names the modified action and renders no diff for equal input"
    (let* ((change (first (aitools.store.domain:changes->json
                           (list (%result "a.txt" :modified "a" "b")))))
           (same (first (aitools.store.domain:changes->json
                         (list (%result "a.txt" :modified "a" "a"))))))
      (expect (mapcar #'car (json-alist change))
              :to-equal '("path" "action" "hash_before" "hash_after" "diff"))
      (expect (member-value change "action") :to-equal "modified")
      (expect (member-value same "diff") :to-equal "")))
  (it "renders a null before hash for a created file"
    (let ((change (first (aitools.store.domain:changes->json
                          (list (%result "n" :created nil "x"))))))
      (expect (member-value change "hash_before") :to-be json-kit:+json-null+)))
  (progn (cl-weave:it-property "renders created text including empty and multiline input" ((text (cl-weave:gen-string :min-length 0 :max-length 20
                                  :alphabet (format nil "abcx漢é~%~C~C" #\Return #\Tab)))) (let* ((change (first (aitools.store.domain:changes->json (list (%result "n" :created nil text)))))
           (length (length text))
           (final-newline (and (plusp length) (char= (char text (1- length)) #\Newline)))
           (lines (+ (count #\Newline text) (if (and (plusp length) (not final-newline)) 1 0)))
           (expected
             (if (zerop length) ""
                 (with-output-to-string (out)
                   (format out "@@ -0,0 +1,~D @@~%" lines)
                   (loop for start = 0 then (1+ end)
                         for end = (position #\Newline text :start start)
                         while (< start length)
                         do (format out "+~A~%" (subseq text start end))
                         unless end do (format out "\\ No newline at end of file~%")
                         while end)))))
      (expect (member-value change "hash_after") :to-equal (aitools.kernel.domain:content-hash (bytes text)))
      (expect (%diff-matches-p (member-value change "diff") expected) :to-be t))) (it "renders created text including empty and multiline input broken omits added lines"
    (let* ((render (lambda (text)
                     (member-value (first (aitools.store.domain:changes->json
                                           (list (%result "n" :created nil text)))) "diff")))
           (broken (lambda (text) (remove #\+ (funcall render text)))))
      (dolist (case (list (list "a" (format nil "@@ -0,0 +1,1 @@~%+a~%~C No newline at end of file~%" #\\))
                          (list (format nil "a~%b~%") (format nil "@@ -0,0 +1,2 @@~%+a~%+b~%"))))
        (expect (%diff-matches-p (funcall render (first case)) (second case)) :to-be t)
        (expect (%diff-matches-p (funcall broken (first case)) (second case)) :to-be-falsy)))))
  (progn (cl-weave:it-property "shows generated LF to CRLF changes" ((text (cl-weave:gen-string :min-length 1 :max-length 20 :alphabet "abc漢é"))) (let ((change (first (aitools.store.domain:changes->json
                          (list (%result "e" :modified (format nil "~A~%" text)
                                         (format nil "~A~C~%" text #\Return)))))))
      (expect (%diff-crlf-p (member-value change "diff") text) :to-be t))) (it "shows generated LF to CRLF changes broken normalizes carriage returns"
    (let* ((render (lambda (text)
                     (member-value
                      (first (aitools.store.domain:changes->json
                              (list (%result "e" :modified (format nil "~A~%" text)
                                             (format nil "~A~C~%" text #\Return)))))
                      "diff")))
           (broken (lambda (text) (remove #\Return (funcall render text)))))
      (dolist (text (list "a" "漢" "ab"))
        (expect (%diff-crlf-p (funcall render text) text) :to-be t)
        (expect (%diff-crlf-p (funcall broken text) text) :to-be-falsy)))))
  (it "omits diffs for binary content, moves, and mode changes"
    (dolist (case (list (list (%result "b.bin" :modified "a" "b" :binary t) "modified")
                        (list (%result "to.txt" :moved nil "same" :from "from.txt") "moved")
                        (list (%result "mode.txt" :mode-changed "a" "a") "mode-changed")))
      (let ((change (first (aitools.store.domain:changes->json (list (first case))))))
        (expect (member-value change "diff" :none) :to-be :none)
        (expect (member-value change "action") :to-equal (second case)))))
  (cl-weave:it-property "retains a generated move source"
      ((source (cl-weave:gen-string :min-length 1 :max-length 30 :alphabet "from.txt漢é")))
    (let ((change (first (aitools.store.domain:changes->json
                          (list (%result "to.txt" :moved nil "same" :from source))))))
      (expect (member-value change "from") :to-equal source)))
  (it "cuts exactly above each limit and leaves the boundary unmarked"
    (loop for count from 1 to 10 do
      (loop for limit from 0 to (+ count 2) do
        (multiple-value-bind (changes longest)
            (aitools.store.domain:changes->json (list (%result "big" :created nil (%lines count)))
                                                :max-diff-lines limit)
          (let* ((change (first changes)) (total (1+ count)) (cut (> total limit)))
            (expect (count #\Newline (member-value change "diff")) :to-be (min total limit))
            (expect (member-value change "diff_truncated" :none) :to-be (if cut t :none))
            (expect longest :to-be (and cut total)))))))
  (it "checks the default diff limit from 198 through 202 lines"
    (loop for total from 198 to 202 do
      (multiple-value-bind (changes longest)
          (aitools.store.domain:changes->json
           (list (%result "big" :created nil (%lines (1- total)))))
        (let* ((change (first changes))
               (cut (> total 200)))
          (expect (count #\Newline (member-value change "diff")) :to-be (min total 200))
          (expect (member-value change "diff_truncated" :none) :to-be (if cut t :none))
          (expect longest :to-be (and cut total)))))))

(describe "aitools.store write-result-fields"
  (cl-weave:it-property "returns the generated operation and transaction references for cut diffs"
      ((count (cl-weave:gen-integer :min 200 :max 300))
       (op (cl-weave:gen-string :min-length 1 :max-length 20 :alphabet "op-x123"))
       (tx (cl-weave:gen-string :min-length 1 :max-length 20 :alphabet "tx-123"))
       (tx-op (cl-weave:gen-integer :min 0 :max 1000)))
    (let* ((results (list (%result "big" :created nil (%lines count))))
           (committed (aitools.store.domain:write-result-fields results :op-id op))
           (staged (aitools.store.domain:write-result-fields results :tx tx :tx-op tx-op)))
      (expect (field committed "op_id") :to-equal op)
      (expect (field committed "next_commands") :to-equal (list (format nil "aitools diff --op ~A" op)))
      (expect (field staged "tx") :to-equal tx)
      (expect (field staged "tx_op") :to-be tx-op)
      (expect (field staged "next_commands")
              :to-equal (list (format nil "aitools tx diff ~A --max-diff-lines ~D" tx (1+ count))))))
  (it "uses the fields for committed, staged, and dry-run writes"
    (let* ((results (list (%result "big.txt" :created nil (%lines 300))))
           (committed (aitools.store.domain:write-result-fields results :op-id "op-x"))
           (staged (aitools.store.domain:write-result-fields results :tx "tx-1" :tx-op 3))
           (dry (aitools.store.domain:write-result-fields results :dry-run t)))
      (expect (mapcar #'car committed) :to-equal '("changes" "op_id" "next_commands"))
      (expect (mapcar #'car staged) :to-equal '("changes" "tx" "tx_op" "next_commands"))
      (expect (mapcar #'car dry) :to-equal '("changes" "dry_run"))
      (expect (field dry "dry_run") :to-be t)))
  (it "omits next commands for diffs within the limit"
    (dolist (text (cons "a" (loop for count from 1 to 10 collect (%lines count))))
      (let ((fields (aitools.store.domain:write-result-fields
                     (list (%result "a" :created nil text)) :op-id "op-x")))
        (expect (mapcar #'car fields) :to-equal '("changes" "op_id"))
        (expect (field fields "op_id") :to-equal "op-x")))))

