(in-package #:aitools.journal.test)

(defun numbered-lines (count)
  (format nil "~{line-~D~%~}" (loop for i below count collect i)))

(defun envelope-keys (object)
  (sort (loop for key being the hash-keys of object collect key) #'string<))

(defun run-journal-write (root arguments)
  "The successful envelope of a journal write and its only change."
  (multiple-value-bind (code envelope) (apply #'run-aitools "--root" root arguments)
    (expect code :to-be 0)
    (expect (length (envelope-value envelope "changes")) :to-be 1)
    (values envelope (aref (envelope-value envelope "changes") 0))))

(defun expect-only-diffs-omitted (root full-arguments compact-arguments)
  "Both runs must cut their diff at one line unless --no-diff omits it."
  (multiple-value-bind (full full-change)
      (run-journal-write root (append full-arguments (list "--max-diff-lines" "1")))
    (multiple-value-bind (compact compact-change)
        (run-journal-write root (append compact-arguments (list "--max-diff-lines" "1" "--no-diff")))
      (expect (envelope-value full-change "diff_truncated") :to-be t)
      (expect (envelope-keys compact-change)
              :to-equal (remove-if (lambda (key) (member key '("diff" "diff_truncated") :test #'string=))
                                   (envelope-keys full-change)))
      (expect (envelope-keys compact)
              :to-equal (remove "next_commands" (envelope-keys full) :test #'string=))
      (values full compact))))

(defun recorded-op (root envelope)
  "(VALUES argv diff) that `diff --op` shows for the op ENVELOPE reports."
  (let ((shown (nth-value 1 (run-aitools "--root" root "diff" "--op" (envelope-value envelope "op_id")))))
    (values (coerce (envelope-value shown "argv") 'list)
            (envelope-value (aref (envelope-value shown "changes") 0) "diff"))))

(defun expect-recorded-whole (root full compact compact-argv)
  (let ((full-diff (nth-value 1 (recorded-op root full))))
    (multiple-value-bind (argv diff) (recorded-op root compact)
      (expect argv :to-equal compact-argv)
      (expect (search "line-4" diff) :to-be-truthy)
      (expect diff :to-equal full-diff))))

(describe "aitools journal writes with --no-diff"
  (it "omits the diffs of tx commit and leaves its journal record whole"
    (call-with-cli-workspace
     (lambda (root store)
       (flet ((staged-tx (path)
                (let ((tx (begin store)))
                  (stage-append store tx path (numbered-lines 5))
                  tx)))
         (let ((first (staged-tx "a.txt")) (second (staged-tx "b.txt")))
           (multiple-value-bind (full compact)
               (expect-only-diffs-omitted root (list "tx" "commit" first) (list "tx" "commit" second))
             (expect (disk-text store "b.txt") :to-equal (numbered-lines 5))
             (expect-recorded-whole root full compact (list "tx" "commit" second))))))))

  (it "omits the diffs of undo and leaves its journal record whole"
    (call-with-cli-workspace
     (lambda (root store)
       (let ((first (write-op store "a.txt" (numbered-lines 5)))
             (second (write-op store "b.txt" (numbered-lines 5))))
         (multiple-value-bind (full compact)
             (expect-only-diffs-omitted root (list "undo" first) (list "undo" second))
           (expect (disk-text store "b.txt") :to-be :absent)
           (expect-recorded-whole root full compact (list "undo" second)))))))

  (it "omits the diffs of undo --dry-run"
    (call-with-cli-workspace
     (lambda (root store)
       (let* ((op (write-op store "a.txt" (numbered-lines 5)))
              (arguments (list "undo" op "--dry-run"))
              (compact (nth-value 1 (expect-only-diffs-omitted root arguments arguments))))
         (expect (envelope-value compact "dry_run") :to-be t)
         (expect (disk-text store "a.txt") :to-equal (numbered-lines 5))))))

  (it "keeps --no-diff off the commands that only show a diff"
    (call-with-cli-workspace
     (lambda (root store)
       (let ((tx (begin store)) (op (write-op store "a.txt" "a")))
         (dolist (arguments (list (list "tx" "diff" tx) (list "diff" "--op" op)))
           (expect (apply #'run-aitools "--root" root arguments) :to-be 0)
           (multiple-value-bind (code envelope)
               (apply #'run-aitools "--root" root (append arguments (list "--no-diff")))
             (expect code :to-be 1)
             (expect (envelope-value envelope "error" "code") :to-equal "argument.invalid"))))))))
