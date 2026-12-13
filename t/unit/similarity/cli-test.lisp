(in-package #:aitools.similarity.test)
(defun %run-ok (root arguments)
  (multiple-value-bind (code envelope stream) (aitools.test.support:run-aitools root arguments)
    (expect code :to-equal 0)
    (expect stream :to-equal :stdout)
    envelope))

(describe "staged symlink replacement"
  (it "skips a staged symlink while scanning the target file"
    (aitools.test.support:with-workspace (root state :chdir t)
      (declare (ignore state))
      (dolist (name (list "target.txt" "old.txt"))
        (aitools.test.support:write-text (concatenate 'string root "/" name)
                                         "alpha bravo charlie delta"))
      (let ((tx (aitools.test.support:envelope-value (%run-ok root (list "tx" "begin")) "tx")))
        (%run-ok root (list "rm" "old.txt" "--tx" tx))
        (%run-ok root (list "link" "target.txt" "old.txt" "--tx" tx))
        (let ((result (%run-ok root (list "similar" "pairs" "--min-words" "1" "--tx" tx))))
          (expect (aitools.test.support:envelope-value result "files_scanned") :to-equal 1)
          (expect (aitools.test.support:envelope-value result "units") :to-equal 1))
        (%run-ok root (list "tx" "abort" tx))))))

(describe "similarity scans staged directories"
  (it "finds a new nested file while walking the transaction view"
    (aitools.test.support:with-workspace (root state :chdir t)
      (declare (ignore state))
      (let ((tx (aitools.test.support:envelope-value (%run-ok root (list "tx" "begin")) "tx")))
        (%run-ok root (list "write" "new/nested/note.txt" "--content" "alpha bravo charlie delta" "--tx" tx))
        (let ((disk (%run-ok root (list "similar" "pairs" "--min-words" "1")))
              (staged (%run-ok root (list "similar" "pairs" "--min-words" "1" "--tx" tx))))
          (expect (aitools.test.support:envelope-value disk "files_scanned") :to-equal 0)
          (expect (aitools.test.support:envelope-value staged "files_scanned") :to-equal 1)
          (expect (aitools.test.support:envelope-value staged "units") :to-equal 1))
        (%run-ok root (list "tx" "abort" tx))))))

(describe "similarity rejects a path outside the root"
  (it "reports an invalid argument for each scan command"
    (aitools.test.support:with-workspace (root state :chdir t)
      (declare (ignore state))
      (dolist (command (list "pairs" "phrases" "pool"))
        (multiple-value-bind (code envelope stream)
            (aitools.test.support:run-aitools root (list "similar" command "/"))
          (expect code :to-equal 1)
          (expect stream :to-equal :stderr)
          (expect (aitools.test.support:envelope-value envelope "error" "code") :to-equal "argument.invalid"))))))

(describe "similarity root outside the current directory"
  (it "scans the requested root when no paths are supplied"
    (aitools.test.support:with-workspace (root state)
      (declare (ignore state))
      (aitools.test.support:write-text (concatenate 'string root "/note.txt")
                                       "alpha bravo charlie delta")
      (let ((result (%run-ok root (list "similar" "pairs" "--min-words" "1"))))
        (expect (aitools.test.support:envelope-value result "files_scanned") :to-equal 1)
        (expect (aitools.test.support:envelope-value result "units") :to-equal 1)))))

(describe "staged ignore rules in similarity scans"
  (it "uses the staged ignore file when scanning the transaction view"
    (aitools.test.support:with-workspace (root state :chdir t)
      (declare (ignore state))
      (let ((git-dir (concatenate 'string root "/.git/HEAD")))
        (ensure-directories-exist git-dir)
        (aitools.test.support:write-text git-dir "ref: refs/heads/main"))
      (aitools.test.support:write-text (concatenate 'string root "/keep.txt") "alpha beta gamma delta")
      (aitools.test.support:write-text (concatenate 'string root "/omit.txt") "alpha beta gamma echo")
      (let ((tx (aitools.test.support:envelope-value (%run-ok root (list "tx" "begin")) "tx")))
        (%run-ok root (list "write" ".gitignore" "--content" (format nil "omit.txt~%") "--tx" tx))
        (let ((disk (%run-ok root (list "similar" "pairs" "--glob" "*.txt" "--min-words" "1")))
              (staged (%run-ok root (list "similar" "pairs" "--glob" "*.txt" "--min-words" "1" "--tx" tx))))
          (expect (aitools.test.support:envelope-value disk "files_scanned") :to-equal 2)
          (expect (aitools.test.support:envelope-value staged "files_scanned") :to-equal 1))
        (%run-ok root (list "tx" "abort" tx))))))

(describe "similarity flow defaults"
  (it "returns the expected units and pairs with omitted options"
    (aitools.test.support:with-workspace (root state :chdir t)
      (declare (ignore state))
      (aitools.test.support:write-text
       (concatenate 'string root "/a.txt") "alpha bravo charlie delta echo foxtrot golf hotel india")
      (aitools.test.support:write-text
       (concatenate 'string root "/b.txt") "alpha bravo charlie delta echo foxtrot golf hotel juliet")
      (let ((boundaries (aitools.similarity.composition::make-similarity-dependencies
                         :workspace-host (aitools.workspace.infrastructure:make-host-workspace-boundaries))))
        (dolist (flow (list #'aitools.similarity.application:similar-pairs/k
                            #'aitools.similarity.application:similar-phrases/k
                            #'aitools.similarity.application:similar-pool-eval/k))
          (let ((fields (funcall flow boundaries :root root
                                 :on-ok #'identity
                                 :on-partial (lambda (&rest args) (error "Unexpected partial: ~S" args))
                                 :on-error (lambda (&rest args) (error "Unexpected error: ~S" args)))))
            (expect (cdr (assoc "files_scanned" fields :test #'equal)) :to-equal 2)
            (expect (length (cdr (assoc "pairs" fields :test #'equal))) :to-equal 1)
            (let* ((pair (first (cdr (assoc "pairs" fields :test #'equal))))
                   (members (aitools.protocol.domain:json-object-members pair))
                   (a (cdr (assoc "a" members :test #'equal)))
                   (b (cdr (assoc "b" members :test #'equal))))
              (if a
                  (progn
                    (expect (cdr (assoc "text" (aitools.protocol.domain:json-object-members a) :test #'equal))
                            :to-equal "alpha bravo charlie delta echo foxtrot golf hotel india")
                    (expect (cdr (assoc "text" (aitools.protocol.domain:json-object-members b) :test #'equal))
                            :to-equal "alpha bravo charlie delta echo foxtrot golf hotel juliet"))
                  (progn
                    (expect (cdr (assoc "a_path" members :test #'equal)) :to-equal "a.txt")
                    (expect (cdr (assoc "b_path" members :test #'equal)) :to-equal "b.txt")
                    (let* ((runs (cdr (assoc "runs" members :test #'equal)))
                           (run (aitools.protocol.domain:json-object-members (first runs))))
                      (expect (length runs) :to-equal 1)
                      (expect (cdr (assoc "text" run :test #'equal))
                              :to-equal "alpha bravo charlie delta echo foxtrot golf hotel")))))
            (when (eq flow #'aitools.similarity.application:similar-pairs/k)
              (expect (cdr (assoc "units" fields :test #'equal)) :to-equal 2))))))))

(describe "similarity path extension"
  (it "treats a dot in a directory as distinct from a file extension"
    (aitools.test.support:with-workspace (root state :chdir t)
      (declare (ignore state))
      (let ((path (concatenate 'string root "/v1.2/note")))
        (ensure-directories-exist path)
        (aitools.test.support:write-text path "alpha beta gamma delta")
        (let ((result (%run-ok root (list "similar" "pairs" "v1.2/note" "--min-words" "1"))))
          (expect (aitools.test.support:envelope-value result "files_scanned") :to-equal 1)
          (expect (aitools.test.support:envelope-value result "units") :to-equal 1))))))

(describe "similarity workspace failures"
  (it "reports a missing workspace root"
    (aitools.test.support:with-workspace (root state :chdir t)
      (declare (ignore state))
      (dolist (command (list "pairs" "phrases" "pool"))
        (multiple-value-bind (code envelope stream)
            (aitools.test.support:run-aitools
             (concatenate 'string root "/absent") (list "similar" command))
          (expect code :to-equal 1)
          (expect stream :to-equal :stderr)
          (expect (aitools.test.support:envelope-value envelope "error" "code")
                  :to-equal "input.not-found")))))
  (it "skips a file that becomes unreadable after discovery"
    (aitools.test.support:with-workspace (root state :chdir t)
      (declare (ignore state))
      (aitools.test.support:write-text (concatenate 'string root "/unreadable.txt") "alpha beta")
      (let* ((real-host (aitools.workspace.infrastructure:make-host-workspace-boundaries))
             (reader (cl-boundary-kit:boundary-context-require real-host :workspace-read-octets))
             (host (cl-boundary-kit:boundary-context-with
                    real-host :workspace-read-octets
                    (lambda (path &rest args)
                      (if (search "/unreadable.txt" path)
                          nil
                          (apply reader path args)))))
             (boundaries (aitools.similarity.composition::make-similarity-dependencies :workspace-host host)))
        (aitools.similarity.application::%scan/k
         boundaries (list "unreadable.txt") root nil :sentence 1 nil nil nil nil nil
         :on-error (lambda (&rest args) (error "Unexpected scan error: ~S" args))
         :on-scanned
         (lambda (units files skipped)
           (expect units :to-be nil)
           (expect files :to-equal 0)
           (expect (length skipped) :to-equal 1)
           (let ((members (aitools.protocol.domain:json-object-members (first skipped))))
             (expect (cdr (assoc "path" members :test #'equal)) :to-equal "unreadable.txt")
             (expect (cdr (assoc "reason" members :test #'equal)) :to-equal "unreadable"))))))))

(describe "similarity scan errors"
  (it "reports missing input paths for every scan command"
    (aitools.test.support:with-workspace (root state :chdir t)
      (declare (ignore state))
      (aitools.test.support:write-text (concatenate 'string root "/labels.jsonl") "")
      (dolist (args (list (list "pairs") (list "phrases") (list "pool")
                          (list "eval" "--labels" "labels.jsonl")))
        (multiple-value-bind (code envelope stream)
            (aitools.test.support:run-aitools root (append (list "similar") args (list "missing.txt")))
          (expect code :to-equal 1)
          (expect stream :to-equal :stderr)
          (expect (aitools.test.support:envelope-value envelope "error" "code") :to-equal "input.not-found")))))
  (it "rejects an invalid scan language"
    (aitools.test.support:with-workspace (root state :chdir t)
      (declare (ignore state))
      (dolist (command (list "pairs" "phrases" "pool"))
        (multiple-value-bind (code envelope stream)
            (aitools.test.support:run-aitools root (list "similar" command "--lang" "not-a-language"))
          (expect code :to-equal 1)
          (expect stream :to-equal :stderr)
          (expect (aitools.test.support:envelope-value envelope "error" "code") :to-equal "argument.invalid"))))))

(describe "similar pairs through the CLI"
  (it "reads staged file contents through a transaction"
    (aitools.test.support:with-workspace (root state :chdir t)
      (declare (ignore state))
      (aitools.test.support:write-text (concatenate 'string root "/a.txt") "red orange yellow green blue indigo violet bright")
      (aitools.test.support:write-text (concatenate 'string root "/b.txt") "quiet planets orbit distant solar systems tonight")
      (let* ((tx (aitools.test.support:envelope-value (%run-ok root '("tx" "begin")) "tx"))
             (staged "red orange yellow green blue indigo violet dark"))
        (%run-ok root (list "edit" "b.txt" "--old" "quiet planets orbit distant solar systems tonight" "--new" staged "--tx" tx))
        (let ((disk (%run-ok root '("similar" "pairs" "--min" "0.5")))
              (view (%run-ok root (list "similar" "pairs" "--min" "0.5" "--tx" tx))))
          (expect (length (aitools.test.support:envelope-value disk "pairs")) :to-equal 0)
          (expect (length (aitools.test.support:envelope-value view "pairs")) :to-equal 1))))))

(describe "similar pairs regression cases"
  (it "uses exact decimal boundaries and rejects other numeric syntax"
    (aitools.test.support:with-workspace (root state :chdir t)
      (declare (ignore state))
      (aitools.test.support:write-text (concatenate 'string root "/a.txt") "alpha bravo charlie delta")
      (aitools.test.support:write-text (concatenate 'string root "/b.txt") "alpha bravo charlie echo")
      (dolist (minimum '("0.5" "0.6" ".6" "0.6000"))
        (let ((result (%run-ok root (list "similar" "pairs" "a.txt" "b.txt" "--min-words" "4" "--min" minimum))))
          (expect (length (aitools.test.support:envelope-value result "pairs")) :to-equal 1)))
      (dolist (minimum '("" "." "1." "-0.1" "1.01" "3/5" "6e-1" "#.(+ 1 1)"))
        (multiple-value-bind (code envelope stream)
            (aitools.test.support:run-aitools root (list "similar" "pairs" "--min" minimum))
          (expect code :to-equal 1)
          (expect stream :to-equal :stderr)
          (expect (aitools.test.support:envelope-value envelope "error" "code") :to-equal "argument.invalid")))))
  (it "accepts a bracket in markdown paths for both commands"
    (aitools.test.support:with-workspace (root state :chdir t)
      (declare (ignore state))
      (aitools.test.support:write-text (concatenate 'string root "/a[.md") "alpha bravo charlie delta")
      (dolist (command '("pairs" "phrases"))
        (let ((result (%run-ok root (list "similar" command "a[.md"))))
          (expect (aitools.test.support:envelope-value result "files_scanned") :to-equal 1)))))
  (it "includes newly staged files with newer"
    (aitools.test.support:with-workspace (root state :chdir t)
      (declare (ignore state))
      (let ((tx (aitools.test.support:envelope-value (%run-ok root '("tx" "begin")) "tx")))
        (%run-ok root (list "write" "sub/new.txt" "--content" "alpha bravo charlie delta" "--tx" tx))
        (let ((result (%run-ok root (list "similar" "pairs" "--tx" tx "--newer" "1h" "--min" "0"))))
          (expect (aitools.test.support:envelope-value result "files_scanned") :to-equal 1))
        (%run-ok root (list "tx" "abort" tx)))))
  (it "reports a missing transaction"
    (aitools.test.support:with-workspace (root state :chdir t)
      (declare (ignore state))
      (multiple-value-bind (code envelope stream)
          (aitools.test.support:run-aitools root '("similar" "pairs" "--tx" "tx-does-not-exist"))
        (expect code :to-equal 1)
        (expect stream :to-equal :stderr)
        (expect (aitools.test.support:envelope-value envelope "error" "code") :to-equal "input.not-found")))))

(describe "binary scan input"
  (it "reports binary files as skipped"
    (aitools.test.support:with-workspace (root state :chdir t)
      (declare (ignore state))
      (aitools.test.support:write-bytes (concatenate 'string root "/data.bin")
                                        (make-array 4 :element-type '(unsigned-byte 8) :initial-contents '(0 1 2 3)))
      (let* ((result (%run-ok root '("similar" "pairs" "data.bin")))
             (skipped (aitools.test.support:envelope-value result "skipped")))
        (expect (length skipped) :to-equal 1)
        (expect (aitools.test.support:envelope-value (aref skipped 0) "reason") :to-equal "binary")))))

(describe "staged modification time filtering"
  (it "includes touched and new files and excludes untouched old files"
    (aitools.test.support:with-workspace (root state :chdir t)
      (declare (ignore state))
      (dolist (name '("old.txt" "untouched.txt"))
        (aitools.test.support:write-text (concatenate 'string root "/" name) "alpha bravo charlie delta epsilon zeta")
        (%run-ok root (list "touch" name "--mtime" "@1000000000")))
      (let* ((tx (aitools.test.support:envelope-value (%run-ok root '("tx" "begin")) "tx"))
             (now (format nil "@~D" (aitools.kernel.domain:universal-time-to-unix-seconds (get-universal-time)))))
        (%run-ok root (list "touch" "old.txt" "--mtime" now "--tx" tx))
        (%run-ok root (list "write" "new.txt" "--content" "alpha bravo charlie delta epsilon zeta" "--tx" tx))
        (dolist (case '(("old.txt" 1) ("new.txt" 1) ("untouched.txt" 0)))
          (let ((result (%run-ok root (list "similar" "pairs" (first case) "--tx" tx "--newer" "1h" "--min" "0"))))
            (expect (aitools.test.support:envelope-value result "files_scanned") :to-equal (second case))))
        (%run-ok root (list "tx" "abort" tx))))))
