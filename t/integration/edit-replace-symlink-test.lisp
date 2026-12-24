(in-package #:aitools.edit.test)

(describe "aitools replace without scan limits on a named symlink leading outside the workspace"
  (it-each (("src" "l") ("src" "ld") ("l" nil))
      "refuses ~A ~A without writing"
      (first-path second-path)
    (call-with-cli-workspace
     (lambda ()
       (let* ((outside-directory (concatenate 'string *root* "/../outside-dir"))
              (outside (concatenate 'string outside-directory "/outside.txt")))
         (ensure-directories-exist (sb-ext:parse-native-namestring outside))
         (with-open-file (out outside :direction :output :if-exists :supersede)
           (write-string "a" out))
         (unwind-protect
              (progn
                (put "src/in.txt" "a")
                (sb-posix:symlink "../outside-dir/outside.txt" (disk "l"))
                (sb-posix:symlink "../outside-dir" (disk "ld"))
                (multiple-value-bind (code envelope)
                    (apply #'run-aitools "replace" "a" "b"
                           (append (remove nil (list first-path second-path))
                                   (list "--expect-count" "1")))
                  (expect code :to-be 1)
                  (expect (envelope-value envelope "error" "code")
                          :to-equal "refusal.outside-workspace"))
                (expect (uiop:read-file-string outside) :to-equal "a")
                (expect (text "src/in.txt") :to-equal "a"))
           (delete-file outside)
           (sb-posix:rmdir outside-directory))))))

  (it "still passes over an outward symlink found while walking a named directory"
    (call-with-cli-workspace
     (lambda ()
       (let ((outside (concatenate 'string *root* "/../outside.txt")))
         (with-open-file (out outside :direction :output :if-exists :supersede)
           (write-string "a" out))
         (unwind-protect
              (progn
                (put "src/in.txt" "a")
                (sb-posix:symlink "../../outside.txt" (disk "src/l"))
                (expect (run-aitools "replace" "a" "b" "src" "--expect-count" "1") :to-be 0)
                (expect (text "src/in.txt") :to-equal "b")
                (expect (uiop:read-file-string outside) :to-equal "a"))
           (delete-file outside)))))))

(describe "aitools replace naming a symlink that stays inside the workspace"
  (it "does not refuse it"
    (call-with-cli-workspace
     (lambda ()
       (put "src/in.txt" "a")
       (put "other.txt" "a")
       (sb-posix:symlink "other.txt" (disk "l"))
       (expect (run-aitools "replace" "a" "b" "src" "l" "--expect-count" "1") :to-be 0)
       (expect (text "src/in.txt") :to-equal "b")))))
