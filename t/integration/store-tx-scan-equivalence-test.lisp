(in-package #:aitools.store.test)

(defun tx-scan-file-entries (envelope)
  (map 'list
       (lambda (entry)
         (mapcar
          (lambda (key)
            (gethash key entry))
          '("path" "kind" "size" "mode" "mtime")))
       (gethash "items" envelope)))

(describe "transaction scan equivalence"
          (it
           "matches committed file attributes after writes, deletion and chmod"
           (call-with-cli-store
            (lambda (root store)
              (put-file store "changed.txt" "old")
              (put-file store "removed.txt" "gone")
              (let ((tx (begin store)))
                (expect
                 (stage store
                        tx
                        (list
                         (write-file-request "changed.txt"
                                             (bytes "longer staged text"))
                         (delete-request "removed.txt")
                         (write-file-request "deep/child/new.txt" (bytes "new"))))
                 :to-be
                 1)
                (expect
                 (stage store tx (list (chmod-request "changed.txt" #o750)))
                 :to-be
                 2)
                (multiple-value-bind (before-code before)
                    (run-cli root
                             "find"
                             "*"
                             root
                             "--no-ignore"
                             "--type"
                             "file"
                             "--limit"
                             "100"
                             "--tx"
                             tx)
                  (progn
                    (expect before-code :to-be 0)
                    (expect (> (length (tx-scan-file-entries before)) 0)
                            :to-be
                            t)
                    (expect
                     (find-if
                      (lambda (entry)
                        (search "changed.txt" (first entry)))
                      (tx-scan-file-entries before))
                     :not
                     :to-be
                     nil)
                    (expect
                     (find-if
                      (lambda (entry)
                        (search "new.txt" (first entry)))
                      (tx-scan-file-entries before))
                     :not
                     :to-be
                     nil))
                  (sleep 2)
                  (expect (commit-tx store tx) :to-be :committed)
                  (multiple-value-bind (after-code after)
                      (run-cli root
                               "find"
                               "*"
                               root
                               "--no-ignore"
                               "--type"
                               "file"
                               "--limit"
                               "100")
                    (expect after-code :to-be 0)
                    (expect (tx-scan-file-entries before)
                            :to-equal
                            (tx-scan-file-entries after))
                    (expect (disk-text store "changed.txt")
                            :to-equal
                            "longer staged text")
                    (expect (disk-text store "deep/child/new.txt")
                            :to-equal
                            "new")
                    (expect (disk-text store "removed.txt") :to-be :absent)))))))
          (it "matches staged symlink size and mode after commit"
              (call-with-cli-store
               (lambda (root store)
                 (put-file store "あ.txt" "target")
                 (let ((tx (begin store)))
                   (expect
                    (stage store tx (list (symlink-request "link" "あ.txt")))
                    :to-be
                    1)
                   (multiple-value-bind (before-code before)
                       (run-cli root
                                "find"
                                "*"
                                root
                                "--no-ignore"
                                "--type"
                                "symlink"
                                "--tx"
                                tx)
                     (expect before-code :to-be 0)
                     (let ((entries (tx-scan-file-entries before)))
                       (expect (length entries) :to-be 1)
                       (expect (search "link" (first (first entries)))
                               :not
                               :to-be
                               nil)
                       (expect (third (first entries)) :to-be 7)
                       (expect (commit-tx store tx) :to-be :committed)
                       (multiple-value-bind (after-code after)
                           (run-cli root
                                    "find"
                                    "*"
                                    root
                                    "--no-ignore"
                                    "--type"
                                    "symlink")
                         (expect after-code :to-be 0)
                         (expect
                          (mapcar
                           (lambda (entry)
                             (subseq entry 0 4))
                           entries)
                          :to-equal
                          (mapcar
                           (lambda (entry)
                             (subseq entry 0 4))
                           (tx-scan-file-entries after)))))))))))

(defun call-with-umask (mask function)
  (let ((previous (sb-posix:umask mask)))
    (unwind-protect (funcall function)
      (sb-posix:umask previous))))

(defun find-entry-attributes (root &rest arguments)
  "Path, kind, size and mode of every entry `find` reports below ROOT."
  (multiple-value-bind (code envelope)
      (apply #'run-cli root "find" "*" root "--no-ignore" "--limit" "100" arguments)
    (expect code :to-be 0)
    (mapcar (lambda (entry) (subseq entry 0 4)) (tx-scan-file-entries envelope))))

(defun entry-mode-at (path entries)
  (fourth (find path entries :key #'first :test #'string=)))

(defun expect-new-entry-modes-kept (mask directory-mode)
  (call-with-cli-store
   (lambda (root store)
     (put-file store "kept/old.txt" "old")
     (sb-posix:chmod (disk-path store "kept") #o711)
     (call-with-umask
      mask
      (lambda ()
        (let ((tx (begin store)))
          (expect (stage store tx
                         (list (write-file-request "deep/nested/new.txt" (bytes "new"))
                               (write-file-request "kept/new.txt" (bytes "new"))
                               (write-file-request "tool.sh" (bytes "run") :mode #o750)
                               (mkdir-request "empty")
                               (mkdir-request "shared" :mode #o775)))
                  :to-be 1)
          (let ((before (find-entry-attributes root "--tx" tx)))
            (expect (commit-tx store tx) :to-be :committed)
            (let ((after (find-entry-attributes root)))
              (expect before :to-equal after)
              (loop for (path mode) in `(("deep" ,directory-mode)
                                         ("deep/nested" ,directory-mode)
                                         ("empty" ,directory-mode)
                                         ("shared" "0775")
                                         ("kept" "0711")
                                         ("tool.sh" "0750")
                                         ("deep/nested/new.txt" "0644"))
                    do (expect (entry-mode-at path after) :to-equal mode))))))))))

(describe "transaction scan modes of new entries"
  (it "match the committed modes under umask 022"
    (expect-new-entry-modes-kept #o022 "0755"))
  (it "match the committed modes under umask 077"
    (expect-new-entry-modes-kept #o077 "0700")))
