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
