(in-package #:aitools.workspace.test)

(describe "git config generated unsupported paths and malformed text"
  (it-property "preserves unsupported tilde user paths"
    ((user (gen-string :min-length 1 :max-length 24 :alphabet "abcdefghijklmnopqrstuvwxyz"))
     (name (gen-string :min-length 1 :max-length 24 :alphabet "abcdefghijklmnopqrstuvwxyz"))
     (home (gen-string :min-length 1 :max-length 24 :alphabet "abcdefghijklmnopqrstuvwxyz")))
    (let ((path (format nil "~~~A/~A" user name)))
      (expect (expand-config-path path (format nil "/home/~A" home)) :to-equal path)))
  (it-property "keeps empty paths empty for generated home directories"
    ((home (gen-string :min-length 1 :max-length 24 :alphabet "abcdefghijklmnopqrstuvwxyz")))
    (expect (expand-config-path "" (format nil "/home/~A" home)) :to-equal ""))
  (it "replaces every invalid standalone high byte after each ASCII byte"
    (loop for prefix from 0 to 127
          do (loop for byte from 128 to 255
                   for decoded = (decode-git-text (vector prefix byte))
                   do (expect decoded :to-equal
                              (coerce (vector (code-char prefix) (code-char 65533)) (quote string)))))))
(defun index-paths-roundtrip (left middle right version hash-size)
  (let* ((paths (list (concatenate 'string "a/" left)
                      (format nil "a/~A/~A" left right)
                      (concatenate 'string "b/" middle)
                      (concatenate 'string "a/" left)
                      (concatenate 'string "c/" right)
                      right))
         (expected (sort (remove-duplicates (copy-list paths) :test #'string=) #'string<)))
    (equal (coerce (parse-git-index-paths
                    (index-octets paths :version version :extended (= version 3)
                                  :hash-size hash-size)
                    :hash-size hash-size)
                   'list)
           expected)))
(describe "git index format combinations"
  (it-property "sorts and deduplicates version 2 paths with 20-byte hashes"
    ((left (gen-string :min-length 1 :max-length 24 :alphabet "abcxyz0123456789._-"))
     (middle (gen-string :min-length 1 :max-length 24 :alphabet "abcxyz0123456789._-"))
     (right (gen-string :min-length 1 :max-length 24 :alphabet "abcxyz0123456789._-")))
    (expect (index-paths-roundtrip left middle right 2 20) :to-be-truthy))
  (it-property "sorts and deduplicates version 2 paths with 32-byte hashes"
    ((left (gen-string :min-length 1 :max-length 24 :alphabet "abcxyz0123456789._-"))
     (middle (gen-string :min-length 1 :max-length 24 :alphabet "abcxyz0123456789._-"))
     (right (gen-string :min-length 1 :max-length 24 :alphabet "abcxyz0123456789._-")))
    (expect (index-paths-roundtrip left middle right 2 32) :to-be-truthy))
  (it-property "sorts and deduplicates version 3 paths with 20-byte hashes"
    ((left (gen-string :min-length 1 :max-length 24 :alphabet "abcxyz0123456789._-"))
     (middle (gen-string :min-length 1 :max-length 24 :alphabet "abcxyz0123456789._-"))
     (right (gen-string :min-length 1 :max-length 24 :alphabet "abcxyz0123456789._-")))
    (expect (index-paths-roundtrip left middle right 3 20) :to-be-truthy))
  (it-property "sorts and deduplicates version 3 paths with 32-byte hashes"
    ((left (gen-string :min-length 1 :max-length 24 :alphabet "abcxyz0123456789._-"))
     (middle (gen-string :min-length 1 :max-length 24 :alphabet "abcxyz0123456789._-"))
     (right (gen-string :min-length 1 :max-length 24 :alphabet "abcxyz0123456789._-")))
    (expect (index-paths-roundtrip left middle right 3 32) :to-be-truthy))
  (it-property "sorts and deduplicates version 4 paths with 20-byte hashes"
    ((left (gen-string :min-length 1 :max-length 24 :alphabet "abcxyz0123456789._-"))
     (middle (gen-string :min-length 1 :max-length 24 :alphabet "abcxyz0123456789._-"))
     (right (gen-string :min-length 1 :max-length 24 :alphabet "abcxyz0123456789._-")))
    (expect (index-paths-roundtrip left middle right 4 20) :to-be-truthy))
  (it-property "sorts and deduplicates version 4 paths with 32-byte hashes"
    ((left (gen-string :min-length 1 :max-length 24 :alphabet "abcxyz0123456789._-"))
     (middle (gen-string :min-length 1 :max-length 24 :alphabet "abcxyz0123456789._-"))
     (right (gen-string :min-length 1 :max-length 24 :alphabet "abcxyz0123456789._-")))
    (expect (index-paths-roundtrip left middle right 4 32) :to-be-truthy)))
