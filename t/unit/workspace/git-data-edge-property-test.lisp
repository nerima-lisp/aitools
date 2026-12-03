(in-package #:aitools.workspace.test)

(describe "git config generated unsupported paths and malformed text"
  (it "preserves unsupported tilde user paths"
    (let ((path "~alice/file"))
      (expect (expand-config-path path "/home/user") :to-equal path)))
  (it "keeps an empty config path empty"
    (expect (expand-config-path "" "/home/user") :to-equal ""))
  (it "replaces every invalid standalone high byte after each ASCII byte"
    (loop for prefix from 0 to 127
          do (loop for byte from 128 to 255
                   for decoded = (decode-git-text (vector prefix byte))
                   do (expect decoded :to-equal
                              (coerce (vector (code-char prefix) (code-char 65533)) 'string))))))

(describe "git index format combinations"
  (it-property "sorts and deduplicates paths across versions and hash sizes"
    ((left (gen-string :min-length 1 :max-length 24 :alphabet "abcxyz0123456789._-"))
     (middle (gen-string :min-length 1 :max-length 24 :alphabet "abcxyz0123456789._-"))
     (right (gen-string :min-length 1 :max-length 24 :alphabet "abcxyz0123456789._-")))
    (let* ((paths (list (concatenate 'string "a/" left)
                        (format nil "a/~A/~A" left right)
                        (concatenate 'string "b/" middle)
                        (concatenate 'string "a/" left)
                        (concatenate 'string "c/" right)
                        right))
           (expected (sort (remove-duplicates (copy-list paths) :test #'string=) #'string<)))
      (dolist (version '(2 3 4))
        (dolist (hash-size '(20 32))
          (expect (coerce (parse-git-index-paths
                           (index-octets paths :version version :extended (= version 3)
                                         :hash-size hash-size)
                           :hash-size hash-size)
                          'list)
                  :to-equal expected))))))
