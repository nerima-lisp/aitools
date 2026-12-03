(in-package #:aitools.workspace.test)

(describe "git index malformed input boundaries"
  (it "rejects every header shorter than twelve octets"
    (let ((valid (index-octets nil)))
      (loop for length from 0 below 12
            do (expect (index-failure (subseq valid 0 length))
                       :to-equal "malformed git index: missing DIRC signature"))
      (expect (coerce (parse-git-index-paths valid) 'list) :to-equal nil)))
  (it "accepts supported versions and rejects adjacent versions"
    (dolist (version '(0 1 2 3 4 5))
      (if (member version '(2 3 4))
          (expect (coerce (parse-git-index-paths (index-octets nil :version version)) 'list)
                  :to-equal nil)
          (expect (index-failure (index-octets nil :version version))
                  :to-equal (format nil "malformed git index: unsupported version ~D" version)))))
  (it-property "reports the unsupported version from generated headers"
    ((version (cl-weave:gen-integer :min 5 :max 65535))
     (name (gen-string :min-length 1 :max-length 24 :alphabet "abcxyz012._-")))
    (expect (index-failure (index-octets (list name) :version version))
            :to-equal (format nil "malformed git index: unsupported version ~D" version)))
  (it "rejects every entry cut before both flag octets"
    (let ((valid (index-octets '("abc"))))
      (loop for length from 12 below 74
            do (expect (index-failure (subseq valid 0 length))
                       :to-equal "malformed git index: truncated"))
      (expect (coerce (parse-git-index-paths valid) 'list) :to-equal '("abc"))))
  (it-property "rejects an unterminated generated version 2 name"
    ((name (gen-string :min-length 1 :max-length 24 :alphabet "abcxyz012._-")))
    (let* ((valid (index-octets (list name) :version 2))
           (cut (subseq valid 0 (+ 74 (length (string-bytes name))))))
      (expect (index-failure cut)
              :to-equal "malformed git index: unterminated entry name")
      (expect (coerce (parse-git-index-paths valid) 'list) :to-equal (list name))))
  (it "rejects a missing or incomplete version 4 prefix varint"
    (let ((prefix (index-prefix '("a"))))
      (expect (index-failure prefix) :to-equal "malformed git index: truncated varint")
      (loop for byte from 128 to 255
            do (expect (index-failure (index-with prefix (vector byte)))
                       :to-equal "malformed git index: truncated varint"))
      (expect (coerce (parse-git-index-paths (index-with prefix #(0 97 0))) 'list)
              :to-equal '("a"))))
  (it "rejects overflowing repeated version 4 continuation bytes"
    (let ((prefix (index-prefix '("a"))))
      (loop for byte from 128 to 255
            do (expect (index-failure
                        (index-with prefix (make-array 12 :initial-element byte)))
                       :to-equal "malformed git index: varint overflow"))))
  (it "rejects every one-byte strip larger than an empty previous name"
    (let ((prefix (index-prefix '("a"))))
      (loop for strip from 1 to 127
            do (expect (index-failure (index-with prefix (vector strip 97 0)))
                       :to-equal "malformed git index: prefix strip exceeds previous name"))
      (expect (coerce (parse-git-index-paths (index-with prefix #(0 97 0))) 'list)
              :to-equal '("a")))))
