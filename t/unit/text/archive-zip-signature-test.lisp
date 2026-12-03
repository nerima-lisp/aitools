(in-package #:aitools.text.test)

(describe "aitools.text.domain zip central-directory signature"
  (it-property "rejects a corrupted signature in an archive with a generated name"
    ((name (gen-map (lambda (codes) (map (quote string) (function code-char) codes))
                    (gen-vector (gen-integer :min 97 :max 122) :min-length 1 :max-length 32))))
    (let* ((archive (write-zip (list (make-archive-member :name name :data (string-bytes "x")))))
           (eocd (- (length archive) 22))
           (directory-offset (logior (aref archive (+ eocd 16))
                                     (ash (aref archive (+ eocd 17)) 8))))
      (expect (archive-entry-name (first (read-zip-entries archive))) :to-equal name)
      (put-u32 archive directory-offset 0)
      (expect (zip-entries-reason archive)
              :to-equal (list (quote archive-error) "bad central directory entry signature")))))
