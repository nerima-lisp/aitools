(in-package #:aitools.text.test)

(describe "zip symlink member"
  (it-property "preserves generated names with an empty target when none is supplied"
    ((name (gen-map (lambda (codes) (map (quote string) (function code-char) codes))
                    (gen-vector (gen-integer :min 97 :max 122) :min-length 1 :max-length 32))))
    (let* ((archive (write-zip (list (make-archive-member :name name :kind :symlink))))
           (entry (first (read-zip-entries archive))))
      (expect (archive-entry-name entry) :to-equal name)
      (expect (archive-entry-link-target entry) :to-equal ""))))
(describe "zip timestamps"
  (it-property "stores generated UTC times at two-second precision"
    ((mtime (gen-integer :min 315532800 :max 4354819198)))
    (let* ((archive (write-zip (list (make-archive-member :name "a" :mtime mtime))))
           (entry (first (read-zip-entries archive))))
      (expect (archive-entry-mtime entry) :to-be (- mtime (mod mtime 2))))))
(describe "zip output limit"
  (it "accepts the entry size and rejects one byte less"
    (let* ((data (make-array 100000 :element-type (quote (unsigned-byte 8)) :initial-element 0))
           (archive (write-zip (list (make-archive-member :name "z" :data data))))
           (entry (first (read-zip-entries archive))))
      (expect (archive-entry-data archive entry :max-output (length data)) :to-equalp data)
      (signals archive-limit-exceeded (archive-entry-data archive entry :max-output (1- (length data)))))))
(describe "zip creator attributes"
  (it-property "preserves generated Unix permission bits for other entry types"
    ((mode (gen-integer :min 0 :max #o7777)))
    (let* ((member (make-archive-member :name "p" :data (string-bytes "xyz")))
           (archive (one-entry-zip member :made-by #x0314 :external (ash (logior #o010000 mode) 16)))
           (entry (first (read-zip-entries archive))))
      (expect (list (archive-entry-name entry) (archive-entry-kind entry) (archive-entry-mode entry))
              :to-equal (list "p" :other mode))))
  (it-property "preserves generated Unix permission bits for a directory name"
    ((mode (gen-integer :min 0 :max #o7777)))
    (let* ((member (make-archive-member :name "q/" :data (string-bytes "xyz")))
           (archive (one-entry-zip member :made-by #x0314 :external (ash (logior #o010000 mode) 16)))
           (entry (first (read-zip-entries archive))))
      (expect (list (archive-entry-name entry) (archive-entry-kind entry) (archive-entry-mode entry))
              :to-equal (list "q" :directory mode)))))
(describe "zip Unix mode boundaries"
  (it "preserves zero and the maximum permission bits"
    (dolist (mode (list 0 #o7777))
      (let* ((member (make-archive-member :name "p" :data (string-bytes "xyz")))
             (archive (one-entry-zip member :made-by #x0314 :external (ash (logior #o010000 mode) 16)))
             (entry (first (read-zip-entries archive))))
        (expect (archive-entry-mode entry) :to-be mode)))))
(describe "zip multi-member round trip"
  (it-property "preserves sample member metadata and generated file data"
    ((data-a (gen-archive-octets)) (data-b (gen-archive-octets))
     (data-c (gen-archive-octets)) (data-d (gen-archive-octets))
     (data-e (gen-archive-octets)) (data-f (gen-archive-octets)))
    (let* ((members (sample-members-with-data (list data-a data-b data-c data-d data-e data-f)))
           (archive (write-zip members))
           (entries (read-zip-entries archive)))
      (expect (entry-summary entries archive) :to-equal (member-summary members))
      (expect (mapcar (function archive-entry-format) entries)
              :to-equal (make-list (length members) :initial-element :zip))
      (expect (archive-entry-size (third entries)) :to-be (length data-b))
      (expect (detect-archive-format archive "x.zip") :to-be :zip))))
(describe "zip compression choice"
  (it-property "deflates shifted compressible sample data"
    ((offset (gen-integer :min 0 :max 255)))
    (let* ((data (map (quote (simple-array (unsigned-byte 8) (*)))
                      (lambda (byte) (mod (+ byte offset) 256)) (dynamic-vector-input)))
           (members (sample-members)))
      (setf (third members) (make-archive-member :name "dir/big.bin" :data data :mode #o600 :mtime 1700000002))
      (let* ((archive (write-zip members))
             (entry (third (read-zip-entries archive))))
        (expect (archive-entry-data archive entry) :to-equalp data)
        (expect (aitools.text.domain::archive-entry-method entry) :to-be 8))))
  (it-property "chooses the smaller representation for generated noise"
    ((seed (gen-integer :min 0 :max 100000)))
    (let* ((data (pseudo-random-octets 5000 seed))
           (members (sample-members)))
      (setf (fourth members) (make-archive-member :name "dir/noise.bin" :data data :mtime 1700000004))
      (let* ((archive (write-zip members))
             (entry (fourth (read-zip-entries archive)))
             (expected-method 0))
        (expect (archive-entry-data archive entry) :to-equalp data)
        (expect (aitools.text.domain::archive-entry-method entry) :to-be expected-method)))))
(describe "zip central-directory digital signature"
  (it "accepts a signature after an entry and rejects an invalid length"
    (let* ((data (octets 0))
           (archive (write-zip (list (make-archive-member :name "a" :data data))))
           (eocd (- (length archive) 22))
           (directory-offset (logior (aref archive (+ eocd 16)) (ash (aref archive (+ eocd 17)) 8)))
           (directory-size (- eocd directory-offset))
           (directory-end (+ directory-offset directory-size))
           (signature (octets #x50 #x4B #x05 #x05 3 0 1 2 3))
           (signed (concatenate (quote (vector (unsigned-byte 8)))
                                (subseq archive 0 directory-end) signature (subseq archive directory-end)))
           (signed-eocd (+ eocd (length signature))))
      (put-u32 signed (+ signed-eocd 12) (+ directory-size (length signature)))
      (let ((entry (first (read-zip-entries signed))))
        (expect (archive-entry-name entry) :to-equal "a")
        (expect (archive-entry-data signed entry) :to-equalp data)
        (let ((invalid (copy-seq signed)))
          (put-u16 invalid (+ directory-end 4) 2)
          (expect (zip-entries-reason invalid)
                  :to-equal (quote (archive-error "parsed entries do not consume declared directory size"))))))))
