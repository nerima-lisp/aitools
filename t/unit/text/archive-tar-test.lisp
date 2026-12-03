(in-package #:aitools.text.test)
(describe "tar metadata component limits"
  (it "checks a duplicate PAX path before discarding it"
    (let* ((component (make-string 256 :initial-element #\a))
           (records (join-octets
                     (aitools.text.domain::%pax-record "path" "ok")
                     (aitools.text.domain::%pax-record
                      "path" (format nil "~A/x" component))))
           (archive (tar-of
                     (tar-block "PaxHeader" #\x :data records)
                     (tar-block "file" #\0))))
      (signals archive-limit-exceeded (read-tar-entries archive))))
  (it "bounds an overlong component in a GNU LongLink path"
    (let* ((component (make-string 256 :initial-element #\a))
           (name (format nil "~A/x" component))
           (archive (tar-of
                     (tar-block "././@LongLink" #\L :data (string-bytes name))
                     (tar-block "file" #\0))))
      (signals archive-limit-exceeded (read-tar-entries archive)))))

(describe "aitools.text.domain tar on crafted archives"
  (it "rejects a negative base-256 number and a non-octal digit"
    (expect (tar-entries-reason (tar-of (tar-block "a" #\0 :patch (lambda (header) (setf (aref header 124) #xFF)))))
            :to-equal '(archive-error "negative base-256 tar number"))
    (expect (tar-entries-reason (tar-of (tar-block "a" #\0 :patch (lambda (header)
                                                                    (setf (aref header 130) (char-code #\9))))))
            :to-equal '(archive-error "invalid octal digit in tar header")))

  (it-each (("without a length" ("abc") "pax record has no length")
            ("with a non-decimal length" ("x6 a=b~%") "pax record length is not decimal")
            ("with a length inside its own digits" ("1 a=b~%") "malformed pax record")
            ("with a length past the header data" ("99 a=b~%") "malformed pax record")
            ("not ending in a newline" ("7 a=bc ") "malformed pax record")
            ("without a key" ("6 abc~%") "pax record has no key")
            ("with a non-decimal size" ("11 size=ab~%") "pax numeric value is not decimal")
            ("with an empty size" ("8 size=~%") "pax numeric value is not decimal"))
      "rejects a pax record ~A"
      (description records reason)
    (declare (ignore description))
    (expect (tar-entries-reason
             (tar-of (tar-block "PaxHeader" #\x :data (apply #'pax-body (mapcar (lambda (record) (format nil record)) records)))
                     (tar-block "f" #\0)))
            :to-equal (list 'archive-error reason)))

  (it-property "uses integer seconds from generated fractional PAX mtimes"
    ((seconds (gen-integer :min 0 :max 2000000000)))
    (let* ((record (aitools.text.domain::%pax-record "mtime" (format nil "~D.5" seconds)))
           (archive (tar-of (tar-block "PaxHeader" #\x :data (join-octets record (octets 0 0 0)))
                            (tar-block "f" #\0))))
      (expect (tar-summary archive) :to-equal (list (list "f" :file 0 seconds nil)))))

  (it "reads hard links, other types, and directories by trailing slash"
    (expect (tar-summary (tar-of (tar-block "h" #\1 :link "f")
                                 (tar-block "c" #\3)
                                 (tar-block "dir/" #\0)
                                 (tar-block "" #\0)))
            :to-equal (quote (("h" :hardlink 0 0 "f") ("c" :other 0 0 nil)
                              ("dir" :directory 0 0 nil) ("" :file 0 0 nil)))))

  (it "counts the extra digit when a pax record's length gains one by counting itself"
    ;; "path=" plus a 91-byte name plus LF is 97 bytes: 98 with the space,
    ;; 100 with two digits, so the length is written with three: 101.
    (let* ((name (concatenate 'string (string (code-char #xE9)) (make-string 89 :initial-element #\a)))
           (archive (write-tar (list (make-archive-member :name name :data (string-bytes "x"))))))
      (expect (map 'string #'code-char (subseq archive 512 516)) :to-equal "101 ")
      (expect (archive-entry-name (first (read-tar-entries archive))) :to-equal name)))

  (it-property "bounds and checks generated tar entry data"
    ((data (gen-map (lambda (bytes)
                      (map (quote (simple-array (unsigned-byte 8) (*))) (function identity) bytes))
                    (gen-vector (gen-integer :min 0 :max 255) :min-length 1 :max-length 512))))
    (let* ((archive (write-tar (list (make-archive-member :name "a" :data data))))
           (entry (first (read-tar-entries archive)))
           (size (length data)))
      (expect (archive-entry-data archive entry :max-output size) :to-equalp data)
      (expect (archive-reason (lambda () (archive-entry-data archive entry :max-output (1- size))))
              :to-equal (quote (archive-limit-exceeded "entry size")))
      (expect (archive-reason (lambda () (archive-entry-data (subseq archive 0 (+ 512 (1- size))) entry)))
              :to-equal (quote (archive-error "tar entry data is truncated"))))))
(describe "aitools.text.domain tar pax extensions"
  (it-property "ignores unknown PAX keys before a generated global path"
    ((name (gen-map (lambda (codes) (map (quote string) (function code-char) codes))
                    (gen-vector (gen-integer :min 97 :max 122) :min-length 1 :max-length 32))))
    (flet ((invalid-value-record (key)
             (let* ((record (aitools.text.domain::%pax-record key "x"))
                    (equals (position #x3D record)))
               (setf (aref record (1+ equals)) #xFF)
               record))
           (invalid-key-record ()
             (let* ((record (aitools.text.domain::%pax-record "vendor.key" "x"))
                    (space (position 32 record)))
               (setf (aref record (1+ space)) #xFF)
               record)))
      (let* ((records (append (loop for index below 32
                                    collect (invalid-value-record (format nil "vendor.~D" index)))
                              (list (invalid-key-record))))
             (unknown-records (apply (function join-octets) records))
             (archive (tar-of (tar-block "Global" #\g :data unknown-records)
                              (tar-block "Global" #\g :data (aitools.text.domain::%pax-record "path" name))
                              (tar-block "f" #\0))))
        (expect (aitools.text.domain::%parse-pax-records unknown-records 0 (length unknown-records))
                :to-equal nil)
        (expect (tar-summary archive) :to-equal (list (list name :file 0 0 nil))))))

  (it "bounds PAX numbers before integer conversion"
    (let* ((too-large-size (make-string 128 :initial-element #\9))
           (size-archive (tar-of (tar-block "PaxHeader" #\x
                                            :data (aitools.text.domain::%pax-record "size" too-large-size))
                                 (tar-block "f" #\0)))
           (max-mtime (1- (* 127 (expt 256 11))))
           (exact-mtime (tar-of (tar-block "PaxHeader" #\x
                                           :data (aitools.text.domain::%pax-record "mtime" (princ-to-string max-mtime)))
                                (tar-block "f" #\0)))
           (over-mtime (tar-of (tar-block "PaxHeader" #\x
                                          :data (aitools.text.domain::%pax-record "mtime" (princ-to-string (1+ max-mtime))))
                               (tar-block "f" #\0))))
      (expect (tar-entries-reason size-archive)
              :to-equal '(archive-limit-exceeded "tar pax size"))
      (expect (archive-entry-mtime (first (read-tar-entries exact-mtime))) :to-be max-mtime)
      (expect (tar-entries-reason over-mtime)
              :to-equal '(archive-limit-exceeded "tar pax mtime"))))

  (it-property "uses a generated PAX size to override the header size"
    ((data (gen-map (lambda (bytes)
                      (map (quote (simple-array (unsigned-byte 8) (*))) (function identity) bytes))
                    (gen-vector (gen-integer :min 0 :max 255) :min-length 2 :max-length 512))))
    (let* ((archive (tar-of (tar-block "PaxHeader" #\x
                                       :data (aitools.text.domain::%pax-record "size" (princ-to-string (length data))))
                            (tar-block "f" #\0 :size 1 :data data)))
           (entry (first (read-tar-entries archive))))
      (expect (archive-entry-size entry) :to-be (length data))
      (expect (archive-entry-data archive entry) :to-equalp data)))

  (it "rejects malformed fractional PAX mtime digits"
    (let ((invalid (tar-of (tar-block "PaxHeader" #\x
                                      :data (aitools.text.domain::%pax-record "mtime" "123.x"))
                           (tar-block "f" #\0))))
      (expect (tar-entries-reason invalid)
              :to-equal (quote (archive-error "pax numeric value is not decimal")))))

  (it "rejects a PAX record length larger than its available payload"
    (let ((archive (tar-of (tar-block "PaxHeader" #\x
                                      :data (string-bytes (format nil "999999999999999999999 a=b~%")))
                           (tar-block "f" #\0))))
      (expect (tar-entries-reason archive)
              :to-equal '(archive-error "malformed pax record")))))

(describe "aitools.text.domain tar"
  (it "pads exactly across a 10240-byte record boundary"
    (dolist (size (quote (8704 8705)))
      (let ((archive (write-tar (list (make-archive-member :name "a" :data
                                      (make-array size :element-type (quote (unsigned-byte 8)) :initial-element 0))))))
        (expect (length archive) :to-be (if (= size 8704) 10240 20480)))))
  (it-property "pads generated payloads to 512-byte blocks and 10240-byte records"
    ((data (gen-map (lambda (bytes)
                      (map (quote (simple-array (unsigned-byte 8) (*))) (function identity) bytes))
                    (gen-vector (gen-integer :min 0 :max 255) :min-length 0 :max-length 16384))))
    (let* ((archive (write-tar (list (make-archive-member :name "a" :data data))))
           (entry (first (read-tar-entries archive))))
      (expect (length archive) :to-be (* 10240 (ceiling (+ 512 (length data) 1024) 10240)))
      (expect (map (quote string) (function code-char) (subseq archive 257 262)) :to-equal "ustar")
      (expect (archive-entry-data archive entry) :to-equalp data)))

  (it-property "splits generated long ASCII names into the ustar prefix"
    ((first-part (gen-map (lambda (codes) (map (quote string) (function code-char) codes))
                          (gen-vector (gen-integer :min 97 :max 122) :min-length 120 :max-length 120)))
     (last-part (gen-map (lambda (codes) (map (quote string) (function code-char) codes))
                         (gen-vector (gen-integer :min 97 :max 122) :min-length 90 :max-length 90))))
    (let* ((name (format nil "~A/~A" first-part last-part))
           (archive (write-tar (list (make-archive-member :name name :data (string-bytes "x"))))))
      (expect (code-char (aref archive 156)) :to-be #\0)
      (expect (archive-entry-name (first (read-tar-entries archive))) :to-equal name)))

  (it-property "reads generated base-256 sizes and data"
    ((data (gen-map (lambda (bytes)
                      (map (quote (simple-array (unsigned-byte 8) (*))) (function identity) bytes))
                    (gen-vector (gen-integer :min 0 :max 255) :min-length 1 :max-length 512))))
    (let* ((size (length data))
           (archive (tar-block "b" #\0 :data data
                               :patch (lambda (header)
                                        (fill header 0 :start 124 :end 136)
                                        (setf (aref header 124) #x80
                                              (aref header 134) (ldb (byte 8 8) size)
                                              (aref header 135) (ldb (byte 8 0) size)))))
           (entry (first (read-tar-entries archive))))
      (expect (archive-entry-size entry) :to-be size)
      (expect (archive-entry-data archive entry) :to-equalp data)))

  (it-property "rejects a checksum mismatch and a truncated generated entry"
    ((data (gen-map (lambda (bytes)
                      (map (quote (simple-array (unsigned-byte 8) (*))) (function identity) bytes))
                    (gen-vector (gen-integer :min 0 :max 255) :min-length 1 :max-length 512))))
    (let* ((archive (write-tar (list (make-archive-member :name "a" :data data))))
           (entry (first (read-tar-entries archive)))
           (corrupt (copy-seq archive)))
      (expect (archive-entry-data archive entry) :to-equalp data)
      (setf (aref corrupt 10) 65)
      (signals archive-error (read-tar-entries corrupt))
      (signals archive-error (read-tar-entries (subseq archive 0 (+ 512 (1- (length data))))))))

  (it "survives every truncation of a valid archive"
    (let ((archive (write-tar (sample-members))))
      (expect (loop for end from 0 below (length archive) by 97
                    always (only-archive-errors-p
                            (lambda (bytes) (dolist (entry (read-tar-entries bytes))
                                              (archive-entry-data bytes entry)))
                            (subseq archive 0 end)))
              :to-be-truthy))))

(describe "tar PAX numeric writer thresholds"
  (it "creates PAX numeric records without a large payload"
    (let* ((limit (expt 8 11))
           (records (aitools.text.domain::%tar-pax-numeric-record
                     "size" limit limit)))
      (expect (aitools.text.domain::%tar-pax-numeric-record
               "size" (1- limit) limit)
              :to-be nil)
      (expect (map (quote string) (function code-char) (first records))
              :to-equal
              (map (quote string) (function code-char)
                   (aitools.text.domain::%pax-record
                    "size" (princ-to-string limit)))))
  (it "round-trips an mtime at the octal field limit"
    (let* ((mtime (expt 8 11))
           (entry (first
                   (read-tar-entries
                    (write-tar
                     (list (make-archive-member
                            :name "large-mtime"
                            :mtime mtime)))))))
      (expect (archive-entry-mtime entry) :to-be mtime)))))
