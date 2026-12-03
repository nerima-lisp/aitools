(in-package #:aitools.text.test)

(describe "tar global PAX path"
  (it-property "uses the later global path for every subsequent entry"
    ((name (gen-map (lambda (codes) (map (quote string) (function code-char) codes))
                    (gen-vector (gen-integer :min 97 :max 122) :min-length 1 :max-length 32))))
    (let ((archive (tar-of
                    (tar-block "Global" #\g :data
                               (aitools.text.domain::%pax-record "path" "old"))
                    (tar-block "Global" #\g :data
                               (aitools.text.domain::%pax-record "path" name))
                    (tar-block "file" #\0) (tar-block "other" #\0))))
      (expect (mapcar (function archive-entry-name) (read-tar-entries archive))
              :to-equal (list name name)))))
(describe "tar PAX writer"
  (it-property "preserves generated long symlink targets"
    ((target (gen-map (lambda (codes) (map (quote string) (function code-char) codes))
                      (gen-vector (gen-integer :min 97 :max 122) :min-length 150 :max-length 150))))
    (let* ((archive (write-tar (list (make-archive-member :name "l" :kind :symlink :link-target target))))
           (entry (first (read-tar-entries archive))))
      (expect (list (archive-entry-kind entry) (archive-entry-size entry) (archive-entry-link-target entry))
              :to-equal (list :symlink 0 target))))
  (it-property "preserves generated non-ASCII symlink targets"
    ((suffix (gen-map (lambda (codes) (map (quote string) (function code-char) codes))
                      (gen-vector (gen-integer :min 97 :max 122) :min-length 0 :max-length 32))))
    (let* ((target (concatenate (quote string) "日本" suffix))
           (archive (write-tar (list (make-archive-member :name "m" :kind :symlink :link-target target))))
           (entry (first (read-tar-entries archive))))
      (expect (list (archive-entry-kind entry) (archive-entry-size entry) (archive-entry-link-target entry))
              :to-equal (list :symlink 0 target))))
  (it-property "preserves generated mtimes beyond the octal field limit"
    ((mtime (gen-integer :min 8589934592 :max 10000000000)))
    (let* ((archive (write-tar (list (make-archive-member :name "t" :data (string-bytes "x") :mtime mtime))))
           (entry (first (read-tar-entries archive))))
      (expect (list (archive-entry-kind entry) (archive-entry-size entry) (archive-entry-mtime entry))
              :to-equal (list :file 1 mtime))))
  (it-each (("largest octal mtime" 8589934591 #\0)
            ("first PAX mtime" 8589934592 #\x))
      "writes ~A"
      (description mtime header-type)
    (declare (ignore description))
    (let* ((archive (write-tar (list (make-archive-member :name "t" :mtime mtime))))
           (entry (first (read-tar-entries archive))))
      (expect (code-char (aref archive 156)) :to-be header-type)
      (expect (archive-entry-mtime entry) :to-be mtime)))
  (it-each (("one-byte" "a" 1 #\0)
            ("two-byte" "é" 2 #\x)
            ("three-byte" "日" 3 #\x)
            ("four-byte" "😀" 4 #\x))
      "writes a ~A UTF-8 path"
      (description name byte-length header-type)
    (declare (ignore description))
    (let* ((archive (write-tar (list (make-archive-member :name name))))
           (entry (first (read-tar-entries archive))))
      (expect (aitools.text.domain::%archive-utf8-byte-length name) :to-be byte-length)
      (expect (code-char (aref archive 156)) :to-be header-type)
      (expect (archive-entry-name entry) :to-equal name))))
(describe "tar GNU long link"
  (it-property "uses the generated long-link target instead of the short header target"
    ((target (gen-map (lambda (codes)
                        (map (quote string) (lambda (code) (if (= code 26) #\/ (code-char (+ 97 code)))) codes))
                      (gen-vector (gen-integer :min 0 :max 26) :min-length 1 :max-length 100))))
    (let* ((archive (tar-of (tar-block "././@LongLink" #\K :data (string-bytes target))
                            (tar-block "l" #\2 :link "short")))
           (entry (first (read-tar-entries archive))))
      (expect (archive-entry-link-target entry) :to-equal target))))
(describe "tar GNU long name"
  (it-property "uses the generated name from a GNU long-name header"
    ((name (gen-map (lambda (codes) (map (quote string) (function code-char) codes))
                    (gen-vector (gen-integer :min 97 :max 122) :min-length 150 :max-length 150))))
    (let ((archive (tar-of (tar-block "././@LongLink" #\L
                                       :data (join-octets (string-bytes name) (octets 0)))
                           (tar-block "short" #\0 :data (string-bytes "data")))))
      (expect (archive-entry-name (first (read-tar-entries archive))) :to-equal name))))
(describe "fractional tar PAX mtime"
  (it-property "parses generated fractional values as integer seconds"
    ((seconds (gen-integer :min 0 :max 2000000000)))
    (let* ((record (aitools.text.domain::%pax-record "mtime" (format nil "~D.50" seconds)))
           (archive (tar-of (tar-block "PaxHeader" #\x :data record)
                            (tar-block "f" #\0 :mtime 456)))
           (parser (symbol-function (quote aitools.text.domain::%parse-pax-record))))
      (expect (archive-entry-mtime (first (read-tar-entries archive))) :to-be seconds)
      (multiple-value-bind (record-end key duplicate value)
          (funcall parser record 0 (length record) nil
                   (lambda (start end) (map (quote string) (function code-char) (subseq record start end)))
                   aitools.text.domain::+tar-max-pax-mtime+)
        (expect (list record-end key duplicate value)
                :to-equal (list (length record) "mtime" nil seconds))))))
(describe "tar multi-member round trip"
  (it-property "preserves sample member metadata and generated file data"
    ((data-a (gen-archive-octets)) (data-b (gen-archive-octets))
     (data-c (gen-archive-octets)) (data-d (gen-archive-octets))
     (data-e (gen-archive-octets)) (data-f (gen-archive-octets)))
    (let* ((members (sample-members-with-data (list data-a data-b data-c data-d data-e data-f)))
           (archive (write-tar members))
           (entries (read-tar-entries archive)))
      (expect (entry-summary entries archive) :to-equal (member-summary members)))))
(describe "tar format detection"
  (it-property "detects generated tar payloads under generated names"
    ((data (gen-archive-octets))
     (name (gen-map (lambda (codes)
                      (map (quote string) (lambda (code) (if (= code 26) #\. (code-char (+ 97 code)))) codes))
                    (gen-vector (gen-integer :min 0 :max 26) :min-length 0 :max-length 32))))
    (let* ((archive (write-tar (list (make-archive-member :name "a.txt" :data data))))
           (entry (first (read-tar-entries archive))))
      (expect (archive-entry-data archive entry) :to-equalp data)
      (expect (detect-archive-format archive name) :to-be :tar)))
  (it-property "detects generated tar payloads within gzip"
    ((data (gen-archive-octets)))
    (let* ((tar (write-tar (list (make-archive-member :name "a.txt" :data data))))
           (gzip (gzip-compress tar)))
      (expect (gzip-decompress gzip) :to-equalp tar)
      (expect (detect-archive-format gzip "bundle.gz") :to-be :tar-gz))))
