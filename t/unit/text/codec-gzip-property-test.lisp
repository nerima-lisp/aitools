(in-package #:aitools.text.test)

(describe "gzip member composition"
  (it "round-trips the minimum and maximum gzip mtimes"
    (dolist (mtime (list 0 #xFFFFFFFF))
      (let ((gzip (gzip-compress (string-bytes "x") :name "a.txt" :mtime mtime)))
        (expect (gzip-decompress gzip) :to-equalp (string-bytes "x"))
        (expect (nth-value 1 (gzip-member-header gzip)) :to-be mtime))))
  (it-property "decompresses concatenated generated members with trailing zeros"
    ((first (gen-map (lambda (bytes)
                       (map (quote (simple-array (unsigned-byte 8) (*))) (function identity) bytes))
                     (gen-vector (gen-integer :min 0 :max 255) :min-length 0 :max-length 512)))
     (second (gen-map (lambda (bytes)
                        (map (quote (simple-array (unsigned-byte 8) (*))) (function identity) bytes))
                      (gen-vector (gen-integer :min 0 :max 255) :min-length 0 :max-length 512))))
    (let ((stream (join-octets (gzip-compress first) (gzip-compress second) (octets 0 0))))
      (expect (gzip-decompress stream) :to-equalp (join-octets first second))))
  (it-property "round-trips generated data and member mtime"
    ((input (gen-map (lambda (bytes)
                       (map (quote (simple-array (unsigned-byte 8) (*))) (function identity) bytes))
                     (gen-vector (gen-integer :min 0 :max 255) :min-length 0 :max-length 512)))
     (mtime (gen-integer :min 0 :max 4294967295)))
    (let ((gzip (gzip-compress input :name "a.txt" :mtime mtime)))
      (expect (gzip-decompress gzip) :to-equalp input)
      (multiple-value-bind (name read-mtime) (gzip-member-header gzip)
        (expect name :to-equal "a.txt")
        (expect read-mtime :to-be mtime)))))
(describe "gzip header offsets"
  (it-property "reports the generated name and absolute data start"
    ((name (gen-map (lambda (codes) (map (quote string) (function code-char) codes))
                    (gen-vector (gen-integer :min 97 :max 122) :min-length 1 :max-length 32))))
    (let* ((prefix (octets #xAA #xBB))
           (gzip (gzip-compress (string-bytes "payload") :name name :mtime 1700000000))
           (input (join-octets prefix gzip)))
      (expect (multiple-value-list (gzip-member-header input :start (length prefix)))
              :to-equal (list name 1700000000 (+ (length prefix) 10 (length name) 1))))))
(describe "gzip truncated members"
  (it-property "rejects each strict prefix of generated members"
    ((payload (gen-map (lambda (bytes)
                         (map (quote (simple-array (unsigned-byte 8) (*))) (function identity) bytes))
                       (gen-vector (gen-integer :min 0 :max 255) :min-length 0 :max-length 32))))
    (let ((gzip (gzip-compress payload :name "prefix")))
      (expect (gzip-decompress gzip) :to-equalp payload)
      (loop for end from 0 below (length gzip)
            do (expect (first (gzip-reason (lambda () (gzip-decompress (subseq gzip 0 end)))))
                       :to-equal (quote archive-error))))))
(describe "gzip fallback names"
  (it-property "strips a lowercase gzip extension from generated archive names"
    ((name (gen-map (lambda (codes) (map (quote string) (function code-char) codes))
                    (gen-vector (gen-integer :min 97 :max 122) :min-length 1 :max-length 32))))
    (expect (gzip-member-name (gzip-compress (string-bytes "payload")) (concatenate (quote string) name ".gz"))
            :to-equal name))
  (it-property "strips an uppercase gzip extension from generated archive names"
    ((name (gen-map (lambda (codes) (map (quote string) (function code-char) codes))
                    (gen-vector (gen-integer :min 65 :max 90) :min-length 1 :max-length 32))))
    (expect (gzip-member-name (gzip-compress (string-bytes "payload")) (concatenate (quote string) name ".GZ"))
            :to-equal name)))
(describe "gzip unsafe header names"
  (it-property "falls back to a generated archive basename for a path FNAME"
    ((name (gen-map (lambda (codes) (map (quote string) (function code-char) codes))
                    (gen-vector (gen-integer :min 97 :max 122) :min-length 1 :max-length 32))))
    (let ((gzip (gzip-compress (string-bytes "payload") :name "dir/x")))
      (expect (gzip-member-name gzip (concatenate (quote string) name ".gz")) :to-equal name)))
  (it-property "falls back to a generated archive basename for a traversal FNAME"
    ((name (gen-map (lambda (codes) (map (quote string) (function code-char) codes))
                    (gen-vector (gen-integer :min 97 :max 122) :min-length 1 :max-length 32))))
    (let ((gzip (gzip-compress (string-bytes "payload") :name "../escape")))
      (expect (gzip-member-name gzip (concatenate (quote string) name ".gz")) :to-equal name))))
(describe "gzip fallback extensions"
  (it-property "adds an output extension to generated extensionless archive names"
    ((name (gen-map (lambda (codes) (map (quote string) (function code-char) codes))
                    (gen-vector (gen-integer :min 97 :max 122) :min-length 1 :max-length 32))))
    (expect (gzip-member-name (gzip-compress (string-bytes "payload")) name)
            :to-equal (concatenate (quote string) name ".out")))
  (it-property "strips gzip and later extensions from generated archive names"
    ((name (gen-map (lambda (codes) (map (quote string) (function code-char) codes))
                    (gen-vector (gen-integer :min 97 :max 122) :min-length 1 :max-length 32))))
    (expect (gzip-member-name (gzip-compress (string-bytes "payload")) (concatenate (quote string) name ".gz.bak"))
            :to-equal name)))
(describe "gzip empty and dot header names"
  (it-property "uses a generated archive basename when FNAME is empty"
    ((name (gen-map (lambda (codes) (map (quote string) (function code-char) codes))
                    (gen-vector (gen-integer :min 97 :max 122) :min-length 1 :max-length 32))))
    (expect (gzip-member-name (gzip-compress (string-bytes "payload") :name "")
                              (concatenate (quote string) name ".gz")) :to-equal name))
  (it-property "uses a generated archive basename when FNAME is a dot"
    ((name (gen-map (lambda (codes) (map (quote string) (function code-char) codes))
                    (gen-vector (gen-integer :min 97 :max 122) :min-length 1 :max-length 32))))
    (expect (gzip-member-name (gzip-compress (string-bytes "payload") :name ".")
                              (concatenate (quote string) name ".gz")) :to-equal name)))
(describe "gzip fallback basename boundaries"
  (it "retains a one-character basename for either extension case"
    (dolist (pair (list (cons "a.gz" "a") (cons "A.GZ" "A")))
      (expect (gzip-member-name (gzip-compress (string-bytes "payload")) (car pair))
              :to-equal (cdr pair)))))
(describe "gzip format detection"
  (it-property "recognizes generated short text in a gzip member"
    ((data (gen-map (lambda (bytes)
                      (map (quote (simple-array (unsigned-byte 8) (*))) (function identity) bytes))
                    (gen-vector (gen-integer :min 32 :max 122) :min-length 0 :max-length 32))))
    (let ((gzip (gzip-compress data)))
      (expect (gzip-decompress gzip) :to-equalp data)
      (expect (detect-archive-format gzip "notes.gz") :to-be :gz)))
  (it-property "recognizes generated short text under a tgz name"
    ((data (gen-map (lambda (bytes)
                      (map (quote (simple-array (unsigned-byte 8) (*))) (function identity) bytes))
                    (gen-vector (gen-integer :min 32 :max 122) :min-length 0 :max-length 32))))
    (let ((gzip (gzip-compress data)))
      (expect (gzip-decompress gzip) :to-equalp data)
      (expect (detect-archive-format gzip "notes.tgz") :to-be :tar-gz))))
