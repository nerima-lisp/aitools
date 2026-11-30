;;;;
;;;; Correspondence table rows 31-32 and 34-36: JSON queries, tables, and
;;;; archive reads. Expected values come from jq, cut, awk, sort, uniq, tar,
;;;; unzip, and zcat through ORACLE, or from an independently built archive.
(in-package #:aitools.e2e.test)

(defun jq-stream (workspace filter file fixed)
  "Every value jq -c FILTER FILE prints, parsed, as a list."
  (mapcar #'parse-json-text
          (text-lines (oracle workspace '("jq") (format nil "jq -c '~A' ~A" filter file) fixed))))
(defmacro define-format-row-property ((row name &key foreign) (workspace)
                                      trials bindings &body body)
  "DEFINE-ROW-PROPERTY with the trial count TRIALS this case's processes allow."
  `(describe ,(format nil "aitools e2e row ~2,'0D trial budget" row)
     (cl-weave:around-each (next)
       (let ((cl-weave:*property-test-count* ,trials)) (funcall next)))
     (define-row-property (,row ,name :foreign ,foreign) (,workspace) ,bindings ,@body)))

;;; Row 31
(define-format-row-property
    (31 "jq '.k' and 'length' are doc get and its length" :foreign ("jq")) (ws) 6
    ((name (cl-weave:gen-string :min-length 1 :max-length 6
                                :alphabet "abcdefghijklmnopqrstuvwxyz0123456789"))
     (items (cl-weave:gen-list (cl-weave:gen-integer :min 0 :max 99)
                               :min-length 0 :max-length 4)))
  (let ((key (format nil "k~A" name)))
    (put ws "f.json" (format nil "{\"~A\":[~{~D~^,~}],\"z\":0}" key items))
    (let ((envelope (run-ok ws (list "doc" "get" "f.json" (format nil "/~A" key)))))
      (expect (json= (jget envelope "value") (jq ws (format nil ".~A" key) "f.json" nil))
              :to-be t)
      (expect (jget envelope "length") :to-be (length items)))))
(define-format-row-property
    (31 "jq 'keys_unsorted' and 'keys' are doc get --keys" :foreign ("jq")) (ws) 6
    ((names (cl-weave:gen-list (cl-weave:gen-string :min-length 1 :max-length 5
                                                    :alphabet "abcdefghijklmnopqrstuvwxyz")
                               :min-length 3 :max-length 3)))
  (let* ((keys (loop for name in names for index from 0
                     collect (format nil "k~D~A" index name)))
         (ordered (list (third keys) (first keys) (second keys))))
    (put ws "f.json" (format nil "{~{\"~A\":0~^,~}}" ordered))
    (let ((actual (jlist (jget (run-ok ws '("doc" "get" "f.json" "" "--keys")) "keys"))))
      (expect (json= (coerce actual 'vector) (jq ws "keys_unsorted" "f.json" nil))
              :to-be t)
      (expect (json= (coerce (sorted actual) 'vector) (jq ws "keys" "f.json" nil))
              :to-be t))))
(define-format-row-property (31 "jq -r is doc get --raw" :foreign ("jq")) (ws) 6
    ((name (cl-weave:gen-string :min-length 1 :max-length 6
                                :alphabet "abcdefghijklmnopqrstuvwxyz0123456789"))
     (text (cl-weave:gen-string :min-length 0 :max-length 12 :alphabet "abcXYZ 09é日")))
  (let ((key (format nil "k~A" name)))
    (put ws "f.json" (format nil "{\"~A\":\"~A\"}" key text))
    (expect (format nil "~A~%"
                    (jget (run-ok ws (list "doc" "get" "f.json" (format nil "/~A" key)
                                           "--raw"))
                          "text"))
            :to-equal (oracle ws '("jq") (format nil "jq -r '.~A' f.json" key) nil))))

;;; Row 32
(define-format-row-property (32 "jq '.[] | select(.x == 1)' and its length are doc select"
                                 :foreign ("jq")) (ws) 3
    ((entries (cl-weave:gen-list
               (cl-weave:gen-tuple (cl-weave:gen-integer :min 0 :max 3)
                                   (cl-weave:gen-string :min-length 1 :max-length 4
                                                        :alphabet "abcXYZ"))
               :min-length 0 :max-length 4)))
  (put ws "f.json"
       (format nil "[~{{\"x\":~D,\"n\":\"~A\"}~^,~}]"
               (loop for (x n) in entries append (list x n))))
  (let ((actual (mapcar (lambda (item) (jget item "value"))
                        (jlist (jget (run-ok ws '("doc" "select" "f.json" ""
                                                        "--where" "/x=1"))
                                     "items")))))
    (expect (json= (coerce actual 'vector)
                   (coerce (jq-stream ws ".[] | select(.x == 1)" "f.json" nil) 'vector))
            :to-be t))
  (expect (jget (run-ok ws '("doc" "select" "f.json" "" "--where" "/x=1"
                                  "--output" "count")) "count")
          :to-be (parse-json-text
                  (oracle ws '("jq") "jq -c 'map(select(.x == 1)) | length' f.json"
                          nil))))
(define-format-row-property (32 "jq 'sort_by(.x)' is doc select --sort-by" :foreign ("jq")) (ws) 6
    ((names (cl-weave:gen-list (cl-weave:gen-string :min-length 1 :max-length 5
                                                   :alphabet "abcXYZ09")
                               :min-length 2 :max-length 4)))
  (let* ((total (length names))
         (entries (loop for name in names for index from 0
                        collect (cons (- total 1 index) name))))
    (put ws "f.json"
         (format nil "[~{{\"x\":~D,\"n\":\"~A\"}~^,~}]"
                 (loop for (x . name) in entries append (list x name))))
    (let ((actual (mapcar (lambda (item) (jget item "value"))
                          (jlist (jget (run-ok ws '("doc" "select" "f.json" ""
                                                          "--sort-by" "/x"))
                                       "items")))))
      (expect (json= (coerce actual 'vector) (jq ws "sort_by(.x)" "f.json" nil))
              :to-be t))))

;;; Row 34
(defun table-column (envelope)
  (format nil "~{~A~%~}" (mapcar (lambda (row) (aref row 0)) (jlist (jget envelope "rows")))))
(define-format-row-property (34 "cut -d: -f1 and awk -F: are table read --format sep"
                                :foreign ("cut" "awk")) (ws) 6
    ((rows (cl-weave:gen-list
            (cl-weave:gen-list (cl-weave:gen-string :min-length 1 :max-length 5
                                                    :alphabet "abcdefghijklmnopqrstuvwxyz")
                               :min-length 2 :max-length 3)
            :min-length 1 :max-length 4)))
  (put ws "p.txt" (format nil "~{~{~A~^:~}~%~}" rows))
  (let ((actual (table-column (run-ok ws '("table" "read" "p.txt" "--format" "sep"
                                                "--delimiter" ":" "--no-header"
                                                "--columns" "1")))))
    (expect actual :to-equal (oracle ws '("cut") "cut -d: -f1 p.txt" nil))
    (expect actual :to-equal (oracle ws '("awk") "awk -F: '{print $1}' p.txt" nil))))
(define-format-row-property (34 "awk '{print $3}' is table read --format ws --columns 3"
                                :foreign ("awk")) (ws) 6
    ((rows (cl-weave:gen-list
            (cl-weave:gen-list (cl-weave:gen-string :min-length 1 :max-length 5
                                                    :alphabet "abcdefghijklmnopqrstuvwxyz")
                               :min-length 3 :max-length 5)
            :min-length 1 :max-length 4))
     (gaps (cl-weave:gen-list (cl-weave:gen-string
                               :min-length 1 :max-length 3
                               :alphabet (concatenate 'string " " (string #\Tab)))
                              :min-length 8 :max-length 8)))
  (put ws "w.txt"
       (format nil "~{~A~%~}"
               (loop for row in rows for index from 0
                     collect (with-output-to-string (out)
                               (write-string (nth (mod index 8) gaps) out)
                               (loop for field in row for position from 0
                                     do (when (plusp position)
                                          (write-string (nth (mod (+ index position) 8) gaps)
                                                        out))
                                        (write-string field out))))))
  (expect (table-column (run-ok ws '("table" "read" "w.txt" "--format" "ws"
                                            "--no-header" "--columns" "3")))
          :to-equal (oracle ws '("awk") "awk '{print $3}' w.txt" nil)))

;;; Row 35
(define-format-row-property (35 "awk '{s+=$2} END {print s}' is table agg --sum"
                                 :foreign ("awk")) (ws) 6
    ((amounts (cl-weave:gen-list (cl-weave:gen-integer :min 0 :max 40)
                                 :min-length 1 :max-length 4)))
  (put ws "s.txt"
       (format nil "~{~A~%~}"
               (loop for value in amounts for index from 0
                     collect (format nil "k~D ~A" index
                                     (if (evenp value)
                                         (princ-to-string (/ value 2))
                                         (format nil "~D.5" (/ (1- value) 2)))))))
  (expect (= (jget (run-ok ws '("table" "agg" "s.txt" "--format" "ws" "--no-header"
                                      "--sum" "2")) "groups" 0 "sum")
             (parse-json-text (oracle ws '("awk") "awk '{s+=$2} END {print s}' s.txt"
                                      nil)))
          :to-be t))
(define-format-row-property
    (35 "sort | uniq -c | sort -rn is table agg --count --sort count --desc"
     :foreign ("sort" "uniq")) (ws) 6
    ((names (cl-weave:gen-list (cl-weave:gen-string :min-length 1 :max-length 5
                                                   :alphabet "abcdefghijklmnopqrstuvwxyz")
                               :min-length 2 :max-length 4)))
  (put ws "l.txt"
       (format nil "~{~A~%~}"
               (loop for name in names for index from 0
                     append (make-list (1+ index)
                                       :initial-element (format nil "~A~D" name index)))))
  (expect (mapcar (lambda (group)
                    (format nil "~D ~A" (jget group "count") (jget group "key" "line")))
                  (jlist (jget (run-ok ws '("table" "agg" "l.txt" "--format" "lines"
                                                  "--group-by" "line" "--count"
                                                  "--sort" "count" "--desc"))
                               "groups")))
          :to-equal (mapcar (lambda (line) (string-left-trim " " line))
                            (text-lines (oracle ws '("sort" "uniq")
                                                "sort l.txt | uniq -c | sort -rn" nil)))))
(define-format-row-property (35 "sort | uniq -d is table agg --min-count 2"
                                 :foreign ("uniq")) (ws) 6
    ((names (cl-weave:gen-list (cl-weave:gen-string :min-length 1 :max-length 5
                                                   :alphabet "abcdefghijklmnopqrstuvwxyz")
                               :min-length 2 :max-length 4))
     (counts (cl-weave:gen-list (cl-weave:gen-integer :min 1 :max 3)
                                :min-length 4 :max-length 4)))
  (let* ((keys (loop for name in names for index from 0
                     collect (format nil "~A~D" name index)))
         (lines (loop for key in keys for index from 0
                      append (make-list (nth (mod index 4) counts) :initial-element key))))
    (put ws "l.txt" (format nil "~{~A~%~}" lines))
    (expect (sorted (loop for key in keys for index from 0
                          when (>= (nth (mod index 4) counts) 2) collect key))
            :to-equal (text-lines (oracle ws '("sort" "uniq")
                                          "sort l.txt | uniq -d" nil)))))

;;; Row 36
(defun archive-paths (workspace archive)
  (sorted (mapcar (lambda (item) (jget item "path"))
                  (jlist (jget (run-ok workspace (list "archive" "list" archive)) "items")))))
(defun without-trailing-slash (lines)
  (sorted (mapcar (lambda (line) (string-right-trim "/" line)) lines)))
(defun fmt-oracle-lines (workspace tools script)
  (mapcar (lambda (line) (string-right-trim (string #\Return) line))
          (text-lines (oracle workspace tools script nil))))
(defun generated-archive-paths (names)
  (loop for name in names for index from 0
        collect (if (= index 1)
                    (format nil "d/sub/~A~D.txt" name index)
                    (format nil "d/~A~D.txt" name index))))
(defun build-generated-archives (workspace gz-member)
  "Build t.tar, t.tgz, z.zip, and a.gz from the files already under d/."
  (shell workspace (format nil "tar -cf t.tar d && tar -czf t.tgz d && zip -qr z.zip d ~
                               && gzip -c ~A > a.gz"
                           gz-member)))
(define-format-row-property (36 "tar -tf, tar -tzf, and unzip -Z1 are archive list"
                                :foreign ("tar" "unzip" "zip" "gzip")) (ws) 3
    ((names (cl-weave:gen-list (cl-weave:gen-string :min-length 1 :max-length 6
                                                    :alphabet "abcdefghijklmnopqrstuvwxyz0123456789")
                               :min-length 2 :max-length 3)))
  (let ((paths (generated-archive-paths names)))
    (dolist (path paths) (put ws path "x"))
    (build-generated-archives ws (first paths))
    (expect (without-trailing-slash (archive-paths ws "t.tar"))
            :to-equal (without-trailing-slash (fmt-oracle-lines ws '("tar") "tar -tf t.tar")))
    (expect (without-trailing-slash (archive-paths ws "t.tgz"))
            :to-equal (without-trailing-slash (fmt-oracle-lines ws '("tar") "tar -tzf t.tgz")))
    (expect (without-trailing-slash (archive-paths ws "z.zip"))
            :to-equal (without-trailing-slash
                       (fmt-oracle-lines ws '("unzip") "unzip -Z1 z.zip")))))
(define-format-row-property (36 "zcat, unzip -p, and tar -xOf are archive read"
                                :foreign ("tar" "unzip" "zcat" "zip" "gzip")) (ws) 3
    ((name (cl-weave:gen-string :min-length 1 :max-length 6
                                :alphabet "abcdefghijklmnopqrstuvwxyz0123456789"))
     (text (cl-weave:gen-string :min-length 0 :max-length 10 :alphabet "abcXYZ 09é日"))
     (crlf (cl-weave:gen-boolean))
     (final (cl-weave:gen-boolean)))
  (let* ((path (format nil "d/~A.txt" name))
         (content (format nil "~A~A" text
                          (cond ((and final crlf) (format nil "~C~C" #\Return #\Newline))
                                (final (string #\Newline))
                                (t "")))))
    (put ws path content)
    (put ws "d/sub/other.txt" "x")
    (build-generated-archives ws path)
    (let ((gz-member (first (archive-paths ws "a.gz"))))
      (expect (jlist (jget (run-ok ws (list "archive" "read" "a.gz" gz-member)) "lines"))
              :to-equal (fmt-oracle-lines ws '("zcat") "zcat < a.gz")))
    (expect (jlist (jget (run-ok ws (list "archive" "read" "z.zip" path)) "lines"))
            :to-equal (fmt-oracle-lines ws '("unzip")
                                        (format nil "unzip -p z.zip ~A" path)))
    (expect (jlist (jget (run-ok ws (list "archive" "read" "t.tgz" path)) "lines"))
            :to-equal (fmt-oracle-lines ws '("tar")
                                        (format nil "tar -xzOf t.tgz ~A" path)))))
