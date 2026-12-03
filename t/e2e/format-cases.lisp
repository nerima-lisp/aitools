;;;;
;;;; Correspondence table rows 31-32 and 34-36: JSON queries, tables, and
;;;; archive reads. Expected values come from jq, cut, awk, sort, uniq, tar,
;;;; unzip, and zcat through ORACLE, or from an independently built archive.
(in-package #:aitools.e2e.test)

(defun jq-stream (workspace filter file fixed)
  "Every value jq -c FILTER FILE prints, parsed, as a list."
  (mapcar #'parse-json-text
          (text-lines (oracle workspace '("jq") (format nil "jq -c '~A' ~A" filter file) fixed))))

;;; Row 31
(define-row-case (31 "jq '.k' and 'length' are doc get and its length for an empty and a populated array"
                     :foreign ("jq")) (ws)
  (dolist (items '(() (0 7 99)))
    (put ws "f.json" (format nil "{\"k1\":[~{~D~^,~}],\"z\":0}" items))
    (let ((envelope (run-ok ws '("doc" "get" "f.json" "/k1"))))
      (expect (json= (jget envelope "value") (jq ws ".k1" "f.json" nil))
              :to-be t)
      (expect (jget envelope "length") :to-be (length items)))))
(define-row-case (31 "jq 'keys_unsorted' and 'keys' are doc get --keys"
                     :foreign ("jq")) (ws)
  (put ws "f.json" "{\"k2gamma\":0,\"k0alpha\":0,\"k1beta\":0}")
  (let ((actual (jlist (jget (run-ok ws '("doc" "get" "f.json" "" "--keys")) "keys"))))
    (expect (json= (coerce actual 'vector) (jq ws "keys_unsorted" "f.json" nil))
            :to-be t)
    (expect (json= (coerce (sorted actual) 'vector) (jq ws "keys" "f.json" nil))
            :to-be t)))
(define-row-case (31 "jq -r is doc get --raw for an empty and a non-empty string"
                     :foreign ("jq")) (ws)
  (dolist (text '("" "abc XYZ 09é日"))
    (put ws "f.json" (format nil "{\"k1\":\"~A\"}" text))
    (expect (format nil "~A~%"
                    (jget (run-ok ws '("doc" "get" "f.json" "/k1" "--raw")) "text"))
            :to-equal (oracle ws '("jq") "jq -r '.k1' f.json" nil))))

;;; Row 32
(define-row-case (32 "jq '.[] | select(.x == 1)' and its length are doc select"
                     :foreign ("jq")) (ws)
  (dolist (entries '(() ((0 "a") (2 "b")) ((1 "a")) ((1 "a") (1 "b") (0 "c"))))
    (put ws "f.json"
         (format nil "[~{{\"x\":~D,\"n\":\"~A\"}~^,~}]"
                 (loop for (x n) in entries append (list x n))))
    (let ((actual (mapcar (lambda (item) (jget item "value"))
                          (jlist (jget (run-ok ws '("doc" "select" "f.json" ""
                                                           "--where" "/x=1"))
                                       "items")))))
      (expect (json= (coerce actual 'vector)
                     (coerce (jq-stream ws ".[] | select(.x == 1)" "f.json" nil)
                             'vector))
              :to-be t))
    (expect (jget (run-ok ws '("doc" "select" "f.json" "" "--where" "/x=1"
                                    "--output" "count"))
                  "count")
            :to-be (parse-json-text
                    (oracle ws '("jq")
                            "jq -c 'map(select(.x == 1)) | length' f.json" nil)))))
(define-row-case (32 "jq 'sort_by(.x)' is doc select --sort-by"
                     :foreign ("jq")) (ws)
  (let* ((names '("c" "a" "b" "d"))
         (total (length names))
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
(define-row-case (34 "cut -d: -f1 and awk -F: are table read --format sep"
                     :foreign ("cut" "awk")) (ws)
  (dolist (rows '((("alpha" "beta" "gamma"))
                  (("a" "b") ("c" "d"))
                  (("one" "two" "three" "four"))))
    (put ws "p.txt" (format nil "~{~{~A~^:~}~%~}" rows))
    (let ((actual (table-column (run-ok ws '("table" "read" "p.txt" "--format" "sep"
                                                  "--delimiter" ":" "--no-header"
                                                  "--columns" "1")))))
      (expect actual :to-equal (oracle ws '("cut") "cut -d: -f1 p.txt" nil))
      (expect actual :to-equal (oracle ws '("awk") "awk -F: '{print $1}' p.txt" nil)))))
(define-row-case (34 "awk '{print $3}' is table read --format ws --columns 3"
                     :foreign ("awk")) (ws)
  (put ws "w.txt"
       (format nil "~{~A~%~}"
               (list "   alpha   beta    gamma"
                     (format nil "~C~Ca~Cb~Cc~Cd" #\Tab #\Tab #\Tab #\Tab #\Tab)
                     (format nil "one  two~Cthree~Cfour~Cfive"
                             #\Tab #\Tab #\Tab))))
  (expect (table-column (run-ok ws '("table" "read" "w.txt" "--format" "ws"
                                          "--no-header" "--columns" "3")))
          :to-equal (oracle ws '("awk") "awk '{print $3}' w.txt" nil)))

;;; Row 35
(define-row-case (35 "awk '{s+=$2} END {print s}' is table agg --sum"
                     :foreign ("awk")) (ws)
  (dolist (amounts '(("0") ("1" "2" "3") ("0.5" "1.5") ("20" "19.5" "0.5")))
    (put ws "s.txt"
         (format nil "~{~A~%~}"
                 (loop for value in amounts for index from 0
                       collect (format nil "k~D ~A" index value))))
    (expect (= (jget (run-ok ws '("table" "agg" "s.txt" "--format" "ws"
                                      "--no-header" "--sum" "2"))
                    "groups" 0 "sum")
               (parse-json-text
                (oracle ws '("awk") "awk '{s+=$2} END {print s}' s.txt" nil)))
            :to-be t)))
(define-row-case (35 "sort | uniq -c | sort -rn is table agg --count --sort count --desc"
                     :foreign ("sort" "uniq")) (ws)
  (let ((names '("alpha" "beta" "gamma")))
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
                                                  "sort l.txt | uniq -c | sort -rn" nil))))))
(define-row-case (35 "sort | uniq -d is table agg --min-count 2 at the count boundaries"
                     :foreign ("uniq")) (ws)
  (dolist (counts '((1 1 1 1) (1 2 2 3) (3 3 3 3)))
    (let* ((keys (loop for index from 0 below 4 collect (format nil "k~D" index)))
           (lines (loop for key in keys for index from 0
                        append (make-list (nth index counts) :initial-element key))))
      (put ws "l.txt" (format nil "~{~A~%~}" lines))
      (let ((groups (jlist (jget (run-ok ws '("table" "agg" "l.txt"
                                             "--format" "lines"
                                             "--group-by" "line"
                                             "--min-count" "2"))
                                  "groups"))))
        (expect (sorted (mapcar (lambda (group) (jget group "key" "line")) groups))
                :to-equal (text-lines (oracle ws '("sort" "uniq")
                                              "sort l.txt | uniq -d" nil)))))))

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
(define-row-case (36 "tar -tf, tar -tzf, and unzip -Z1 are archive list"
                     :foreign ("tar" "unzip" "zip" "gzip")) (ws)
  (let* ((names '("alpha" "beta"))
         (paths (generated-archive-paths names)))
    (dolist (path paths) (put ws path "x"))
    (build-generated-archives ws (first paths))
    (expect (without-trailing-slash (archive-paths ws "t.tar"))
            :to-equal (without-trailing-slash (fmt-oracle-lines ws '("tar") "tar -tf t.tar")))
    (expect (without-trailing-slash (archive-paths ws "t.tgz"))
            :to-equal (without-trailing-slash
                       (fmt-oracle-lines ws '("tar") "tar -tzf t.tgz")))
    (expect (without-trailing-slash (archive-paths ws "z.zip"))
            :to-equal (without-trailing-slash
                       (fmt-oracle-lines ws '("unzip") "unzip -Z1 z.zip")))))
(define-row-case (36 "zcat, unzip -p, and tar -xOf are archive read"
                     :foreign ("tar" "unzip" "zcat" "zip" "gzip")) (ws)
  (dolist (config '(("" nil nil) ("line one" t t) ("café 日" nil t) ("no final" t nil)))
    (destructuring-bind (text crlf final) config
      (let* ((path "d/alpha.txt")
             (content (format nil "~A~A" text
                              (cond ((and final crlf) (format nil "~C~C" #\Return #\Newline))
                                    (final (string #\Newline))
                                    (t "")))))
        (put ws path content)
        (put ws "d/sub/other.txt" "x")
        (build-generated-archives ws path)
        (let ((gz-member (first (archive-paths ws "a.gz"))))
          (expect (jlist (jget (run-ok ws (list "archive" "read" "a.gz" gz-member))
                               "lines"))
                  :to-equal (fmt-oracle-lines ws '("zcat") "zcat < a.gz")))
        (expect (jlist (jget (run-ok ws (list "archive" "read" "z.zip" path)) "lines"))
                :to-equal (fmt-oracle-lines ws '("unzip")
                                            (format nil "unzip -p z.zip ~A" path)))
        (expect (jlist (jget (run-ok ws (list "archive" "read" "t.tgz" path)) "lines"))
                :to-equal (fmt-oracle-lines ws '("tar")
                                            (format nil "tar -xzOf t.tgz ~A" path)))))))
