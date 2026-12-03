(in-package #:aitools.search.test)

(describe "aitools.search.application search/k reads, skips, and scan options"
  (it-property "skips a listed file that is gone or fails to read, and a directory it cannot list, as unreadable"
      ((suffix (cl-weave:gen-string :min-length 0 :max-length 12 :alphabet "abc")))
    (let* ((gone (format nil "gone~A.txt" suffix))
           (bad (format nil "bad~A.txt" suffix))
           (locked (format nil "locked~A" suffix))
           (files (list (list (format nil "/w/~A" gone) "hit")
                        (list (format nil "/w/~A" bad) "hit")
                        (list (format nil "/w/~A/x.txt" locked) "hit")
                        (list "/w/ok.txt" "hit"))))
      (multiple-value-bind (kind fields)
          (run-flow (function search/k)
                    (make-fake-search-boundaries :files files :unreadable (list (format nil "/w/~A" gone))
                                                 :failing (list (format nil "/w/~A" bad))
                                                 :unlistable (list (format nil "/w/~A" locked)))
                    :patterns (list "hit"))
        (expect kind :to-be :ok)
        ;; An unlistable directory is reported during the walk, before the
        ;; files the pool reads, so compare the entries without their order.
        (expect (sort (mapcar (lambda (entry) (list (json-alist-value entry "path") (json-alist-value entry "reason")))
                              (field fields "skipped"))
                      (function string<) :key (function first))
                :to-equal (list (list bad "unreadable") (list gone "unreadable") (list locked "unreadable")))
        (expect (field fields "files_scanned") :to-be 1))))

  (it-property "joins a file read in several chunks, and judges binary-ness by the first chunk alone"
      ((size (gen-integer :min 65536 :max 71000)))
    (let ((text (concatenate (quote string) (make-string size :initial-element #\a) (string #\Nul) "hit")))
      (multiple-value-bind (kind fields)
          (run-flow (function search/k) (make-fake-search-boundaries :files (list (list "/w/big.txt" text)) :split-chunks t)
                    :patterns (list "hit") :output :matches)
        (expect kind :to-be :ok)
        (expect (field fields "skipped") :to-equal nil)
        (expect (jfield (first (field fields "matches")) "col") :to-be (+ size 2)))))

  (it "reads an empty file as text with no lines"
    (multiple-value-bind (kind fields)
        (search-in (list (list "/w/empty.txt" "")) :patterns '("x") :output :files-without-match)
      (expect kind :to-be :ok)
      (expect (field fields "paths") :to-equal '("empty.txt"))
      (expect (field fields "files_scanned") :to-be 1)))

  (it-property "takes --newer as a duration before now when it names no path"
      ((old-time (gen-integer :min 1 :max 96399))
       (new-time (gen-integer :min 96401 :max 100000))
       (suffix (cl-weave:gen-string :min-length 0 :max-length 12 :alphabet "abc")))
    (let* ((new-name (format nil "new~A.txt" suffix))
           (files (list (list "/w/old.txt" "hit" :mtime old-time)
                        (list (concatenate (quote string) "/w/" new-name) "hit" :mtime new-time))))
      (expect (mapcar (lambda (block) (jfield block "path"))
                      (field (nth-value 1 (search-in files :patterns (list "hit") :newer "1h")) "blocks"))
              :to-equal (list new-name))))
  (it "treats only times strictly newer than the duration boundary as matches"
    (let ((files (list (list "/w/before.txt" "hit" :mtime 96399)
                       (list "/w/exact.txt" "hit" :mtime 96400)
                       (list "/w/after.txt" "hit" :mtime 96401))))
      (expect (mapcar (lambda (block) (jfield block "path"))
                      (field (nth-value 1 (search-in files :patterns (list "hit") :newer "1h")) "blocks"))
              :to-equal (list "after.txt"))))

  (it-property "treats an existing duration-shaped --newer path as a path"
      ((days (gen-integer :min 1 :max 100)))
    (let* ((reference (format nil "~Dd" days))
           (name (format nil "new~D.txt" days))
           (files (list (list (concatenate (quote string) "/w/" reference) "ref" :mtime 1000)
                        (list (concatenate (quote string) "/w/" name) "hit" :mtime 1500))))
      (expect (mapcar (lambda (block) (jfield block "path"))
                      (field (nth-value 1 (run-flow (function search/k) (make-fake-search-boundaries :files files :now 10000000) :patterns (list "hit") :newer reference)) "blocks"))
              :to-equal (list name))))

  (it-property "reports files skipped by --skip-larger-than with a --newer path"
      ((size (gen-integer :min 4 :max 100)))
    (let ((files (list (list "/w/7d" "ref" :mtime 1000)
                       (list "/w/old.txt" "hit" :mtime 500)
                       (list "/w/big.txt" (concatenate (quote string) "hit" (make-string (- size 2) :initial-element #\x)) :mtime 2000)
                       (list "/w/new.txt" (concatenate (quote string) "hit" (make-string (- size 3) :initial-element #\x)) :mtime 1500))))
      (multiple-value-bind (kind fields)
          (search-in files :patterns (list "hit") :newer "7d" :skip-larger-than (princ-to-string size))
        (expect kind :to-be :ok)
        (expect (mapcar (lambda (entry) (list (jfield entry "path") (jfield entry "reason"))) (field fields "skipped"))
                :to-equal (list (list "big.txt" "too-large")))
        (expect (mapcar (lambda (block) (jfield block "lines")) (field fields "blocks"))
                :to-equal (list (list (concatenate (quote string) "hit" (make-string (- size 3) :initial-element #\x))))))))

  (describe "invalid scan options"
    (flet ((verify (option value message)
             (multiple-value-bind (kind fields) (search-in (list (list "/w/a.txt" "hit")) :patterns (list "hit") option value)
               (expect kind :to-be :error)
               (expect (error-code fields) :to-equal "argument.invalid")
               (expect (error-message fields) :to-contain message))))
      (it-property "rejects an unknown language and offers the use-known-language repair"
          ((suffix (cl-weave:gen-string :min-length 0 :max-length 12 :alphabet "abc")))
        (let ((value (concatenate (quote string) "cobol" suffix)))
          (multiple-value-bind (kind fields) (search-in (list (list "/w/a.txt" "hit")) :patterns (list "hit") :lang value)
            (expect kind :to-be :error)
            (expect (error-code fields) :to-equal "argument.invalid")
            (expect (error-message fields) :to-contain (format nil "unknown language ~A" value))
            (expect (getf (first (getf fields :repairs)) :action) :to-equal "use-known-language")
            (expect (getf (first (getf fields :repairs)) :command) :to-equal "aitools search --lang common-lisp"))))
      (it-property "rejects an invalid size"
          ((suffix (cl-weave:gen-string :min-length 0 :max-length 12 :alphabet "abc")))
        (let ((value (concatenate (quote string) "huge" suffix)))
          (verify :skip-larger-than value (format nil "--skip-larger-than: not a size: ~A" value))))
      (it-property "rejects a nonexistent path that is not a duration"
          ((suffix (cl-weave:gen-string :min-length 0 :max-length 12 :alphabet "abc")))
        (let ((value (concatenate (quote string) "yesterday" suffix)))
          (verify :newer value (format nil "--newer: ~A is neither an existing path nor a duration" value))))))

  (it-property "rejects a start path outside the workspace with a --root repair"
      ((suffix (cl-weave:gen-string :min-length 0 :max-length 12 :alphabet "abc")))
    (let ((path (concatenate (quote string) "/elsewhere" suffix)))
      (multiple-value-bind (kind fields)
          (search-in (list (list "/w/a.txt" "hit") (list (concatenate (quote string) path "/b.txt") "hit"))
                     :patterns (list "hit") :paths (list path))
        (expect kind :to-be :error)
        (expect (error-code fields) :to-equal "argument.invalid")
        (expect (error-message fields) :to-equal (format nil "~A is outside the workspace root" path))
        (expect (getf (first (getf fields :repairs)) :command)
                :to-equal (format nil "aitools --root ~A search" path)))))

  (it-property "rejects a --root that is a file as argument.invalid"
      ((suffix (cl-weave:gen-string :min-length 0 :max-length 12 :alphabet "abc")))
    (let ((path (format nil "/w/a~A.txt" suffix)))
      (multiple-value-bind (kind fields)
          (search-in (list (list path "hit")) :patterns (list "hit") :root path)
        (expect kind :to-be :error)
        (expect (error-code fields) :to-equal "argument.invalid")
        (expect (error-message fields) :to-equal (format nil "workspace root ~A is not a directory" path)))))

  (it "reports internal.unexpected when built without a workspace host, or asked for --tx without a store"
    (multiple-value-bind (kind fields) (run-flow #'search/k (cl-boundary-kit:make-boundary-context :search-workspace-host nil :search-text-context nil :search-open-store nil :search-universal-now nil :search-read-stdin-octets nil) :patterns '("x"))
      (expect kind :to-be :error)
      (expect (error-code fields) :to-equal "internal.unexpected")
      (expect (getf (first (getf fields :repairs)) :command) :to-equal "aitools schema search"))
    (multiple-value-bind (kind fields) (search-in (list (list "/w/a.txt" "x")) :patterns '("x") :tx "tx-1")
      (expect kind :to-be :error)
      (expect (error-code fields) :to-equal "internal.unexpected"))))
