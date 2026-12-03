(in-package #:aitools.search.test)

(describe "aitools.search.application search/k reads, skips, and scan options"
  (it "includes files at the 1 KiB scan limit and skips those above it"
    (dolist (size (list 1023 1024 1025))
      (let* ((content (concatenate 'string "hit" (make-string (- size 3) :initial-element #\x)))
             (fields (nth-value 1 (search-in (list (list "/w/a.txt" content))
                                             :patterns (list "hit") :skip-larger-than "1KiB"))))
        (expect (mapcar (lambda (block) (jfield block "path")) (field fields "blocks"))
                :to-equal (if (<= size 1024) (list "a.txt") nil))
        (expect (mapcar (lambda (entry) (list (jfield entry "path") (jfield entry "reason")))
                        (field fields "skipped"))
                :to-equal (if (> size 1024) (list (list "a.txt" "too-large")) nil)))))

  (it "skips a listed file that is gone or fails to read, and a directory it cannot list, as unreadable"
    (let ((files (list (list "/w/gone.txt" "hit")
                        (list "/w/bad.txt" "hit")
                        (list "/w/locked/x.txt" "hit")
                        (list "/w/ok.txt" "hit"))))
      (multiple-value-bind (kind fields)
          (run-flow #'search/k
                    (make-fake-search-boundaries :files files :unreadable (list "/w/gone.txt")
                                                 :failing (list "/w/bad.txt")
                                                 :unlistable (list "/w/locked"))
                    :patterns (list "hit"))
        (expect kind :to-be :ok)
        ;; An unlistable directory is reported during the walk, before the
        ;; files the pool reads, so compare the entries without their order.
        (expect (sort (mapcar (lambda (entry) (list (json-alist-value entry "path") (json-alist-value entry "reason")))
                              (field fields "skipped"))
                      #'string< :key #'first)
                :to-equal (list (list "bad.txt" "unreadable") (list "gone.txt" "unreadable") (list "locked" "unreadable")))
        (expect (field fields "files_scanned") :to-be 1))))

  (it-each ((65535) (65536) (65537))
      "joins chunks with a NUL at byte offset ~D after the sniff window"
      (size)
    (let ((text (concatenate 'string (make-string size :initial-element #\a) (string #\Nul) "hit")))
      (multiple-value-bind (kind fields)
          (run-flow #'search/k
                    (make-fake-search-boundaries :files (list (list "/w/big.txt" text)) :split-chunks t)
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
      ((offset (gen-integer :min -10000 :max 10000)))
    (let ((files (list (list "/w/old.txt" "hit" :mtime 1)
                       (list "/w/new.txt" "hit" :mtime (+ 96400 offset)))))
      (expect (mapcar (lambda (block) (jfield block "path"))
                      (field (nth-value 1 (search-in files :patterns (list "hit") :newer "1h")) "blocks"))
              :to-equal (if (plusp offset) (list "new.txt") nil))))
  (it "treats only times strictly newer than the duration boundary as matches"
    (let ((files (list (list "/w/before.txt" "hit" :mtime 96399)
                       (list "/w/exact.txt" "hit" :mtime 96400)
                       (list "/w/after.txt" "hit" :mtime 96401))))
      (expect (mapcar (lambda (block) (jfield block "path"))
                      (field (nth-value 1 (search-in files :patterns (list "hit") :newer "1h")) "blocks"))
              :to-equal (list "after.txt"))))

  (it "treats an existing duration-shaped --newer path as a path"
    (let ((files (list (list "/w/1d" "ref" :mtime 1000)
                        (list "/w/new1.txt" "hit" :mtime 1500))))
      (expect (mapcar (lambda (block) (jfield block "path"))
                      (field (nth-value 1 (run-flow #'search/k (make-fake-search-boundaries :files files :now 10000000) :patterns (list "hit") :newer "1d")) "blocks"))
              :to-equal (list "new1.txt"))))

  (it-property "reports files skipped by --skip-larger-than with a --newer path"
      ((size (gen-integer :min 4 :max 100)))
    (let ((files (list (list "/w/7d" "ref" :mtime 1000)
                       (list "/w/old.txt" "hit" :mtime 500)
                       (list "/w/big.txt" (concatenate 'string "hit" (make-string (- size 2) :initial-element #\x)) :mtime 2000)
                       (list "/w/new.txt" (concatenate 'string "hit" (make-string (- size 3) :initial-element #\x)) :mtime 1500))))
      (multiple-value-bind (kind fields)
          (search-in files :patterns (list "hit") :newer "7d" :skip-larger-than (princ-to-string size))
        (expect kind :to-be :ok)
        (expect (mapcar (lambda (entry) (list (jfield entry "path") (jfield entry "reason"))) (field fields "skipped"))
                :to-equal (list (list "big.txt" "too-large")))
        (expect (mapcar (lambda (block) (jfield block "lines")) (field fields "blocks"))
                :to-equal (list (list (concatenate 'string "hit" (make-string (- size 3) :initial-element #\x))))))))

  (describe "invalid scan options"
    (flet ((verify (option value message)
             (multiple-value-bind (kind fields) (search-in (list (list "/w/a.txt" "hit")) :patterns (list "hit") option value)
               (expect kind :to-be :error)
               (expect (error-code fields) :to-equal "argument.invalid")
               (expect (error-message fields) :to-contain message))))
      (it "rejects an unknown language and offers the use-known-language repair"
        (multiple-value-bind (kind fields) (search-in (list (list "/w/a.txt" "hit")) :patterns (list "hit") :lang "cobol")
          (expect kind :to-be :error)
          (expect (error-code fields) :to-equal "argument.invalid")
          (expect (error-message fields) :to-contain "unknown language cobol")
          (expect (getf (first (getf fields :repairs)) :action) :to-equal "use-known-language")
          (expect (getf (first (getf fields :repairs)) :command) :to-equal "aitools search --lang common-lisp")))
      (it "rejects an invalid size" (verify :skip-larger-than "huge" "--skip-larger-than: not a size: huge"))
      (it "rejects a nonexistent path that is not a duration" (verify :newer "yesterday" "--newer: yesterday is neither an existing path nor a duration"))))

  (it "rejects a start path outside the workspace with a --root repair"
    (multiple-value-bind (kind fields)
        (search-in (list (list "/w/a.txt" "hit") (list "/elsewhere/b.txt" "hit"))
                   :patterns (list "hit") :paths (list "/elsewhere"))
      (expect kind :to-be :error)
      (expect (error-code fields) :to-equal "argument.invalid")
      (expect (error-message fields) :to-equal "/elsewhere is outside the workspace root")
      (expect (getf (first (getf fields :repairs)) :command)
              :to-equal "aitools --root /elsewhere search")))

  (it "rejects a --root that is a file as argument.invalid"
    (multiple-value-bind (kind fields)
        (search-in (list (list "/w/a.txt" "hit")) :patterns (list "hit") :root "/w/a.txt")
      (expect kind :to-be :error)
      (expect (error-code fields) :to-equal "argument.invalid")
      (expect (error-message fields) :to-equal "workspace root /w/a.txt is not a directory")))

  (it "reports internal.unexpected when built without a workspace host, or asked for --tx without a store"
    (multiple-value-bind (kind fields)
        (run-flow #'search/k
                  (cl-boundary-kit:make-boundary-context :search-workspace-host nil :search-text-context nil
                                                       :search-open-store nil :search-universal-now nil
                                                       :search-read-stdin-octets nil)
                  :patterns '("x"))
      (expect kind :to-be :error)
      (expect (error-code fields) :to-equal "internal.unexpected")
      (expect (getf (first (getf fields :repairs)) :command) :to-equal "aitools schema search"))
    (multiple-value-bind (kind fields) (search-in (list (list "/w/a.txt" "x")) :patterns '("x") :tx "tx-1")
      (expect kind :to-be :error)
      (expect (error-code fields) :to-equal "internal.unexpected"))))
