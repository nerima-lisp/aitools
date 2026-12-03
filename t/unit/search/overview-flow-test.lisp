(in-package #:aitools.search.test)

(describe "aitools.search.application overview/k scanning"
  (it "is partial below the language total and skips a file that fails to read"
    (loop for limit from 0 to 2 do
      (multiple-value-bind (kind fields)
          (run-flow (function overview/k)
                    (make-fake-search-boundaries :files (list (list "/w/src/a.lisp" "x")
                                                              (list "/w/src/b.py" "y")
                                                              (list "/w/src/c.py" "z"))
                                                 :failing (list "/w/src/c.py"))
                    :path "src" :limit limit)
        (expect kind :to-be (if (< limit 2) :partial :ok))
        (expect (length (field fields "languages")) :to-be limit)
        (when (plusp limit)
          (expect (list (jfield (first (field fields "languages")) "lang")
                        (jfield (first (field fields "languages")) "files"))
                  :to-equal (list "common-lisp" 1)))
        (expect (field fields "languages_total") :to-be 2)
        (expect (length (field fields "entries")) :to-be 3)
        (when (< limit 2)
          (expect (field fields "next_commands") :to-equal (list "aitools overview src --limit 2"))))))

  (it-property "reports a path that does not exist as input.not-found"
      ((suffix (cl-weave:gen-string :min-length 0 :max-length 12 :alphabet "abc")))
    (let ((path (concatenate (quote string) "nope" suffix)))
      (multiple-value-bind (kind fields)
          (run-flow (function overview/k) (make-fake-search-boundaries :directories (list "/w")) :path path)
        (expect kind :to-be :error)
        (expect (getf fields :code) :to-equal "input.not-found")
        (expect (getf fields :message) :to-contain path)))))

(describe "aitools.search.domain overview parts"
  (it-property "orders tally rows by lines, then bytes, then name"
      ((lines (gen-integer :min 0 :max 10000))
       (bytes (gen-integer :min 0 :max 10000)))
    (let ((tally (make-language-tally)))
      (tally-file tally "b" lines bytes)
      (tally-file tally "a" lines bytes)
      (tally-file tally "c" lines (1+ bytes))
      (tally-file tally "d" (1+ lines) 0)
      (expect (mapcar (function first) (aitools.search.domain::language-tally-rows tally))
              :to-equal (quote ("d" "c" "a" "b"))))))
