;;;;
;;;; `search` through the flow, over the in-memory filesystem, with the
;;;; ignore-rule and regex cases. Standard
;;;; input, patterns, next commands and scan options are in
;;;; search-flow-options-test.lisp, which uses the helpers defined here.
(in-package #:aitools.search.test)

(defun numbered-lines (count &key (match-every 0) (prefix "line"))
  "COUNT lines `<prefix> N`; every MATCH-EVERY-th also holds `hit`."
  (with-output-to-string (out)
    (loop for n from 1 to count
          do (format out "~A ~D~:[~; hit~]~%" prefix n (and (plusp match-every) (zerop (mod n match-every)))))))

(defun search-in (files &rest arguments)
  (apply #'run-flow #'search/k (make-fake-search-boundaries :files files) arguments))

(describe "aitools.search.application search/k blocks"
  (it-property "merges matches whose context touches into one block and keeps separate ones apart"
      ((offset (gen-integer :min 0 :max 30)))
    (let* ((first (+ offset 3))
           (second (+ offset 5))
           (third (+ offset 15))
           (pattern (format nil "line (~D|~D|~D)$" first second third)))
      (multiple-value-bind (kind fields)
          (search-in (list (list "/w/a.txt" (numbered-lines (+ offset 20))))
                     :patterns (list pattern) :context 1)
        (expect kind :to-be :ok)
        (let ((blocks (field fields "blocks")))
          (expect (length blocks) :to-be 2)
          (expect (jfield (first blocks) "start_line") :to-be (1- first))
          (expect (jfield (first blocks) "lines") :to-equal
                  (loop for n from (1- first) to (1+ second) collect (format nil "line ~D" n)))
          (expect (jfield (first blocks) "match_lines") :to-equal (list first second))
          (expect (jfield (second blocks) "match_lines") :to-equal (list third)))
        (expect (field fields "total_matches") :to-be 3)
        (expect (field fields "files_scanned") :to-be 1)
        (expect (field fields "mode") :to-equal "blocks"))))

  (it-property "lets --before and --after override --context"
      ((offset (gen-integer :min 0 :max 30)))
    (let ((line (+ 5 offset)))
      (multiple-value-bind (kind fields)
          (search-in (list (list "/w/a.txt" (numbered-lines (+ 10 offset))))
                     :patterns (list (format nil "line ~D$" line))
                     :context 3 :before 0 :after 1)
        (expect kind :to-be :ok)
        (let ((block (first (field fields "blocks"))))
          (expect (jfield block "start_line") :to-be line)
          (expect (jfield block "lines") :to-equal
                  (list (format nil "line ~D" line)
                        (format nil "line ~D" (1+ line))))))))

  (it-property "is partial past --limit with an exact total_matches and a next command"
      ((limit (gen-integer :min 1 :max 30))
       (extra (gen-integer :min 1 :max 30)))
    (let* ((count (+ limit extra))
           (total (* 2 count))
           (files (list (list "/w/a.txt" (numbered-lines (* 2 count) :match-every 2))
                        (list "/w/b.txt" (numbered-lines count :match-every 1)))))
      (multiple-value-bind (kind fields)
          (search-in files :patterns (list "hit") :limit limit :context 0)
        (expect kind :to-be :partial)
        (expect (field fields "total_matches") :to-be total)
        (expect (loop for block in (field fields "blocks")
                      sum (length (jfield block "match_lines"))) :to-be limit)
        (expect (false-p (field fields "truncated")) :to-be nil)
        (expect (first (field fields "next_commands"))
                :to-contain (format nil "--limit ~D" total)))))

  (it-property "reports files in path order whatever order the filesystem lists them in"
      ((suffix (gen-integer :min 0 :max 10000)))
    (let* ((paths (mapcar (lambda (path) (format nil "~A~D.txt" path suffix))
                          (list "z" "a/b" "a" "m")))
           (files (mapcar (lambda (path) (list (concatenate (quote string) "/w/" path) "hit")) paths)))
      (multiple-value-bind (kind fields) (search-in files :patterns (list "hit"))
        (expect kind :to-be :ok)
        (expect (mapcar (lambda (block) (jfield block "path")) (field fields "blocks"))
                :to-equal (sort (copy-list paths) (function string<))))))

  (it-property "produces byte-identical output for the same input"
      ((first-count (gen-integer :min 0 :max 60))
       (second-count (gen-integer :min 0 :max 60)))
    (let ((files (list (list "/w/a.txt" (numbered-lines first-count :match-every 3))
                       (list "/w/b.txt" (numbered-lines second-count :match-every 2)))))
      (expect (multiple-value-call (function rendered) (search-in files :patterns (list "hit")))
              :to-equal (multiple-value-call (function rendered) (search-in files :patterns (list "hit")))))))

(describe "aitools.search.application search/k errors, input, and scanning"
  (it-property "returns input.syntax-error (exit 1) with a --fixed repair for a bad regex"
      ((suffix (cl-weave:gen-string :min-length 0 :max-length 12 :alphabet "abc")))
    (let ((pattern (format nil "a~A(" suffix)))
      (multiple-value-bind (kind fields) (search-in (list (list "/w/a.txt" "x")) :patterns (list pattern))
        (expect kind :to-be :error)
        (expect (getf fields :code) :to-equal "input.syntax-error")
        (expect (getf fields :message) :to-contain pattern)
        (expect (aitools.protocol.domain:error-code-exit-code (getf fields :code)) :to-be 1)
        (expect (getf (first (getf fields :repairs)) :command) :to-contain "--fixed"))))

  (it-property "reads the pattern from standard input only with --stdin, dropping one trailing newline"
      ((suffix (cl-weave:gen-string :min-length 0 :max-length 12 :alphabet "abc")))
    (let* ((pattern (format nil "$1 ~C~A" (code-char 92) suffix))
           (line (format nil "x ~A y" pattern)))
      (multiple-value-bind (kind fields)
          (run-flow (function search/k)
                    (make-fake-search-boundaries :files (list (list "/w/a.txt" (format nil "~A~%" line)))
                                                 :stdin (format nil "~A~%" pattern))
                    :stdin t :fixed t)
        (expect kind :to-be :ok)
        (expect (field fields "total_matches") :to-be 1)
        (expect (jfield (first (field fields "blocks")) "lines") :to-equal (list line)))))

  (it-property "lists binary files in skipped instead of searching them"
      ((suffix (cl-weave:gen-string :min-length 0 :max-length 12 :alphabet "abc")))
    (let* ((path (format nil "bin~A.dat" suffix))
           (files (list (list (concatenate (quote string) "/w/" path)
                              (coerce #(104 105 116 0 1) (quote (vector (unsigned-byte 8)))))
                        (list "/w/t.txt" "hit"))))
      (multiple-value-bind (kind fields) (search-in files :patterns (list "hit"))
        (expect kind :to-be :ok)
        (let ((skipped (first (field fields "skipped"))))
          (expect skipped :to-be-truthy)
          (when skipped
            (expect (json-alist-value skipped "path") :to-equal path)
            (expect (json-alist-value skipped "reason") :to-equal "binary")))
        (expect (field fields "files_scanned") :to-be 1))))

  (it-property "applies .gitignore in a repository, reports ignore_source, and --no-ignore lifts it"
      ((suffix (cl-weave:gen-string :min-length 0 :max-length 12 :alphabet "abc")))
    (let* ((generated-path (format nil "out/gen~A.txt" suffix))
           (source-path (format nil "src~A.txt" suffix))
           (files (list (list "/w/.git/HEAD" (format nil "ref: refs/heads/main~%"))
                        (list "/w/.gitignore" (format nil "out/~%"))
                        (list (concatenate (quote string) "/w/" generated-path) "hit")
                        (list (concatenate (quote string) "/w/" source-path) "hit"))))
      (multiple-value-bind (kind fields) (search-in files :patterns (list "hit"))
        (expect kind :to-be :ok)
        (expect (field fields "ignore_source") :to-equal "gitignore")
        (expect (mapcar (lambda (block) (jfield block "path")) (field fields "blocks")) :to-equal (list source-path)))
      (multiple-value-bind (kind fields) (search-in files :patterns (list "hit") :no-ignore t)
        (expect kind :to-be :ok)
        (expect (field fields "ignore_source") :to-equal "none")
        (expect (mapcar (lambda (block) (jfield block "path")) (field fields "blocks"))
                :to-equal (list generated-path source-path)))))

  (describe "scan filters"
    (it-property "honours --glob and --skip-larger-than"
        ((size (gen-integer :min 1022 :max 3000)))
      (let* ((name (format nil "big~D.lisp" size))
             (large (concatenate (quote string) "hit" (make-string size :initial-element #\x)))
             (files (list (list "/w/a.lisp" "hit" :mtime 5000) (list "/w/b.txt" "hit" :mtime 100)
                          (list (concatenate (quote string) "/w/" name) large))))
        (expect (mapcar (lambda (block) (jfield block "path"))
                        (field (nth-value 1 (search-in files :patterns (list "hit") :glob (list "*.lisp") :skip-larger-than "1KiB")) "blocks"))
                :to-equal (list "a.lisp"))
        (expect (mapcar (lambda (entry) (list (jfield entry "path") (jfield entry "reason")))
                        (field (nth-value 1 (search-in files :patterns (list "hit") :skip-larger-than "1KiB")) "skipped"))
                :to-equal (list (list name "too-large")))))
    (it-property "honours --newer with a reference path"
        ((suffix (cl-weave:gen-string :min-length 0 :max-length 12 :alphabet "abc")))
      (let* ((name (format nil "a~A.lisp" suffix))
             (files (list (list (concatenate (quote string) "/w/" name) "hit" :mtime 5000)
                          (list "/w/b.txt" "hit" :mtime 100)
                          (list "/w/big.lisp" "hit" :mtime 1000))))
        (expect (mapcar (lambda (block) (jfield block "path"))
                        (field (nth-value 1 (search-in files :patterns (list "hit") :newer "/w/b.txt")) "blocks"))
                :to-equal (list name "big.lisp")))))

  (it-property "skips a file on which the bounded advanced executor runs out of steps, and searches the rest"
      ((suffix (cl-weave:gen-string :min-length 0 :max-length 12 :alphabet "abc")))
    (let ((name (format nil "a~A.txt" suffix)))
      (multiple-value-bind (kind fields)
          (search-in (list (list (concatenate (quote string) "/w/" name) (make-string 40 :initial-element #\a))
                           (list "/w/b.txt" "ab"))
                     :patterns (list "(a+)+(?=[bc])"))
        (expect kind :to-be :ok)
        (expect (mapcar (lambda (entry) (list (json-alist-value entry "path") (json-alist-value entry "reason")))
                        (field fields "skipped"))
                :to-equal (list (list name "regex-limit")))
        (expect (field fields "total_matches") :to-be 1))))

  (it-property "reports a start path that does not exist as input.not-found"
      ((suffix (cl-weave:gen-string :min-length 0 :max-length 12 :alphabet "abc")))
    (let ((path (concatenate (quote string) "nope" suffix)))
      (multiple-value-bind (kind fields)
          (search-in (list (list "/w/a.txt" "x")) :patterns (list "x") :paths (list path))
        (expect kind :to-be :error)
        (expect (getf fields :code) :to-equal "input.not-found")
        (expect (getf fields :message) :to-contain path))))

  (it "masks secrets in the returned lines of the written envelope"
    (let ((text (multiple-value-call #'rendered
                  (search-in (list (list "/w/a.txt" (format nil "token ghp_abcdefghijklmnopqrstuvwxyz0123456789~%")))
                             :patterns '("token")))))
      (expect text :to-contain "token [REDACTED_SECRET]")
      (expect text :to-contain "\"redactions\":1")
      (expect (search "ghp_" text) :to-be nil)))

  (it "skips a file as regex-limit once the run's cumulative regex budget is spent"
    ;; The per-call step budget resets per line; a run budget already spent
    ;; stands in for a cumulative overrun and must stop the file, not the
    ;; whole command. It is negative, not zero: a zero budget puts the
    ;; deadline at the current tick, and SBCL's Linux clock is
    ;; CLOCK_MONOTONIC_COARSE, which can still read that same tick when the
    ;; matcher checks it, so the deadline would not yet be past.
    (let ((aitools.search.application::*search-regex-budget-seconds* -1))
      (multiple-value-bind (kind fields)
          (search-in (list (list "/w/a.txt" "hit here")) :patterns '("hit"))
        (expect kind :to-be :ok)
        (expect (mapcar (lambda (entry) (list (json-alist-value entry "path") (json-alist-value entry "reason")))
                        (field fields "skipped"))
                :to-equal '(("a.txt" "regex-limit")))
        (expect (field fields "total_matches") :to-be 0)))))

(describe "aitools.search.application benchmark"
  (it "records advisory timings for a correct in-memory search flow"
    (let* ((files (list (list "/w/a.txt" (numbered-lines 128 :match-every 4))))
           (boundaries (make-fake-search-boundaries :files files))
           (runs 0)
           (outputs nil))
      (multiple-value-bind (kind fields)
          (run-flow (function search/k) boundaries :patterns (quote ("hit")) :context 0 :limit 50)
        (expect kind :to-be :ok)
        (expect (field fields "total_matches") :to-be 32))
      (let* ((expected (multiple-value-call (function rendered)
                         (run-flow (function search/k) boundaries :patterns (quote ("hit")) :context 0 :limit 50)))
             (result (cl-weave:benchmark (:warmup 2 :samples 5 :iterations 5)
                        (incf runs)
                        (push (multiple-value-call (function rendered)
                                (run-flow (function search/k) boundaries :patterns (quote ("hit")) :context 0 :limit 50))
                              outputs))))
        (expect runs :to-be 27)
        (expect (length outputs) :to-be 27)
        (expect (cl-weave:benchmark-result-warmup result) :to-be 2)
        (expect (cl-weave:benchmark-result-iterations result) :to-be 5)
        (expect (length (cl-weave:benchmark-result-samples result)) :to-be 5)
        (expect (every (function realp) (cl-weave:benchmark-result-samples result)) :to-be-truthy)
        (expect (every (lambda (output) (string= output expected)) outputs) :to-be-truthy)))))
