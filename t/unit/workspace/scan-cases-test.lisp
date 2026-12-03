(in-package #:aitools.workspace.test)

(describe "aitools.workspace.application scan: order, filters, and exits"
  (it "applies scan filter reasons at size and mtime boundaries"
    (let* ((size 8)
           (mtime 100)
           (entry (make-workspace-entry :name "a.lisp" :kind :file :size size :mtime mtime))
           (directory (make-workspace-entry :name "a.lisp" :kind :directory :size size :mtime mtime))
           (filter (make-glob-filter (list "*.lisp"))))
      (expect (scan-filter-reason entry "a.lisp" nil filter (constantly t) size (1- mtime)) :to-be nil)
      (expect (scan-filter-reason entry "a.lisp" nil filter (constantly t) size mtime) :to-be :too-old)
      (expect (scan-filter-reason entry "a.lisp" nil filter nil (1- size) nil) :to-be :too-large)
      (expect (scan-filter-reason directory "a.lisp" nil filter nil (1- size) nil) :to-be nil)))

  (it-each (("a") ("漢") ("a b"))
    "emits representative names in full-path order, with a directory sorting as NAME/: ~A" (name)
    (let* ((file (format nil "~A.txt" name))
            (directory name)
            (child (format nil "~A/b" name))
            (later (format nil "~A0" name))
            (host (repo-host (list (cons file "") (cons child "") (cons later "")))))
       (expect (scan-paths host (resolved-root host)) :to-equal (list file directory child later))))

  (it-each (("a") ("漢") ("a b"))
    "filters representative filenames by glob, language predicate, and mtime: ~A" (stem)
    (let* ((lisp (format nil "~A.lisp" stem))
            (python (format nil "~A.py" stem))
            (nested (format nil "d/~A.lisp" stem))
            (host (repo-host (list (cons lisp "") (cons python "") (cons nested ""))))
            (root (resolved-root host)))
       (expect (scan-paths host root :glob (list "*.lisp"))
               :to-equal (sort (list lisp nested) #'string<))
       (expect (scan-paths host root :lang (lambda (path) (search ".py" path)))
               :to-equal (list python))
       (expect (scan-paths host root :newer 1000) :to-equal nil)
       (expect (length (scan-paths host root :newer 999)) :to-be 4)))

  (it "reports files above the size limit and emits files at the limit"
    (let* ((limit 8)
           (host
            (repo-host
             (list (cons "small" (make-string limit :initial-element #\a))
                   (cons "big" (make-string (1+ limit) :initial-element #\b)))))
           (skipped nil))
      (expect
       (scan-paths host
                   (resolved-root host)
                   :skip-larger-than
                   limit
                   :on-skip
                   (lambda (entry reason)
                     (expect (list (scan-entry-name entry) (scan-entry-mtime entry)) :to-equal (list "big" 1000))
                     (push (list (scan-entry-path entry) reason) skipped)))
       :to-equal
       (list "small"))
      (expect skipped :to-equal (list (list "big" :too-large)))))

  (it-each (("a") ("漢") ("a b"))
    "stops at representative directory without listing its child: ~A" (stem)
    (let* ((directory (format nil "m~A" stem))
            (counts (make-hash-table :test 'equal))
            (host (counting-host (repo-host (list (cons "a" "")
                                                 (cons (format nil "~A/child" directory) "")
                                                 (cons "z" ""))) counts))
            (seen nil))
       (expect (multiple-value-list
                (call-with-workspace-scan/k
                 host (resolved-root host)
                 :emit (lambda (entry result)
                         (declare (ignore result))
                         (push (scan-entry-path entry) seen)
                         (when (string= (scan-entry-path entry) directory) :stop))
                 :on-complete (lambda (source stopped) (values source stopped :stopped))
                 :on-error (lambda (&rest args) args)))
               :to-equal (list :gitignore t :stopped))
       (expect (reverse seen) :to-equal (list "a" directory))
       (expect (gethash (format nil "/r/~A" directory) counts) :to-be-falsy)))

  (it "delivers WORK results in path order when the mapper runs them backwards"
    (let* ((count 150)
           (files
            (loop for i below
                  count
                  collect (cons (format nil "f~3,'0D" i) "")))
           (base (repo-host files))
           (host
            (make-workspace-boundaries :list-directory
                                       (lambda (path)
                                         (host-list-directory base path))
                                       :stat
                                       (lambda (path)
                                         (host-stat base path))
                                       :read-link
                                       (lambda (path)
                                         (host-read-link base path))
                                       :read-octets
                                       (lambda (path)
                                         (host-read-octets base path))
                                       :environment
                                       (cl-boundary-kit:boundary-context-require base :environment)
                                       :working-directory
                                       (cl-boundary-kit:boundary-context-require base :working-directory)
                                       :home-directory
                                       (lambda ()
                                         (host-home-directory base))
                                       :call-with-ordered-mapper
                                       (lambda (thunk)
                                         (funcall thunk
                                                  (lambda (mapper items)
                                                    (reverse (mapcar mapper (reverse items))))))))
           (results nil))
      (call-with-workspace-scan/k host
                                  (resolved-root host)
                                  :work
                                  (lambda (entry)
                                    (string-upcase (scan-entry-path entry)))
                                  :emit
                                  (lambda (entry result)
                                    (push (list (scan-entry-path entry) result) results)
                                    nil)
                                  :on-complete
                                  (constantly nil)
                                  :on-error
                                  (constantly nil))
      (setf results (nreverse results))
      (expect (length results) :to-be 150)
      (expect (first results) :to-equal '("f000" "F000"))
      (expect (car (last results)) :to-equal '("f149" "F149"))
      (expect (mapcar #'first results) :to-equal (sort (mapcar #'first results) #'string<))
      (expect results
              :to-equal
              (mapcar
               (lambda (file)
                 (list (car file) (string-upcase (car file))))
               files))))

  (it-each (("a") ("漢") ("a b"))
    "scans explicit starting points, including representative ignored files: ~A" (stem)
    (let* ((ignored (format nil "x/~A.log" stem))
            (visible (format nil "x/~A.txt" stem))
            (other (format nil "y/~A.txt" stem))
            (host (repo-host (list (cons ".gitignore" "*.log") (cons ignored "")
                                   (cons visible "") (cons other ""))))
            (root (resolved-root host)))
       (expect (scan-paths host root :paths (list "y" ignored)) :to-equal (list ignored other))
       (expect (scan-paths host root :paths (list "x" visible)) :to-equal (list visible))))

  (it "refuses starting points outside the root and reports missing ones"
    (let* ((host (repo-host '(("a" . ""))))
           (root (resolved-root host)))
      (expect (call-with-workspace-scan/k host root :paths '("../elsewhere")
                                                    :emit (constantly nil) :on-complete (constantly :done)
                                                    :on-error (lambda (reason path) (list reason path)))
              :to-equal '(:outside-root "../elsewhere"))
      (expect (call-with-workspace-scan/k host root :paths '("missing")
                                                    :emit (constantly nil) :on-complete (constantly :done)
                                                    :on-error (lambda (reason path) (list reason path)))
              :to-equal '(:not-found "missing"))))
  (it "treats a NIL skip callback as omitted"
    (let ((host (repo-host '(("big" . "0123456789")))))
      (expect (call-with-workspace-scan/k host (resolved-root host)
                :skip-larger-than 5 :on-skip nil
                :emit (constantly nil)
                :on-complete (constantly :done)
                :on-error (constantly :error))
              :to-be :done)))
  (it "deduplicates and prunes overlapping starting paths"
    (let* ((host (repo-host '(("x/a" . "") ("x/b" . "") ("xy/c" . ""))))
           (root (resolved-root host)))
      (expect (scan-paths host root :paths '("x/a" "x/a")) :to-equal '("x/a"))
      (expect (scan-paths host root :paths '("x/a" "x")) :to-equal '("x/a" "x/b"))
      (expect (scan-paths host root :paths '("x" "x/a")) :to-equal '("x/a" "x/b"))
      (expect (scan-paths host root :paths '("x" "xy")) :to-equal '("x/a" "x/b" "xy/c"))
      (expect (scan-paths host root :paths '("x/a" "" "x"))
              :to-equal '("x" "x/a" "x/b" "xy" "xy/c"))))
  (it "accepts files at zero and one byte limits and skips the next byte"
    (let* ((host (repo-host '(("empty" . "") ("one" . "a") ("two" . "ab"))))
           (root (resolved-root host)))
      (expect (scan-paths host root :skip-larger-than 0) :to-equal '("empty"))
      (expect (scan-paths host root :skip-larger-than 1) :to-equal '("empty" "one"))))
  (it "filters by glob, language predicate, and mtime"
    (let* ((host (repo-host '(("a.lisp" . "") ("b.py" . "") ("d/c.lisp" . ""))))
           (root (resolved-root host)))
      (expect (scan-paths host root :glob '("*.lisp")) :to-equal '("a.lisp" "d/c.lisp"))
      (expect (scan-paths host root :lang (lambda (path) (search ".py" path))) :to-equal '("b.py"))
      (expect (scan-paths host root :newer 1000) :to-equal '())
      (expect (length (scan-paths host root :newer 999)) :to-be 4)))
  (it "reports files above --skip-larger-than instead of emitting them"
    (let* ((host (repo-host '(("small" . "x") ("big" . "0123456789"))))
           (skipped '()))
      (expect (scan-paths host (resolved-root host) :skip-larger-than 5
                                                    :on-skip (lambda (entry reason)
                                                               (expect (list (scan-entry-name entry) (scan-entry-mtime entry)) :to-equal (list "big" 1000))
                                                               (push (list (scan-entry-path entry) reason) skipped)))
              :to-equal '("small"))
      (expect skipped :to-equal '(("big" :too-large)))))
  (it "stops when EMIT returns :STOP without listing the child directory"
    (let* ((counts (make-hash-table :test 'equal))
           (host (counting-host
                  (repo-host '(("a" . "") ("b/child" . "") ("c" . "")))
                  counts))
           (seen '()))
      (expect
       (multiple-value-list
        (call-with-workspace-scan/k
         host
         (resolved-root host)
         :emit (lambda (entry result)
                 (declare (ignore result))
                 (push (scan-entry-path entry) seen)
                 (when (string= (scan-entry-path entry) "b") :stop))
         :on-complete (lambda (source stopped)
                        (values source stopped :stopped))
         :on-error (lambda (&rest args) args)))
       :to-equal '(:gitignore t :stopped))
      (expect (reverse seen) :to-equal '("a" "b"))
      (expect (gethash "/r/b" counts) :to-be-falsy)))
  (it "scans explicit starting points, emitting a named file even when ignored"
    (let* ((host (repo-host '((".gitignore" . "*.log") ("x/a.log" . "") ("x/b" . "") ("y/c" . ""))))
           (root (resolved-root host)))
      (expect (scan-paths host root :paths '("y" "x/a.log")) :to-equal '("x/a.log" "y/c"))
      (expect (scan-paths host root :paths '("x" "x/b")) :to-equal '("x/b")))))

(describe "workspace fixed scan filter classifications"
  (it "classifies language, glob, and explicit-start filters"
    (let ((entry (make-workspace-entry :name "a.lisp" :kind :file :size 8 :mtime 100))
          (filter (make-glob-filter (list "*.lisp"))))
      (expect (scan-filter-reason entry "a.lisp" nil filter (constantly nil) 9 nil) :to-be :language)
      (expect (scan-filter-reason entry "a.txt" nil filter nil 9 nil) :to-be :glob)
      (expect (scan-filter-reason entry "a.txt" t filter nil 9 nil) :to-be nil))))
