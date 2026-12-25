;;;;
;;;; The search context over the real filesystem: the production workspace
;;;; host (a CPU-sized worker pool) and text boundary context, a real store for
;;;; `--tx`, and the rule that scanning never
;;;; starts a git process.
(in-package #:aitools.search.test)

(defun %write-file (path content)
  (ensure-directories-exist (sb-ext:parse-native-namestring path))
  (with-open-file (out (sb-ext:parse-native-namestring path) :direction :output :if-exists :supersede
                                                             :element-type '(unsigned-byte 8))
    (write-sequence (%bytes content) out)))

(defun %real-root (directory)
  (string-right-trim "/" (namestring (truename (sb-ext:parse-native-namestring
                                                (concatenate 'string directory "/"))))))

(defun %host-boundaries (root &key open-store)
  (aitools.search.composition::make-search-dependencies :clock (cl-boundary-kit:make-clock) :stdin-reader (function aitools.text.infrastructure:read-stdin-octets) :workspace-host
   (aitools.workspace.infrastructure:make-host-workspace-boundaries
    :getenv (constantly nil)
    :home-directory (constantly "/nonexistent-home")
    :current-directory (constantly root))
   :text-source (aitools.text.infrastructure:make-host-text-source)
   :open-store open-store))

(defmacro %with-temp-workspace ((root) &body body)
  `(let ((,root (%real-root (sb-posix:mkdtemp (format nil "~A/aitools-search-XXXXXX"
                                                      (string-right-trim "/" (or (sb-posix:getenv "TMPDIR") "/tmp")))))))
     (unwind-protect (progn ,@body)
       (uiop:delete-directory-tree (sb-ext:parse-native-namestring (concatenate 'string ,root "/"))
                                   :validate (lambda (path) (search "aitools-search-" (namestring path)))))))

(defun %block-paths (fields)
  (mapcar (lambda (block) (jfield block "path")) (field fields "blocks")))

(describe "aitools.search on the real filesystem"
  (it "returns path-ordered, byte-identical results from the parallel worker pool"
    (%with-temp-workspace (root)
      (let ((expected '()))
        ;; Names chosen so creation order, directory order, and path order differ.
        (loop for d in '("zeta" "alpha" "mid" "Beta")
              do (loop for f in '("9.txt" "10.txt" "a.txt" "_.txt" "Z.txt")
                       for path = (format nil "~A/~A" d f)
                       do (%write-file (format nil "~A/~A" root path) (format nil "one~%hit ~A~%" path))
                          (push path expected)))
        (%write-file (format nil "~A/top.txt" root) "hit")
        (push "top.txt" expected)
        (let ((boundaries (%host-boundaries root)))
          (multiple-value-bind (kind fields) (run-flow #'search/k boundaries :patterns '("hit") :limit 100)
            (expect kind :to-be :ok)
            (expect (%block-paths fields) :to-equal (sort (copy-list expected) #'string<))
            (expect (multiple-value-call #'rendered (run-flow #'search/k boundaries :patterns '("hit") :limit 100))
                    :to-equal (rendered kind fields)))))))

  (it "reads through a tx: staged edits, additions, deletions, and the tx's .gitignore"
    (aitools.store.test-support:call-with-temp-store (lambda (store) (let* ((root (%real-root (aitools.store.application:store-root store)))
             (boundaries (%host-boundaries root :open-store (constantly store))))
        (%write-file (format nil "~A/.git/HEAD" root) (format nil "ref: refs/heads/main~%"))
        (%write-file (format nil "~A/a.txt" root) "old hit")
        (%write-file (format nil "~A/gone.txt" root) "hit")
        (%write-file (format nil "~A/secret.txt" root) "hit")
        (let ((tx (aitools.store.application:tx-begin/k store :on-begun (lambda (id name created)
                                                                           (declare (ignore name created))
                                                                           id)
                                                               :on-busy (lambda () (fail "tx begin busy")))))
          (aitools.store.application:tx-stage/k
           store tx '("test")
           (lambda (view commit reject)
             (declare (ignore view reject))
             (funcall commit (list (aitools.store.domain:write-file-request "a.txt" (%bytes "new hit"))
                                   (aitools.store.domain:write-file-request "new/added.txt" (%bytes "hit"))
                                   (aitools.store.domain:write-file-request ".gitignore" (%bytes (format nil "secret.txt~%")))
                                   (aitools.store.domain:delete-request "gone.txt"))))
           :on-staged (lambda (tx-op results) (declare (ignore results)) tx-op)
           :on-rejected (lambda (code &rest rest) (fail (format nil "stage rejected ~A ~S" code rest)))
           :on-not-found (lambda () (fail "tx not found"))
           :on-busy (lambda () (fail "tx busy")))
          (multiple-value-bind (kind fields) (run-flow #'search/k boundaries :patterns '("hit") :context 0 :tx tx)
            (expect kind :to-be :ok)
            (expect (%block-paths fields) :to-equal '("a.txt" "new/added.txt"))
            (expect (jfield (first (field fields "blocks")) "lines") :to-equal '("new hit")))
          (multiple-value-bind (kind fields) (run-flow #'search/k boundaries :patterns '("hit") :context 0)
            (expect kind :to-be :ok)
            (expect (%block-paths fields) :to-equal '("a.txt" "gone.txt" "secret.txt")))
          (multiple-value-bind (kind fields) (run-flow #'find/k boundaries :type :file :tx tx)
            (expect kind :to-be :ok)
            (expect (mapcar (lambda (item) (jfield item "path")) (field fields "items"))
                    :to-equal '(".gitignore" "a.txt" "new/added.txt")))
          (multiple-value-bind (kind fields) (run-flow #'find/k boundaries :type :file :tx "tx-missing")
            (declare (ignore kind))
            (expect (getf fields :code) :to-equal "input.not-found"))
          (expect (probe-file (sb-ext:parse-native-namestring (format nil "~A/new/added.txt" root))) :to-be nil)))) :io nil))

  (it "never starts a process: the search context names no process or git kit"
    (let ((sources (directory (merge-pathnames (make-pathname :directory '(:relative "packages" "feature" "search" "src" :wild-inferiors)
                                                   :name :wild :type "lisp")
                                    (asdf:system-source-directory "aitools")))))
      (expect (length sources) :to-be-greater-than 10)
      (dolist (source sources)
        (let ((text (uiop:read-file-string source)))
          (dolist (needle '("process-kit:" "run-program" "run-git"))
            (expect (search needle text :test #'char-equal) :to-be nil))))))
  (it "reads from disk when a tx has no staged paths"
    (aitools.store.test-support:call-with-temp-store (lambda (store) (let* ((root (%real-root (aitools.store.application:store-root store)))
             (boundaries (%host-boundaries root :open-store (constantly store))))
        (%write-file (format nil "~A/a.txt" root) "disk hit")
        (let ((tx (aitools.store.application:tx-begin/k
                   store
                   :on-begun (lambda (id name created)
                               (declare (ignore name created))
                               id)
                   :on-busy (lambda () (fail "tx begin busy")))))
          (multiple-value-bind (kind fields)
              (run-flow #'search/k boundaries :patterns '("hit") :tx tx)
            (expect kind :to-be :ok)
            (expect (%block-paths fields) :to-equal '("a.txt"))
            (expect (jfield (first (field fields "blocks")) "lines")
                    :to-equal '("disk hit")))))) :io nil)))

(defun %begin-staged-tx (store requests)
  "A new tx of STORE with REQUESTS staged in it; its id."
  (let ((tx (aitools.store.application:tx-begin/k store :on-begun (lambda (id name created)
                                                                     (declare (ignore name created))
                                                                     id)
                                                         :on-busy (lambda () (fail "tx begin busy")))))
    (aitools.store.application:tx-stage/k
     store tx '("test")
     (lambda (view commit reject)
       (declare (ignore view reject))
       (funcall commit requests))
     :on-staged (lambda (tx-op results) (declare (ignore results)) tx-op)
     :on-rejected (lambda (code &rest rest) (fail (format nil "stage rejected ~A ~S" code rest)))
     :on-not-found (lambda () (fail "tx not found"))
     :on-busy (lambda () (fail "tx busy")))
    tx))

(describe "aitools.search read-through of a tx on the real filesystem"
  (it "carries --tx into every flow's next command and reads staged, deleted, and binary paths from the tx"
    (aitools.store.test-support:call-with-temp-store (lambda (store) (let* ((root (%real-root (aitools.store.application:store-root store)))
             (boundaries (%host-boundaries root :open-store (constantly store))))
        (%write-file (format nil "~A/.git/HEAD" root) (format nil "ref: refs/heads/main~%"))
        (%write-file (format nil "~A/a.lisp" root) "(defun old ())")
        ;; Read from disk through the overlay: the tx does not stage it.
        (%write-file (format nil "~A/.gitignore" root) (format nil "ignored.lisp~%"))
        (%write-file (format nil "~A/ignored.lisp" root) (format nil "(parse)~%"))
        (%write-file (format nil "~A/sub/.gitignore" root) (format nil "x.lisp~%"))
        (%write-file (format nil "~A/sub/x.lisp" root) (format nil "(parse)~%"))
        (%write-file (format nil "~A/gone.lisp" root) (format nil "(defun parse ())~%"))
        (let* ((tx (%begin-staged-tx
                    store
                    (list (aitools.store.domain:write-file-request "a.lisp" (%bytes (format nil "(defun parse ())~%(parse)~%")))
                          (aitools.store.domain:write-file-request "sub/b.lisp" (%bytes (format nil "(defun parse-b ())~%")))
                          (aitools.store.domain:write-file-request "fresh/c.py" (%bytes (format nil "parse = 1~%")))
                          (aitools.store.domain:write-file-request "two.lisp" (%bytes (format nil "(defun one ())~%(defun two ())~%")))
                          (aitools.store.domain:write-file-request "bin.lisp" (coerce #(40 0 41) '(vector (unsigned-byte 8))))
                          (aitools.store.domain:delete-request "sub/.gitignore")
                          (aitools.store.domain:delete-request "gone.lisp"))))
               (suffix (format nil "--tx ~A" tx)))
          (flet ((next (flow &rest arguments)
                   (multiple-value-bind (kind fields) (apply #'run-flow flow boundaries :tx tx arguments)
                     (expect kind :to-be :partial)
                     (first (field fields "next_commands")))))
            (expect (next #'search/k :patterns '("parse") :limit 1)
                    :to-equal (format nil "aitools search --pattern parse --before 2 --after 2 --limit 1 --offset 1 ~A" suffix))
            (expect (next #'code-defs/k :name "parse" :prefix t :limit 1)
                    :to-equal (format nil "aitools code defs parse --prefix --offset 1 --limit 1 ~A" suffix))
            (expect (next #'code-refs/k :name "parse" :limit 1)
                    :to-equal (format nil "aitools code refs parse --offset 1 --limit 1 ~A" suffix))
            (expect (next #'code-outline/k :path "two.lisp" :limit 1)
                    :to-equal (format nil "aitools code outline two.lisp --offset 1 --limit 1 ~A" suffix))
            (expect (next #'code-outline/k :path "two.lisp" :limit 1 :root root)
                    :to-equal (format nil "aitools --root ~A code outline two.lisp --offset 1 --limit 1 ~A" root suffix))
            (expect (next #'overview/k :limit 1) :to-equal (format nil "aitools overview --limit 2 ~A" suffix))
            (expect (next #'find/k :type :file :limit 1) :to-equal (format nil "aitools find --type file --offset 1 --limit 1 ~A" suffix)))
          (multiple-value-bind (kind fields) (run-flow #'search/k boundaries :patterns '("parse") :context 0 :tx tx :limit 50)
            (expect kind :to-be :ok)
            ;; sub/x.lisp shows because the tx deletes the .gitignore that hid it.
            (expect (%block-paths fields) :to-equal '("a.lisp" "fresh/c.py" "sub/b.lisp" "sub/x.lisp"))
            (expect (mapcar (lambda (entry) (json-alist-value entry "reason")) (field fields "skipped")) :to-equal '("binary")))
          (multiple-value-bind (kind fields) (run-flow #'code-outline/k boundaries :path "gone.lisp" :tx tx)
            (expect kind :to-be :error)
            (expect (getf fields :code) :to-equal "input.not-found"))
          (multiple-value-bind (kind fields) (run-flow #'code-outline/k boundaries :path "gone.lisp" :root root :tx tx)
            (expect kind :to-be :error)
            (expect (getf (first (getf fields :repairs)) :command)
                    :to-equal (format nil "aitools --root ~A find gone.lisp" root)))
          (multiple-value-bind (kind fields) (run-flow #'find/k boundaries :path "fresh" :tx tx)
            (expect kind :to-be :ok)
            (expect (mapcar (lambda (item) (jfield item "path")) (field fields "items")) :to-equal '("fresh/c.py")))))) :io nil)))

(describe "aitools.search find repair of a missing file on the real filesystem"
  (it "finds the file by name when run from the same directory outside --root"
    (%with-temp-workspace (base)
      (let ((root (format nil "~A/w" base)) (cwd (format nil "~A/elsewhere" base)))
        (%write-file (format nil "~A/src/real.lisp" root) "(defun real ())")
        (%write-file (format nil "~A/other.txt" cwd) "x")
        (multiple-value-bind (code stdout stderr)
            (dispatch-search (%host-boundaries cwd) "--root" root "code" "outline" (format nil "~A/lib/real.lisp" root))
          (declare (ignore stdout))
          (expect code :to-be 1)
          (let* ((command (json-get stderr "error" "repairs" 0 "command"))
                 (found (nth-value 1 (apply #'dispatch-search (%host-boundaries cwd)
                                            (rest (uiop:split-string command :separator " "))))))
            (expect (json-get found "total") :to-be 1)
            (expect (json-get found "items" 0 "path") :to-equal "src/real.lisp")))))))

(defun %production-stdin (limit)
  "The outcome of the production :SEARCH-READ-STDIN-OCTETS reader with LIMIT."
  (let* ((boundaries (aitools.search.composition::make-search-dependencies :clock (cl-boundary-kit:make-clock) :stdin-reader (function aitools.text.infrastructure:read-stdin-octets)))
         (reader
           (cl-boundary-kit:boundary-context-require
            boundaries :search-read-stdin-octets))
         (outcome (funcall reader limit)))
    (ecase (first outcome)
      (:octets
       (let ((octets (second outcome)))
         (list :octets
               (length octets)
               (and (plusp (length octets)) (aref octets 0)))))
      (:too-large (list :too-large))
      (:failure (list :failure (stringp (second outcome)))))))

(describe "aitools.search production boundaries"
  (it "reads standard input as raw octets up to the limit, over several reads"
    (%with-temp-workspace (root)
      (let ((path (format nil "~A/in" root)))
        (%write-file path (make-array 10000 :element-type '(unsigned-byte 8) :initial-element 255))
        (aitools.test.support:with-stdin-from (path) (expect (%production-stdin 10000) :to-equal '(:octets 10000 255)))
        (aitools.test.support:with-stdin-from (path) (expect (%production-stdin 9999) :to-equal '(:too-large)))
        (%write-file path "")
        (aitools.test.support:with-stdin-from (path) (expect (%production-stdin 10) :to-equal '(:octets 0 nil))))))

  (it "reports a standard input that cannot be read as a failure"
    (%with-temp-workspace (root)
      (aitools.test.support:with-stdin-from (root) (expect (%production-stdin 10) :to-equal '(:failure t)))))

  (it "provides raw universal time from its production clock"
    (let* ((boundaries
             (aitools.search.composition::make-search-dependencies :clock (cl-boundary-kit:make-clock) :stdin-reader (function aitools.text.infrastructure:read-stdin-octets)))
           (now
             (cl-boundary-kit:clock-now
              (cl-boundary-kit:boundary-context-require boundaries :clock)))
           (expected (get-universal-time)))
      (expect (<= (abs (- now expected)) 2) :to-be t))))
