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
  (aitools.search.composition::make-search-dependencies
   :workspace-host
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
  (cl-weave:it-property
   "returns path-ordered, byte-identical results from the parallel worker pool"
   ((directory (cl-weave:gen-string :min-length 1 :max-length 8 :alphabet "zetaAlphaBetaMid_"))
    (filename (cl-weave:gen-string :min-length 1 :max-length 8 :alphabet "aZ_910")))
   (%with-temp-workspace (root)
     (let ((expected '()))
       (loop for index from 19 downto 0
             for path = (format nil "~A~D/~A~D.txt" directory (mod index 4) filename index)
             do (%write-file (format nil "~A/~A" root path) (format nil "one~%hit ~A~%" path))
                (push path expected))
       (%write-file (format nil "~A/top.txt" root) "hit")
       (push "top.txt" expected)
       (let ((boundaries (%host-boundaries root)))
         (multiple-value-bind (kind fields)
             (run-flow #'search/k boundaries :patterns '("hit") :limit 100)
           (expect kind :to-be :ok)
           (expect (%block-paths fields) :to-equal (sort (copy-list expected) #'string<))
           (expect (multiple-value-call #'rendered
                     (run-flow #'search/k boundaries :patterns '("hit") :limit 100))
                   :to-equal (rendered kind fields)))))))

  (cl-weave:it-property "reads through a tx: staged edits, additions, deletions, and the tx's .gitignore"
    ((suffix (cl-weave:gen-string :min-length 0 :max-length 12 :alphabet "abc")))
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
             (funcall commit (list (aitools.store.domain:write-file-request "a.txt" (%bytes (format nil "new~A hit" suffix)))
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
            (expect (jfield (first (field fields "blocks")) "lines") :to-equal (list (format nil "new~A hit" suffix))))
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
  (cl-weave:it-property "reads from disk when a tx has no staged paths"
    ((suffix (cl-weave:gen-string :min-length 0 :max-length 12 :alphabet "abc")))
    (aitools.store.test-support:call-with-temp-store (lambda (store) (let* ((root (%real-root (aitools.store.application:store-root store)))
             (boundaries (%host-boundaries root :open-store (constantly store))))
        (%write-file (format nil "~A/a.txt" root) (format nil "disk~A hit" suffix))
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
                    :to-equal (list (format nil "disk~A hit" suffix))))))) :io nil)))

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
  (cl-weave:it-property "carries --tx into every flow's next command and reads staged, deleted, and binary paths from the tx"
    ((stem (cl-weave:gen-string :min-length 0 :max-length 12 :alphabet "abc")))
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
                          (aitools.store.domain:write-file-request (format nil "fresh/c~A.py" stem) (%bytes (format nil "parse = 1~%")))
                          (aitools.store.domain:write-file-request "bin.lisp" (coerce #(40 0 41) '(vector (unsigned-byte 8))))
                          (aitools.store.domain:delete-request "sub/.gitignore")
                          (aitools.store.domain:delete-request "gone.lisp"))))
               (suffix (format nil "--tx ~A" tx)))
          (flet ((next (flow &rest arguments)
                   (multiple-value-bind (kind fields) (apply #'run-flow flow boundaries :tx tx arguments)
                     (expect kind :to-be :partial)
                     (first (field fields "next_commands")))))
            (expect (next #'search/k :patterns '("parse") :limit 1)
                    :to-equal (format nil "aitools search --pattern parse --before 2 --after 2 --limit 5 ~A" suffix))
            (expect (next #'code-defs/k :name "parse" :prefix t :limit 1)
                    :to-equal (format nil "aitools code defs parse --prefix --limit 2 ~A" suffix))
            (expect (next #'code-refs/k :name "parse" :limit 1)
                    :to-equal (format nil "aitools code refs parse --limit 4 ~A" suffix))
            (expect (next #'overview/k :limit 1) :to-equal (format nil "aitools overview --limit 2 ~A" suffix))
            (expect (next #'find/k :type :file :limit 1) :to-equal (format nil "aitools find --type file --limit 6 ~A" suffix)))
          (multiple-value-bind (kind fields) (run-flow #'search/k boundaries :patterns '("parse") :context 0 :tx tx :limit 50)
            (expect kind :to-be :ok)
            ;; sub/x.lisp shows because the tx deletes the .gitignore that hid it.
            (expect (%block-paths fields) :to-equal (list "a.lisp" (format nil "fresh/c~A.py" stem) "sub/b.lisp" "sub/x.lisp"))
            (expect (mapcar (lambda (entry) (json-alist-value entry "reason")) (field fields "skipped")) :to-equal '("binary")))
          (multiple-value-bind (kind fields) (run-flow #'code-outline/k boundaries :path "gone.lisp" :tx tx)
            (expect kind :to-be :error)
            (expect (getf fields :code) :to-equal "input.not-found"))
          (multiple-value-bind (kind fields) (run-flow #'find/k boundaries :path "fresh" :tx tx)
            (expect kind :to-be :ok)
            (expect (mapcar (lambda (item) (jfield item "path")) (field fields "items")) :to-equal (list (format nil "fresh/c~A.py" stem))))))) :io nil)))

(defun %production-stdin (limit)
  "The outcome of the production :SEARCH-READ-STDIN-OCTETS reader with LIMIT."
  (let* ((boundaries (aitools.search.composition::make-search-dependencies))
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
  (it "reads stdin at empty, single-byte, and multi-read limits"
    (%with-temp-workspace (root)
      (let ((path (format nil "~A/in" root)))
        (dolist (size '(0 1 10000))
          (%write-file path (make-array size :element-type '(unsigned-byte 8) :initial-element 255))
          (aitools.test.support:with-stdin-from (path)
            (expect (%production-stdin size)
                    :to-equal (list :octets size (and (plusp size) 255))))
          (when (plusp size)
            (aitools.test.support:with-stdin-from (path)
              (expect (%production-stdin (1- size)) :to-equal '(:too-large))))))))
  (cl-weave:it-property
   "accepts generated octets at the limit and rejects one byte below"
   ((size (cl-weave:gen-integer :min 1 :max 12000))
    (octet (cl-weave:gen-integer :min 0 :max 255)))
   (%with-temp-workspace (root)
     (let ((path (format nil "~A/in" root)))
       (%write-file path (make-array size :element-type '(unsigned-byte 8) :initial-element octet))
       (aitools.test.support:with-stdin-from (path)
         (expect (%production-stdin size) :to-equal (list :octets size octet)))
       (aitools.test.support:with-stdin-from (path)
         (expect (%production-stdin (1- size)) :to-equal '(:too-large))))))
  (it "reports a standard input that cannot be read as a failure"
    (%with-temp-workspace (root)
      (aitools.test.support:with-stdin-from (root) (expect (%production-stdin 10) :to-equal '(:failure t)))))
  (it "provides raw universal time from its production clock"
    (let* ((boundaries
             (aitools.search.composition::make-search-dependencies))
           (now
             (funcall
              (cl-boundary-kit:boundary-context-require
               boundaries :search-universal-now)))
           (expected (get-universal-time)))
      (expect (<= (abs (- now expected)) 2) :to-be t))))
