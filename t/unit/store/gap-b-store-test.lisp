(in-package #:aitools.store.test)

(describe "coverage gap b store i/o macro expansion"
  (it "clears disk-view caches when the expanded i/o operation runs"
    (call-with-temp-store
     (lambda (store)
       (put-file store "from" "data")
       (let* ((cache (make-hash-table :test #'equal))
              (aitools.store.application::*disk-view-caches*
                (list (cons "gap-b" cache)))
              (expansion (macroexpand-1
                          '(aitools.store.application::%io store rename from to))))
         (setf (gethash :stale cache) t)
         (funcall (compile nil `(lambda (store from to) ,expansion))
                  store (disk-path store "from") (disk-path store "to"))
         (expect (hash-table-count cache) :to-be 0)
         (expect (disk-text store "to") :to-equal "data")))))
  (it "clears disk-view caches when the expanded create-file macro runs"
    (call-with-temp-store
     (lambda (store)
       (let* ((cache (make-hash-table :test #'equal))
              (aitools.store.application::*disk-view-caches*
                (list (cons "gap-b" cache)))
              (target (disk-path store "created.txt"))
              (octets (bytes "new"))
              (expansion (macroexpand-1
                          '(aitools.store.application::%create-file
                            store target octets))))
         (setf (gethash :stale cache) t)
         (funcall (compile nil `(lambda (store target octets) ,expansion))
                  store target octets)
         (expect (hash-table-count cache) :to-be 0)
         (expect (disk-text store "created.txt") :to-equal "new"))))))

(defun gap-b-refusal-code (thunk)
  (handler-case (progn (funcall thunk) :accepted)
    (aitools.store.application::store-refusal (condition)
      (aitools.store.application::store-refusal-code condition))))

(defun gap-b-recheck (store path target)
  (let ((index (make-tx-index)))
    (tx-index-put index path (absent-state) (symlink-state target))
    (gap-b-refusal-code
     (lambda ()
       (aitools.store.application::%recheck-tx-symlink-targets store index (constantly nil))))))

(describe "coverage gap b store absolute tx symlink targets"
  (it "accepts absolute and relative targets inside the workspace"
    (call-with-temp-store
     (lambda (store)
       (put-file store "sub/target" "data")
       (sb-posix:mkdir (disk-path store "dir") #o755)
       (dolist (entry (list (list "dir/link" (disk-path store "sub/target"))
                            (list "link" (disk-path store "sub/target"))
                            (list "deep/nested/link" (disk-path store "sub/target"))
                            (list "link" (disk-path store ""))
                            (list "link" "relative/target")
                            (list "link" "link")))
         (expect (gap-b-recheck store (first entry) (second entry)) :to-be :accepted)))))
  (it "refuses absolute targets outside the root or inside git metadata"
    (call-with-temp-store
     (lambda (store)
       (put-file store "sub/target" "data")
       (put-file store ".git/sub/x" "x")
       (sb-posix:symlink ".git/sub" (disk-path store "git-link"))
       (dolist (target (list (concatenate 'string (store-root store) "/../outside")
                             (concatenate 'string (store-root store) "/.git/config")
                             (disk-path store "git-link/x")))
         (expect (gap-b-recheck store "link" target)
                 :to-equal "refusal.outside-workspace")))))
  (it "resolves a target through staged symlinks, their aliases, and pending deletions"
    (call-with-temp-store
     (lambda (store)
       (flet ((escapes-p (staged path target)
                (let ((index (make-tx-index)))
                  (loop for (staged-path state) in staged
                        do (tx-index-put index staged-path (absent-state) state))
                  (aitools.store.application:symlink-target-escapes-p
                   (aitools.store.application::%make-store-view store index) path target (constantly nil)))))
         (put-file store "a/b/file" "x")
         (sb-posix:symlink "." (disk-path store "up"))
         (expect (escapes-p '() "l" "up/../secret") :to-be t)
         (expect (escapes-p (list (list "up" (absent-state))) "l" "up/../secret") :to-be t)
         (expect (escapes-p (list (list "up" (directory-state))) "l" "up/../secret") :to-be nil)
         (expect (escapes-p (list (list "up" (file-state "h" #o644))) "l" "up/../secret") :to-be nil)
         (expect (escapes-p (list (list "new" (symlink-state "."))) "l" "new/../secret") :to-be t)
         (expect (escapes-p (list (list "new" (symlink-state "."))) "l" "NEW/../secret") :to-be t)
         (expect (escapes-p (list (list "new" (symlink-state "a/b"))) "l" "new/../secret") :to-be nil))))))

(describe "coverage gap b store intent identities"
  (it "round-trips a device/inode pair and rejects non-canonical forms"
    (expect (aitools.store.domain::%identity-string '(4 . 5)) :to-equal "4:5")
    (expect (aitools.store.domain::%identity-string "raw") :to-equal "raw")
    (expect (aitools.store.domain::%parse-identity "4:5") :to-equal '(4 . 5))
    (expect (aitools.store.domain::%parse-identity "04:5") :to-equal "04:5")
    (expect (aitools.store.domain::%parse-identity "4:x") :to-equal "4:x")
    (expect (aitools.store.domain::%parse-identity nil) :to-be nil)))

(defun gap-b-call-with-fifo-read (source errno thunk)
  (let* ((fifo (concatenate 'string source ".fifo"))
         (stat-object (sb-posix:stat source))
         (writer nil) (delivered nil))
    (sb-posix:mkfifo fifo #o600)
    (let ((probe (sb-posix:open fifo (logior sb-posix:o-rdonly sb-posix:o-nonblock))))
      (setf writer (sb-posix:open fifo (logior sb-posix:o-wronly sb-posix:o-nonblock)))
      (sb-posix:close probe))
    (unwind-protect
         (cl-weave:with-mocked-functions
             (((symbol-function 'sb-posix:fstat)
               (lambda (fd &optional stat)
                 (declare (ignore fd stat))
                 stat-object))
              ((symbol-function 'sb-posix:syscall-error)
               (lambda (&optional name)
                 (declare (ignore name))
                 (unless delivered
                   (setf delivered t)
                   (let ((payload (bytes "abcdef")))
                     (sb-sys:with-pinned-objects (payload)
                       (sb-posix:write writer (sb-sys:vector-sap payload) 6)))
                   (sb-posix:close writer)
                   (setf writer nil))
                 (error (make-condition 'sb-posix:syscall-error :errno errno)))))
           (funcall thunk fifo))
      (when writer (sb-posix:close writer)))))

(describe "coverage gap b store posix read-file edges"
  (it "retries a read interrupted by EINTR"
    (call-with-temp-store
     (lambda (store)
       (put-file store "data" "abcdef")
       (let ((path (disk-path store "data")))
         (expect (octets-string
                  (gap-b-call-with-fifo-read
                   path sb-posix:eintr
                   (function aitools.store.infrastructure::%read-file)))
                 :to-equal "abcdef")))))
  (it "reports a non-EINTR read error as store-io-error"
    (call-with-temp-store
     (lambda (store)
       (put-file store "data" "abcdef")
       (let ((path (disk-path store "data")))
         (let ((outcome
                 (handler-case
                     (gap-b-call-with-fifo-read
                      path sb-posix:eio
                      (lambda (fifo)
                        (aitools.store.infrastructure::%read-file fifo)
                        :ok))
                   (store-io-error (condition)
                     (list (store-io-error-operation condition)
                           (store-io-error-errno condition))))))
           (expect (first outcome) :to-equal "read")
           (expect (second outcome) :to-be sb-posix:eio))))))
  (it "returns the bytes read when the file shrinks after fstat"
    (call-with-temp-store
     (lambda (store)
       (put-file store "shrinking" "abcdef")
       (let* ((path (disk-path store "shrinking"))
              (aitools.store.application::*fault-hook*
                (lambda (point &rest details)
                  (declare (ignore details))
                  (when (eq point :after-read-stat)
                    (sb-posix:truncate path 2)))))
         (expect (octets-string (aitools.store.infrastructure::%read-file path))
                 :to-equal "ab")))))
  (it "grows the buffer when the file grows after fstat"
    (call-with-temp-store
     (lambda (store)
       (put-file store "growing" "abc")
       (let* ((path (disk-path store "growing"))
              (aitools.store.application::*fault-hook*
                (lambda (point &rest details)
                  (declare (ignore details))
                  (when (eq point :after-read-stat)
                    (with-open-file (out (sb-ext:parse-native-namestring path)
                                         :direction :output :if-exists :append
                                         :element-type '(unsigned-byte 8))
                      (write-sequence (string-octets "defghij") out))))))
         (expect (octets-string (aitools.store.infrastructure::%read-file path))
                 :to-equal "abcdefghij")))))
  (it "grows a bounded buffer when the file grows after fstat"
    (call-with-temp-store
     (lambda (store)
       (put-file store "growing" "abc")
       (let* ((path (disk-path store "growing"))
              (aitools.store.application::*fault-hook*
                (lambda (point &rest details)
                  (declare (ignore details))
                  (when (eq point :after-read-stat)
                    (with-open-file (out (sb-ext:parse-native-namestring path)
                                         :direction :output :if-exists :append
                                         :element-type '(unsigned-byte 8))
                      (write-sequence (string-octets "defghij") out))))))
         (expect (octets-string
                  (aitools.store.infrastructure::%read-file path :max-bytes 100))
                 :to-equal "abcdefghij")))))
  (it "refuses growth beyond a max-bytes limit"
    (call-with-temp-store
     (lambda (store)
       (put-file store "growing" "abc")
       (let* ((path (disk-path store "growing"))
              (aitools.store.application::*fault-hook*
                (lambda (point &rest details)
                  (declare (ignore details))
                  (when (eq point :after-read-stat)
                    (with-open-file (out (sb-ext:parse-native-namestring path)
                                         :direction :output :if-exists :append
                                         :element-type '(unsigned-byte 8))
                      (write-sequence (string-octets "defghij") out))))))
         (expect (handler-case
                     (progn (aitools.store.infrastructure::%read-file path :max-bytes 5)
                            :ok)
                   (store-byte-limit-error () :too-large))
                 :to-be :too-large))))))

(describe "coverage gap b store relative-below and root guard"
  (it "computes paths below the filesystem root"
    (expect (aitools.store.infrastructure::%relative-below "/" "/a/b") :to-equal "a/b")
    (expect (aitools.store.infrastructure::%relative-below "/" "/") :to-be nil)
    (expect (aitools.store.infrastructure::%relative-below "/" "a/b") :to-be nil))
  (it "refuses a workspace root that is the filesystem root"
    (let ((outcome
            (handler-case
                (progn
                  (aitools.store.infrastructure::%call-with-parent
                   "/.." "/tmp/child" (lambda (fd name)
                                        (declare (ignore fd name))
                                        :called))
                  :called)
              (store-io-error (condition)
                (list (store-io-error-operation condition)
                      (store-io-error-detail condition))))))
      (expect (first outcome) :to-equal "open")
      (expect (second outcome) :to-equal "workspace root is missing or invalid"))))

(describe "coverage gap b store changes json no-diff"
  (it "omits diffs when no-diff is requested"
    (let ((change (first (changes->json
                           (list (%store-render-result "a.txt" :modified "one" "two"))
                           :no-diff t))))
      (expect (aitools.test.support:json-alist-value change "diff") :to-be nil))))
