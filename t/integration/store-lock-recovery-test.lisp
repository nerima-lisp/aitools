;;;;
;;;; Writers that find another process's unfinished record when they take the
;;;; workspace lock. No test here runs startup recovery before the writer: the
;;;; other process stopped after the writer's startup recovery had finished.
(in-package #:aitools.store.test)

(defun replace-text (store path old new)
  "Replace OLD in PATH, reading the file under the workspace lock."
  (commit-changes/k store '("edit")
                    (lambda (commit reject)
                      (declare (ignore reject))
                      (let* ((text (disk-text store path))
                             (start (search old text)))
                        (funcall commit
                                 (list (write-file-request
                                        path
                                        (bytes (concatenate 'string (subseq text 0 start) new
                                                            (subseq text (+ start (length old))))))))))
                    :on-committed (lambda (op-id results) (values :committed op-id results))
                    :on-rejected (lambda (code message &rest keys) (values :rejected code message keys))
                    :on-busy (lambda () :busy)))

(defun stop-writer-at (point store path old new)
  "Leave the record of a replacement whose process died at POINT."
  (expect (call-with-fault-at point (lambda () (replace-text store path old new))) :to-be-truthy)
  (expect (length (intent-files store)) :to-be 1))

(defun put-unfinished-record (store)
  "An empty record, sorted before every real one; recovery discards it as \"0\"."
  (write-raw (join-path (commit-directory (store-state-directory store)) "0.json") ""))

(defun observing-recoveries (thunk)
  "(values entry-lists condition): what THUNK reported to the recovery
observer, and the STORE-IO-ERROR it signalled, if any."
  (let* ((reports '())
         (condition (let ((*recovery-observer* (lambda (entries) (push entries reports))))
                      (handler-case (progn (funcall thunk) nil)
                        (store-io-error (condition) condition)))))
    (values (nreverse reports) condition)))

(defun store-refusing-renames-to (store path)
  "STORE with every rename onto the workspace file PATH failing."
  (let ((base (store-boundaries store)))
    (make-store (cl-boundary-kit:boundary-context-with
                 base
                 :rename (lambda (from to)
                           (if (string= to (disk-path store path))
                               (error 'store-io-error :operation "rename" :path to :detail "injected")
                               (funcall (store-operation base :rename) from to))))
                (store-root store)
                (state-home-of store))))

(describe "aitools.store writers settle another writer's unfinished record"
  (it-each ((:after-intent) (:after-apply-step) (:after-apply) (:after-journal))
      "keeps both edits when the other writer stopped at ~A" (point)
    (call-with-temp-store
     (lambda (store)
       (put-file store "f.txt" "one two three")
       (stop-writer-at point store "f.txt" "one" "ONE")
       (expect (replace-text store "f.txt" "three" "THREE") :to-be :committed)
       (expect (disk-text store "f.txt") :to-equal "ONE two THREE")
       (expect (intent-files store) :to-equal '())
       (expect (recover store) :to-be :none)
       (expect (disk-text store "f.txt") :to-equal "ONE two THREE")
       (expect (length (read-journal store)) :to-be 2))
     :io nil))

  (it "discards a record that never reached its commit point and then writes"
    (call-with-temp-store
     (lambda (store)
       (put-file store "f.txt" "one two three")
       (stop-writer-at :after-prepare store "f.txt" "one" "ONE")
       (expect (replace-text store "f.txt" "three" "THREE") :to-be :committed)
       (expect (disk-text store "f.txt") :to-equal "one two THREE")
       (expect (temp-files store) :to-equal '())
       (expect (intent-files store) :to-equal '())
       (expect (length (read-journal store)) :to-be 1))
     :io nil))

  (it "refuses an undo that would revert the other writer's committed edit"
    (call-with-temp-store
     (lambda (store)
       (put-file store "f.txt" "one")
       (let ((op-id (nth-value 1 (replace-text store "f.txt" "one" "two"))))
         (stop-writer-at :after-intent store "f.txt" "two" "three")
         (expect (undo store op-id) :to-be :rejected)
         (expect (disk-text store "f.txt") :to-equal "three")
         (expect (intent-files store) :to-equal '())))
     :io nil))

  (it "stages a tx change on top of the other writer's edit"
    (call-with-temp-store
     (lambda (store)
       (put-file store "f.txt" "old")
       (let ((tx (begin store)))
         (stop-writer-at :after-intent store "f.txt" "old" "new")
         (stage-append store tx "f.txt" "+tx")
         (expect (tx-view-text store tx "f.txt") :to-equal "new+tx")
         (expect (commit-tx store tx) :to-be :committed)
         (expect (recover store) :to-be :none)
         (expect (disk-text store "f.txt") :to-equal "new+tx")))
     :io nil))

  (it "rejects a tx commit whose base the other writer changed"
    (call-with-temp-store
     (lambda (store)
       (put-file store "f.txt" "old")
       (let ((tx (begin store)))
         (stage-append store tx "f.txt" "+tx")
         (stop-writer-at :after-intent store "f.txt" "old" "new")
         (expect (commit-tx store tx) :to-be :rejected)
         (expect (disk-text store "f.txt") :to-equal "new")
         (expect (intent-files store) :to-equal '())))
     :io nil)))

(describe "aitools.store recovery observer"
  (it "receives what taking the lock recovered, and nothing when no record was left"
    (call-with-temp-store
     (lambda (store)
       (put-file store "f.txt" "one two")
       (stop-writer-at :after-intent store "f.txt" "one" "ONE")
       (let ((reports (observing-recoveries (lambda () (replace-text store "f.txt" "two" "TWO")))))
         (expect (length reports) :to-be 1)
         (expect (mapcar #'cdr (first reports)) :to-equal '("rolled-forward")))
       (expect (observing-recoveries (lambda () (replace-text store "f.txt" "TWO" "2"))) :to-equal '()))
     :io nil)))

(describe "aitools.store writers stop when a record cannot be settled"
  (it "writes nothing, reports earlier recoveries, and does not claim the other op as its own"
    (call-with-temp-store
     (lambda (store)
       (put-file store "f.txt" "one")
       (put-file store "g.txt" "keep")
       (stop-writer-at :after-intent store "f.txt" "one" "ONE")
       (put-unfinished-record store)
       (let ((broken (store-refusing-renames-to store "f.txt")))
         (multiple-value-bind (reports condition)
             (observing-recoveries (lambda () (replace-text broken "g.txt" "keep" "lost")))
           (expect reports :to-equal '((("0" . "discarded"))))
           (expect (type-of condition) :to-be 'store-io-error)
           (expect (store-io-error-operation condition) :to-equal "recover")
           (expect (store-io-error-path condition) :to-equal (disk-path store "f.txt"))
           (expect (search "injected" (store-io-error-detail condition)) :to-be-truthy)))
       (expect (disk-text store "g.txt") :to-equal "keep")
       (expect (length (intent-files store)) :to-be 1)
       (expect (replace-text store "g.txt" "keep" "kept") :to-be :committed)
       (expect (disk-text store "f.txt") :to-equal "ONE"))
     :io nil)))

(describe "aitools.store locks that leave records alone"
  (it "does not settle records again when the lock is already held"
    (call-with-temp-store
     (lambda (store)
       (with-workspace-lock (store 1000)
         (put-unfinished-record store)
         (with-workspace-lock (store 1000)
           (expect (intent-files store) :to-equal '("0.json"))))
       (with-workspace-lock (store 1000)
         (expect (intent-files store) :to-equal '())))
     :io nil))

  (it "leaves the workspace's record to workspace writers when writing the mktemp area"
    (call-with-temp-store
     (lambda (plain)
       (let* ((state-home (concatenate 'string (base-directory plain) "/state"))
              (workspace (posix-store-under (store-root plain) state-home))
              (tmp (tmp-directory (store-state-directory workspace))))
         (put-file workspace "f.txt" "one")
         (stop-writer-at :after-intent workspace "f.txt" "one" "ONE")
         (sb-posix:mkdir tmp #o700)
         (expect (commit (posix-store-under tmp state-home)
                         (list (write-file-request "scratch.txt" (bytes "s"))))
                 :to-be :committed)
         (expect (length (intent-files workspace)) :to-be 1)
         (expect (disk-text workspace "f.txt") :to-equal "one")))
     :io nil)))
