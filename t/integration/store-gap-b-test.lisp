(in-package #:aitools.store.test)

(defun gap-b-tx-view-state (store tx)
  (call-with-tx-view/k store tx
                       :on-view (lambda (view) (view-path-state view "a.txt"))
                       :on-not-found (lambda () :missing)))

(describe "coverage gap b store tx stage computed state"
  (it "stages an identical write at its base state without an mtime"
    (call-with-temp-store
     (lambda (store)
       (put-file store "a.txt" "same")
       (let ((tx (begin store)))
         (expect (stage store tx (list (write-file-request "a.txt" (bytes "same"))))
                 :to-be-truthy)
         (let ((state (gap-b-tx-view-state store tx)))
           (expect (entry-state-kind state) :to-be :file)
           (expect (entry-state-mtime state) :to-be nil)
           (expect (entry-state-hash state) :to-equal
                   (entry-state-hash (workspace-state store "a.txt")))
           (expect (entry-state-mode state) :to-equal
                   (entry-state-mode (workspace-state store "a.txt"))))))))
  (it "keeps the staged file mtime when a chmod follows a write"
    (call-with-temp-store
     (lambda (store)
       (put-file store "a.txt" "old")
       (let* ((tx (begin store))
              (first (stage store tx (list (write-file-request "a.txt" (bytes "new")))))
              (before (entry-state-mtime (gap-b-tx-view-state store tx))))
         (expect first :to-be-truthy)
         (expect before :to-be-truthy)
         (stage store tx (list (chmod-request "a.txt" #o600)))
         (let ((state (gap-b-tx-view-state store tx)))
           (expect (entry-state-mode state) :to-be #o600)
           (expect (entry-state-mtime state) :to-be before))))))
  (it "rejects a staged write inside git metadata as outside-workspace"
    (call-with-temp-store
     (lambda (store)
       (let ((tx (begin store)))
         (expect (stage store tx (list (write-file-request ".git/config" (bytes "x"))))
                 :to-equal "refusal.outside-workspace")
         (expect (entry-state-kind (workspace-state store ".git/config")) :to-be :absent)))))
  (it "rejects a staged move whose source is inside git metadata"
    (call-with-temp-store
     (lambda (store)
       (put-file store ".git/x" "x")
       (let ((tx (begin store)))
         (expect (stage store tx (list (move-request ".git/x" "moved")))
                 :to-equal "refusal.outside-workspace"))))))

(describe "coverage gap b store transaction scan entry kinds"
  (it "derives symlink, directory, and file modes for scan entries"
    (call-with-temp-store
     (lambda (store)
       (let* ((view (disk-view store))
              (now 1000)
              (new-directory-mode (constantly #o710))
              (symlink (aitools.store.application::%tx-scan-entry
                        view "link" "link" (symlink-state "target") nil now new-directory-mode))
              (directory (aitools.store.application::%tx-scan-entry
                          view "dir" "dir" (directory-state) nil now new-directory-mode))
              (file (aitools.store.application::%tx-scan-entry
                     view "absent" "absent" (file-state "missing" nil) nil now new-directory-mode))
              (disk-entry (aitools.workspace.application:make-workspace-entry
                           :name "dir" :kind :directory :size 0 :mtime 1 :mode #o700))
              (from-disk (aitools.store.application::%tx-scan-entry
                          view "dir" "dir" (directory-state) disk-entry now new-directory-mode)))
         (expect (aitools.workspace.domain:workspace-entry-kind symlink) :to-be :symlink)
         (expect (aitools.workspace.domain:workspace-entry-mode symlink) :to-be-truthy)
         (expect (aitools.workspace.domain:workspace-entry-size symlink) :to-be 6)
         (expect (aitools.workspace.domain:workspace-entry-mode directory) :to-be #o710)
         (expect (aitools.workspace.domain:workspace-entry-mode file) :to-be #o644)
         (expect (aitools.workspace.domain:workspace-entry-mode from-disk) :to-be #o700))))))

(describe "coverage gap b store retry boundary clock callback"
  (it "passes the boundary clock as a thunk for retry scheduling"
    (let* ((boundaries (make-posix-store-io))
           (call-with-retry (store-operation boundaries :call-with-retry))
           (clock (cl-boundary-kit:make-fake-clock :start 7))
           (sleeper (cl-boundary-kit:boundary-context-require boundaries :sleeper))
           (observed nil))
      (cl-weave:with-mocked-functions
          (((symbol-function 'resilience-kit:call-with-retry)
            (lambda (policy thunk &rest arguments)
              (declare (ignore policy thunk))
              (setf observed (funcall (getf arguments :clock))))))
        (funcall call-with-retry nil (lambda () :unused) clock sleeper))
      (expect observed :to-be 7))))

(describe "coverage gap b store non-file prior staged state"
  (it "stages an after file without an mtime when the prior staged state is absent"
    (call-with-temp-store
     (lambda (store)
       (let* ((index (make-tx-index))
              (base (file-state "hash-before" #o644))
              (after (file-state "hash-after" #o600))
              (result (make-change-result
                       :path "a.txt" :action :mode-changed
                       :before base :after after)))
         (tx-index-put index "a.txt" base (absent-state))
         (aitools.store.application::%stage-results store index (list result))
         (let ((staged (tx-path-staged (tx-index-find index "a.txt"))))
           (expect (entry-state-kind staged) :to-be :file)
           (expect (entry-state-mode staged) :to-be #o600)
           (expect (entry-state-mtime staged) :to-be nil)
           (expect (entry-state-hash staged) :to-equal "hash-after")))))))

(describe "coverage gap b store different-device root"
  (it "does not compare a root on another device with / by inode"
    (let ((seen nil))
      (expect
       (aitools.store.infrastructure::%call-with-parent
        "/dev" "/dev/gap-b-root"
        (lambda (fd name)
          (declare (ignore fd))
          (setf seen name)
          :called))
       :to-be :called)
      (expect seen :to-equal "gap-b-root"))))
