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
              (symlink (aitools.store.application::%tx-scan-entry
                        view "link" "link" (symlink-state "target") nil now))
              (directory (aitools.store.application::%tx-scan-entry
                          view "dir" "dir" (directory-state) nil now))
              (file (aitools.store.application::%tx-scan-entry
                     view "absent" "absent" (file-state "missing" nil) nil now))
              (disk-entry (aitools.workspace.application:make-workspace-entry
                           :name "dir" :kind :directory :size 0 :mtime 1 :mode #o700))
              (from-disk (aitools.store.application::%tx-scan-entry
                          view "dir" "dir" (directory-state) disk-entry now)))
         (expect (aitools.workspace.domain:workspace-entry-kind symlink) :to-be :symlink)
         (expect (aitools.workspace.domain:workspace-entry-mode symlink) :to-be-truthy)
         (expect (aitools.workspace.domain:workspace-entry-size symlink) :to-be 6)
         (expect (aitools.workspace.domain:workspace-entry-mode directory) :to-be #o755)
         (expect (aitools.workspace.domain:workspace-entry-mode file) :to-be #o644)
         (expect (aitools.workspace.domain:workspace-entry-mode from-disk) :to-be #o700))))))

(describe "coverage gap b store retry clock adapter"
  (it "passes the boundary clock through the retry lambda"
    (let* ((boundaries (make-posix-store-io))
           (call-with-retry (store-operation boundaries :call-with-retry))
           (clock (cl-boundary-kit:boundary-context-require boundaries :clock))
           (sleeper (cl-boundary-kit:boundary-context-require boundaries :sleeper))
           (attempts 0)
           (policy (resilience-kit:make-retry-policy
                     :max-attempts 2 :initial-delay 0 :multiplier 1
                     :max-delay 0 :jitter :none :retry-safe-p t
                     :result-classifier (lambda (value attempt)
                                          (declare (ignore value))
                                          (< attempt 2)))))
      (expect (funcall call-with-retry policy
                       (lambda () (incf attempts) nil)
                       clock sleeper)
              :to-be nil)
      (expect attempts :to-be 2))))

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
