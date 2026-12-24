(in-package #:aitools.store.test)

(defun recheck-archive-target (store path target)
  (gap-b-refusal-code
   (lambda ()
     (aitools.store.application:recheck-archive-symlink-targets store (list (cons path target)))
     nil)))

(describe "store archive symlink recheck of parent components"
  (it-each (("dir/link" "../file") ("dir/sub/link" "../../file") ("dir/link" "./sub/../../file"))
      "accepts ~A -> ~A, which returns into the workspace"
      (path target)
    (call-with-temp-store
     (lambda (store)
       (put-file store "file" "data")
       (put-file store "dir/sub/file" "data")
       (expect (recheck-archive-target store path target) :to-be :accepted))))
  (it-each (("link" "../file") ("dir/link" "../../file") ("dir/link" "sub/../../../file"))
      "refuses ~A -> ~A, which leaves the workspace"
      (path target)
    (call-with-temp-store
     (lambda (store)
       (put-file store "dir/sub/file" "data")
       (expect (recheck-archive-target store path target)
               :to-equal "refusal.outside-workspace"))))
  (it-each ((nil) ("") ("/etc/hosts") ("a\\b") ("C:file"))
      "refuses the unsafe target ~S"
      (target)
    (call-with-temp-store
     (lambda (store)
       (expect (recheck-archive-target store "link" target)
               :to-equal "refusal.outside-workspace")))))

(describe "store symlink target escape edges"
  (flet ((escapes-p (store staged path target)
           (let ((index (make-tx-index)))
             (loop for (staged-path state) in staged
                   do (tx-index-put index staged-path (absent-state) state))
             (aitools.store.application:symlink-target-escapes-p
              (aitools.store.application::%make-store-view store index)
              path target (constantly nil)))))
    (it "ignores a staged symlink whose folded name is another file on disk"
      (call-with-temp-store
       (lambda (store)
         (let* ((native (store-operation (store-boundaries store) :lstat))
                (serial 0)
                (distinct (make-store
                           (cl-boundary-kit:boundary-context-with
                            (store-boundaries store) :lstat
                            (lambda (path)
                              (let ((values (multiple-value-list (funcall native path))))
                                (values-list (append (subseq values 0 5) (list (incf serial)))))))
                           (store-root store) (store-state-directory store))))
           (expect (escapes-p distinct (list (list "new" (symlink-state "."))) "l" "NEW/../secret")
                   :to-be nil)))))
    (it "judges an empty and an absolute target"
      (call-with-temp-store
       (lambda (store)
         (put-file store "file" "data")
         (expect (escapes-p store '() "l" "") :to-be nil)
         (expect (escapes-p store '() "l" (disk-path store "file")) :to-be nil)
         (expect (escapes-p store '() "l" "/") :to-be t))))
    (it "falls back to the given root when it cannot be resolved"
      (call-with-temp-store
       (lambda (store)
         (let ((native #'aitools.store.application::%real-path)
               (root (store-root store)))
           (cl-weave:with-mocked-functions
               (((symbol-function 'aitools.store.application::%real-path)
                 (lambda (store path &rest options)
                   (if options
                       (apply native store path options)
                       (values nil "unresolved")))))
             (expect (escapes-p store '() "l" "file") :to-be nil)
             (expect (escapes-p store '() "l" (concatenate 'string root "/../outside"))
                     :to-be t))))))))
