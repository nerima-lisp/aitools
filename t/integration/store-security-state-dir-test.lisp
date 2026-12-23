(in-package #:aitools.store.test)

(describe "aitools.store state directory behind a symlink"
  (flet ((linked-store (plain)
           (let ((state-home (concatenate 'string (base-directory plain) "/linked"))
                 (elsewhere (concatenate 'string (base-directory plain) "/elsewhere")))
             (sb-posix:mkdir state-home #o700)
             (sb-posix:mkdir elsewhere #o700)
             (sb-posix:symlink elsewhere (concatenate 'string state-home "/aitools"))
             (posix-store-under (store-root plain) state-home))))
    (it "writes and stages a tx when <state-home>/aitools is a symlink"
      (call-with-temp-store
       (lambda (plain)
         (let ((store (linked-store plain)))
           (expect (commit store (list (write-file-request "a.txt" (bytes "a")))) :to-be :committed)
           (expect (stage store (begin store) (list (write-file-request "a.txt" (bytes "b")))) :to-be 1)
           (expect (disk-text store "a.txt") :to-equal "a")))
       :io nil))
    (it "still refuses a symlink below the symlinked state directory"
      (call-with-temp-store
       (lambda (plain)
         (let ((store (linked-store plain))
               (outside (concatenate 'string (base-directory plain) "/outside")))
           (seed-state store)
           (sb-posix:mkdir outside #o700)
           (let ((commit-directory (commit-directory (store-state-directory store))))
             (sb-posix:rmdir commit-directory)
             (sb-posix:symlink outside commit-directory))
           (multiple-value-bind (status code)
               (commit store (list (write-file-request "a.txt" (bytes "a"))))
             (expect status :to-be :rejected)
             (expect code :to-equal "environment.io"))
           (expect (funcall (store-operation (store-boundaries plain) :list-directory) outside)
                   :to-equal '())
           (expect (disk-text plain "a.txt") :to-be :absent)))
       :io nil)))
  (it "anchors a state path at the deepest existing state directory"
    (call-with-temp-store
     (lambda (plain)
       (let* ((base (base-directory plain))
              (real-base (aitools.store.infrastructure::%real-directory base))
              (home (concatenate 'string base "/aitools"))
              (file (concatenate 'string home "/id/lock")))
         (flet ((anchor (state-home path)
                  (multiple-value-list
                   (aitools.store.infrastructure::%state-anchor state-home path))))
           (expect (anchor nil file) :to-equal '(nil))
           (expect (anchor "/aitools" "/aitools/id") :to-equal '(nil))
           (expect (anchor home (store-root plain)) :to-equal '(nil))
           (expect (anchor "/no-such-aitools-dir/aitools" "/no-such-aitools-dir/aitools/id")
                   :to-equal '(nil))
           (expect (anchor home file)
                   :to-equal (list real-base (concatenate 'string real-base "/aitools/id/lock")))
           (sb-posix:mkdir (concatenate 'string base "/target") #o700)
           (sb-posix:symlink (concatenate 'string base "/target") home)
           (expect (anchor home file)
                   :to-equal (list (concatenate 'string real-base "/target")
                                   (concatenate 'string real-base "/target/id/lock")))
           (expect (anchor home home)
                   :to-equal (list real-base (concatenate 'string real-base "/aitools"))))))
     :io nil)))

(describe "aitools.store state directory under the root"
  (it "refuses every spelling of it that a case-insensitive volume opens"
    (call-with-temp-store
     (lambda (store)
       (let* ((root (store-root store))
              (base (subseq root 0 (position #\/ root :from-end t)))
              (outer (make-store (store-boundaries store) base
                                 (concatenate 'string base "/state/aitools"))))
         (dolist (name (list "aitools" "AITOOLS" (concatenate 'string "aitool" (string (code-char #x17F)))))
           (expect (aitools.store.application::%path-violation
                    outer (format nil "state/~A/ws/commit/forged.json" name))
                   :to-equal "is inside the aitools state directory"))
         (expect (aitools.store.application::%path-violation outer "state/aitools-other/x")
                 :to-be nil)))
     :io nil)))
