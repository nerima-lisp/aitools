(in-package #:aitools.edit.test)

(defun gap-noop-plan (context &key on-committed on-rejected)
  (declare (ignore context on-rejected))
  (funcall on-committed (list)))

(defun gap-inspect-plan (plan max-diff-lines)
  (let ((result nil))
    (aitools.edit.application::%inspect-write-plan/k
     plan nil nil '("edit" "a.txt") "a.txt" max-diff-lines
     :on-ok (lambda (lock-timeout-ms hash-entries expect-count diff-limit)
              (declare (ignore lock-timeout-ms hash-entries expect-count))
              (setf result (list :ok diff-limit)))
     :on-error (lambda (code message repairs)
                 (declare (ignore repairs))
                 (setf result (list :error code message))))
    result))

(describe "aitools edit write plan inspection gap coverage"
  (it "accepts integer and textual diff limits"
    (let ((plan (aitools.edit.application:make-write-plan :command "edit" :targets (list (aitools.edit.application:make-write-target "a.txt"))
                                 :plan (function gap-noop-plan))))
      (dolist (case (list (list 5 5) (list 0 0) (list "7" 7) (list nil 200)))
        (destructuring-bind (input expected) case
          (expect (gap-inspect-plan plan input) :to-equal (list :ok expected))))
      (dolist (input (list -1 "x"))
        (expect (gap-inspect-plan plan input)
                :to-equal
                (list :error "argument.invalid"
                      "--max-diff-lines must be a non-negative integer")))))

  (it "names the missing hash without a path when the write has one target"
    (let ((result
            (gap-inspect-plan
             (aitools.edit.application:make-write-plan :command "edit"
                              :targets (list (aitools.edit.application:make-write-target "a.txt"))
                              :guard-requirements '((:expect-hash "a.txt"))
                              :expect-hashes '("b.txt=00")
                              :plan (function gap-noop-plan))
             nil)))
      (expect (first result) :to-be :error)
      (expect (second result) :to-equal "argument.invalid")
      (expect (third result) :to-equal "this write needs --expect-hash <hash>"))))

(describe "aitools edit rm byte budget gap coverage"
  (it "refuses oversized view bytes when the disk view cache is bypassed"
    (call-with-edit-workspace
     (lambda ()
       (put "small.bin" "x")
       (let* ((target (disk "small.bin"))
              (read-count 0)
              (read-limit nil)
              (store-io (aitools.store.infrastructure:make-posix-store-io :root *root*))
              (read-file (cl-boundary-kit:boundary-context-require store-io :read-file))
              (test-io
                (cl-boundary-kit:boundary-context-with
                 store-io :read-file
                 (lambda (path &key max-bytes)
                   (if (string= path target)
                       (progn (incf read-count) (setf read-limit max-bytes)
                              (octet-vector 0 1 2))
                       (funcall read-file path :max-bytes max-bytes)))))
              (store (aitools.store.application:make-store
                      test-io *root* *home* :temporary (%temporary-area-p *root*)))
              (context (aitools.edit.application::make-write-context
                        :view (aitools.store.application:disk-view store)
                        :host (aitools.workspace.infrastructure:make-host-workspace-boundaries)
                        :root (aitools.workspace.domain:make-workspace-root
                               :path *root* :real *root* :source :cwd)
                        :paths '("small.bin")))
              (result nil))
         (let ((aitools.store.application::*disk-view-caches* nil))
           (aitools.edit.application::%rm-requests/k context nil 100 2
             :on-error (lambda (code message &rest arguments)
                         (declare (ignore arguments))
                         (setf result (list code message)))
             :on-committed (lambda (&rest arguments)
                             (declare (ignore arguments))
                             (setf result :ok))))
         (expect result :to-equal '("refusal.too-large" "rm exceeds --max-bytes"))
         (expect read-count :to-be 1)
         (expect read-limit :to-be 2)
         (expect (kind "small.bin") :to-be :file))))))

(describe "aitools edit write validation gap coverage"
  (it "accepts a single-target move-lines guard with the expected hash"
    (call-with-edit-workspace
     (lambda ()
       (put "a.txt" (format nil "a~%"))
       (let ((result nil))
         (aitools.edit.application:run-write-command/k
          *boundaries*
          (aitools.edit.application:make-write-plan :command "move-lines"
                           :targets (list (aitools.edit.application:make-write-target "a.txt"))
                           :guard-requirements '((:expect-hash "a.txt"))
                           :expect-hashes (list (format nil "a.txt=~A" (hash "a.txt")))
                           :plan (function gap-noop-plan))
          :root *root*
          :on-ok (lambda (fields) (declare (ignore fields)) (setf result :ok))
          :on-error (lambda (code &rest arguments) (declare (ignore arguments)) (setf result code)))
         (expect result :to-be :ok)))))

  (it "refuses a move-lines destination above the target byte ceiling"
    (call-with-edit-workspace
     (lambda ()
       (put "a.txt" "a")
       (put "b.txt" "12345")
       (let ((before (snapshot))
             (result nil))
         (aitools.edit.application:run-write-command/k
          *boundaries*
          (aitools.edit.application:make-write-plan :command "move-lines"
                           :targets (list (aitools.edit.application:make-write-target "a.txt")
                                          (aitools.edit.application:make-write-target "b.txt"))
                           :guard-requirements '((:expect-hash "a.txt"))
                           :expect-hashes (list (format nil "a.txt=~A" (hash "a.txt"))
                                                (format nil "b.txt=~A" (hash "b.txt")))
                           :max-target-bytes 4
                           :plan (function gap-noop-plan))
          :root *root*
          :on-ok (lambda (fields) (declare (ignore fields)) (setf result :ok))
          :on-error (lambda (code message &rest arguments)
                      (declare (ignore arguments))
                      (setf result (list code message))))
         (expect result :to-equal
                 '("refusal.too-large" "move-lines target exceeds the 4-byte read limit"))
         (expect (snapshot) :to-equal before))))))

(describe "aitools edit write plan multi-target guard gap coverage"
  (it "names the missing hash path when the write has several targets"
    (let ((result
            (gap-inspect-plan
             (aitools.edit.application:make-write-plan
              :command "edit"
              :targets (list (aitools.edit.application:make-write-target "a.txt")
                             (aitools.edit.application:make-write-target "b.txt"))
              :guard-requirements '((:expect-hash "b.txt"))
              :expect-hashes nil
              :plan (function gap-noop-plan))
             nil)))
      (expect (first result) :to-be :error)
      (expect (second result) :to-equal "argument.invalid")
      (expect (third result) :to-equal "this write needs --expect-hash b.txt=<hash>"))))
