(in-package #:aitools.workspace.test)

(describe "workspace generated additional scan values"
  (cl-weave:it-property "recognizes generated HEAD names and their locks"
    ((name (cl-weave:gen-string :min-length 1 :max-length 20 :alphabet "ABCDEFGHIJKLMNOPQRSTUVWXYZ")))
    (let ((entry (format nil "~A_HEAD" name)))
      (expect (git-common-root-entry-name-p entry) :to-be-truthy)
      (expect (git-common-root-entry-name-p (format nil "~A.lock" entry)) :to-be-truthy)))
  (cl-weave:it-property "scans a generated filename through the direct entry point"
    ((name (cl-weave:gen-string :min-length 1 :max-length 20 :alphabet "abcdefghijklmnopqrstuvwxyz")))
    (let* ((host (make-fake-workspace-boundaries
                  :files (list (cons "/r/.git/HEAD" "ref: refs/heads/main")
                               (cons (format nil "/r/~A" name) "")) :cwd "/r"))
           (root (resolved-root host)) (seen nil))
      (aitools.workspace.application:call-with-workspace-scan/k
       host root :emit (lambda (entry result) (declare (ignore result))
                         (push (scan-entry-path entry) seen) nil)
       :on-complete (lambda (source stopped) (declare (ignore source stopped)))
       :on-error (lambda (&rest arguments) (declare (ignore arguments)) (fail "scan failed")))
      (expect (nreverse seen) :to-equal (list name)))))
