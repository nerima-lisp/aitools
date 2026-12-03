(in-package #:aitools.workspace.test)

(describe "workspace direct scan"
  (it "scans representative filename through the direct entry point"
    (let* ((name "a")
           (host
            (make-fake-workspace-boundaries :files
                                            (list (cons "/r/.git/HEAD" "ref: refs/heads/main")
                                                  (cons (format nil "/r/~A" name) ""))
                                            :cwd
                                            "/r"))
           (root (resolved-root host))
           (seen nil))
      (aitools.workspace.application:call-with-workspace-scan/k host
                                                                root
                                                                :emit
                                                                (lambda (entry result)
                                                                  (declare (ignore result))
                                                                  (push (scan-entry-path entry) seen)
                                                                  nil)
                                                                :on-complete
                                                                (lambda (source stopped)
                                                                  (declare (ignore source stopped)))
                                                                :on-error
                                                                (lambda (&rest arguments)
                                                                  (declare (ignore arguments))
                                                                  (fail "scan failed")))
      (expect (nreverse seen) :to-equal (list name)))))
