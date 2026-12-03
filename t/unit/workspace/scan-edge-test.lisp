(in-package #:aitools.workspace.test)

(describe "aitools.workspace.application scan boundary callbacks"
  (it "reports representative unreadable directories through ON-SKIP"
    (dolist (name '("a" "漢" "a b"))
      (let* ((base (repo-host (list (cons (format nil "~A/child" name) ""))))
             (host (make-workspace-boundaries
                    :list-directory (lambda (path)
                                      (if (string= path (format nil "/r/~A" name))
                                          (values nil nil) (host-list-directory base path)))
                    :stat (lambda (path) (host-stat base path))
                    :read-link (lambda (path) (host-read-link base path))
                    :read-octets (lambda (path) (host-read-octets base path))
                    :environment (cl-boundary-kit:boundary-context-require base :environment)
                    :working-directory (cl-boundary-kit:boundary-context-require base :working-directory)
                    :home-directory (lambda () (host-home-directory base))))
             (skipped nil))
        (expect (scan-paths host (resolved-root host)
                            :on-skip (lambda (entry reason)
                                       (push (list (scan-entry-path entry) reason) skipped)))
                :to-equal (list name))
        (expect skipped :to-equal (list (list name :unreadable))))))
  (it "preserves entry modes through the scan accessor"
    (let* ((entry (make-workspace-entry :name "mode" :mode #o755))
           (candidate (aitools.workspace.application::%make-scan-entry "mode" "/r/mode" entry)))
      (expect (scan-entry-mode candidate) :to-be #o755)))
  (it "never classifies a path outside the root as ignored"
    (let* ((host (repo-host (list (cons "a.log" ""))))
           (root (resolved-root host)))
      (expect (multiple-value-list (workspace-path-ignored-p host root "/elsewhere"))
              :to-equal (list nil :gitignore)))))

(describe "workspace scan exit and default limit"
  (it "stops a work batch after the first representative result"
      (dolist (stem '("a" "漢" "a b"))
        (let* ((first (format nil "a~A" stem))
               (second (format nil "z~A" stem))
               (host (repo-host (list (cons first "") (cons second ""))))
               (completed nil) (seen nil))
          (call-with-workspace-scan/k
           host (resolved-root host) :work #'scan-entry-path
           :emit (lambda (entry result) (push (list (scan-entry-path entry) result) seen) :stop)
           :on-complete (lambda (source stopped) (setf completed (list source stopped)))
           :on-error (constantly nil))
          (expect seen :to-equal (list (list first first)))
          (expect completed :to-equal (list :gitignore t)))))
  (it "stops later explicit starts after representative nested emit"
      (dolist (stem '("a" "漢" "a b"))
        (let* ((child (format nil "a/~A" stem))
               (host (repo-host (list (cons child "") (cons "b" ""))))
               (completed nil) (seen nil))
          (call-with-workspace-scan/k
           host (resolved-root host) :paths (list "a" "b")
           :emit (lambda (entry result) (declare (ignore result))
                   (push (scan-entry-path entry) seen) :stop)
           :on-complete (lambda (source stopped) (setf completed (list source stopped)))
           :on-error (constantly nil))
          (expect seen :to-equal (list child))
          (expect completed :to-equal (list :gitignore t)))))
  (it "accepts the default size limit and rejects the next byte"
      (loop for size from (1- +default-skip-larger-than+) to (1+ +default-skip-larger-than+)
            do (let* ((base (repo-host (list (cons "large" ""))))
                      (host (make-workspace-boundaries
                             :list-directory
                             (lambda (path)
                               (multiple-value-bind (entries readable) (host-list-directory base path)
                                 (values (mapcar (lambda (entry)
                                                   (if (string= (workspace-entry-name entry) "large")
                                                       (make-workspace-entry :name "large" :kind :file :size size)
                                                     entry))
                                                 entries)
                                         readable)))
                             :stat (lambda (path) (host-stat base path))
                             :read-link (lambda (path) (host-read-link base path))
                             :read-octets (lambda (path) (host-read-octets base path))
                             :environment (cl-boundary-kit:boundary-context-require base :environment)
                             :working-directory (cl-boundary-kit:boundary-context-require base :working-directory)
                             :home-directory (lambda () (host-home-directory base))))
                      (skipped nil))
                 (expect (scan-paths host (resolved-root host)
                                     :on-skip (lambda (entry reason)
                                                (push (list (scan-entry-path entry) reason) skipped)))
                         :to-equal (if (> size +default-skip-larger-than+) nil (list "large")))
                 (expect skipped :to-equal
                         (if (> size +default-skip-larger-than+) (list (list "large" :too-large)) nil))))))
