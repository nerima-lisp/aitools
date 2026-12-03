(in-package #:aitools.workspace.test)

(describe "aitools.workspace.application scan boundary callbacks"
  (cl-weave:it-property
   "reports generated unreadable directories through ON-SKIP"
   ((name (cl-weave:gen-string :min-length 1 :max-length 16 :alphabet "abcdefghijklmnopqrstuvwxyz")))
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
     (expect skipped :to-equal (list (list name :unreadable)))))
  (cl-weave:it-property
   "preserves generated entry modes through the scan accessor"
   ((mode (cl-weave:gen-integer :min 0 :max 4095)))
   (let* ((entry (make-workspace-entry :name "mode" :mode mode))
          (candidate (aitools.workspace.application::%make-scan-entry "mode" "/r/mode" entry)))
     (expect (scan-entry-mode candidate) :to-be mode)))
  (it "never classifies a path outside the root as ignored"
    (let* ((host (repo-host (list (cons "a.log" ""))))
           (root (resolved-root host)))
      (expect (multiple-value-list (workspace-path-ignored-p host root "/elsewhere"))
              :to-equal (list nil :gitignore)))))

(describe "workspace scan exit and default limit"
          (cl-weave:it-property
   "stops a work batch after the first generated result"
   ((stem (cl-weave:gen-string :min-length 1 :max-length 16 :alphabet "abcdefghijklmnopqrstuvwxyz")))
   (let* ((first (format nil "a~A" stem))
          (second (format nil "z~A" stem))
          (host (repo-host (list (cons first "") (cons second ""))))
          (completed nil) (seen nil))
     (call-with-workspace-scan/k
      host (resolved-root host) :work (function scan-entry-path)
      :emit (lambda (entry result) (push (list (scan-entry-path entry) result) seen) :stop)
      :on-complete (lambda (source stopped) (setf completed (list source stopped)))
      :on-error (constantly nil))
     (expect seen :to-equal (list (list first first)))
     (expect completed :to-equal (list :gitignore t))))
          (cl-weave:it-property
   "stops later explicit starts after a generated nested emit"
   ((stem (cl-weave:gen-string :min-length 1 :max-length 16 :alphabet "abcdefghijklmnopqrstuvwxyz")))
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
     (expect completed :to-equal (list :gitignore t))))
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
