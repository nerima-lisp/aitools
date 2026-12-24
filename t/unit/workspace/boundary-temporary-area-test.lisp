(in-package #:aitools.workspace.test)

(describe "workspace verdict for a temporary area that does not exist yet"
  (flet ((verdict (&key file-identities stat-failures (directories '()))
           (aitools.workspace.application::%common-root-identity-verdict
            (make-fake-workspace-boundaries
             :directories (list* "/bare/hooks" "/checkout" "/state/area" directories)
             :file-identities file-identities
             :stat-failures stat-failures)
            "/bare" "/checkout" "/checkout"
            "/state/area/tmp" "/state/area/tmp" "/state/area/tmp")))
    (it "allows it when no existing ancestor is Git metadata"
      (expect (verdict) :to-be-falsy))
    (it "refuses it when an existing ancestor is a Git metadata directory"
      (expect (verdict :file-identities (list (cons "/bare/hooks" (cons 9 9))
                                              (cons "/state" (cons 9 9))))
              :to-be :git-directory))
    (it "refuses it when its absence cannot be proven"
      (expect (verdict :directories '("/state/area/tmp")
                       :stat-failures '("/state/area/tmp"))
              :to-be :git-directory))))

(describe "workspace absence proof for a temporary area"
  (it "refuses an entry its parent lists although it cannot be stat'ed"
    (let* ((host (make-fake-workspace-boundaries
                  :directories '("/bare/hooks" "/checkout" "/state/area/tmp")))
           (stat (cl-boundary-kit:boundary-context-require host :workspace-stat))
           (racing (cl-boundary-kit:boundary-context-with
                    host :workspace-stat
                    (lambda (path)
                      (unless (string= path "/state/area/tmp")
                        (funcall stat path))))))
      (expect (aitools.workspace.application::%common-root-identity-verdict
               racing "/bare" "/checkout" "/checkout"
               "/state/area/tmp" "/state/area/tmp" "/state/area/tmp")
              :to-be :git-directory))))
