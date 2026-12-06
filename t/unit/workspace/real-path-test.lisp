(in-package #:aitools.workspace.test)

(describe "aitools.workspace.application real path resolution"
  (it "resolves relative symlinks with tails"
    (let ((host
           (make-fake-workspace-boundaries :directories
                                           (list "/r/target")
                                           :symlinks
                                           (list (cons "/r/relative" "target")))))
      (expect
       (aitools.workspace.application::resolve-real-path host "/r/relative/abc")
       :to-equal
       "/r/target/abc")))
  (it "resolves absolute symlinks with tails"
    (let ((host
           (make-fake-workspace-boundaries :directories
                                           (list "/r" "/absolute")
                                           :symlinks
                                           (list (cons "/r/absolute" "/absolute")))))
      (expect
       (aitools.workspace.application::resolve-real-path host "/r/absolute/abc")
       :to-equal
       "/absolute/abc")))
  (it "resolves dot components before tails"
    (let ((host (make-fake-workspace-boundaries :directories (list "/r"))))
      (expect
       (aitools.workspace.application::resolve-real-path host "/r/./missing/../abc")
       :to-equal
       "/r/abc")))
  (it "resolves repeated links and parent components before tails" (let ((host
           (make-fake-workspace-boundaries :directories
                                           (list "/r/target")
                                           :symlinks
                                           (list (cons "/r/relative" "target")))))
      (expect
       (aitools.workspace.application::resolve-real-path host
                                                         "/r/relative/../relative/../abc")
       :to-equal
       "/r/abc")
      (expect (aitools.workspace.application::resolve-real-path host "/r/relative/../relative/..") :to-equal "/r")))
  (it "reuses cached prefixes and paths"
    (let ((host (make-fake-workspace-boundaries :directories (list "/r")))
           )
      (let ((aitools.workspace.application::*realpath-cache*
             (make-hash-table :test #'equal)))
        (expect (aitools.workspace.application::resolve-real-path host "/r/abc")
                :to-equal
                "/r/abc")
        (expect (gethash "/r" aitools.workspace.application::*realpath-cache*)
                :to-equal
                "/r")
        (expect (aitools.workspace.application::resolve-real-path host "/r/abc")
                :to-equal
                "/r/abc"))
      (let ((aitools.workspace.application::*realpath-cache*
             (make-hash-table :test #'equal)))
        (setf (gethash "/r" aitools.workspace.application::*realpath-cache*) "/alias/r")
        (expect (aitools.workspace.application::resolve-real-path host "/r/abc")
                :to-equal
                "/alias/r/abc"))
      (let ((aitools.workspace.application::*realpath-cache*
             (make-hash-table :test #'equal)))
        (setf (gethash "/r" aitools.workspace.application::*realpath-cache*) nil)
        (expect (aitools.workspace.application::resolve-real-path host "/r/abc")
                :to-be
                nil)
        (expect
         (nth-value 1
                    (gethash "/r/abc" aitools.workspace.application::*realpath-cache*))
         :to-be-truthy))))
  (it "caches unreadable link paths"
    (let* ((path "/r/abc")
           (host
            (make-fake-workspace-boundaries :directories
                                            (list "/r")
                                            :symlinks
                                            (list (cons path nil))))
           (aitools.workspace.application::*realpath-cache*
            (make-hash-table :test #'equal)))
      (expect (aitools.workspace.application::resolve-real-path host path)
              :to-be
              nil)
      (expect
       (nth-value 1 (gethash path aitools.workspace.application::*realpath-cache*))
       :to-be-truthy)
      (expect (aitools.workspace.application::resolve-real-path host path)
              :to-be
              nil)))
  (it "stops a symlink loop beyond the hop limit"
    (let ((host (make-fake-workspace-boundaries
                 :directories (list "/r")
                 :symlinks (list (cons "/r/a" "b") (cons "/r/b" "a"))))
          (aitools.workspace.application::*symlink-hop-limit* 1))
      (expect (aitools.workspace.application::resolve-real-path host "/r/a") :to-be nil))))
