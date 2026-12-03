(in-package #:aitools.workspace.test)

(describe "aitools.workspace.application real path resolution"
  (it-property "resolves relative symlinks with generated tails"
    ((tail (gen-string :min-length 1 :max-length 24 :alphabet "abcXYZ09漢é")))
    (let ((host (make-fake-workspace-boundaries
                 :directories (list "/r/target")
                 :symlinks (list (cons "/r/relative" "target")))))
      (expect (aitools.workspace.application::resolve-real-path
               host (concatenate (quote string) "/r/relative/" tail))
              :to-equal (concatenate (quote string) "/r/target/" tail))))
 (it-property "resolves absolute symlinks with generated tails"
    ((tail (gen-string :min-length 1 :max-length 24 :alphabet "abcXYZ09漢é")))
    (let ((host (make-fake-workspace-boundaries
                 :directories (list "/r" "/absolute")
                 :symlinks (list (cons "/r/absolute" "/absolute")))))
      (expect (aitools.workspace.application::resolve-real-path
               host (concatenate (quote string) "/r/absolute/" tail))
              :to-equal (concatenate (quote string) "/absolute/" tail))))
 (it-property "resolves dot components before generated tails"
    ((tail (gen-string :min-length 1 :max-length 24 :alphabet "abcXYZ09漢é")))
    (let ((host (make-fake-workspace-boundaries :directories (list "/r"))))
      (expect (aitools.workspace.application::resolve-real-path
               host (concatenate (quote string) "/r/./missing/../" tail))
              :to-equal (concatenate (quote string) "/r/" tail))))
 (it-property "resolves repeated links and parent components before generated tails"
    ((tail (gen-string :min-length 1 :max-length 24 :alphabet "abcXYZ09漢é")))
    (let ((host (make-fake-workspace-boundaries
                 :directories (list "/r/target")
                 :symlinks (list (cons "/r/relative" "target")))))
      (expect (aitools.workspace.application::resolve-real-path
               host (concatenate (quote string) "/r/relative/../relative/../" tail))
              :to-equal (concatenate (quote string) "/r/" tail))))
  (it-property "reuses cached prefixes and generated paths"
    ((tail (gen-string :min-length 1 :max-length 24 :alphabet "abcXYZ09漢é")))
    (let* ((host (make-fake-workspace-boundaries :directories (list "/r")))
           (path (concatenate (quote string) "/r/" tail)))
      (let ((aitools.workspace.application::*realpath-cache*
              (make-hash-table :test (function equal))))
        (expect (aitools.workspace.application::resolve-real-path host path) :to-equal path)
        (expect (gethash "/r" aitools.workspace.application::*realpath-cache*) :to-equal "/r")
        (expect (aitools.workspace.application::resolve-real-path host path) :to-equal path))
      (let ((aitools.workspace.application::*realpath-cache*
              (make-hash-table :test (function equal))))
        (setf (gethash "/r" aitools.workspace.application::*realpath-cache*) "/alias/r")
        (expect (aitools.workspace.application::resolve-real-path host path)
                :to-equal (concatenate (quote string) "/alias/r/" tail)))
      (let ((aitools.workspace.application::*realpath-cache*
              (make-hash-table :test (function equal))))
        (setf (gethash "/r" aitools.workspace.application::*realpath-cache*) nil)
        (expect (aitools.workspace.application::resolve-real-path host path) :to-be nil)
        (expect (nth-value 1 (gethash path aitools.workspace.application::*realpath-cache*))
                :to-be-truthy))))
  (it-property "caches generated unreadable link paths"
    ((name (gen-string :min-length 1 :max-length 20 :alphabet "abcXYZ09漢é")))
    (let* ((path (concatenate (quote string) "/r/" name))
           (host (make-fake-workspace-boundaries
                  :directories (list "/r") :symlinks (list (cons path nil))))
           (aitools.workspace.application::*realpath-cache* (make-hash-table :test (function equal))))
      (expect (aitools.workspace.application::resolve-real-path host path) :to-be nil)
      (expect (nth-value 1 (gethash path aitools.workspace.application::*realpath-cache*))
              :to-be-truthy)
      (expect (aitools.workspace.application::resolve-real-path host path) :to-be nil)))
  (it "stops a symlink loop beyond the hop limit"
    (let ((host (make-fake-workspace-boundaries
                 :directories (list "/r")
                 :symlinks (list (cons "/r/a" "b") (cons "/r/b" "a"))))
          (aitools.workspace.application::*symlink-hop-limit* 1))
      (expect (aitools.workspace.application::resolve-real-path host "/r/a") :to-be nil))))
