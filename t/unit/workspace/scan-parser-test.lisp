(in-package #:aitools.workspace.test)

(describe "workspace generated parser entry points"
  (it "parses a generated one-entry version two index"
    (dolist (name '("a" "abcdefghijklmnop"))
    (let ((index (make-array 96 :element-type '(unsigned-byte 8) :initial-element 0)))
      (replace index #(68 73 82 67 0 0 0 2 0 0 0 1))
      (replace index (string-bytes name) :start1 74)
      (expect (coerce (aitools.workspace.domain:parse-git-index-paths index) 'list)
              :to-equal (list name)))))
  (it "parses representative ignore lines"
   (let ((name "a"))
      (let* ((path (format nil "~A.tmp" name))
             (rules (aitools.workspace.domain:parse-ignore-lines (list path))))
        (expect (aitools.workspace.domain:ignore-list-verdict rules path nil) :to-be :ignored))))
  (it "parses representative ignore octets"
   (let ((name "漢"))
      (let* ((path (format nil "~A.tmp" name))
             (rules (aitools.workspace.domain:parse-ignore-octets (string-bytes path))))
        (expect (aitools.workspace.domain:ignore-list-verdict rules path nil) :to-be :ignored)))))
