(in-package #:aitools.workspace.test)

(describe "workspace generated parser entry points"
  (cl-weave:it-property "parses a generated one-entry version two index"
    ((name (cl-weave:gen-string :min-length 1 :max-length 16 :alphabet "abcdefghijklmnopqrstuvwxyz")))
    (let ((index (make-array 96 :element-type (quote (unsigned-byte 8)) :initial-element 0)))
      (replace index #(68 73 82 67 0 0 0 2 0 0 0 1))
      (replace index (string-bytes name) :start1 74)
      (expect (coerce (aitools.workspace.domain:parse-git-index-paths index) (quote list))
              :to-equal (list name))))
  (cl-weave:it-property "parses generated ignore lines"
    ((name (cl-weave:gen-string :min-length 1 :max-length 16 :alphabet "abcdefghijklmnopqrstuvwxyz")))
    (let* ((path (format nil "~A.tmp" name))
           (rules (aitools.workspace.domain:parse-ignore-lines (list path))))
      (expect (aitools.workspace.domain:ignore-list-verdict rules path nil) :to-be :ignored)))
  (cl-weave:it-property "parses generated ignore octets"
    ((name (cl-weave:gen-string :min-length 1 :max-length 16 :alphabet "abcdefghijklmnopqrstuvwxyz")))
    (let* ((path (format nil "~A.tmp" name))
           (rules (aitools.workspace.domain:parse-ignore-octets (string-bytes path))))
      (expect (aitools.workspace.domain:ignore-list-verdict rules path nil) :to-be :ignored))))
