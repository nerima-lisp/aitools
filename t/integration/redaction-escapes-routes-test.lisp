(in-package #:aitools/test)

;;; The routes of redaction-boundary-routes-test.lisp, over secrets right after
;;; a line break or a color that is spelled out or sent to a terminal.

(defun %escape-lines ()
  (append (loop for escape in (list "\\n" "\\u000a" "\\u001b[32m"
                                    (format nil "~C[32m" #\Escape) (format nil "~C[m" #\Escape))
                append (loop for (head secret) in *boundary-secrets*
                             collect (format nil "line ~A~A~A end" escape head secret)))
          *boundary-kept*))

(describe "aitools masks secrets right after an escape on every route"
  (it-each ((("read" "fixture.txt"))
            (("read" "fixture.txt" "--match" "."))
            (("read" "fixture.txt" "--escape-invisible"))
            (("read" "fixture.txt" "--as" "strings"))
            (("read" "fixture.txt" "--as" "hex" "--bytes" "0:" "--max-lines" "1000"))
            (("read" "fixture.json"))
            (("search" "." "fixture.txt" "--limit" "200"))
            (("diff" "empty.txt" "fixture.txt"))
            (("write" "copy.txt" "--content-file" "fixture.txt" "--max-diff-lines" "200"))
            (("doc" "get" "fixture.json" "/lines"))
            (("doc" "get" "fixture.json" "/lines" "--raw"))
            (("table" "read" "fixture.csv" "--limit" "200"))
            (("archive" "read" "fixture.zip" "fixture.txt"))
            (("archive" "read" "fixture.zip" "fixture.txt" "--as" "hex" "--max-lines" "1000"))
            (("run" "--head" "200" "--" "cat" "fixture.txt"))
            (("run" "--no-strip-ansi" "--head" "200" "--" "cat" "fixture.txt"))
            (("util" "redact" "--content-file" "fixture.txt")))
      "masks them and keeps hashes and UUIDs in ~{~A~^ ~}" (arguments)
    (aitools.test.support:with-workspace (*root* state-home :chdir t)
      (declare (ignore state-home))
      (%boundary-put-files *root* (%escape-lines))
      (multiple-value-bind (code envelope) (%gap-dispatch *root* arguments)
        (%expect-boundary-route arguments envelope code))))

  (it "masks them in the log of a background process"
    (aitools.test.support:with-workspace (*root* state-home :chdir t)
      (declare (ignore state-home))
      (%boundary-put-files *root* (%escape-lines))
      (flet ((show (&rest arguments)
               (multiple-value-bind (code envelope) (%gap-dispatch *root* arguments)
                 (expect (list arguments code) :to-equal (list arguments 0))
                 envelope)))
        (let ((id (%gap-value (show "bg" "start" "--" "cat" "fixture.txt") "id")))
          (show "wait" "--bg" id "--exit" "--timeout" "30s")
          (%expect-boundary-route "bg logs" (show "bg" "logs" id "--tail" "200") 0))))))
