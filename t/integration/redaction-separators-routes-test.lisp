;;;; The routes of redaction-boundary-routes-test.lisp, over full-width separators
;;;; and a katakana character before each secret, in UTF-8, Shift_JIS and EUC-JP.
(in-package #:aitools/test)

(defparameter *separator-heads*
  '("password：" "password＝" "password　=" "password=　" "password：　" "Bearer　"
    "Authorization: Basic　" "Authorization：Basic " "アpassword：" "アBearer　"))

(defun %separator-lines ()
  (append (loop for (head secret) in *boundary-secrets*
                collect (format nil "line ア~A~A end" head secret))
          (loop for head in *separator-heads*
                collect (format nil "line ~ACANARYPAYLOAD123456 end" head))
          *boundary-kept*))

(defun %separator-octets (encoding &optional (lines (%separator-lines)))
  (aitools.text.domain:encode-string/k
   (format nil "~{~A~%~}" lines) encoding
   :on-encoded (lambda (octets replaced) (declare (ignore replaced)) octets)
   :on-unmappable (lambda (index char) (error "~S at ~D has no ~A form" char index encoding))))

(defun %expect-separator-route (arguments envelope code)
  "Like %EXPECT-BOUNDARY-ROUTE for text that may be garbled: only the ASCII parts
of the kept lines are looked for."
  (expect (list arguments code (%boundary-leaks envelope)) :to-equal (list arguments 0 '()))
  (dolist (kept '("4b825dc642cb6eb9a060e54bf8d69288fbee4904" "550e8400-e29b-41d4-a716-446655440000"
                  "desk-lamp" "task-1"))
    (expect (list arguments kept (and (some (lambda (line) (search kept line))
                                            (%boundary-shown-lines envelope))
                                      t))
            :to-equal (list arguments kept t))))

(defun %put-separator-files (root encoding)
  (aitools.test.support:write-bytes (format nil "~A/fixture.txt" root) (%separator-octets encoding))
  (%gap-put root "empty.txt" "")
  (%gap-dispatch root '("archive" "create" "fixture.zip" "fixture.txt")))

(describe "aitools masks secrets after full-width separators on every route"
  (it-each ((("read" "fixture.txt" "--escape-invisible"))
            (("read" "fixture.json"))
            (("write" "copy.txt" "--content-file" "fixture.txt" "--max-diff-lines" "200"))
            (("doc" "get" "fixture.json" "/lines"))
            (("doc" "get" "fixture.json" "/lines" "--raw"))
            (("table" "read" "fixture.csv" "--limit" "200")))
      "masks them in UTF-8 in ~{~A~^ ~}" (arguments)
    (aitools.test.support:with-workspace (*root* state-home :chdir t)
      (declare (ignore state-home))
      (%boundary-put-files *root* (%separator-lines))
      (multiple-value-bind (code envelope) (%gap-dispatch *root* arguments)
        (%expect-separator-route arguments envelope code))))

  (it-each ((("read" "fixture.txt"))
            (("read" "fixture.txt" "--match" "."))
            (("read" "fixture.txt" "--as" "strings"))
            (("read" "fixture.txt" "--as" "hex" "--bytes" "0:" "--max-lines" "1000"))
            (("search" "." "fixture.txt" "--limit" "200"))
            (("diff" "empty.txt" "fixture.txt"))
            (("archive" "read" "fixture.zip" "fixture.txt"))
            (("archive" "read" "fixture.zip" "fixture.txt" "--as" "hex" "--max-lines" "1000"))
            (("run" "--head" "200" "--" "cat" "fixture.txt"))
            (("util" "redact" "--content-file" "fixture.txt")))
      "masks them in UTF-8, Shift_JIS and EUC-JP in ~{~A~^ ~}" (arguments)
    (dolist (encoding '(:utf-8 :shift_jis :euc-jp))
      (aitools.test.support:with-workspace (*root* state-home :chdir t)
        (declare (ignore state-home))
        (%put-separator-files *root* encoding)
        (multiple-value-bind (code envelope) (%gap-dispatch *root* arguments)
          (%expect-separator-route (cons encoding arguments) envelope code)))))

  (it-each ((:utf-8) (:shift_jis) (:euc-jp))
      "masks them in the ~A log of a background process" (encoding)
    (aitools.test.support:with-workspace (*root* state-home :chdir t)
      (declare (ignore state-home))
      (%put-separator-files *root* encoding)
      (aitools.process.integration-test::call-with-completed-job-log
       "fixture.txt" (lambda (id state)
                       (multiple-value-bind (code envelope)
                           (aitools.process.integration-test::invoke
                            (list "jobs" "logs" id "--tail" "200") :jobs-state-path state)
                         (%expect-separator-route (list encoding "jobs logs") envelope code))))))

  (it "masks them in decoded text, and all of a decoded line that is not UTF-8"
    (aitools.test.support:with-workspace (*root* state-home :chdir t)
      (declare (ignore state-home))
      (flet ((decode (encoding lines)
               (%gap-dispatch *root* (list "util" "decode" "base64" "--content"
                                           (aitools.util.domain:encode-octets
                                            "base64" (%separator-octets encoding lines))))))
        (multiple-value-bind (code envelope) (decode :utf-8 (%separator-lines))
          (%expect-separator-route "util decode" envelope code))
        (dolist (encoding '(:shift_jis :euc-jp))
          (dolist (head *separator-heads*)
            (let ((line (format nil "鍵 ~ACANARYPAYLOAD123456 end" head)))
              (expect (list encoding head
                            (%gap-value (nth-value 1 (decode encoding (list line))) "output_hex"))
                      :to-equal (list encoding head "[REDACTED_SECRET]")))))))))
