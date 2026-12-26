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

(defun %separator-octets (encoding)
  (aitools.text.domain:encode-string/k
   (format nil "~{~A~%~}" (%separator-lines)) encoding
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
      "masks them in decoded ~A text and in the log of a background process" (encoding)
    (aitools.test.support:with-workspace (*root* state-home :chdir t)
      (declare (ignore state-home))
      (%put-separator-files *root* encoding)
      (flet ((show (&rest arguments)
               (multiple-value-bind (code envelope) (%gap-dispatch *root* arguments)
                 (expect (list arguments code) :to-equal (list arguments 0))
                 envelope)))
        (let ((decoded (show "util" "decode" "base64" "--content"
                             (aitools.util.domain:encode-octets "base64" (%separator-octets encoding))))
              (id (%gap-value (show "bg" "start" "--" "cat" "fixture.txt") "id")))
          (%expect-separator-route "util decode" decoded 0)
          (show "wait" "--bg" id "--exit" "--timeout" "30s")
          (%expect-separator-route "bg logs" (show "bg" "logs" id "--tail" "200") 0))))))
