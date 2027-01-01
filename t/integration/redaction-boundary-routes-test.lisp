(in-package #:aitools/test)

;;; Every command that shows file, archive or process text, over one file that
;;; holds each made-up secret right before and right after non-ASCII characters.

(defparameter *boundary-secrets*
  (list (list "" (format nil "ghp_~A" (make-string 36 :initial-element #\a)))
        (list "" "AKIAIOSFODNN7EXAMPLE")
        (list "password=" "CANARYPAYLOAD123456")
        (list "Bearer " "CANARYPAYLOAD123456")))

(defparameter *boundary-kept*
  '("コミット4b825dc642cb6eb9a060e54bf8d69288fbee4904は空の木"
    "識別子は550e8400-e29b-41d4-a716-446655440000です"
    "机のdesk-lampとtask-1の話"))

(defun %boundary-lines ()
  "Kanji, hiragana, katakana, full-width letter, digit and sign, and an accented
letter on either side of each secret. The last UTF-8 byte of all but the digit
and the sign is alphanumeric in Latin-1, which `--as hex` reads bytes as."
  (append (loop for neighbour in '("鍵" "ぺ" "ズ" "Ｊ" "１" "：" "ê")
                append (loop for (head secret) in *boundary-secrets*
                             collect (format nil "line ~A~A~A end" neighbour head secret)
                             collect (format nil "line ~A~A~A end" head secret neighbour)))
          *boundary-kept*))

(defun %boundary-strings (value)
  "Every string in the JSON VALUE, with hex rows decoded into one string."
  (typecase value
    (string (list value))
    (hash-table
     (let ((rows (gethash "rows" value)))
       (if (and rows (equal (gethash "mode" value) "hex"))
           (list (%boundary-hex-text rows))
           (loop for entry being the hash-values of value append (%boundary-strings entry)))))
    (sequence (loop for entry in (coerce value 'list) append (%boundary-strings entry)))))

(defun %boundary-hex-text (rows)
  (sb-ext:octets-to-string
   (coerce (loop for row across rows
                 append (loop for octet in (uiop:split-string (gethash "hex" row) :separator " ")
                              collect (parse-integer octet :radix 16)))
           '(vector (unsigned-byte 8)))
   :external-format '(:utf-8 :replacement #\?)))

(defun %boundary-shown-lines (envelope)
  (loop for string in (%boundary-strings envelope)
        append (uiop:split-string string :separator '(#\Newline))))

(defun %boundary-leaks (envelope)
  (remove-if-not (lambda (line)
                   (some (lambda (entry) (search (second entry) line)) *boundary-secrets*))
                 (%boundary-shown-lines envelope)))

(defun %expect-boundary-route (arguments envelope code)
  (expect (list arguments code (%boundary-leaks envelope)) :to-equal (list arguments 0 '()))
  (dolist (kept *boundary-kept*)
    (expect (list arguments (and (some (lambda (line) (search kept line))
                                       (%boundary-shown-lines envelope))
                                 t))
            :to-equal (list arguments t))))

(defun %boundary-put-files (root &optional (lines (%boundary-lines)))
  (let ((text (format nil "~{~A~%~}" lines)))
    (%gap-put root "fixture.txt" text)
    (%gap-put root "empty.txt" "")
    (%gap-put root "fixture.csv" (format nil "value~%~A" text))
    (%gap-put root "fixture.json"
              (json-kit:stringify (aitools.protocol.domain:json-object-from-alist
                                   (list (cons "lines" (coerce lines 'vector))))))
    (%gap-dispatch root '("archive" "create" "fixture.zip" "fixture.txt"))))

(describe "aitools masks secrets next to non-ASCII text on every route"
  (it-each ((("read" "fixture.txt"))
            (("read" "fixture.txt" "--match" "."))
            (("read" "fixture.txt" "--as" "strings"))
            (("read" "fixture.txt" "--as" "hex" "--bytes" "0:" "--max-lines" "1000"))
            (("search" "." "fixture.txt" "--limit" "200"))
            (("diff" "empty.txt" "fixture.txt"))
            (("write" "copy.txt" "--content-file" "fixture.txt" "--max-diff-lines" "200"))
            (("doc" "get" "fixture.json" "/lines"))
            (("doc" "get" "fixture.json" "/lines" "--raw"))
            (("table" "read" "fixture.csv" "--limit" "200"))
            (("archive" "read" "fixture.zip" "fixture.txt"))
            (("archive" "read" "fixture.zip" "fixture.txt" "--as" "hex" "--max-lines" "1000"))
            (("run" "--head" "200" "--" "cat" "fixture.txt"))
            (("run" "--grep" "." "--grep-limit" "200" "--matches-only" "--" "cat" "fixture.txt"))
            (("util" "redact" "--content-file" "fixture.txt")))
      "masks them and keeps hashes and UUIDs in ~{~A~^ ~}" (arguments)
    (aitools.test.support:with-workspace (*root* state-home :chdir t)
      (declare (ignore state-home))
      (%boundary-put-files *root*)
      (multiple-value-bind (code envelope) (%gap-dispatch *root* arguments)
        (%expect-boundary-route arguments envelope code))))

  (it "masks them in decoded text and in the log of a background process"
    (aitools.test.support:with-workspace (*root* state-home :chdir t)
      (declare (ignore state-home))
      (%boundary-put-files *root*)
      (flet ((show (&rest arguments)
               (multiple-value-bind (code envelope) (%gap-dispatch *root* arguments)
                 (expect (list arguments code) :to-equal (list arguments 0))
                 envelope)))
        (let* ((encoded (aitools.util.domain:encode-octets "base64" (sb-ext:string-to-octets (format nil "~{~A~%~}" (%boundary-lines))
                                                  :external-format :utf-8)))
               (decoded (show "util" "decode" "base64" "--content" encoded)))
          (%expect-boundary-route "util decode" decoded 0)
          (aitools.process.integration-test::call-with-completed-job-log
           "fixture.txt" (lambda (id state)
                           (multiple-value-bind (code envelope)
                               (aitools.process.integration-test::invoke
                                (list "jobs" "logs" id "--tail" "200") :jobs-state-path state)
                             (%expect-boundary-route "jobs logs" envelope code))))))))

  (it "masks one in a command line that is stored and in a line that is waited for"
    (aitools.test.support:with-workspace (*root* state-home :chdir t)
      (declare (ignore state-home))
      (let ((line "鍵password=CANARYPAYLOAD123456"))
        (dolist (arguments (list (list "write" "note.txt" "--content" line)
                                 (list "history")
                                 (list "wait" "--file" "note.txt" "--pattern" "password")))
          (multiple-value-bind (code envelope) (%gap-dispatch *root* arguments)
            (expect (list arguments code (%boundary-leaks envelope))
                    :to-equal (list arguments 0 '()))
            (expect (some (lambda (shown) (search "鍵password=[REDACTED_SECRET]" shown))
                          (%boundary-shown-lines envelope))
                    :to-be-truthy)))))))
