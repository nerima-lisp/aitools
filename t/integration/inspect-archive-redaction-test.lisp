;;;;
;;;; `archive read` of members that hold secrets, through dispatch. The hex rows
;;;; are decoded and compared with the member whose secrets are overwritten with
;;;; `*`, so a leaked byte and an over-masked byte both fail. Values are made up;
;;;; HEX-VIEW-TEXT and FAKE-KEY-TEXT come from inspect-pem-leak-test.lisp.
(in-package #:aitools.integration.inspect-cli-test)

(defparameter *archive-formats* '(:zip :tar :tar.gz :gz))

(defun archive-octets (format octets)
  (flet ((members ()
           (list (aitools.text.domain:make-archive-member
                  :name "fixture.txt" :kind :file :mode #o644 :mtime 1700000000 :data octets))))
    (ecase format
      (:zip (aitools.text.domain:write-zip (members)))
      (:tar (aitools.text.domain:write-tar (members)))
      (:tar.gz (aitools.text.domain:gzip-compress (aitools.text.domain:write-tar (members))))
      (:gz (aitools.text.domain:gzip-compress octets :name "fixture.txt")))))

(defun read-member (workspace format content &rest options)
  "RUN-AITOOLS on `archive read` of an archive whose only member holds CONTENT."
  (let ((file (write-bytes (inspect-test-path workspace "a.bin")
                           (archive-octets format
                                           (if (stringp content)
                                               (sb-ext:string-to-octets content :external-format :utf-8)
                                               content)))))
    (apply #'run-aitools "--root" workspace "archive" "read" file "fixture.txt" options)))

(defun secret-members ()
  "(CONTENT . SECRETS) for each kind of secret, the first line holding one."
  (let ((token (format nil "ghp_~A" (make-string 36 :initial-element #\a)))
        (key (fake-key-text "OLD")))
    (list (list (format nil "{\"api-key\": \"CANARYPAYLOAD123456\"}~%plain~%") "CANARYPAYLOAD123456")
          (list (format nil "https://user:pass@example.com/path~%plain~%") "pass")
          (list (format nil "~A~%plain~%" token) token)
          (cons (format nil "~Aplain~%" key)
                (remove "" (uiop:split-string key :separator '(#\Newline)) :test #'string=)))))

(defun overwrite-secrets (content secrets)
  (let ((masked (copy-seq content)))
    (dolist (secret secrets masked)
      (loop for start = (search secret masked) then (search secret masked :start2 (1+ start))
            while start
            do (fill masked #\* :start start :end (+ start (length secret)))))))

(defun expect-hex-masked (workspace format content secrets rows)
  "Expect a dump of ROWS rows to show CONTENT with only SECRETS overwritten."
  (multiple-value-bind (code envelope)
      (read-member workspace format content "--as" "hex" "--max-lines" (princ-to-string rows))
    (let ((end (min (length content) (* 16 rows))))
      (expect (list format rows code (hex-view-text envelope))
              :to-equal (list format rows (if (< end (length content)) 3 0)
                              (subseq (overwrite-secrets content secrets) 0 end)))
      (expect (plusp (or (value-at envelope "redactions") 0)) :to-be t))))

(defun every-second-char (text start)
  (coerce (loop for index from start below (length text) by 2 collect (char text index)) 'string))

(defun expect-wide-hex-masked (workspace octets masked low-byte rows)
  "Expect the low bytes of a dump of UTF-16 OCTETS, from LOW-BYTE on, to spell MASKED."
  (multiple-value-bind (code envelope)
      (read-member workspace :zip octets "--as" "hex" "--max-lines" (princ-to-string rows))
    (let ((shown (every-second-char (hex-view-text envelope) low-byte)))
      (expect (list rows code shown)
              :to-equal (list rows (if (< (* 16 rows) (length octets)) 3 0)
                              (subseq masked 0 (ceiling (- (min (length octets) (* 16 rows)) low-byte) 2))))
      (expect (plusp (or (value-at envelope "redactions") 0)) :to-be t))))

(describe "archive read --as hex of members holding secrets"
  (it "overwrites the bytes of each secret in every archive format"
    (aitools.test.support:with-workspace (workspace state)
      (declare (ignore state))
      (loop for (content . secrets) in (secret-members)
            do (dolist (format *archive-formats*)
                 (expect-hex-masked workspace format content secrets 1)
                 (expect-hex-masked workspace format content secrets 80)))))

  (it "overwrites a secret at every offset in a row, wherever --max-lines cuts it"
    (aitools.test.support:with-workspace (workspace state)
      (declare (ignore state))
      (loop for (content . secrets) in (butlast (secret-members))
            do (dotimes (shift 16)
                 (let ((shifted (concatenate 'string (make-string shift :initial-element #\.) content)))
                   (loop for rows from 1 to (ceiling (length shifted) 16)
                         do (expect-hex-masked workspace :zip shifted secrets rows)))))))

  (it "overwrites a private key body cut at any row before its END line"
    (aitools.test.support:with-workspace (workspace state)
      (declare (ignore state))
      (destructuring-bind (content . secrets) (first (last (secret-members)))
        (loop for rows from 1 to (ceiling (length content) 16)
              do (expect-hex-masked workspace :tar content secrets rows)))))

  (cl-weave:it-each ((:utf-16le 0 0) (:utf-16le 0 1) (:utf-16be 1 0) (:utf-16be 1 1))
      "overwrites the secrets of a ~A member (low byte ~D) after ~D other bytes"
      (encoding low-byte shift)
    (aitools.test.support:with-workspace (workspace state)
      (declare (ignore state))
      (loop for (content . secrets) in (secret-members)
            for octets = (concatenate '(vector (unsigned-byte 8)) (make-list shift :initial-element 1)
                                      (sb-ext:string-to-octets content :external-format encoding))
            do (loop for rows from 1 to (ceiling (length octets) 16)
                     do (expect-wide-hex-masked workspace octets (overwrite-secrets content secrets)
                                                (+ shift low-byte) rows))))))

(describe "archive read as text of members holding secrets"
  (it "masks the lines of each secret in every archive format"
    (aitools.test.support:with-workspace (workspace state)
      (declare (ignore state))
      (loop for (content . secrets) in (secret-members)
            do (dolist (format *archive-formats*)
                 (multiple-value-bind (code envelope) (read-member workspace format content)
                   (let ((output (format nil "~{~A~%~}" (coerce (value-at envelope "lines") 'list))))
                     (expect (list format code (remove-if-not (lambda (secret) (search secret output)) secrets))
                             :to-equal (list format 0 nil))
                     (expect (plusp (or (value-at envelope "redactions") 0)) :to-be t)))))))

  (cl-weave:it-each ((0 ("--range" "4:5")) (0 ("--match" "PAYLOAD0004")) (3 ("--max-lines" "3")))
      "masks part of a private key body, with exit code ~A under ~A"
      (expected-code options)
    (aitools.test.support:with-workspace (workspace state)
      (declare (ignore state))
      (multiple-value-bind (code envelope)
          (apply #'read-member workspace :tar (fake-key-text "OLD") options)
        (expect (list code (search "CANARY" (json-kit:stringify (value-at envelope "lines"))))
                :to-equal (list expected-code nil))
        (expect (plusp (or (value-at envelope "redactions") 0)) :to-be t)))))

(describe "archive read of members holding identifiers"
  (cl-weave:it-each ((:zip) (:tar) (:tar.gz) (:gz))
      "keeps a git SHA and a UUID of a ~A member as they are"
      (format)
    (aitools.test.support:with-workspace (workspace state)
      (declare (ignore state))
      (let* ((lines '("a9993e364706816aba3e25717850c26c9cd0d89d" "id=550e8400-e29b-41d4-a716-446655440000 ok"))
             (content (format nil "~{~A~%~}" lines)))
        (multiple-value-bind (code envelope) (read-member workspace format content "--as" "hex")
          (expect (list code (hex-view-text envelope) (value-at envelope "redactions"))
                  :to-equal (list 0 content nil)))
        (multiple-value-bind (code envelope) (read-member workspace format content)
          (expect (list code (coerce (value-at envelope "lines") 'list) (value-at envelope "redactions"))
                  :to-equal (list 0 lines nil))))))

  (cl-weave:it-each ((:utf-16le) (:utf-16be))
      "keeps a git SHA of a ~A member as it is"
      (encoding)
    (aitools.test.support:with-workspace (workspace state)
      (declare (ignore state))
      (let ((octets (sb-ext:string-to-octets "a9993e364706816aba3e25717850c26c9cd0d89d"
                                             :external-format encoding)))
        (multiple-value-bind (code envelope) (read-member workspace :zip octets "--as" "hex")
          (expect (list code (hex-view-text envelope) (value-at envelope "redactions"))
                  :to-equal (list 0 (map 'string #'code-char octets) nil)))))))

(defun boundary-cases ()
  "(BEFORE SECRET) for each made-up secret right after a byte order mark, alone or
with a kanji, hiragana, katakana, full-width colon, curly quote or accented
letter behind it. The last UTF-8 byte of the letters is alphanumeric in Latin-1."
  (loop for code in '(nil #x9375 #x307A #x30BA #xFF1A #x201C #xEA)
        for prefix = (format nil "~C~@[~C~]" (code-char #xFEFF) (and code (code-char code)))
        append (loop for (head secret)
                       in (list (list "" (format nil "ghp_~A" (make-string 36 :initial-element #\a)))
                                '("password=" "CANARYPAYLOAD123456")
                                '("api_key: " "CANARYPAYLOAD123456")
                                '("Bearer " "CANARYPAYLOAD123456"))
                     collect (list (concatenate 'string prefix head) secret))))

(defun expect-only-secret-masked (envelope code label octets start end)
  "Expect `*` for each byte of OCTETS[START,END) in the hex view, and the other
bytes as they are, except the two next to the secret: they can be half of a
UTF-16 unit that an odd offset reads as part of it."
  (let ((shown (hex-view-text envelope)))
    (expect (list label code (length shown)
                  (count #\* shown :start start :end end)
                  (loop for index from 0 below (length octets)
                        count (and (not (<= (1- start) index end))
                                   (/= (aref octets index) (char-code (char shown index))))))
            :to-equal (list label 0 (length octets) (- end start) 0))))

(describe "secrets right after a byte order mark or non-ASCII text"
  (cl-weave:it-each ((:utf-8) (:utf-16le) (:utf-16be))
      "are overwritten in the hex view of ~A files and archive members"
      (encoding)
    (aitools.test.support:with-workspace (workspace state)
      (declare (ignore state))
      (flet ((encode (text) (sb-ext:string-to-octets text :external-format encoding)))
        (loop for (before secret) in (boundary-cases)
              for octets = (encode (format nil "~A~A end~%plain~%" before secret))
              for start = (length (encode before))
              for end = (+ start (length (encode secret)))
              for file = (write-bytes (inspect-test-path workspace "fixture.txt") octets)
              do (multiple-value-bind (code envelope) (read-member workspace :zip octets "--as" "hex")
                   (expect-only-secret-masked envelope code (list "archive read" before) octets start end))
                 (multiple-value-bind (code envelope)
                     (run-aitools "--root" workspace "read" file "--as" "hex" "--bytes" "0:")
                   (expect-only-secret-masked envelope code (list "read" before) octets start end))))))

  (it "are masked in the text of UTF-8 archive members"
    (aitools.test.support:with-workspace (workspace state)
      (declare (ignore state))
      (loop for (before secret) in (boundary-cases)
            do (multiple-value-bind (code envelope)
                   (read-member workspace :zip (format nil "~A~A end~%" before secret))
                 (expect (list before code (search secret (json-kit:stringify (value-at envelope "lines"))))
                         :to-equal (list before 0 nil))
                 (expect (value-at envelope "redactions") :to-be 1))))))
