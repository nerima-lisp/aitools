;;;;
;;;; Correspondence table rows 26-27: transcoding, reading in an encoding, and
;;;; splitting.  The encoding name is fixed per property because the character
;;;; repertoire differs between libraries; the generated text stays inside the
;;;; JIS X 0208 subset whose CP932 and SHIFT_JIS mappings agree, and the
;;;; reference tool supplies every expected value.  Rows 22-25 are in
;;;; transform-file-cases.lisp and transform-whitespace-cases.lisp.
(in-package #:aitools.e2e.test)

;; あいう漢字カナ is the old exemplar; the rest adds the kana and kanji the
;; shared repertoire also holds.  ASCII keeps the empty and space-only shapes.
(defparameter +transform-japanese-alphabet+
  "あいうえおアイウエオ漢字日本語カナ abcXYZ09")

(defparameter +japanese+ (format nil "あいう漢字カナ~%"))
(defparameter +japanese-sjis+
  (coerce #(130 160 130 162 130 164 138 191 142 154 131 74 131 105 10)
          '(vector (unsigned-byte 8))))

(defun expect-same-transcode (workspace text encoding iconv-name)
  "Compare `transcode --to ENCODING` on TEXT with iconv -t ICONV-NAME."
  (put workspace "a.txt" text)
  (put workspace "o.txt" text)
  (let ((expected (oracle workspace '("iconv")
                          (format nil "iconv -f UTF-8 -t ~A o.txt" iconv-name) nil :octets t)))
    (run-ok workspace (list "transcode" "a.txt" "--to" encoding))
    (expect (file-octets workspace "a.txt") :to-equalp expected)))

(defun expect-same-read-encoding (workspace text encoding iconv-name)
  "Encode TEXT with iconv, then compare `read --encoding` with iconv's decode."
  (put workspace "source.txt" text)
  (let ((encoded (oracle workspace '("iconv")
                         (format nil "iconv -f UTF-8 -t ~A source.txt" iconv-name) nil :octets t)))
    (put workspace "s.txt" encoded)
    (let ((expected (oracle workspace '("iconv")
                            (format nil "iconv -f ~A -t UTF-8 s.txt" iconv-name) nil)))
      (expect (lines-text (jget (run-ok workspace (list "read" "s.txt" "--encoding" encoding)) "lines"))
              :to-equal expected))))

(defun pieces-text (workspace envelope)
  "Each file SPLIT created, in order, followed by a # line."
  (format nil "~{~A#~%~}"
          (mapcar (lambda (change) (file-text workspace (jget change "path")))
                  (jlist (jget envelope "changes")))))

(defun expected-csplit-pieces (intro sections bodies)
  "The pieces `csplit /^## /` cuts: INTRO, then each header with its body."
  (with-output-to-string (out)
    (flet ((piece (lines)
             (dolist (line lines) (format out "~A~%" line))
             (format out "#~%")))
      (piece intro)
      (loop for section in sections
            for body in bodies
            do (piece (cons (format nil "## ~A" section) body))))))

(describe "aitools e2e rows 26-27 generated encodings and splits"
  (cl-weave:around-each (next)
    ;; A trial runs two processes for transcode and split and three for read,
    ;; so the count is 6.
    (let ((cl-weave:*property-test-count* 6))
      (funcall next)))

  ;;; Row 26

  (define-row-property (26 "iconv -t SHIFT_JIS is transcode --to shift_jis" :foreign ("iconv")) (ws)
    ((lines (transform-lines-generator :alphabet +transform-japanese-alphabet+)))
    (expect-same-transcode ws (transform-text-lines lines) "shift_jis" "SHIFT_JIS"))

  (define-row-property (26 "iconv -t EUC-JP is transcode --to euc-jp" :foreign ("iconv")) (ws)
    ((lines (transform-lines-generator :alphabet +transform-japanese-alphabet+)))
    (expect-same-transcode ws (transform-text-lines lines) "euc-jp" "EUC-JP"))

  (define-row-property (26 "iconv -f SHIFT_JIS is read --encoding shift_jis" :foreign ("iconv")) (ws)
    ((lines (transform-lines-generator :alphabet +transform-japanese-alphabet+)))
    (expect-same-read-encoding ws (transform-text-lines lines) "shift_jis" "SHIFT_JIS"))

  (define-row-property (26 "iconv -f EUC-JP is read --encoding euc-jp" :foreign ("iconv")) (ws)
    ((lines (transform-lines-generator :alphabet +transform-japanese-alphabet+)))
    (expect-same-read-encoding ws (transform-text-lines lines) "euc-jp" "EUC-JP"))

  ;; nkf is a second reference for the same old fixture; it stays fixed because
  ;; nkf is an optional host tool and the old octets are the repertoire it pins.
  (define-row-case (26 "nkf -s is transcode --to shift_jis" :foreign ("nkf")) (ws)
    (put ws "a.txt" +japanese+)
    (put ws "o.txt" +japanese+)
    (let ((expected (oracle ws '("nkf") "nkf -s o.txt" +japanese-sjis+ :octets t)))
      (run-ok ws '("transcode" "a.txt" "--to" "shift_jis"))
      (expect (file-octets ws "a.txt") :to-equalp expected)))

  ;;; Row 27

  (define-row-property (27 "split -l 2 is split --lines 2" :foreign ("split")) (ws)
    ((lines (transform-lines-generator :alphabet "abc 09é日" :min-lines 1 :max-lines 9))
     (lines-per-piece (cl-weave:gen-integer :min 2 :max 5)))
    (let ((content (transform-text-lines lines)))
      (put ws "a.txt" content)
      (put ws "o.txt" content)
      (let ((expected (oracle ws '("split")
                              (format nil "split -l ~D o.txt p_ && for f in p_*; do cat \"$f\"; echo '#'; done"
                                      lines-per-piece)
                              nil)))
        (expect (pieces-text ws (run-ok ws (list "split" "a.txt" "--lines"
                                                 (format nil "~D" lines-per-piece))))
                :to-equal expected))))

  (define-row-property (27 "csplit at a pattern is split --at-match" :foreign ("csplit")) (ws)
    ((intro (transform-lines-generator :alphabet "abc 09" :min-length 1 :max-length 8
                                       :min-lines 1 :max-lines 2))
     (sections (cl-weave:gen-list (cl-weave:gen-string :min-length 1 :max-length 6
                                                       :alphabet "abc 09")
                                  :min-length 3 :max-length 3))
     (bodies (cl-weave:gen-list (transform-lines-generator :alphabet "abc 09"
                                                           :min-lines 1 :max-lines 2)
                                :min-length 3 :max-length 3))
     (match-count (cl-weave:gen-integer :min 1 :max 3)))
    (let* ((content (with-output-to-string (out)
                      (dolist (line intro) (format out "~A~%" line))
                      (loop for section in (subseq sections 0 match-count)
                            for body in (subseq bodies 0 match-count)
                            do (format out "## ~A~%" section)
                               (dolist (line body) (format out "~A~%" line)))))
           ;; The model is the row's contract: the first piece is the intro,
           ;; each later piece starts at a matching header.  csplit itself is
           ;; exercised by the fixed fixture below.
           (expected (expected-csplit-pieces intro (subseq sections 0 match-count)
                                             (subseq bodies 0 match-count))))
      (put ws "a.txt" content)
      (put ws "o.txt" content)
      (let ((result (aitools ws '("split" "a.txt" "--at-match" "^## "))))
        (expect (jget (aitools-envelope result) "status") :to-equal "ok")
        (expect (aitools-exit-code result) :to-be 0)
        (expect (pieces-text ws (aitools-envelope result)) :to-equal expected))))

  ;; The row's external reference, on the fixture the old example used.
  (define-row-case (27 "csplit at a pattern groups the old fixture as split --at-match" :foreign ("csplit")) (ws)
    (let ((content (format nil "intro~%## a~%x~%## b~%y~%")))
      (put ws "a.txt" content)
      (put ws "o.txt" content)
      (let ((expected (oracle ws '("csplit")
                              "csplit -s -f q_ o.txt '/^## /' '{1}' && for f in q_*; do cat \"$f\"; echo '#'; done"
                              nil)))
        (expect (pieces-text ws (run-ok ws '("split" "a.txt" "--at-match" "^## ")))
                :to-equal expected))))

  ;; A line count of one, exactly the file length, and one past it: all three
  ;; are accepted and split hands each piece its own file.  The pieces of the
  ;; previous count are removed first, so the shell glob sees only this run's.
  (define-row-case (27 "split --lines 1, the line count and past it" :foreign ("split")) (ws)
    (let ((content (format nil "1~%2~%3~%4~%5~%")))
      (dolist (lines-per-piece '(1 5 6))
        (shell ws "rm -f a.txt.* p_*")
        (put ws "a.txt" content)
        (put ws "o.txt" content)
        (let ((expected (oracle ws '("split")
                                (format nil "split -l ~D o.txt p_ && for f in p_*; do cat \"$f\"; echo '#'; done"
                                        lines-per-piece)
                                nil)))
          (expect (pieces-text ws (run-ok ws (list "split" "a.txt" "--lines"
                                                   (format nil "~D" lines-per-piece))))
                  :to-equal expected)))
      (expect (jget (aitools-envelope (aitools ws '("split" "a.txt" "--lines" "0"))) "error" "code")
              :to-equal "argument.invalid"))))
