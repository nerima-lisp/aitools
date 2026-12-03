(in-package #:aitools.e2e.test)

;;;; Correspondence table row 37: archive extraction failures.

;;; A corrupt gzip member
;;;
;;; This stays a fixed example (house rule 1), and the reason is the shape of
;;; the classification, not an unavailable generator. The 18 bytes are a
;;; gzip header the parser accepts (1F 8B, method 8, flags 0) followed by 0xFF,
;;; which starts a reserved deflate block, so inflate fails; every decode
;;; failure in %GZIP-DECOMPRESS-WITH-MEMBER-LIMIT ends in ARCHIVE-ERROR
;;; (codec-gzip.lisp:209-222), and the write pipeline maps that condition to
;;; input.syntax-error (pipeline.lisp:104-108). The error code therefore does
;;; not depend on which undecodable bytes follow the header, so generated
;;; payloads would assert one constant. The neighbouring classes differ by
;;; header, not payload: a bad magic is not detected as an archive at all
;;; (archive-format.lisp:41-50) and an unsupported method is ARCHIVE-UNSUPPORTED
;;; (codec-gzip.lisp:71-77), which the pipeline reports as
;;; input.unsupported-format (pipeline.lisp:99-103). This example pins the
;;; "header parses, deflate data invalid" class on its own.
(define-row-case (37 "archive extract reports corrupt gzip as input syntax error" :foreign ()) (ws)
  (put ws "broken.gz" (make-array 18 :element-type '(unsigned-byte 8)
                                     :initial-contents '(31 139 8 0 0 0 0 0 0 255 255 255 255 0 0 0 0 0)))
  (let ((before (tree-snapshot ws "out/"))
        (result (aitools ws '("archive" "extract" "broken.gz" "--to" "out"))))
    (expect (aitools-exit-code result) :to-be 1)
    (expect (aitools-envelope result) :to-match-envelope "status" "error" "command" "archive extract")
    (expect (jget (aitools-envelope result) "error" "code") :to-equal "input.syntax-error")
    (expect (tree-snapshot ws "out/") :to-equal before)))

;;; The output limit

(defun archive-failure-source (size fill)
  (make-array size :element-type '(unsigned-byte 8) :initial-element fill))

(defun archive-failure-make-gzip (workspace name octets)
  "Write OCTETS to NAME and gzip it into bomb.gz with the reference gzip."
  (put workspace name octets)
  (oracle workspace '("gzip")
          (format nil "gzip -c ~A > bomb.gz"
                  (aitools.protocol.domain:shell-quote name))
          nil))

(defun archive-failure-extract (workspace limit)
  (aitools workspace (list "archive" "extract" "bomb.gz" "--to" "out"
                           "--max-bytes" (princ-to-string limit))))

;; The two accept/reject boundaries of the gzip output limit, enumerated.
(define-row-case (37 "archive extract accepts a gzip member exactly at --max-bytes" :foreign ("gzip")) (ws)
  (let ((content (archive-failure-source 4096 97)))
    (archive-failure-make-gzip ws "at-limit.bin" content)
    (let ((result (archive-failure-extract ws 4096)))
      (expect (aitools-exit-code result) :to-be 0)
      (expect (aitools-envelope result) :to-match-envelope "status" "ok" "command" "archive extract")
      (expect (file-octets ws "out/at-limit.bin") :to-equalp content))))

(define-row-case (37 "archive extract rejects a gzip member one byte over --max-bytes without writing" :foreign ("gzip")) (ws)
  (archive-failure-make-gzip ws "over-limit.bin" (archive-failure-source 4097 97))
  (put ws "out/keep.txt" "unchanged")
  (let ((before (tree-snapshot ws "out/"))
        (result (archive-failure-extract ws 4096)))
    (expect (aitools-exit-code result) :to-be 1)
    (expect (aitools-envelope result) :to-match-envelope "status" "error" "command" "archive extract")
    (expect (jget (aitools-envelope result) "error" "code") :to-equal "refusal.too-large")
    (expect (tree-snapshot ws "out/") :to-equalp before)))

(describe "aitools e2e row 37 extraction limit"
  (cl-weave:around-each (next)
    ;; Each trial runs two processes: gzip to build the archive and one
    ;; aitools extraction; the acceptance branch also asks gzip -dc once.
    (let ((cl-weave:*property-test-count* 6))
      (funcall next)))

  ;; Generated: whether the member's length exceeds the chosen --max-bytes selects the refusal.too-large branch or the success branch, and the varied limit moves the boundary across the size range.
  (define-row-property (37 "archive extract enforces the gzip output limit without partial writes" :foreign ("gzip")) (ws)
      ((name (cl-weave:gen-string :min-length 1 :max-length 6 :alphabet "abcxyz09"))
       (content (cl-weave:gen-vector (cl-weave:gen-integer :min 0 :max 255)
                                     :min-length 1 :max-length 4096))
       (limit (cl-weave:gen-integer :min 1 :max 4096))
       (existing-name (cl-weave:gen-string :min-length 1 :max-length 6 :alphabet "abcxyz09"))
       (existing-content (cl-weave:gen-string :min-length 0 :max-length 12
                                              :alphabet (format nil "abcXYZ 09é日~C" #\Tab))))
    (let ((source (format nil "~A.bin" name)))
      (archive-failure-make-gzip ws source content)
      (put ws (format nil "out/~A" existing-name) existing-content :mode #o644)
      (let ((before (tree-snapshot ws "out/"))
            (result (archive-failure-extract ws limit)))
        (if (> (length content) limit)
            (progn
              (expect (aitools-exit-code result) :to-be 1)
              (expect (aitools-envelope result) :to-match-envelope "status" "error" "command" "archive extract")
              (expect (jget (aitools-envelope result) "error" "code") :to-equal "refusal.too-large")
              (expect (tree-snapshot ws "out/") :to-equalp before))
            (let ((expected (oracle ws '("gzip") "gzip -dc bomb.gz" nil :octets t)))
              (expect (aitools-exit-code result) :to-be 0)
              (expect (aitools-envelope result) :to-match-envelope "status" "ok" "command" "archive extract")
              (expect (tree-snapshot ws "out/")
                      :to-equalp
                      (sort (list (list existing-name :file #o644 (octets existing-content))
                                  (list source :file #o644 expected))
                            #'string< :key #'first))))))))
