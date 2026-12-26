(in-package #:aitools.protocol.test)

;;; Kana and kanji end a token. The helpers are those of
;;; redaction-separator-reading-test.lisp.

(defun %lost-positions (text scan)
  "The positions of TEXT masked when kana and kanji continue a token, but not under SCAN."
  (flet ((positions (scan)
           (cl-weave:with-mocked-functions
               (((symbol-function 'aitools.protocol.domain::%scan-token-run-end) scan))
             (loop for (start . end) in (%all-token-spans text)
                   append (loop for position from start below end collect position)))))
    (set-difference (positions (lambda (text start)
                                 (or (position-if-not
                                      (lambda (char) (or (alphanumericp char) (find char "_-./+=")))
                                      text :start start)
                                     (length text))))
                    (positions scan))))

(defun %after-non-ascii-p (text positions)
  "True when each of POSITIONS holds or follows the first non-ASCII character of TEXT."
  (let ((first (position-if (lambda (char) (> (char-code char) 127)) text)))
    (every (lambda (position) (and first (>= position first))) positions)))

(describe "aitools.protocol.domain tokens before non-ASCII text"
  (aitools.test.support:with-reached-classes ((reach :kept))
    (cl-weave:it-property
        "ending a token at a non-ASCII character unmasks nothing before the first one"
        ((pieces (cl-weave:gen-vector
                  (cl-weave:gen-member
                   (append (list " " "x" "-" "鍵" "の" "：" "é" "Bearer ")
                           (loop repeat 3 collect (second (first *boundary-secrets*)))))
                  :min-length 1 :max-length 8)))
      (let* ((text (format nil "~{~A~}" (coerce pieces 'list)))
             (lost (%lost-positions text (symbol-function 'aitools.protocol.domain::%scan-token-run-end))))
        (when lost (reach '(:kept)))
        (expect (list text (%after-non-ascii-p text lost)) :to-equal (list text t)))))
  (it "ending a token at a non-ASCII character unmasks nothing before the first one broken scan stops early"
    (let* ((text (%join (second (first *boundary-secrets*)) "鍵"))
           (scan (symbol-function (quote aitools.protocol.domain::%scan-token-run-end)))
           (broken (lambda (text start) (1- (funcall scan text start)))))
      (expect (%after-non-ascii-p text (%lost-positions text scan)) :to-be t)
      (expect (%after-non-ascii-p text (%lost-positions text broken)) :to-be-falsy))))
