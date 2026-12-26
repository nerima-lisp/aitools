(in-package #:aitools.protocol.test)

;;; An escape such as `\n` or `ESC[32m` ends in an ASCII letter or digit, but a
;;; secret right after it is not part of a word. *BOUNDARY-SECRETS* holds the
;;; made-up secrets.

(defparameter *spelled-escapes*
  '("\\n" "\\t" "\\r" "\\r\\n" "\\\\n" "\\\"" "\\/" "\\u000a" "\\u000A" "\\u0020" "\\u9375"
    "\\x0a" "\\012" "\\U0001f600"))

(defparameter *terminal-sequences*
  (append (loop for tail in '("[32m" "[0m" "[m" "[1;32m" "[38;5;10m" "[38:2::1:2:3m" "[K" "[2K")
                collect (format nil "~C~A" #\Escape tail))
          (list (format nil "~C[31m~:*~C[K" #\Escape))
          (loop for escape in '("\\u001b" "\\u001B" "\\x1b" "\\033" "\\u{001B}")
                append (loop for tail in '("[32m" "[m" "[1;32m")
                             collect (concatenate 'string escape tail)))
          (list "\\e[32m")))

(defun %expect-masked-after (before)
  "Expect each secret right after BEFORE to be masked, and nothing else."
  (loop for (head secret) in *boundary-secrets*
        for kept = (concatenate 'string before head)
        do (expect (multiple-value-list
                    (redact-secrets (concatenate 'string kept secret " end")))
                   :to-equal (list (concatenate 'string kept "[REDACTED_SECRET] end") 1))))

(defun %expect-unmasked (text)
  (expect (multiple-value-list (redact-secrets text)) :to-equal (list text 0)))

(defun %token-spans (text)
  (aitools.protocol.domain::%collect-token-spans (coerce text 'simple-string) nil))

(defun %token-spans-without-escapes (text)
  "The spans of TEXT when no escape counts as a boundary."
  (cl-weave:with-mocked-functions
      (((symbol-function 'aitools.protocol.domain::%escape-before-p) (constantly nil)))
    (%token-spans text)))

(defun %spans-cover-p (outer inner)
  (every (lambda (span)
           (some (lambda (candidate)
                   (<= (car candidate) (car span) (cdr span) (cdr candidate)))
                 outer))
         inner))

(defun %escapes-only-add-spans-p (text collector)
  "True when COLLECTOR, as the token scan, still finds with escapes all it finds without."
  (cl-weave:with-mocked-functions
      (((symbol-function 'aitools.protocol.domain::%collect-token-spans) collector))
    (%spans-cover-p (aitools.protocol.domain::%merge-spans (%token-spans text))
                    (aitools.protocol.domain::%merge-spans (%token-spans-without-escapes text)))))

(defun %second-pass-changes-nothing-p (text marker-p)
  "True when masking the masked TEXT again finds nothing, with MARKER-P as the marker test."
  (cl-weave:with-mocked-functions
      (((symbol-function 'aitools.protocol.domain::%marker-at-p) marker-p))
    (let ((masked (redact-secrets text)))
      (equal (multiple-value-list (redact-secrets masked)) (list masked 0)))))

(describe "aitools.protocol.domain secrets right after an escape"
  (it "masks every supported secret shape at the remaining escape boundaries"
    (dolist (escape (list "%0A" "%0a" "\\b" "\\f" "\\e[m" (format nil "~C(B" #\Escape)))
      (%expect-masked-after (concatenate 'string "line x" escape))))
  (it "requires complete spellings and does not mistake a literal parenthesis for ESC"
    (dolist (prefix '("x%0B" "x%0" "x0A" "x\\e" "x(B" "x\\a[m"))
      (%expect-unmasked (concatenate 'string prefix (second (first *boundary-secrets*))))))
  (it "distinguishes a literal token from a character class after a regex boundary"
    (dolist (tail '(" end" ""))
      (let ((text (concatenate 'string "\\b" "sk-" (make-string 30 :initial-element #\a) tail)))
        (expect (redact-secrets text)
                :to-equal (concatenate 'string "\\b[REDACTED_SECRET]" tail)))))
  (it "masks a secret after a spelled control character"
    (dolist (escape *spelled-escapes*)
      (%expect-masked-after (concatenate 'string "line x" escape))))
  (it "masks a secret after a terminal control sequence, real or spelled"
    (dolist (sequence *terminal-sequences*)
      (%expect-masked-after (concatenate 'string "line x" sequence))))
  (it "masks a secret after a sequence at the start of the text whose ESC is gone"
    (dolist (sequence '("[32m" "[m" "[K"))
      (%expect-masked-after sequence)))
  (it "takes a key name after an escape for a whole word"
    (expect (secret-key-name-p "\\bpassword") :to-be-truthy)
    (expect (secret-key-name-p "\\npassword") :to-be-truthy)
    (expect (secret-key-name-p "npassword") :to-be-falsy))
  (it "keeps a git SHA and a UUID after an escape in Japanese text"
    (dolist (escape (append *spelled-escapes* *terminal-sequences*))
      (%expect-unmasked
       (format nil "コミット~A4b825dc642cb6eb9a060e54bf8d69288fbee4904は空の木です" escape))
      (%expect-unmasked
       (format nil "識別子は~A550e8400-e29b-41d4-a716-446655440000です" escape))))
  (it-each (("desk-lamp") ("C:\\task-1") ("C:\\new\\desk-lamp") ("\\ask-me") ("[ask-me]")
            ("see [msk-prod] now") ("\\bsk-proj-[A-Z]+") ("\\n\\s*token\\s*=") ("\\btoken=\\S+"))
      "leaves the ordinary text ~A alone" (text)
    (%expect-unmasked text))
  (it-each (("\\u00a") ("\\x") ("\\xzz") ("\\12") ("[32") ("u000a") ("x[m") ("xm") ("0m"))
      "does not take the incomplete form ~A for an escape" (form)
    (%expect-unmasked (concatenate 'string form "sk-lamp"))
    (%expect-unmasked (concatenate 'string "line " form "sk-lamp")))
  (it "leaves a token inside a word alone"
    (let ((token (second (first *boundary-secrets*))))
      (%expect-unmasked (concatenate 'string "x" token))
      (%expect-unmasked (concatenate 'string "xm" token))))
  (aitools.test.support:with-reached-classes ((reach :masked-after-escape))
    (cl-weave:it-property
        "masks all that is masked without escapes, and a second pass changes nothing"
        ((pieces (cl-weave:gen-vector
                  (cl-weave:gen-member
                   (append (list " " "x" "m" "[" "\\" "鍵" "4b825dc642cb6eb9a060e54bf8d69288fbee4904")
                           *spelled-escapes* *terminal-sequences*
                           (loop repeat 4
                                 append (loop for (head secret) in *boundary-secrets*
                                              collect (concatenate 'string head secret)))))
                  :min-length 1 :max-length 10)))
      (let* ((text (format nil "~{~A~}" (coerce pieces 'list)))
             (before (aitools.protocol.domain::%merge-spans (%token-spans-without-escapes text)))
             (after (aitools.protocol.domain::%merge-spans (%token-spans text)))
             (masked (redact-secrets text)))
        (unless (equal before after) (reach '(:masked-after-escape)))
        (expect (list text (%spans-cover-p after before)) :to-equal (list text t))
        (%expect-unmasked masked))))
  (it "masks all that is masked without escapes, and a second pass changes nothing broken escape scan replaces the ordinary one"
    (let* ((token (second (first *boundary-secrets*)))
           (text (format nil "line ~A \\n~A end" token token))
           (collect #'aitools.protocol.domain::%collect-token-spans)
           (broken (lambda (text spans)
                     (let ((found (funcall collect text spans)))
                       (or (remove-if-not
                            (lambda (span)
                              (and (plusp (car span))
                                   (aitools.protocol.domain::%escape-before-p text (car span))))
                            found)
                           found)))))
      (expect (%escapes-only-add-spans-p text collect) :to-be t)
      (expect (%escapes-only-add-spans-p text broken) :to-be-falsy)))
  (it "masks all that is masked without escapes, and a second pass changes nothing broken marker is a second secret"
    (let ((text "line x\\npassword=CANARYPAYLOAD123456 end")
          (broken (constantly nil)))
      (expect (%second-pass-changes-nothing-p text #'aitools.protocol.domain::%marker-at-p)
              :to-be t)
      (expect (%second-pass-changes-nothing-p text broken) :to-be-falsy))))
