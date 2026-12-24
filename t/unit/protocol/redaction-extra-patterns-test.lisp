(in-package #:aitools.protocol.test)

(defparameter *expected-extra-prefixes*
  '("ghs_" "ghu_" "ghr_" "AGE-SECRET-KEY-1" "glpat-" "glrt-" "npm_" "pypi-"
    "whsec_" "sk_live_" "rk_live_" "AIza" "hf_" "xapp-" "xoxe-"))

(defparameter *expected-extra-key-names*
  '("api-key" "access-key" "auth-token" "client-secret" "secret-key" "private-key"))

(defun canary-token (prefix)
  (concatenate 'string prefix "0Canary1Canary2Canary3"))

(defun extra-prefix-masked-p (prefix)
  (multiple-value-bind (text count) (redact-secrets (format nil "before ~A after" (canary-token prefix)))
    (and (= count 1) (string= text "before [REDACTED_SECRET] after"))))

(defun extra-key-masked-p (key)
  (every (lambda (control name)
           (multiple-value-bind (text count) (redact-secrets (format nil control name "canary-value"))
             (and (= count 1) (string= text (format nil control name "[REDACTED_SECRET]")))))
         '("~A: ~A" "~A=~A end" "{\"~A\": \"~A\"}")
         (list key (string-upcase key) key)))

(describe "aitools.protocol.domain extra secret patterns"
  (it "covers every shipped extra prefix and key name"
    (flet ((sorted (names) (sort (copy-list names) #'string<)))
      (expect (sorted aitools.data:*redaction-extra-prefixes*) :to-equal (sorted *expected-extra-prefixes*))
      (expect (sorted aitools.data:*redaction-extra-key-names*) :to-equal (sorted *expected-extra-key-names*))))
  (it "masks a token with each extra prefix"
    (expect (remove-if #'extra-prefix-masked-p *expected-extra-prefixes*) :to-equal '()))
  (it "masks the value of each hyphenated key name"
    (expect (remove-if #'extra-key-masked-p *expected-extra-key-names*) :to-equal '()))
  (it "masks a token with each extra prefix broken missing prefixes are detected"
    (let* ((aitools.data:*redaction-extra-prefixes* '())
           (broken (remove-if-not #'extra-prefix-masked-p *expected-extra-prefixes*)))
      (expect broken :to-equal '())))
  (it "masks the value of each hyphenated key name broken missing key names are detected"
    (let* ((aitools.data:*redaction-extra-key-names* '())
           (broken (every #'extra-key-masked-p *expected-extra-key-names*)))
      (expect broken :to-be-falsy)))
  (it "leaves a bare prefix and a prefix inside a word alone"
    (dolist (text '("run hf_ and npm_ here" "the myhf_name and xnpm_value identifiers"))
      (expect (multiple-value-list (redact-secrets text)) :to-equal (list text 0)))))

(describe "aitools.protocol.domain redaction and quoting input classes"
  (it "masks the secret and keeps the rest in every input class"
    (aitools.test.support:call-with-reached-classes '(:empty :boundary :multibyte :crlf :truncated)
      (lambda (reach)
        (let ((crlf (coerce '(#\Return #\Newline) 'string)))
          (loop for (class before secret after)
                  in (list (list nil "" "" "")
                           (list :boundary "" "hf_a" "")
                           (list nil "日本 " (canary-token "npm_") " 語")
                           (list nil (format nil "a~A" crlf) (canary-token "glrt-") (format nil "~Ab" crlf))
                           (list :truncated (format nil "note~%")
                                 (format nil "-----BEGIN PRIVATE KEY-----~%CANARYPAYLOAD123456") ""))
                for text = (concatenate 'string before secret after)
                do (multiple-value-bind (masked count) (redact-secrets text)
                     (expect count :to-be (if (string= secret "") 0 1))
                     (expect (search before masked) :to-be 0)
                     (expect (and (plusp (length secret)) (search secret masked)) :to-be nil)
                     (expect (search "CANARYPAYLOAD" masked) :to-be nil)
                     (expect (uiop:string-suffix-p masked after) :to-be-truthy)
                     (funcall reach (append (when class (list class)) (aitools.test.support:text-classes text)))))))))
  (it "quotes every input class as one shell word"
    (aitools.test.support:call-with-reached-classes '(:empty :multibyte :crlf)
      (lambda (reach)
        (dolist (text (list "" "日本 語" (format nil "a~C~%b" #\Return)))
          (expect (shell-quote text) :to-equal (format nil "'~A'" text))
          (funcall reach (aitools.test.support:text-classes text)))))))
