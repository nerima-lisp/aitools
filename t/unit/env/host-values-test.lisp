(in-package #:aitools.env.test)

(describe "aitools.env.domain host values"
  (cl-weave:it-property "recognizes generated token names at word boundaries"
    ((prefix (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "abcdefghijklmnopqrstuvwxyz"))
     (suffix (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "abcdefghijklmnopqrstuvwxyz")))
  (expect (secret-environment-name-p (format nil "~A_TOKEN_~A" prefix suffix)) :to-be t))
  (it "recognizes every secret key in every ASCII case and leaves nonsecret names unclassified"
    (dolist (key (list "PASSWORD" "PASSWD" "SECRET" "TOKEN" "API_KEY" "APIKEY"
                       "ACCESS_KEY" "ACCESS_TOKEN" "AUTH_TOKEN" "CLIENT_SECRET"
                       "SECRET_KEY" "PRIVATE_KEY"))
      (loop for mask below (expt 2 (count-if (function alpha-char-p) key))
            for mixed = (let ((index 0))
                          (map (quote string)
                               (lambda (char)
                                 (if (alpha-char-p char)
                                     (prog1 (if (logbitp index mask)
                                                (char-downcase char) (char-upcase char))
                                       (incf index))
                                     char))
                               key))
            do (expect (secret-environment-name-p (format nil "X_~A_Y" mixed)) :to-be t)))
    (dolist (name (list "GITHUB_TOKEN" "AWS_SECRET_ACCESS_KEY" "DB_PASSWORD" "api_key" "OPENAI_API_KEY"))
      (expect (secret-environment-name-p name) :to-be t))
    (dolist (name (list "HOME" "TOKENIZER_PATH" "PATH"))
      (expect (secret-environment-name-p name) :to-be nil)))

  (cl-weave:it-property "splits generated PATH entries in order and removes duplicates and empties"
    ((left (cl-weave:gen-string :min-length 0 :max-length 12 :alphabet "abc09"))
     (right (cl-weave:gen-string :min-length 0 :max-length 12 :alphabet "xyz09")))
  (let ((a (concatenate (quote string) "/a" left))
        (b (concatenate (quote string) "/b" right "/")))
    (expect (split-search-path (format nil "~A::~A:~A" a b a))
            :to-equal (list a b))))

  (cl-weave:it-property "joins generated directory and command names with one separator"
    ((directory (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789"))
     (name (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789")))
  (let ((base (concatenate (quote string) "/" directory)))
    (expect (join-directory base name)
            :to-equal (concatenate (quote string) base "/" name))
    (expect (join-directory (concatenate (quote string) base "/") name)
            :to-equal (concatenate (quote string) base "/" name))))

  (cl-weave:it-property "returns the first generated nonblank line without surrounding whitespace"
    ((head (cl-weave:gen-string :min-length 1 :max-length 1 :alphabet "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789"))
     (line (cl-weave:gen-string :min-length 0 :max-length 39 :alphabet "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789. "))
     (suffix (cl-weave:gen-string :min-length 0 :max-length 20 :alphabet "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789")))
  (let* ((content (concatenate (quote string) head line))
         (expected (string-right-trim " " content)))
    (expect (first-output-line (format nil "~%  ~A  ~%~A~%" content suffix))
            :to-equal expected)))
  (it "returns NIL for empty or whitespace-only output"
    (dolist (text (list "" " " (format nil "~%~C~%" #\Tab)))
      (expect (first-output-line text) :to-be nil)))
  (it "distinguishes dot components from dots inside zone names"
    (dolist (name (list "./x" "../x" "x/." "x/.."))
      (expect (valid-zone-name-p name) :to-be nil)
      (expect (zone-name-from-tz-variable name) :to-be nil))
    (dolist (name (list ".a/x" "a./x" "a..b/x"))
      (expect (valid-zone-name-p name) :to-be-truthy)
      (expect (zone-name-from-tz-variable name) :to-equal name)))
  (it "accepts two-component zone names through 128 characters and rejects 129"
    (dolist (length (list 127 128 129))
      (let ((name (format nil "~A/x" (make-string (- length 2) :initial-element #\A))))
        (expect (not (null (valid-zone-name-p name))) :to-be (<= length 128))
        (expect (zone-name-from-tz-variable name) :to-equal (and (<= length 128) name))
        (expect (zone-name-from-localtime-link (format nil "/etc/zoneinfo/~A" name))
                :to-equal (and (<= length 128) name)))))

  (cl-weave:it-property "validates generated relative zone paths and rejects escaping components"
    ((region (cl-weave:gen-string :min-length 1 :max-length 126 :alphabet "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789_+-."))
     (city (cl-weave:gen-string :min-length 1 :max-length 126 :alphabet "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789_+-.")))
  (let* ((name (format nil "~A/~A" region city))
         (valid (and (<= (length name) 128)
                     (not (member region (list "." "..") :test (function equal)))
                     (not (member city (list "." "..") :test (function equal))))))
    (expect (not (null (valid-zone-name-p name))) :to-be valid)
    (expect (valid-zone-name-p (format nil "/~A" name)) :to-be-falsy)
    (expect (valid-zone-name-p (format nil "../~A" name)) :to-be-falsy)
    (expect (valid-zone-name-p (format nil "~A//~A" region city)) :to-be-falsy)))

  (cl-weave:it-property "extracts generated zone names from TZ and localtime links"
    ((region (cl-weave:gen-string :min-length 1 :max-length 126 :alphabet "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789_+-."))
     (city (cl-weave:gen-string :min-length 1 :max-length 126 :alphabet "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789_+-.")))
  (let* ((name (format nil "~A/~A" region city))
         (valid (and (<= (length name) 128)
                     (not (member region (list "." "..") :test (function equal)))
                     (not (member city (list "." "..") :test (function equal)))))
         (expected (and valid name)))
    (expect (zone-name-from-tz-variable (format nil ":~A" name)) :to-equal expected)
    (expect (zone-name-from-localtime-link (format nil "/etc/zoneinfo/~A" name))
            :to-equal expected)
    (expect (zone-name-from-localtime-link (format nil "/etc/zoneinfo/../~A" name))
            :to-be nil))))
