(in-package #:aitools.env.test)

(defun expected-localtime-zone (link)
  (let* ((suffix (subseq link (+ (search "zoneinfo/" link :from-end t) 9)))
         (parts (uiop:split-string suffix :separator "/")))
    (and (<= 1 (length suffix) 128)
         (every (lambda (part) (not (member part (list "" "." "..") :test (function equal)))) parts)
         suffix)))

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

  (flet ((search-path-p (a b splitter)
           (equal (funcall splitter (format nil "~A::~A:~A" a b a)) (list a b))))
    (cl-weave:it-property "splits generated PATH entries in order and removes duplicates and empties"
        ((left (cl-weave:gen-string :min-length 0 :max-length 12 :alphabet "abc09"))
         (right (cl-weave:gen-string :min-length 0 :max-length 12 :alphabet "xyz09")))
      (expect (search-path-p (concatenate 'string "/a" left) (concatenate 'string "/b" right "/")
                             #'split-search-path) :to-be-truthy))
    (it "splits generated PATH entries in order and removes duplicates and empties broken retains duplicate and empty entries"
      (dolist (pair (list (list "/a" "/b") (list "/ab" "/xyz")))
        (let ((broken (search-path-p (first pair) (second pair)
                        (lambda (input)
                          (let ((actual (split-search-path input)))
                            (append actual (list "" (first actual))))))))
          (expect broken :to-be-falsy)))))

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
         (expected (and valid name))
         (link (format nil "/etc/zoneinfo/~A" name))
         (traversal-link (format nil "/etc/zoneinfo/../~A" name)))
    (expect (zone-name-from-tz-variable (format nil ":~A" name)) :to-equal expected)
    (expect (zone-name-from-localtime-link link) :to-equal (expected-localtime-zone link))
    (expect (zone-name-from-localtime-link traversal-link) :to-equal (expected-localtime-zone traversal-link))))

  (cl-weave:it-property "extracts one- and three-component zone names from macOS localtime links"
      ((first (cl-weave:gen-string :min-length 1 :max-length 126
                                   :alphabet "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789_+-."))
       (second (cl-weave:gen-string :min-length 1 :max-length 126
                                    :alphabet "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789_+-."))
       (third (cl-weave:gen-string :min-length 1 :max-length 126
                                   :alphabet "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789_+-.")))
    (let* ((components (list first second third))
           (name (format nil "~A/~A/~A" first second third))
           (valid-components (every (lambda (part) (not (member part (list "." "..") :test (function equal))))
                                    components))
           (valid-single (not (member first (list "." "..") :test (function equal))))
           (valid-three (and valid-components (<= (length name) 128)))
           (link (format nil "/var/db/timezone/zoneinfo/~A" name)))
      (expect (not (null (valid-zone-name-p first))) :to-be valid-single)
      (expect (zone-name-from-localtime-link (format nil "/var/db/timezone/zoneinfo/~A" first))
              :to-equal (and valid-single first))
      (expect (not (null (valid-zone-name-p name))) :to-be valid-three)
      (expect (zone-name-from-tz-variable (format nil ":~A" name)) :to-equal (and valid-three name))
      (expect (zone-name-from-localtime-link link) :to-equal (expected-localtime-zone link))))

  (it "uses the final zoneinfo marker in localtime links"
    (expect (zone-name-from-localtime-link "/etc/zoneinfo/zoneinfo/Asia/Tokyo")
            :to-equal "Asia/Tokyo")
    (expect (zone-name-from-localtime-link "/etc/zoneinfo/../zoneinfo/X")
            :to-equal "X")
    (expect (zone-name-from-localtime-link "/etc/zoneinfo/xzoneinfo/X")
            :to-equal "X"))

  (it "checks single- and three-component zone names at length and traversal boundaries"
    (dolist (name (list "UTC" "a" "a/b/c"))
      (expect (valid-zone-name-p name) :to-be-truthy)
      (expect (zone-name-from-localtime-link (format nil "/var/db/timezone/zoneinfo/~A" name))
              :to-equal name))
    (dolist (name (list "." ".." "a/../c" "a/./c" "a//c"))
      (expect (valid-zone-name-p name) :to-be nil)
      (expect (zone-name-from-localtime-link (format nil "/var/db/timezone/zoneinfo/~A" name))
              :to-be nil))
    (dolist (length (list 127 128 129))
      (let ((name (format nil "~A/b/c" (make-string (- length 4) :initial-element #\a))))
        (expect (not (null (valid-zone-name-p name))) :to-be (<= length 128))
        (expect (zone-name-from-localtime-link (format nil "/var/db/timezone/zoneinfo/~A" name))
                :to-equal (and (<= length 128) name))))))
