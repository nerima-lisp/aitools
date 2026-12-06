(in-package #:aitools.e2e.test)

;;;; Correspondence table row 33: JSON modification and formatting.

;;; Generated JSON documents and values

(defun json-write-key-generator ()
  (cl-weave:gen-string :min-length 1 :max-length 6 :alphabet "abcxyz09"))

(defun json-write-scalar-generator (&key (null-p t))
  (apply #'cl-weave:gen-one-of
         (append
          (list (cl-weave:gen-integer :min -1000 :max 1000)
                ;; Tabs, newlines, quotes and backslashes make the document
                ;; and the value exercise JSON string escapes, as the old
                ;; fixture's "hi\n" did.
                (cl-weave:gen-string
                 :min-length 0 :max-length 10
                 :alphabet (format nil "abcXYZ 09é日~C~C~C~C~C"
                                   #\Tab #\Newline #\Return #\" #\\))
                (cl-weave:gen-map
                 (lambda (flag) (if flag t json-kit:+json-false+))
                 (cl-weave:gen-boolean)))
          (when null-p
            (list (cl-weave:gen-member (list json-kit:+json-null+)))))))

(defun json-write-object (members)
  "MEMBERS ((KEY VALUE) ...) as an ordered JSON object, first repeated key kept."
  (let ((seen '()) (kept '()))
    (dolist (member members)
      (let ((key (first member)))
        (unless (member key seen :test #'string=)
          (push key seen)
          (push (cons key (second member)) kept))))
    (json-kit:make-json-object (nreverse kept))))

(defun json-write-object-generator (value-generator &key (min-length 0))
  (cl-weave:gen-map #'json-write-object
                    (cl-weave:gen-list
                     (cl-weave:gen-tuple (json-write-key-generator) value-generator)
                     :min-length min-length :max-length 3)))

(defun json-write-value-generator (depth)
  "A JSON value whose containers nest DEPTH levels: arrays and objects mix at
every level, so an object may hold an array and an array an object."
  (if (zerop depth)
      (json-write-scalar-generator)
      (let ((value (json-write-value-generator (1- depth))))
        (cl-weave:gen-one-of
         (json-write-scalar-generator)
         (cl-weave:gen-map (lambda (items) (coerce items 'vector))
                           (cl-weave:gen-list value :min-length 0 :max-length 3))
         (json-write-object-generator value)))))

(defun json-write-patch-value-generator (depth)
  "A merge-patch value with no null anywhere: RFC 7386 reads an object member
whose value is null as a deletion, while jq's `*` would write null, so the jq
filter below is the merge patch only for null-free patches."
  (if (zerop depth)
      (json-write-scalar-generator :null-p nil)
      (let ((value (json-write-patch-value-generator (1- depth))))
        (cl-weave:gen-one-of
         (json-write-scalar-generator :null-p nil)
         (cl-weave:gen-map (lambda (items) (coerce items 'vector))
                           (cl-weave:gen-list value :min-length 0 :max-length 3))
         (json-write-object-generator value)))))

;;; Paths into a generated document

(defun json-write-paths (value &optional (depth 0))
  "Every existing member path under VALUE down to DEPTH 2, as component
lists: strings for object keys, integers for array indexes."
  (when (< depth 2)
    (cond
      ((json-kit:json-object-p value)
       (loop for (key . child) in (json-kit:json-object-members value)
             append (cons (list key)
                          (mapcar (lambda (tail) (cons key tail))
                                  (json-write-paths child (1+ depth))))))
      ((and (vectorp value) (not (stringp value)))
       (loop for index below (length value)
             append (cons (list index)
                          (mapcar (lambda (tail) (cons index tail))
                                  (json-write-paths (aref value index) (1+ depth))))))
      (t nil))))

(defun json-write-pointer (components)
  (format nil "~{/~A~}" (mapcar (lambda (component)
                                  (if (integerp component)
                                      (princ-to-string component)
                                      component))
                                components)))

(defun json-write-components-text (components)
  (json-kit:stringify (coerce components 'vector)))

(defun json-write-parse (text) (json-kit:parse text))

(defun json-write-write-documents (workspace value final-newline)
  "Write VALUE as both a.json (edited by aitools) and o.json (the jq input)."
  (let ((text (concatenate 'string (json-kit:stringify value)
                           (if final-newline (string #\Newline) ""))))
    (put workspace "a.json" text)
    (put workspace "o.json" text)))

(defun json-write-expect-same (workspace expected-text)
  (expect (json= (json-write-parse (file-text workspace "a.json"))
                 (json-write-parse expected-text))
          :to-be t))

(defun json-write-quote (text)
  (aitools.protocol.domain:shell-quote text))

(describe "aitools e2e row 33 modifications"
  (cl-weave:around-each (next)
    ;; Each trial runs two processes: jq for the expected document and one
    ;; aitools write. The generated documents are small.
    (let ((cl-weave:*property-test-count* 6))
      (funcall next)))

  ;; Generated: an object-valued patch member recurses while a scalar or array
  ;; replaces it; the fixed case below pins an update on a colliding key.
  (define-row-case (33 "jq '. * {…}' merges a colliding key" :foreign ("jq")) (ws)
    (let* ((document (json-write-object (list (list "a" 1) (list "c" (vector 2 3)))))
           (patch (json-write-object (list (list "a" 4) (list "b" 5)))))
      (json-write-write-documents ws document t)
      (let* ((patch-text (json-kit:stringify patch))
             (expected (oracle ws '("jq")
                               (format nil "jq -c '. * $patch' --argjson patch ~A o.json"
                                       (json-write-quote patch-text))
                               nil)))
        (run-ok ws '("doc" "merge" "a.json" "--stdin") :stdin patch-text)
        (json-write-expect-same ws expected))))
  (define-row-property (33 "jq '. * {…}' is doc merge" :foreign ("jq")) (ws)
      ((document (json-write-object-generator (json-write-value-generator 2)))
       (patch (json-write-object-generator (json-write-patch-value-generator 1)))
       (final-newline (cl-weave:gen-boolean)))
    (json-write-write-documents ws document final-newline)
    (let* ((patch-text (json-kit:stringify patch))
           (expected (oracle ws '("jq")
                             (format nil "jq -c '. * $patch' --argjson patch ~A o.json"
                                     (json-write-quote patch-text))
                             nil)))
      (run-ok ws '("doc" "merge" "a.json" "--stdin") :stdin patch-text)
      (json-write-expect-same ws expected)))

  ;; Generated: a picked path ending in an object key or an array index selects the object or array branch of json-model-add, at one or two levels.
  (define-row-property (33 "jq '.a = 1' is doc set" :foreign ("jq")) (ws)
      ((document (json-write-object-generator (json-write-value-generator 2)
                                              :min-length 1))
       (path-index (cl-weave:gen-integer :min 0 :max 7))
       (value (json-write-value-generator 2))
       (final-newline (cl-weave:gen-boolean)))
    (json-write-write-documents ws document final-newline)
    (let* ((paths (json-write-paths document))
           (components (nth (mod path-index (length paths)) paths))
           (value-text (json-kit:stringify value))
           (expected (oracle ws '("jq")
                             (format nil "jq -c 'setpath($path; $value)' --argjson path ~A --argjson value ~A o.json"
                                     (json-write-quote (json-write-components-text components))
                                     (json-write-quote value-text))
                             nil)))
      ;; `--` keeps a value that starts with a minus sign a positional.
      (run-ok ws (list "doc" "set" "--" "a.json"
                       (json-write-pointer components) value-text))
      (json-write-expect-same ws expected)))

  ;; The append boundary: an empty array adds element 0 and a non-empty one
  ;; adds at its length; both go through the index the oracle computes.
  (define-row-case (33 "jq '.a += [4]' is doc set /a/-" :foreign ("jq")) (ws)
    (dolist (elements '(() (1 2 3)))
      (let ((document (json-write-object (list (list "a" (coerce elements 'vector))))))
        (json-write-write-documents ws document t)
        (let ((expected (oracle ws '("jq") "jq -c '.a += [4]' o.json" nil)))
          (run-ok ws '("doc" "set" "--" "a.json" "/a/-" "4"))
          (json-write-expect-same ws expected)))))

  ;; Generated: a path ending in an object key or an array index selects the object-remove or array-remove branch of json-model-remove.
  (define-row-property (33 "jq 'del(.b)' is doc delete" :foreign ("jq")) (ws)
      ((document (json-write-object-generator (json-write-value-generator 2)
                                              :min-length 1))
       (path-index (cl-weave:gen-integer :min 0 :max 7))
       (final-newline (cl-weave:gen-boolean)))
    (json-write-write-documents ws document final-newline)
    (let* ((paths (json-write-paths document))
           (components (nth (mod path-index (length paths)) paths))
           (expected (oracle ws '("jq")
                             (format nil "jq -c 'delpaths([$path])' --argjson path ~A o.json"
                                     (json-write-quote
                                      (json-write-components-text components)))
                             nil)))
      (run-ok ws (list "doc" "delete" "a.json"
                       (json-write-pointer components)))
      (json-write-expect-same ws expected))))

;;; The fixed case: jq's pretty-print bytes, not just the document. `doc fmt`
;;; must reproduce jq's own layout for this one document byte for byte; the
;;; expected bytes are the constant below, cross-checked against the jq on
;;; PATH by ORACLE. Keep it an example: the assertion is about jq's byte
;;; layout (a fact of the installed jq), not about a generated value.
(define-row-case (33 "jq . is doc fmt, byte for byte" :foreign ("jq")) (ws)
  (let ((compact (format nil "{\"b\":1,\"a\":{\"c\":[1,2],\"s\":\"x\"}}~%")))
    (put ws "a.json" compact)
    (put ws "o.json" compact)
    (let ((expected (oracle ws '("jq") "jq . o.json"
                            (format nil "{~%  \"b\": 1,~%  \"a\": {~%    \"c\": [~%      1,~%      2~%    ],~%    \"s\": \"x\"~%  }~%}~%"))))
      (run-ok ws '("doc" "fmt" "a.json"))
      (expect (file-text ws "a.json") :to-equal expected))))
