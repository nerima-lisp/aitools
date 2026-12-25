(in-package #:aitools.edit.test)

(describe "edit --old input classes"
  (it "edits or refuses every input class"
    (flet ((edit (text old new)
             (apply-old-edit (doc text) old new
                             :on-edited (lambda (document strategy line)
                                          (declare (ignore line))
                                          (list strategy (doc-string document)))
                             :on-ambiguous (lambda (matches) (list :ambiguous (length matches)))
                             :on-no-match (constantly '(:no-match)))))
      (aitools.test.support:call-with-reached-classes
       '(:empty :boundary :multibyte :crlf :error :truncated)
       (lambda (reach)
         (loop for (text old new expected)
                 in (list (list "" "a" "b" '(:no-match))
                          (list "a" "a" "b" '(:exact "b"))
                          (list (format nil "  日本~%") "日本 " "語" (list :whitespace (format nil "  語~%")))
                          (list (format nil "a~C~%b~C~%" #\Return #\Return) (format nil "a~%b") (format nil "A~%B")
                                (list :exact (format nil "A~C~%B~C~%" #\Return #\Return)))
                          (list (format nil "x~%x~%") "x" "y" '(:ambiguous 2)))
               do (let ((actual (edit text old new)))
                    (expect actual :to-equal expected)
                    (funcall reach (append (when (= (length text) (length old)) (list :boundary))
                                           (when (eq (first actual) :ambiguous) (list :error))
                                           (aitools.test.support:text-classes text)))))
         (let* ((pairs (loop for line from 1 to 9
                             collect (cons line (make-string 401 :initial-element #\a))))
                (candidates (aitools.edit.application::lines-candidates pairs (map 'simple-vector #'cdr pairs))))
           (expect (length candidates) :to-be 8)
           (expect (length (aitools.test.support:json-alist-value (first candidates) "text")) :to-be 400)
           (funcall reach (list :truncated))))))))

(describe "aitools.edit.domain --old matching"
  (flet ((edit (text old new)
           (apply-old-edit (doc text) old new
                           :on-edited (lambda (document strategy line) (list (doc-string document) strategy line))
                           :on-ambiguous (lambda (matches) (list :ambiguous (mapcar #'car matches)))
                           :on-no-match (lambda (candidates) (list :no-match (mapcar #'car candidates)))))
         (reindent-case-p (width ending blank word editor)
           (let* ((indent (make-string width :initial-element #\Space))
                  (prefix (if blank ending ""))
                  (text (format nil "prefix~A~A~Aold~A~Atail~A" ending prefix indent word ending ending))
                  (expected (format nil "prefix~A~A~Anew~A~Atail~A" ending prefix indent word ending ending))
                  (old (format nil (if blank "~%old~A " "old~A ") word))
                  (new (format nil (if blank "~%new~A" "new~A") word))
                  (result (funcall editor text old new)))
             (and (equal (first result) expected) (eq (second result) :whitespace))))
         (candidates-case-p (count width character builder)
           (let* ((pairs (loop for line from 1 to count
                               collect (cons line (make-string width :initial-element character))))
                  (candidates (funcall builder pairs (map 'simple-vector #'cdr pairs))))
             (and (= (length candidates) (min count 8))
                  (every (lambda (candidate)
                           (= (length (aitools.test.support:json-alist-value candidate "text")) (min width 400)))
                         candidates)))))
    (aitools.test.support:with-reached-classes ((reach :empty :boundary :multibyte :crlf :error))
      (cl-weave:it-property
          "edit old reindent preserves leading blank and line ending"
          ((width (cl-weave:gen-integer :min 1 :max 4))
           (ending (cl-weave:gen-member (list (string #\Newline) (format nil "~C~%" #\Return))))
           (blank (cl-weave:gen-member (list nil t)))
           (word (cl-weave:gen-member (list "" "日本"))))
        (when (member width '(1 4)) (reach '(:boundary)))
        (reach (aitools.test.support:text-classes (concatenate 'string word ending)))
        (expect (reindent-case-p width ending blank word #'edit) :to-be-truthy)
        (expect (first (edit "" (format nil "old~A" word) "new")) :to-be :no-match)
        (reach '(:empty :error))))
    (it "edit old reindent preserves leading blank and line ending broken indent is detected"
      (let ((broken (reindent-case-p 2 (string #\Newline) nil ""
                                     (lambda (text old new)
                                       (let ((result (edit text old new)))
                                         (cons (remove #\Space (first result)) (rest result)))))))
        (expect broken :to-be-falsy)))
    (aitools.test.support:with-reached-classes ((reach :empty :boundary :multibyte :truncated))
      (cl-weave:it-property
          "edit old candidates stay within the count and length limits"
          ((count (cl-weave:gen-member (list 0 1 8 9)))
           (width (cl-weave:gen-member (list 0 399 400 401)))
           (character (cl-weave:gen-member (list #\a #\日))))
        (expect (candidates-case-p count width character #'aitools.edit.application::lines-candidates) :to-be-truthy)
        (when (or (= count 0) (= width 0)) (reach '(:empty)))
        (when (or (= count 8) (= width 400)) (reach '(:boundary)))
        (when (and (plusp count) (plusp width) (> (char-code character) 127)) (reach '(:multibyte)))
        (when (or (> count 8) (and (plusp count) (> width 400))) (reach '(:truncated)))))
    (it "edit old candidates stay within the count and length limits broken unbounded list is detected"
      (let ((broken (candidates-case-p
                     9 401 #\a
                     (lambda (pairs lines)
                       (loop for pair in pairs
                             append (aitools.edit.application::lines-candidates (list pair) lines))))))
        (expect broken :to-be-falsy)))))

(describe "aitools.edit.domain replacement templates"
  (flet ((expand (template &rest groups)
           (expand-template (parse-replacement-template template)
                            (lambda (designator)
                              (if (integerp designator)
                                  (nth designator groups)
                                  (getf groups (intern (string-upcase designator) :keyword)))))))
    (flet ((template-cases-p (value expander)
             (every (lambda (case) (equal (funcall expander (first case) value) (second case)))
                    (list (list "$1" value) (list "${1:upper}" (string-upcase value))
                          (list "${1:lower}" (string-downcase value))
                          (list "[$$:$1]" (format nil "[$:~A]" value))))))
      (aitools.test.support:with-reached-classes ((reach :empty :boundary :multibyte :crlf :error))
        (cl-weave:it-property
            "edit template group and filter expansion"
            ((seed (cl-weave:gen-integer :min 0 :max 100))
             (stem (cl-weave:gen-member (list "" "Ab" "日本" (format nil "a~C~%b" #\Return))))
             (digits (cl-weave:gen-member (list "7" "0007" "12345"))))
          (let ((value (if (string= stem "") "" (format nil "~A~D" stem seed))))
            (reach (aitools.test.support:text-classes value))
            (expect (template-cases-p value (lambda (template value) (expand template "whole" value)))
                    :to-be-truthy)
            (expect (expand "${1:pad4}" "whole" digits)
                    :to-equal (if (< (length digits) 4) "0007" digits))
            (when (= 4 (length digits)) (reach '(:boundary)))
            (expect (refusal-code (lambda () (expand "${1:inc}" "whole" (concatenate 'string "v" value))))
                    :to-equal "argument.invalid")
            (reach '(:error)))))
      (it "edit template group and filter expansion broken uppercase is detected"
        (let ((broken (template-cases-p "Ab3"
                                        (lambda (template value)
                                          (expand (if (equal template "${1:upper}") "${1:lower}" template)
                                                  "whole" value)))))
          (expect broken :to-be-falsy))))))

(describe "aitools.edit.application pipeline helpers"
  (flet ((surrounding-lines-p (ending replacement at-end operation)
           (let ((before (format nil "first~Aold~Alast~A" ending ending ending))
                 (expected (if at-end
                               (format nil "first~Aold~A~A~A" ending ending replacement ending)
                               (format nil "first~A~A~Alast~A" ending replacement ending ending))))
             (equal (funcall operation before replacement) expected))))
    (aitools.test.support:with-reached-classes ((reach :empty :boundary :multibyte :crlf))
      (cl-weave:it-property
          "edit apply preserves surrounding lines and endings"
          ((number (cl-weave:gen-integer :min 0 :max 99))
           (stem (cl-weave:gen-member (list "" "new" "日本")))
           (ending (cl-weave:gen-member (list (string #\Newline) (format nil "~C~%" #\Return))))
           (at-end (cl-weave:gen-member (list nil t))))
        (let ((replacement (if (string= stem "") "" (format nil "~A~D" stem number))))
          (reach (aitools.test.support:text-classes replacement))
          (reach (aitools.test.support:text-classes ending))
          (when at-end (reach '(:boundary)))
          (expect (surrounding-lines-p ending replacement at-end
                                       (lambda (before replacement)
                                         (doc-string (document-replace-lines (doc before) (if at-end 2 1)
                                                                             (if at-end 3 2)
                                                                             (list replacement)))))
                  :to-be-truthy))))
    (it "edit apply preserves surrounding lines and endings broken suffix is detected"
      (let ((broken (surrounding-lines-p (string #\Newline) "new1" nil
                                         (lambda (before replacement)
                                           (doc-string (document-replace-lines (doc before) 1 3 (list replacement)))))))
        (expect broken :to-be-falsy)))))
