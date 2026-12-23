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
       '(:empty :boundary :multibyte :crlf :error)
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
                                           (aitools.test.support:text-classes text))))))))))
