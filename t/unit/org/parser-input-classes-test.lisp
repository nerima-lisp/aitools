(in-package #:aitools.org.test)

(describe "org parser input classes"
  (cl-weave:it "round-trips or refuses every input class"
    (flet ((written (text)
             (let ((document (parse-org-octets (aitools.test.support:string-bytes text) :source-name "a.org")))
               (aitools.org.infrastructure::write-org-octets
                (aitools.org.domain:org-document-engine-value document))))
           (refused-p (timestamp)
             (not (null (nth-value 1 (aitools.org.infrastructure::validate-planning-timestamp
                                      "scheduled" timestamp))))))
      (aitools.test.support:call-with-reached-classes
       '(:empty :boundary :multibyte :crlf :error :truncated)
       (lambda (reach)
         (dolist (text (list "" "* A" (format nil "* 日本~%") (format nil "* A~C~%b~C~%" #\Return #\Return)))
           (expect (written text) :to-equalp (aitools.test.support:string-bytes text))
           (funcall reach (aitools.test.support:text-classes text)))
         (expect (mapcar #'refused-p '("<2026-02-28>" "<2026-02-29>")) :to-equal '(nil t))
         (funcall reach (list :boundary))
         (expect (refused-p "tomorrow") :to-be t)
         (funcall reach (list :error))
         (expect (refused-p "<2026-10-") :to-be t)
         (funcall reach (list :truncated)))))))
