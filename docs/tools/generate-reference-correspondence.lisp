(in-package #:cl-user)

(defun retired-document-section ()
  (with-output-to-string (out)
   (let ((*in-table-cell* t))
    (format out "| Retired command names | Current command |~%~A~%" (org-table-rule 2))
    (dolist (row aitools.data:*correspondence-table*)
      (let ((names
             (remove-if-not (function retired-document-command-name-p)
                            (getf row :foreign-names))))
        (when names
          (let ((display-names (format nil "~{~A~^, ~}" (mapcar (function org-code) names))))
            (dolist (repair (getf row :repairs))
              (format out
                      "| ~A | ~A |~%"
                      display-names
                      (org-code (getf repair :command)))))))))))

(defun correspondence-section ()
  (with-output-to-string (out)
   (let ((*in-table-cell* t))
    (format out
            "| Shell command | aitools command | What it does |~%~A~%" (org-table-rule 3))
    (dolist (row aitools.data:*correspondence-table*)
      (let ((names
             (remove-if (function retired-document-command-name-p)
                        (getf row :foreign-names))))
        (when names
          (let ((display-names (format nil "~{~A~^, ~}" (mapcar (function org-code) names))))
            (dolist (repair (getf row :repairs))
              (format out
                      "| ~A | ~A | ~A |~%"
                      display-names
                      (org-code (getf repair :command))
                      (cell (getf repair :detail)))))))))))

(defun retired-document-command-name-p (name)
  (let ((separator (position #\. name)))
    (and separator
         (member (subseq name 0 separator)
                 (list "json" "yaml" "toml")
                 :test
                 (function string=)))))
