(in-package #:aitools.edit.domain)

(defun %yaml-native-value (value)
  (case (aitools.edit.domain:json-value-kind value)
    (:object
     (yaml-kit:make-yaml-mapping
      (mapcar (lambda (member)
                (cons (car member)
                      (%yaml-native-value (cdr member))))
              (aitools.edit.domain:json-obj-members value))))
    (:array
     (map (quote simple-vector) (function %yaml-native-value) value))
    (:number (aitools.edit.domain:edit-json-number value))
    (:null yaml-kit:+yaml-null+)
    (:false yaml-kit:+yaml-false+)
    (otherwise value)))

(defun %toml-native-value (value)
  (case (aitools.edit.domain:json-value-kind value)
    (:object
     (let ((table (make-hash-table :test (function equal))))
       (dolist (member (aitools.edit.domain:json-obj-members value) table)
         (setf (gethash (car member) table)
               (%toml-native-value (cdr member))))))
    (:array
     (map (quote simple-vector) (function %toml-native-value) value))
    (:number (aitools.edit.domain:edit-json-number value))
    (:false cl-toml-kit:+toml-false+)
    (:null (error "validated TOML value contains null"))
    (otherwise value)))

(defun serialize-format-document (format value max-depth) (cond
   ((string= format "yaml")
    (yaml-kit:emit (%yaml-native-value value)))
   ((string= format "toml")
    (let ((cl-toml-kit:*toml-max-nesting-depth*
           max-depth))
      (cl-toml-kit:encode (%toml-native-value value))))
   (t (error "unsupported YAML/TOML format: ~S" format))))
