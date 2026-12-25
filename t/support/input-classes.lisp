(in-package #:aitools.test.support)

(defun text-classes (text)
  "The input classes TEXT itself shows: :EMPTY, :MULTIBYTE, and :CRLF."
  (append (when (zerop (length text)) (list :empty))
          (when (some (lambda (char) (> (char-code char) 127)) text) (list :multibyte))
          (when (search (coerce '(#\Return #\Newline) 'string) text) (list :crlf))))

(defun call-with-reached-classes (classes function)
  "Call FUNCTION with a recorder that takes a list of observed classes, then
signal an error unless each of CLASSES was recorded at least once."
  (let ((hits (make-hash-table)))
    (multiple-value-prog1
        (funcall function (lambda (observed)
                            (dolist (class observed) (incf (gethash class hits 0)))))
      (dolist (class classes)
        (unless (plusp (gethash class hits 0))
          (error "input class ~S was never reached" class))))))

(defmacro with-reached-classes (((reach &rest classes) &key trials) property)
  "Register PROPERTY, a literal CL-WEAVE:IT-PROPERTY form, so that it also fails
unless its generated trials recorded every one of CLASSES through (REACH list).
Same spec name, generators and seed. TRIALS binds inside the test body because
an AROUND-EACH binding does not reach it."
  (destructuring-bind (operator name bindings &body body) property
    (assert (eq operator 'cl-weave:it-property))
    (let ((record (gensym "RECORD"))
          (names (mapcar #'first bindings)))
      `(cl-weave:it ,name
         (call-with-reached-classes ',classes
           (lambda (,record)
             (flet ((,reach (observed) (funcall ,record observed)))
               (let ((cl-weave:*property-test-count* (or ,trials cl-weave:*property-test-count*)))
                 (cl-weave::run-property (list ,@(mapcar #'second bindings))
                                         (lambda ,names ,@body)
                                         ',names
                                         ',property)))))))))
