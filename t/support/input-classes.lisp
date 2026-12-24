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

(defmacro it-property-reaching (name (reach &rest classes) bindings &body body)
  "IT-PROPERTY, failing unless the generated trials recorded every one of
CLASSES through (REACH list). Same spec name, generators and seed.
NAME may be (NAME :TRIALS N); the count binds inside the test body because an
AROUND-EACH binding does not reach it."
  (destructuring-bind (name &key trials) (if (consp name) name (list name))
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
                                       '(it-property ,name ,bindings))))))))))
