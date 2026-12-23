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
