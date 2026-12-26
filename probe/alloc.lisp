(load (merge-pathnames "load.lisp" *load-truename*))
(in-package #:cl-user)
(defun measure-allocation (function)
  (funcall function)
  (loop repeat 5 minimize
    (let ((before (sb-ext:get-bytes-consed)))
      (funcall function)
      (- (sb-ext:get-bytes-consed) before))))
(handler-case
    (progn (load (uiop:getenv "PROBE_TEST_FILE"))
           (format t "~&EDIT_ALLOCATION_PASSED~%"))
  (error (c) (format t "~&EDIT_ALLOCATION_FAILED ~A~%" c)))
