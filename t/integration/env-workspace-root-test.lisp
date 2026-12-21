(in-package #:aitools.env.test)
(progn
  (defun host-workspace-ancestors-p (component depth root-fn)
    (call-with-scratch-directory
     (lambda (base)
       (let* ((outer (concatenate 'string base "repo/"))
              (inner (concatenate 'string outer component "/"))
              (nested (with-output-to-string (out) (write-string inner out)
                        (dotimes (index depth) (format out "d~D/" index)))))
         (ensure-directories-exist nested)
         (ensure-directories-exist (concatenate 'string outer ".git/"))
         (and (equal (funcall root-fn nested outer) outer)
              (progn
                (with-open-file (out (concatenate 'string inner ".git") :direction :output)
                  (write-line "gitdir: elsewhere" out))
                (equal (funcall root-fn nested outer) inner)))))))
  (defun check-host-workspace-ancestors (component depth)
    (expect (host-workspace-ancestors-p component depth
              (lambda (nested outer) (declare (ignore outer)) (call-in-directory nested #'host-workspace-root)))
            :to-be-truthy)))

(describe "aitools.env production workspace root without --root"
  (describe "nearest workspace root"
    (progn
    (cl-weave:it-property "finds generated ancestor names with directory and file markers"
        ((component (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "abcxyz")))
      (expect (host-workspace-ancestors-p component 3
                (lambda (nested outer) (declare (ignore outer)) (call-in-directory nested #'host-workspace-root)))
              :to-be-truthy))
    (it "finds generated ancestor names with directory and file markers broken chooses outer marker"
      (let ((broken (host-workspace-ancestors-p "nested" 1
                      (lambda (nested outer) (declare (ignore nested)) (call-in-directory outer #'host-workspace-root)))))
        (expect broken :to-be-falsy))))
    (it "covers every ancestor depth from zero through six"
      (loop for depth from 0 to 6
            do (check-host-workspace-ancestors "a" depth))))

  (progn
    (flet ((root-without-marker-p (component alter)
             (call-with-scratch-directory
              (lambda (base)
                (let ((nested (format nil "~A~A/plain/dir/" base component)))
                  (ensure-directories-exist nested)
                  (when (git-ancestor-p nested)
                    (cl-weave:skip "every temporary directory is inside a git checkout"))
                  (equal (funcall alter (call-in-directory nested #'host-workspace-root)) nested))))))
      (cl-weave:it-property "uses the generated working directory when no ancestor holds .git"
          ((component (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "abcxyz")))
        (expect (root-without-marker-p component #'identity) :to-be-truthy))
      (it "uses the generated working directory when no ancestor holds .git broken returns parent"
        (let ((broken (root-without-marker-p "a"
                        (lambda (actual)
                          (uiop:native-namestring
                           (uiop:pathname-parent-directory-pathname (uiop:ensure-directory-pathname actual)))))))
          (expect broken :to-be-falsy))))))
