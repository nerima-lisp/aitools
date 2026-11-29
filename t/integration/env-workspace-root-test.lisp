(in-package #:aitools.env.test)
(defun check-host-workspace-ancestors (component depth)
  (call-with-scratch-directory
   (lambda (base)
     (let* ((outer (concatenate 'string base "repo/"))
            (inner (concatenate 'string outer component "/"))
            (nested (with-output-to-string (out)
                      (write-string inner out)
                      (dotimes (index depth)
                        (format out "d~D/" index)))))
       (ensure-directories-exist nested)
       (ensure-directories-exist (concatenate 'string outer ".git/"))
       (expect (call-in-directory nested #'host-workspace-root) :to-equal outer)
       (with-open-file (out (concatenate 'string inner ".git") :direction :output)
         (write-line "gitdir: elsewhere" out))
       (expect (call-in-directory nested #'host-workspace-root) :to-equal inner)))))

(describe "aitools.env production workspace root without --root"
  (describe "nearest workspace root"
    (cl-weave:it-property "finds generated ancestor names with directory and file markers"
        ((component (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "abcxyz")))
      (check-host-workspace-ancestors component 3))
    (it "covers every ancestor depth from zero through six"
      (loop for depth from 0 to 6
            do (check-host-workspace-ancestors "a" depth))))

  (cl-weave:it-property "uses the generated working directory when no ancestor holds .git"
      ((component (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "abcxyz")))
    (call-with-scratch-directory
     (lambda (base)
       (let ((nested (format nil "~A~A/plain/dir/" base component)))
         (ensure-directories-exist nested)
         (when (git-ancestor-p nested)
           (cl-weave:skip "every temporary directory is inside a git checkout"))
         (expect (call-in-directory nested #'host-workspace-root) :to-equal nested))))))
