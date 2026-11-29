(in-package #:aitools.util.test)

(describe "aitools util presentation contract"
  (it-property "passes generated content and file paths into the input request"
      ((content (cl-weave:gen-string :min-length 0 :max-length 20
                                     :alphabet "abcdefghijklmnopqrstuvwxyz"))
       (path (cl-weave:gen-string :min-length 1 :max-length 20
                                  :alphabet "abcdefghijklmnopqrstuvwxyz")))
    (multiple-value-bind (app registry) (aitools/cli:build-app)
      (declare (ignore registry))
      (let* ((root (uiop:native-namestring (uiop:getcwd)))
             (make-request (function aitools.util.presentation::%input-request))
             (base (list "aitools" "--root" root "util" "encode" "base64"))
             (stdin-request (funcall make-request
                                     (cl-cli:parse-argv app (append base (list "--stdin")))))
             (content-request (funcall make-request
                                       (cl-cli:parse-argv app
                                         (append base (list "--content" content)))))
             (file-request (funcall make-request
                                    (cl-cli:parse-argv app
                                      (append base (list "--content-file" path))))))
        (expect (aitools.util.application::input-request-stdin stdin-request) :to-be t)
        (expect (aitools.util.application::input-request-stdin content-request) :to-be nil)
        (expect (aitools.util.application::input-request-stdin file-request) :to-be nil)
        (expect (aitools.util.application::input-request-content content-request)
                :to-equal content)
        (expect (aitools.util.application::input-request-content-file file-request)
                :to-equal path))))
  (it "raises when util schema data is missing"
    (let ((helper
            (find-symbol "%SCHEMA-DATA"
                         (find-package "AITOOLS.UTIL.PRESENTATION"))))
      (expect helper :to-be-truthy)
      (expect (handler-case
                  (progn
                    (funcall (symbol-function helper) "missing")
                    :returned)
                (error () :error))
              :to-be :error))))
