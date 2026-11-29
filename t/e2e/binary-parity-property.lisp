(in-package #:aitools.e2e.test)

;; The only normalized path is produced from the clock and /dev/urandom by
;; store/application/write-planning.lisp:3-6 and store/infrastructure/posix-io.lisp:75-79.
(defparameter *binary-parity-write-paths* '(("op_id")))

(defun binary-parity-dispatch (root arguments)
  (multiple-value-bind (app registry) (aitools/cli:build-app)
    (let* ((out (make-string-output-stream))
           (err (make-string-output-stream))
           (code (aitools/cli:dispatch app registry
                                       (list* "aitools" "--root" root arguments)
                                       :stdout out :stderr err)))
      (make-process-result :exit-code code
                           :stdout (octets (get-output-stream-string out))
                           :stderr (octets (get-output-stream-string err))))))

(defun binary-parity-process (root state arguments)
  (run-process (native (aitools-binary)) (list* "--root" root arguments)
               :directory (pathname (concatenate (quote string) root "/"))
               :environment (environment-with (list (cons "XDG_STATE_HOME" state)))))

(defun binary-parity-normalize-write (bytes)
  (let ((envelope (json-kit:parse (utf8 bytes))))
    (dolist (path *binary-parity-write-paths*)
      (let ((key (first path)))
        (multiple-value-bind (value present) (gethash key envelope)
          (unless (and present (stringp value) (plusp (length value)))
            (error "Expected nonempty write field ~A" key))
          (setf (gethash key envelope) "<generated>"))))
    envelope))

(defun binary-parity-compare (binary local &key write)
  (expect (result-exit-code binary) :to-be (result-exit-code local))
  (expect (result-stderr binary) :to-equalp (result-stderr local))
  (if write
      (expect (json= (binary-parity-normalize-write (result-stdout binary))
                     (binary-parity-normalize-write (result-stdout local))) :to-be t)
      (expect (result-stdout binary) :to-equalp (result-stdout local))))

(describe "delivered binary and in-process parity"
  (cl-weave:it-property "matches raw bytes for generated file contents and read limits"
      ((content (cl-weave:gen-string :min-length 0 :max-length 80
                                     :alphabet "abcXYZ 09é日本"))
       (limit (cl-weave:gen-integer :min 1 :max 10)))
    (aitools.test.support:call-with-workspace (lambda (root state)
       (let ((path (merge-pathnames "sample.txt" (pathname (concatenate 'string root "/"))))
             (arguments (list "read" "sample.txt" "--max-lines" (write-to-string limit))))
         (write-octets path (octets content))
         (binary-parity-compare (binary-parity-process root state arguments)
                                (binary-parity-dispatch root arguments)))) :chdir t))
  (cl-weave:it-property "matches raw error bytes for generated missing paths"
      ((name (cl-weave:gen-string :min-length 1 :max-length 20 :alphabet "abcXYZ09")))
    (aitools.test.support:call-with-workspace (lambda (root state)
       (let ((arguments (list "read" (concatenate 'string name ".txt"))))
         (binary-parity-compare (binary-parity-process root state arguments)
                                (binary-parity-dispatch root arguments)))) :chdir t))
  (cl-weave:it-property "matches generated write envelopes outside the generated operation ID"
      ((content (cl-weave:gen-string :min-length 1 :max-length 80
                                     :alphabet "abcXYZ 09é日本")))
    (aitools.test.support:call-with-workspace (lambda (root state)
       (let* ((path (merge-pathnames "sample.txt" (pathname (concatenate 'string root "/"))))
              (arguments (list "write" "sample.txt" "--content" content))
              (binary (binary-parity-process root state arguments)))
         (expect (result-exit-code binary) :to-be 0)
         (progn
           (delete-file path)
           (uiop:delete-directory-tree (uiop:ensure-directory-pathname state) :validate t)
           (ensure-directories-exist (uiop:ensure-directory-pathname state)))
         (let ((local (binary-parity-dispatch root arguments)))
           (expect (result-exit-code local) :to-be 0)
           (binary-parity-compare binary local :write t)))) :chdir t)))
