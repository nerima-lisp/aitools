(in-package #:aitools.e2e.test)

;; The only normalized field is the generated write op_id, produced from the
;; clock and /dev/urandom by store/application/write-planning.lisp:3-6 and
;; store/infrastructure/posix-io.lisp:75-79.
(defparameter +binary-parity-write-field+ "op_id")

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
  (let* ((envelope (json-kit:parse (utf8 bytes)))
         (id (gethash +binary-parity-write-field+ envelope))
         (normalized (copy-seq bytes)))
    (unless (aitools.store.domain:valid-op-id-p id)
      (error "Expected a valid write operation ID, got ~S" id))
    (multiple-value-bind (key-start start end before after)
        (%trace-byte-parity-field-span bytes +binary-parity-write-field+)
      (declare (ignore key-start before after))
      (unless (equalp (subseq bytes start end) (octets (format nil "~S" id)))
        (error "Expected an unescaped operation ID"))
      (fill normalized 48 :start (1+ start) :end (1- end)))
    normalized))

(defun binary-parity-compare (binary local &key write)
  (expect (result-exit-code binary) :to-be (result-exit-code local))
  (expect (result-stderr binary) :to-equalp (result-stderr local))
  (expect (if write (binary-parity-normalize-write (result-stdout binary))
              (result-stdout binary))
          :to-equalp
          (if write (binary-parity-normalize-write (result-stdout local))
              (result-stdout local))))

(describe "delivered binary and in-process parity"
  (cl-weave:it-property "matches raw bytes for generated file contents and read limits"
      ((content (cl-weave:gen-string :min-length 0 :max-length 32
                                     :alphabet (format nil "abcXYZ 09é日本~%")))
       (limit (cl-weave:gen-integer :min 1 :max 10))
       (start (cl-weave:gen-integer :min 1 :max 4)))
    (aitools.test.support:call-with-workspace
     (lambda (root state)
       (let* ((path (merge-pathnames "sample.txt" (pathname (concatenate (quote string) root "/"))))
              (arguments (list "read" "sample.txt" "--range" (format nil "~D:" start)
                               "--max-lines" (write-to-string limit)))
              (text (with-output-to-string (stream)
                      (dotimes (index (+ start limit 2))
                        (format stream "~A~D~%" content index)))))
         (write-octets path (octets text))
         (let* ((binary (binary-parity-process root state arguments))
                (envelope (json-kit:parse (utf8 (result-stdout binary)))))
           (expect (result-exit-code binary) :to-be 3)
           (expect (length (gethash "lines" envelope)) :to-be limit)
           (expect (gethash "start_line" envelope) :to-be start)
           (expect (gethash "truncated" envelope) :to-be t)
           (expect (gethash "next_commands" envelope) :to-be-truthy)
           (let ((next (first (jlist (gethash "next_commands" envelope)))))
             (expect (search (format nil "--range ~D:" (+ start limit)) next) :to-be-truthy))
           (binary-parity-compare binary (binary-parity-dispatch root arguments)))))
     :chdir t))
  (cl-weave:it-property "matches raw error bytes for generated missing paths"
      ((name (cl-weave:gen-string :min-length 1 :max-length 20 :alphabet "abcXYZ09"))
       (siblings (cl-weave:gen-integer :min 0 :max 5)))
    (aitools.test.support:call-with-workspace
     (lambda (root state)
       (let ((arguments (list "read" (concatenate (quote string) name ".txt"))))
         (dotimes (index siblings)
           (write-octets (merge-pathnames (format nil "~A~D.txt" name index)
                                          (pathname (concatenate (quote string) root "/")))
                         (octets name)))
         (let* ((binary (binary-parity-process root state arguments))
                (envelope (json-kit:parse (utf8 (result-stderr binary)))))
           (expect (result-exit-code binary) :to-be 1)
           (expect (gethash "code" (gethash "error" envelope)) :to-equal "input.not-found")
           (when (plusp siblings)
             (expect (length (gethash "candidates" (gethash "error" envelope))) :to-be siblings))
           (binary-parity-compare binary (binary-parity-dispatch root arguments)))))
     :chdir t))
  (cl-weave:it-property "matches generated write bytes outside the generated operation ID"
      ((content (cl-weave:gen-string :min-length 1 :max-length 80
                                     :alphabet "abcXYZ 09é日本")))
    (aitools.test.support:call-with-workspace
     (lambda (root state)
       (let* ((path (merge-pathnames "sample.txt" (pathname (concatenate (quote string) root "/"))))
              (arguments (list "write" "sample.txt" "--content" content))
              (binary (binary-parity-process root state arguments)))
         (expect (result-exit-code binary) :to-be 0)
         (let ((stdout (result-stdout binary)))
           (expect (aref stdout (1- (length stdout))) :to-be 10))
         (delete-file path)
         (uiop:delete-directory-tree (uiop:ensure-directory-pathname state) :validate t)
         (ensure-directories-exist (uiop:ensure-directory-pathname state))
         (let ((local (binary-parity-dispatch root arguments)))
           (expect (result-exit-code local) :to-be 0)
           (binary-parity-compare binary local :write t))))
     :chdir t)))
