(in-package #:aitools.integration.md-write-test)
(describe "Markdown replacement edge routes"
  (cl-weave:around-each (next)
    (let ((cl-weave:*property-test-count* 20))
      (funcall next)))

  (cl-weave:it-property "reports a generated stdin failure message as an I/O error"
      ((name (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "abcdefgh123"))
       (message (cl-weave:gen-string :min-length 0 :max-length 20 :alphabet "abc 123é漢")))
    (let* ((result (%md-flow-result #'aitools.md.application:md-replace/k
                    (%md-write-boundaries ""
                     (lambda (limit) (declare (ignore limit)) (list :failure message)))
                    name 1 :expect-hash "test" :stdin t))
           (fields (aitools.protocol.application:command-result-fields result)))
      (expect (getf fields :code) :to-equal "environment.io")
      (expect (getf fields :message) :to-equal message)))

  (cl-weave:it-property "classifies each kind of write target under a generated name"
      ((name (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "abcdefgh123")))
    (aitools.test.support:with-workspace (root state :chdir t)
      (declare (ignore state))
      (let* ((boundaries (%md-write-boundaries ""))
             (view (aitools.store.application:disk-view
                    (funcall (cl-boundary-kit:boundary-context-require boundaries :md-open-store) root)))
             (missing (concatenate 'string "missing-" name))
             (folder (concatenate 'string "folder-" name))
             (file (concatenate 'string "file-" name))
             (code-for (lambda (path)
                         (nth 2 (multiple-value-list
                                 (aitools.md.application::%md-prepare-write boundaries
                                  (aitools.edit.application::make-write-context :view view :paths (list path))
                                  1 #()))))))
        (expect (funcall code-for missing) :to-equal "input.not-found")
        (sb-posix:mkdir (format nil "~A/~A" root folder) #o755)
        (expect (funcall code-for folder) :to-equal "refusal.not-a-file")
        (aitools.test.support:write-text (format nil "~A/~A" root file) (format nil "# A~%body~%"))
        (cl-weave:with-mocked-functions
            (((symbol-function (find-symbol "VIEW-READ-FILE" "AITOOLS.STORE.APPLICATION"))
              (lambda (&rest arguments) (declare (ignore arguments))
                (error (make-condition (find-class (find-symbol "STORE-BYTE-LIMIT-ERROR" "AITOOLS.STORE.APPLICATION"))
                                       :operation "read" :path file)))))
          (expect (funcall code-for file) :to-equal "refusal.too-large")))))

  (it "rejects each missing write capability and a missing path"
    (labels ((ready-boundaries (&key workspace-host open-store)
               (%make-md-test-boundaries :workspace-host workspace-host :open-store open-store
                :read-stdin-octets (lambda (limit) (declare (ignore limit)) (list :octets #()))
                :parse-markdown #'aitools.md.infrastructure:parse-md-source)))
      (dolist (boundaries (list (ready-boundaries :open-store #'aitools.store.infrastructure:make-posix-store)
                                (ready-boundaries :workspace-host (aitools.workspace.infrastructure:make-host-workspace-boundaries))))
        (expect (getf (aitools.protocol.application:command-result-fields
                       (%md-flow-result #'aitools.md.application:md-replace/k boundaries "notes.md" 1 :expect-hash "test" :stdin t)) :code)
                :to-equal "internal.unexpected"))
      (expect (getf (aitools.protocol.application:command-result-fields
                     (%md-flow-result #'aitools.md.application:md-replace/k (%md-write-boundaries "") nil 1 :expect-hash "test" :stdin t)) :code)
              :to-equal "argument.invalid"))))

(defun %md-read-replacement-outcome (boundaries)
  (let ((outcome nil))
    (aitools.md.application::%md-read-replacement/k boundaries "md replace"
     :on-replacement (lambda (octets) (setf outcome (list :replacement octets)))
     :on-error (lambda (code message &key diagnostics repairs)
                 (declare (ignore repairs))
                 (setf outcome (list :error code message diagnostics))))
    outcome))

(defun %md-octets (&rest bytes)
  (make-array (length bytes) :element-type '(unsigned-byte 8) :initial-contents bytes))

(describe "Markdown replacement in-process coverage"
  (cl-weave:around-each (next)
    (let ((cl-weave:*property-test-count* 20))
      (funcall next)))

  (cl-weave:it-property "returns generated valid replacement octets unchanged"
      ((body (cl-weave:gen-string :min-length 0 :max-length 30 :alphabet "abc09 é漢")))
    (let ((bytes (sb-ext:string-to-octets body :external-format :utf-8)))
      (expect (%md-read-replacement-outcome
               (%make-md-test-boundaries
                :read-stdin-octets (lambda (limit) (declare (ignore limit)) (list :octets bytes))
                :parse-markdown #'aitools.md.infrastructure:parse-md-source))
              :to-equalp (list :replacement bytes))))

  (it "rejects each invalid single-byte UTF-8 sequence"
    (loop for byte from 128 to 255
          for outcome = (%md-read-replacement-outcome
                         (%make-md-test-boundaries
                          :read-stdin-octets (lambda (limit) (declare (ignore limit))
                                               (list :octets (%md-octets byte)))
                          :parse-markdown #'aitools.md.infrastructure:parse-md-source))
          do (expect (second outcome) :to-equal "input.not-utf8")
             (expect (length (fourth outcome)) :to-be 1)))

  (it "classifies missing capabilities and oversized stdin"
    (flet ((reader (result) (lambda (limit) (declare (ignore limit)) result)))
      (let ((valid (sb-ext:string-to-octets (format nil "# A~%new~%") :external-format :utf-8))
            (parser #'aitools.md.infrastructure:parse-md-source))
        (dolist (boundaries (list (%make-md-test-boundaries :parse-markdown parser)
                                  (%make-md-test-boundaries :read-stdin-octets (reader (list :octets valid)))))
          (expect (second (%md-read-replacement-outcome boundaries)) :to-equal "internal.unexpected"))
        (expect (second (%md-read-replacement-outcome
                         (%make-md-test-boundaries :read-stdin-octets (reader '(:too-large))
                                                   :parse-markdown parser)))
                :to-equal "refusal.too-large"))))

  (cl-weave:it-property "propagates generated parser errors and their optional offsets"
      ((body (cl-weave:gen-string :min-length 0 :max-length 20 :alphabet "abc09 é漢"))
       (message (cl-weave:gen-string :min-length 0 :max-length 20 :alphabet "error 123"))
       (code-suffix (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "abc123"))
       (offset-number (cl-weave:gen-integer :min 0 :max 20))
       (offset-kind (cl-weave:gen-integer :min 0 :max 2)))
    (let* ((bytes (sb-ext:string-to-octets body :external-format :utf-8))
           (code (concatenate 'string "input." code-suffix))
           (offset (and (/= offset-kind 0) offset-number))
           (observed nil)
           (outcome (%md-read-replacement-outcome
                     (%make-md-test-boundaries
                      :read-stdin-octets (lambda (limit) (declare (ignore limit)) (list :octets bytes))
                      :parse-markdown (lambda (source octets)
                                        (setf observed (list source octets))
                                        (values nil code message offset))))))
      (expect observed :to-equalp (list body bytes))
      (expect (subseq outcome 0 3) :to-equal (list :error code message))
      (expect (fourth outcome) :to-equalp
              (and offset (list (aitools.md.application::json-object "offset" offset "message" message))))))

  (cl-weave:it-property "preserves generated target bytes for no-op, dry-run and rejected writes"
      ((body (cl-weave:gen-string :min-length 0 :max-length 20 :alphabet "abc09 é漢"))
       (new-body (cl-weave:gen-string :min-length 0 :max-length 20 :alphabet "xyz18 é漢")))
    (aitools.test.support:with-workspace (root state :chdir t)
      (declare (ignore state))
      (labels ((code (result) (getf (aitools.protocol.application:command-result-fields result) :code)))
        (let* ((source (format nil "# A~%~A~%" body))
               (replacement (format nil "# A revised~%~A~%" new-body))
               (bytes (sb-ext:string-to-octets source :external-format :utf-8))
               (hash (aitools.kernel.domain:content-hash bytes))
               (path (concatenate 'string root "/notes.md")))
          (aitools.test.support:write-bytes path bytes)
          (let ((result (%md-flow-result #'aitools.md.application:md-replace/k (%md-write-boundaries source) "notes.md" 1
                                         :root root :expect-hash hash :stdin t)))
            (expect (aitools.protocol.application:command-result-kind result) :to-be :ok)
            (expect (aitools.test.support:read-bytes path) :to-equalp bytes))
          (let ((result (%md-flow-result #'aitools.md.application:md-replace/k (%md-write-boundaries replacement) "notes.md" 1
                                         :root root :expect-hash hash :stdin t :dry-run t)))
            (expect (aitools.protocol.application:command-result-kind result) :to-be :ok)
            (expect (%field (aitools.protocol.application:command-result-fields result) "dry_run") :to-be t)
            (expect (aitools.test.support:read-bytes path) :to-equalp bytes))
          (expect (code (%md-flow-result #'aitools.md.application:md-replace/k (%md-write-boundaries replacement) "notes.md" 1
                                         :root root :expect-hash "stale" :stdin t))
                  :to-equal "refusal.target-changed")
          (expect (aitools.test.support:read-bytes path) :to-equalp bytes)
          (expect (code (%md-flow-result #'aitools.md.application:md-replace/k
                         (%md-write-boundaries "" (lambda (limit) (declare (ignore limit)) (list :octets (%md-octets 255))))
                         "notes.md" 1 :root root :expect-hash hash :stdin t))
                  :to-equal "input.not-utf8")
          (let* ((encoded (sb-ext:string-to-octets replacement :external-format :utf-16le))
                 (utf16 (make-array (+ 2 (length encoded)) :element-type '(unsigned-byte 8))))
            (setf (aref utf16 0) 255 (aref utf16 1) 254)
            (replace utf16 encoded :start1 2)
            (expect (code (%md-flow-result #'aitools.md.application:md-replace/k
                           (%md-write-boundaries "" (lambda (limit) (declare (ignore limit)) (list :octets utf16)))
                           "notes.md" 1 :root root :expect-hash hash :stdin t))
                    :to-equal "input.not-utf8")
            (expect (aitools.test.support:read-bytes path) :to-equalp bytes)
            (aitools.test.support:write-bytes path utf16)
            (expect (code (%md-flow-result #'aitools.md.application:md-replace/k (%md-write-boundaries replacement) "notes.md" 1
                                           :root root :expect-hash (aitools.kernel.domain:content-hash utf16) :stdin t))
                    :to-equal "input.not-utf8")
            (expect (aitools.test.support:read-bytes path) :to-equalp utf16)
            (aitools.test.support:write-bytes path bytes))
          (expect (code (%md-flow-result #'aitools.md.application:md-replace/k (%md-write-boundaries replacement) "notes.md" 2
                                         :root root :expect-hash hash :stdin t))
                  :to-equal "selection.no-match")
          (expect (aitools.test.support:read-bytes path) :to-equalp bytes)))))

  (cl-weave:it-property "maps prepare-write failures and returns a plan for generated content"
      ((heading (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "abcdef123"))
       (body (cl-weave:gen-string :min-length 0 :max-length 20 :alphabet "xyz18 é漢")))
    (aitools.test.support:with-workspace (root state :chdir t)
      (declare (ignore state))
      (let* ((boundaries (%md-write-boundaries ""))
             (view (aitools.store.application:disk-view
                    (funcall (cl-boundary-kit:boundary-context-require boundaries :md-open-store) root)))
             (replacement (sb-ext:string-to-octets (format nil "# ~A~%new~%" heading) :external-format :utf-8))
             (path (concatenate 'string root "/notes.md"))
             (source (format nil "# ~A~%~A~%" heading body)))
        (labels ((prepare (boundaries section)
                   (multiple-value-list
                    (aitools.md.application::%md-prepare-write boundaries
                     (aitools.edit.application::make-write-context :view view :paths (list "notes.md"))
                     section replacement)))
                 (code (outcome) (nth 2 outcome)))
          (aitools.test.support:write-text path source)
          (cl-weave:with-mocked-functions
              (((symbol-function (find-symbol "VIEW-READ-FILE" "AITOOLS.STORE.APPLICATION"))
                (lambda (&rest arguments) (declare (ignore arguments)) nil)))
            (expect (code (prepare boundaries 1)) :to-equal "input.not-found"))
          (cl-weave:with-mocked-functions
              (((symbol-function (find-symbol "VIEW-READ-FILE" "AITOOLS.STORE.APPLICATION"))
                (lambda (&rest arguments) (declare (ignore arguments))
                  (error 'aitools.store.application:store-io-error :operation "read" :path "notes.md"))))
            (expect (code (prepare boundaries 1)) :to-equal "environment.io"))
          (aitools.test.support:write-bytes path (%md-octets 255))
          (let ((outcome (prepare boundaries 1)))
            (expect (code outcome) :to-equal "input.not-utf8")
            (expect (length (fifth outcome)) :to-be 1))
          (aitools.test.support:write-text path source)
          (expect (code (prepare boundaries 2)) :to-equal "selection.no-match")
          (let ((outcome (prepare boundaries 1)))
            (expect (code outcome) :to-be nil)
            (expect (length (first outcome)) :to-be 1)
            (expect (cdr (assoc "section" (second outcome) :test #'string=)) :to-be 1)
            (expect (cdr (assoc "heading" (second outcome) :test #'string=)) :to-equal heading))
          (let* ((syntax-boundaries (%make-md-test-boundaries :parse-markdown
                                     (lambda (source octets) (declare (ignore source octets))
                                       (values nil "input.syntax-error" "invalid markdown" 3))))
                 (outcome (prepare syntax-boundaries 1)))
            (expect (code outcome) :to-equal "input.syntax-error")
            (expect (length (fifth outcome)) :to-be 1))))))

  (it "bounds descriptor stdin at every limit from 0 to 32 and rejects one byte more"
    (aitools.test.support:with-workspace (root state :chdir t)
      (declare (ignore state))
      (let ((path (concatenate 'string root "/stdin")))
        (loop for limit from 0 to 32
              do (let* ((bytes (make-array limit :element-type '(unsigned-byte 8)))
                        (over (make-array (1+ limit) :element-type '(unsigned-byte 8))))
                   (loop for i below limit do (setf (aref bytes i) (mod (+ i 1) 256)))
                   (replace over bytes)
                   (setf (aref over limit) 255)
                   (aitools.test.support:write-bytes path bytes)
                   (with-open-file (stream (sb-ext:parse-native-namestring path) :element-type '(unsigned-byte 8))
                     (expect (aitools.md.infrastructure::%read-bounded stream limit) :to-equalp (list :octets bytes)))
                   (aitools.test.support:with-stdin-from (path)
                     (expect (aitools.md.infrastructure::read-stdin-octets limit) :to-equalp (list :octets bytes)))
                   (aitools.test.support:write-bytes path over)
                   (with-open-file (stream (sb-ext:parse-native-namestring path) :element-type '(unsigned-byte 8))
                     (expect (aitools.md.infrastructure::%read-bounded stream limit) :to-equal '(:too-large)))
                   (aitools.test.support:with-stdin-from (path)
                     (expect (aitools.md.infrastructure::read-stdin-octets limit) :to-equal '(:too-large))))))))

  (it "reports a descriptor read failure"
    (aitools.test.support:with-workspace (root state :chdir t)
      (declare (ignore state))
      (aitools.test.support:with-stdin-from (root)
        (expect (first (aitools.md.infrastructure::read-stdin-octets 1)) :to-be :failure)))))
