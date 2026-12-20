(in-package #:aitools.integration.md-write-test)
(describe "Markdown replacement edge routes"
  (cl-weave:it-property "reports a generated stdin failure message as an I/O error"
      ((message (cl-weave:gen-string :min-length 0 :max-length 20 :alphabet "abc 123é漢")))
    (let* ((result (%md-flow-result #'aitools.md.application:md-replace/k
                    (%md-write-boundaries ""
                     (lambda (limit) (declare (ignore limit)) (list :failure message)))
                    "notes.md" 1 :expect-hash "test" :stdin t))
           (fields (aitools.protocol.application:command-result-fields result)))
      (expect (getf fields :code) :to-equal "environment.io")
      (expect (getf fields :message) :to-equal message)))

  (it "rejects each missing write capability and a missing path"
    (labels ((ready-boundaries (&key workspace-host open-store)
               (%make-md-test-boundaries :workspace-host workspace-host :open-store open-store
                :read-stdin-octets (lambda (limit) (declare (ignore limit)) (list :octets #()))
                :parse-markdown #'aitools.md.domain:parse-md-source)))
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
  (cl-weave:it-property "returns generated valid replacement octets unchanged"
      ((body (cl-weave:gen-string :min-length 0 :max-length 30 :alphabet "abc09 é漢")))
    (let ((bytes (sb-ext:string-to-octets body :external-format :utf-8)))
      (expect (%md-read-replacement-outcome
               (%make-md-test-boundaries
                :read-stdin-octets (lambda (limit) (declare (ignore limit)) (list :octets bytes))
                :parse-markdown #'aitools.md.domain:parse-md-source))
              :to-equalp (list :replacement bytes))))

  (it "rejects each invalid single-byte UTF-8 sequence"
    (loop for byte from 128 to 255
          for outcome = (%md-read-replacement-outcome
                         (%make-md-test-boundaries
                          :read-stdin-octets (lambda (limit) (declare (ignore limit))
                                               (list :octets (%md-octets byte)))
                          :parse-markdown #'aitools.md.domain:parse-md-source))
          do (expect (second outcome) :to-equal "input.not-utf8")
             (expect (length (fourth outcome)) :to-be 1)))

  (it "classifies missing capabilities and oversized stdin"
    (flet ((reader (result) (lambda (limit) (declare (ignore limit)) result)))
      (let ((valid (sb-ext:string-to-octets (format nil "# A~%new~%") :external-format :utf-8))
            (parser #'aitools.md.domain:parse-md-source))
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

  (cl-weave:it-property "keeps generated target bytes for no-op and dry-run replacements"
      ((body (cl-weave:gen-string :min-length 0 :max-length 20 :alphabet "abc09 é漢"))
       (new-body (cl-weave:gen-string :min-length 0 :max-length 20 :alphabet "xyz18 é漢")))
    (aitools.test.support:with-workspace (root state :chdir t)
      (declare (ignore state))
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
          (expect (aitools.test.support:read-bytes path) :to-equalp bytes)))))

  (cl-weave:it-property "leaves generated target bytes untouched when a write is rejected"
      ((body (cl-weave:gen-string :min-length 0 :max-length 20 :alphabet "abc09 é漢"))
       (new-body (cl-weave:gen-string :min-length 0 :max-length 20 :alphabet "xyz18 é漢")))
    (aitools.test.support:with-workspace (root state :chdir t)
      (declare (ignore state))
      (labels ((replace-code (replacement-boundaries section hash)
                 (getf (aitools.protocol.application:command-result-fields
                        (%md-flow-result #'aitools.md.application:md-replace/k replacement-boundaries
                                         "notes.md" section :root root :expect-hash hash :stdin t))
                       :code))
               (octets-boundaries (octets)
                 (%md-write-boundaries "" (lambda (limit) (declare (ignore limit)) (list :octets octets)))))
        (let* ((replacement (format nil "# A revised~%~A~%" new-body))
               (bytes (sb-ext:string-to-octets (format nil "# A~%~A~%" body) :external-format :utf-8))
               (hash (aitools.kernel.domain:content-hash bytes))
               (path (concatenate 'string root "/notes.md"))
               (encoded (sb-ext:string-to-octets replacement :external-format :utf-16le))
               (utf16 (make-array (+ 2 (length encoded)) :element-type '(unsigned-byte 8))))
          (setf (aref utf16 0) 255 (aref utf16 1) 254)
          (replace utf16 encoded :start1 2)
          (aitools.test.support:write-bytes path bytes)
          (expect (replace-code (%md-write-boundaries replacement) 1 "stale") :to-equal "refusal.target-changed")
          (expect (aitools.test.support:read-bytes path) :to-equalp bytes)
          (expect (replace-code (octets-boundaries (%md-octets 255)) 1 hash) :to-equal "input.not-utf8")
          (expect (replace-code (octets-boundaries utf16) 1 hash) :to-equal "input.not-utf8")
          (expect (aitools.test.support:read-bytes path) :to-equalp bytes)
          (expect (replace-code (%md-write-boundaries replacement) 2 hash) :to-equal "selection.no-match")
          (expect (aitools.test.support:read-bytes path) :to-equalp bytes)
          (aitools.test.support:write-bytes path utf16)
          (expect (replace-code (%md-write-boundaries replacement) 1 (aitools.kernel.domain:content-hash utf16))
                  :to-equal "input.not-utf8")
          (expect (aitools.test.support:read-bytes path) :to-equalp utf16)))))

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
                     (expect (multiple-value-bind (octets too-large) (aitools.text.infrastructure::%read-stdin-stream stream limit) (if too-large (list :too-large) (list :octets octets))) :to-equalp (list :octets bytes)))
                   (aitools.test.support:with-stdin-from (path)
                     (expect (multiple-value-list (aitools.text.infrastructure:read-stdin-octets limit)) :to-equalp (list :octets bytes)))
                   (aitools.test.support:write-bytes path over)
                   (with-open-file (stream (sb-ext:parse-native-namestring path) :element-type '(unsigned-byte 8))
                     (expect (multiple-value-bind (octets too-large) (aitools.text.infrastructure::%read-stdin-stream stream limit) (if too-large (list :too-large) (list :octets octets))) :to-equal '(:too-large)))
                   (aitools.test.support:with-stdin-from (path)
                     (expect (multiple-value-list (aitools.text.infrastructure:read-stdin-octets limit)) :to-equal '(:too-large))))))))

  (it "reports a descriptor read failure"
    (aitools.test.support:with-workspace (root state :chdir t)
      (declare (ignore state))
      (aitools.test.support:with-stdin-from (root)
        (expect (first (multiple-value-list (aitools.text.infrastructure:read-stdin-octets 1))) :to-be :failure)))))
