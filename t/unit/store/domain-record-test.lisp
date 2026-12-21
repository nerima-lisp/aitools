(in-package #:aitools.store.test)

(defun record-json (text)
  "Parse TEXT after expanding @H to a valid content hash and @T to a valid
store temp file name."
  (json-kit:parse
   (with-output-to-string (out)
     (loop with start = 0
           for at = (position #\@ text :start start)
           do (write-string text out :start start :end (or at (length text)))
              (unless at (return))
              (write-string (ecase (char text (1+ at))
                              (#\H (make-string 64 :initial-element #\a))
                              (#\T (temp-file-name (format-op-id 3964000000 "00000001") 1)))
                            out)
              (setf start (+ at 2))))))

(defun format-detail (thunk)
  "The STORE-FORMAT-ERROR detail THUNK signals, or :ACCEPTED."
  (handler-case (progn (funcall thunk) :accepted)
    (store-format-error (condition) (store-format-error-detail condition))))

(describe "aitools.store.domain entry-state decoding"
  (it-each (("a file with a short hash" "{\"kind\":\"file\",\"hash\":\"ab\",\"mode\":420}"
             "file hash is not a content hash")
            ("a mode past 7777" "{\"kind\":\"file\",\"hash\":\"@H\",\"mode\":4096}" "mode out of range")
            ("a file without a mode" "{\"kind\":\"file\",\"hash\":\"@H\"}" "missing field \"mode\"")
            ("a negative mtime" "{\"kind\":\"file\",\"hash\":\"@H\",\"mode\":420,\"mtime\":-1}"
             "field \"mtime\" has the wrong type")
            ("an unknown kind" "{\"kind\":\"fifo\"}" "unknown entry kind")
            ("a numeric symlink target" "{\"kind\":\"symlink\",\"target\":3}" "field \"target\" has the wrong type")
            ("an array" "[1]" "expected an object holding \"kind\""))
      "refuses ~A"
      (label text detail)
    (declare (ignore label))
    (expect (format-detail (lambda () (json->entry-state (record-json text)))) :to-equal detail))

  (it "reads a directory with a null mode and a file with an mtime"
    (expect (entry-state-mode (json->entry-state (record-json "{\"kind\":\"directory\",\"mode\":null}"))) :to-be nil)
    (expect
            (entry-state-mtime
             (json->entry-state
              (record-json "{\"kind\":\"file\",\"hash\":\"@H\",\"mode\":420,\"mtime\":7}")))
            :to-be 7))
  (it-each (("a directory with a null mode" nil)
            ("a directory with an integer mode" 493))
      "serializes ~A"
      (label mode)
    (declare (ignore label))
    (let* ((state (directory-state mode))
           (json (json-kit:parse
                  (json-kit:stringify (entry-state->json state))))
           (decoded (json->entry-state json)))
      (expect (aitools.test.support:json-alist-value json "kind")
              :to-equal "directory")
      (expect (aitools.test.support:json-alist-value json "mode")
              :to-equal (or mode json-kit:+json-null+))
      (expect (length (aitools.test.support:json-alist json)) :to-be 2)
      (expect (list (entry-state-kind decoded)
                    (entry-state-hash decoded)
                    (entry-state-mode decoded)
                    (entry-state-target decoded)
                    (entry-state-mtime decoded))
              :to-equal
              (list (entry-state-kind state)
                    (entry-state-hash state)
                    (entry-state-mode state)
                    (entry-state-target state)
                    (entry-state-mtime state)))))
  (flet ((state-roundtrip-p (state decoder)
           (let ((decoded (funcall decoder (json-kit:parse (json-kit:stringify (entry-state->json state))))))
             (equal (list (entry-state-kind decoded) (entry-state-hash decoded) (entry-state-mode decoded)
                          (entry-state-target decoded) (entry-state-mtime decoded))
                    (list (entry-state-kind state) (entry-state-hash state) (entry-state-mode state)
                          (entry-state-target state) (entry-state-mtime state))))))
    (it-property "entry-state JSON round-trips generated fields"
        ((hash (gen-string :min-length 64 :max-length 64 :alphabet "0123456789abcdef"))
         (mode-text (gen-string :min-length 1 :max-length 4 :alphabet "01234567"))
         (mtime-text (gen-string :min-length 1 :max-length 8 :alphabet "0123456789"))
         (nullable-mode (gen-string :min-length 1 :max-length 1 :alphabet "01"))
         (target (gen-string :min-length 0 :max-length 40 :alphabet "abcXYZ0123 /é✓")))
      (let ((mode (parse-integer mode-text :radix 8)) (mtime (parse-integer mtime-text)))
        (expect (every (lambda (state) (state-roundtrip-p state #'json->entry-state))
                       (list (absent-state) (file-state hash mode mtime)
                             (directory-state (unless (string= nullable-mode "0") mode)) (symlink-state target)))
                :to-be-truthy)))
    (it "entry-state JSON round-trips generated fields broken changes file mode"
      (let ((broken (state-roundtrip-p (file-state (make-string 64 :initial-element #\a) #o644 123)
                      (lambda (json) (let ((state (json->entry-state json)))
                                       (file-state (entry-state-hash state) #o600 (entry-state-mtime state)))))))
        (expect broken :to-be-falsy)))))

(describe "aitools.store.domain change action names"
  (it "maps every action name both ways and refuses an unknown one"
    (dolist (action '(:created :modified :deleted :moved :mode-changed :linked))
      (expect (parse-action-name (action-name action)) :to-be action))
    (expect (format-detail (lambda () (parse-action-name "renamed"))) :to-equal "unknown change action")
    (expect (handler-case (action-name :renamed) (error (condition) (princ-to-string condition)))
            :to-equal "unknown change action :RENAMED")))

(describe "aitools.store.domain intent step decoding"
  (it-each (("an unknown op" "{\"op\":\"frob\",\"path\":\"a\"}" "unknown intent step")
            ("an absolute path" "{\"op\":\"unlink\",\"path\":\"/a\"}" "intent step path has the wrong shape")
            ("a temp that is not a store temp"
             "{\"op\":\"replace\",\"path\":\"a\",\"temp\":\"a.tmp\",\"kind\":\"file\"}"
             "intent temp is not a store temp file name")
            ("a replace without a kind" "{\"op\":\"replace\",\"path\":\"a\",\"temp\":\"@T\"}" "missing field \"kind\"")
            ("an unknown temp kind" "{\"op\":\"replace\",\"path\":\"a\",\"temp\":\"@T\",\"kind\":\"fifo\"}"
             "unknown intent temp kind")
            ("a symlink replace without a target"
             "{\"op\":\"replace\",\"path\":\"a\",\"temp\":\"@T\",\"kind\":\"symlink\"}" "missing field \"target\"")
            ("a move without its source" "{\"op\":\"move\",\"path\":\"a\"}" "missing field \"from\"")
            ("a chmod without a mode" "{\"op\":\"chmod\",\"path\":\"a\"}" "missing field \"mode\"")
            ("a utime without an mtime" "{\"op\":\"utime\",\"path\":\"a\",\"mode\":420}" "missing field \"mtime\""))
      "refuses ~A"
      (label text detail)
    (declare (ignore label))
    (expect (format-detail (lambda () (aitools.store.domain::%json->step (record-json text)))) :to-equal detail))

  (it "decodes a symlink replace and a utime step"
    (let ((link (aitools.store.domain::%json->step
                 (record-json
                    "{\"op\":\"replace\",\"path\":\"a\",\"temp\":\"@T\",\"kind\":\"symlink\",\"target\":\"b\"}")))
          (utime (aitools.store.domain::%json->step
                  (record-json "{\"op\":\"utime\",\"path\":\"a\",\"mode\":420,\"mtime\":9}"))))
      (expect (list (intent-step-kind link) (intent-step-target link)) :to-equal '(:symlink "b"))
      (expect (list (intent-step-op utime) (intent-step-mode utime) (intent-step-mtime utime))
              :to-equal '(:utime #o644 9))))

  (it-each (("a malformed op_id" "{\"op_id\":\"op-x\",\"tx\":null,\"steps\":[],\"journal\":{}}"
             "intent op_id has the wrong shape")
            ("a malformed tx id" "{\"op_id\":\"@O\",\"tx\":\"../t\",\"steps\":[],\"journal\":{}}"
             "intent tx has the wrong shape")
            ("a step that is not an object" "{\"op_id\":\"@O\",\"tx\":null,\"steps\":[1],\"journal\":{}}"
             "intent step is not an object"))
      "refuses an intent header with ~A"
      (label text detail)
    (declare (ignore label))
    (let ((line (let ((at (search "@O" text)))
                  (if at
                      (concatenate 'string
                                  (subseq text 0 at)
                                  (format-op-id 3964000000 "00000001")
                                  (subseq text (+ at 2)))
                      text))))
      (expect (format-detail (lambda () (aitools.store.domain::%decode-header line))) :to-equal detail)
      (expect (multiple-value-list (decode-intent (format nil "~A~%" line))) :to-equal '(:incomplete nil)))))

(describe "aitools.store.domain journal entry decoding"
  (it-each (("a malformed op_id" "{\"op_id\":\"x\",\"argv\":[],\"time\":\"t\",\"changes\":[]}"
             "journal op_id has the wrong shape")
            ("a numeric argv element" "{\"op_id\":\"@O\",\"argv\":[1],\"time\":\"t\",\"changes\":[]}"
             "journal argv holds a non-string")
            ("a malformed undoes" "{\"op_id\":\"@O\",\"argv\":[],\"time\":\"t\",\"changes\":[],\"undoes\":\"x\"}"
             "journal undoes has the wrong shape")
            ("a change that is not an object" "{\"op_id\":\"@O\",\"argv\":[],\"time\":\"t\",\"changes\":[\"a\"]}"
             "journal change is not an object")
            ("a change path outside the workspace"
             "{\"op_id\":\"@O\",\"argv\":[],\"time\":\"t\",\"changes\":[{\"path\":\"../a\",\"action\":\"created\"}]}"
             "journal change path has the wrong shape")
            ("an unknown action"
             "{\"op_id\":\"@O\",\"argv\":[],\"time\":\"t\",\"changes\":[{\"path\":\"a\",\"action\":\"renamed\"}]}"
             "unknown change action")
            ("a line that is not an object" "[]" "journal line is not an object"))
    "refuses ~A"
    (label text detail)
    (declare (ignore label))
    (let ((line (let ((at (search "@O" text)))
                  (if at
                      (concatenate 'string
                                   (subseq text 0 at)
                                   (format-op-id 3964000000 "00000001")
                                   (subseq text (+ at 2)))
                      text))))
      (expect (format-detail (lambda () (decode-journal (format nil "~A~%" line))))
              :to-equal detail)))
  (it "refuses a malformed move source path"
    (let ((line (concatenate 'string
                             "{\"op_id\":\""
                             (format-op-id 3964000000 "00000001")
                             "\",\"argv\":[],\"time\":\"t\",\"changes\":["
                             "{\"path\":\"a\",\"from\":\"/b\",\"action\":\"moved\"}]}")))
      (expect (format-detail (lambda () (decode-journal (format nil "~A~%" line))))
              :to-equal "journal change path has the wrong shape"))))

(defun tx-op-line (n &key (argv "[]") (paths "[]") (replayable "true") (previous "[]"))
  (format nil "{\"tx_op\":~D,\"argv\":~A,\"paths\":~A,\"previous\":~A,\"after\":[],\"replayable\":~A,\"time\":\"t\"}~%"
          n argv paths previous replayable))

(describe "aitools.store.domain tx record decoding"
  (it "refuses ops out of sequence, an index past the last op, and malformed fields"
    (expect (format-detail (lambda () (decode-tx-ops (concatenate 'string (tx-op-line 1) (tx-op-line 3)) 2)))
            :to-equal "tx ops are not numbered consecutively")
    (expect (format-detail (lambda () (decode-tx-ops (tx-op-line 1) 2))) :to-equal "tx index refers to a missing op")
    (expect (format-detail (lambda () (decode-tx-ops (tx-op-line 1 :argv "[1]") 1)))
            :to-equal "tx op argv or paths malformed")
    (expect (format-detail (lambda () (decode-tx-ops (tx-op-line 1 :paths "[\"../a\"]") 1)))
            :to-equal "tx op argv or paths malformed")
    (expect (format-detail (lambda () (decode-tx-ops (tx-op-line 1 :replayable "1") 1)))
            :to-equal "tx op replayable is not a boolean")
    (expect (format-detail (lambda () (decode-tx-ops (tx-op-line 1 :previous "[{\"path\":\"/a\",\"state\":null}]") 1)))
            :to-equal "tx path has the wrong shape")
    (expect (format-detail (lambda () (decode-tx-meta "{\"tx\":\"x\",\"name\":null,\"created\":\"t\"}")))
            :to-equal "tx meta id has the wrong shape"))

  (it "keeps only the records the index covers, and reads a null previous state as not staged"
    (let ((records (decode-tx-ops (concatenate 'string (tx-op-line 1 :replayable "false"
                                                                     :previous "[{\"path\":\"a\",\"state\":null}]")
                                               (format nil "~%")
                                               (tx-op-line 2))
                                  1)))
      (expect (mapcar #'tx-op-record-tx-op records) :to-equal '(1))
      (expect (tx-op-record-replayable (first records)) :to-be nil)
      (expect (tx-op-record-previous (first records)) :to-equal '(("a")))))

  (it "reads a tx meta with and without a name"
    (let ((id (format-tx-id 3964000000 "0123abcd")))
      (expect
       (tx-meta-name
        (decode-tx-meta
         (format nil "{\"tx\":~S,\"name\":\"n\",\"created\":\"t\"}" id)))
       :to-equal "n")
      (expect
       (tx-meta-name
        (decode-tx-meta
         (format nil "{\"tx\":~S,\"name\":null,\"created\":\"t\"}" id)))
       :to-be nil))))
