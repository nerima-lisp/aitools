;;;;
;;;; Pure rendering: command lines, history items, tx path actions,
;;;; commit-conflict repairs, and the replay registry lookup.
(in-package #:aitools.journal.test)

(defun %file (text) (aitools.store.domain:file-state (aitools.kernel.domain:content-hash (bytes text)) #o644))
(defun %context-option-rejects-non-string-p (keyword value)
  (handler-case
      (progn (apply #'make-journal-context (list keyword value)) nil)
    (type-error () t)))

(describe "aitools.journal invocation context"
  (it "leaves options absent when omitted"
    (let ((context (make-journal-context)))
      (expect (list (aitools.journal.application::journal-context-root context)
                    (aitools.journal.application::journal-context-lock-timeout context))
              :to-equal (list nil nil))))
  (cl-weave:it-property "retains generated options"
      ((root (cl-weave:gen-string :min-length 0 :max-length 30 :alphabet "repo 漢é"))
       (timeout (cl-weave:gen-string :min-length 0 :max-length 20 :alphabet "10ms")))
    (let ((context (make-journal-context :root root :lock-timeout timeout)))
      (expect (aitools.journal.application::journal-context-root context) :to-equal root)
      (expect (aitools.journal.application::journal-context-lock-timeout context) :to-equal timeout)))
  (it-each ((:root 1) (:lock-timeout 1))
      "rejects non-string invocation option for ~S" (keyword value)
    (expect (%context-option-rejects-non-string-p keyword value) :to-be t)))

(describe "aitools.journal argv command lines"
  (cl-weave:it-property "renders generated edit and prefixed undo argument lists"
      ((path (cl-weave:gen-string :min-length 1 :max-length 30 :alphabet "a.txt漢é"))
       (value (cl-weave:gen-string :min-length 0 :max-length 30 :alphabet "x yabc漢é"))
       (op (cl-weave:gen-string :min-length 1 :max-length 30 :alphabet "op-123")))
    (expect (argv-command-line (list "edit" path "--old" value))
            :to-equal (aitools.protocol.domain:command-line "aitools" "edit" path "--old" value))
    (expect (argv-command-line (list "aitools" "undo" op))
            :to-equal (aitools.protocol.domain:command-line "aitools" "undo" op))))

(describe "aitools.journal history items"
  (cl-weave:it-property "preserves generated fields and includes undoes only when present"
      ((path (cl-weave:gen-string :min-length 1 :max-length 30 :alphabet "abc.txt漢é"))
       (source (cl-weave:gen-string :min-length 1 :max-length 30 :alphabet "abc.txt漢é"))
       (op (cl-weave:gen-string :min-length 1 :max-length 40 :alphabet "op-0123456789TZ"))
       (time (cl-weave:gen-string :min-length 1 :max-length 30 :alphabet "0123456789-:TZ")))
    (let* ((change (aitools.store.domain:make-change-result
                    :path path :action :moved :from source
                    :before (aitools.store.domain:absent-state) :after (%file "x")))
           (plain (aitools.store.domain:make-journal-entry
                   :op-id op :argv (list "move" source path) :time time :changes (list change)))
           (undo (aitools.store.domain:make-journal-entry
                  :op-id op :argv (list "undo" op) :time time :changes (list change) :undoes op)))
      (expect (member-value (history-item plain) "op_id") :to-equal op)
      (expect (member-value (history-item plain) "command") :to-equal (argv-command-line (list "move" source path)))
      (expect (member-value (history-item plain) "paths") :to-equal (if (equal path source) (list path) (list path source)))
      (expect (member-value (history-item plain) "time") :to-equal time)
      (expect (member-value (history-item plain) "undoes" :none) :to-be :none)
      (expect (member-value (history-item undo) "undoes") :to-equal op)))
  (it "orders the history fields"
    (let ((entry (aitools.store.domain:make-journal-entry :op-id "op" :argv '("edit")
                                                          :time "time" :changes nil)))
      (expect (mapcar #'car (json-alist (history-item entry)))
              :to-equal '("op_id" "command" "paths" "time")))))

(describe "aitools.journal tx path actions"
  (it "classifies each state transition"
    (flet ((action (base staged)
             (tx-path-action (aitools.store.domain:make-tx-path :path "p" :base base :staged staged))))
      (let ((absent (aitools.store.domain:absent-state))
            (file (%file "a"))
            (other (%file "b"))
            (dir (aitools.store.domain:directory-state #o755)))
        (dolist (case (list (list absent file "created")
                            (list file other "modified")
                            (list file absent "deleted")
                            (list file (aitools.store.domain:symlink-state "t") "linked")
                            (list file (aitools.store.domain:file-state
                                        (aitools.kernel.domain:content-hash (bytes "a")) #o755)
                                  "mode-changed")
                            (list file file "unchanged")
                            (list dir (aitools.store.domain:directory-state #o700) "mode-changed")
                            (list dir file "modified")
                            (list file dir "modified")))
          (expect (action (first case) (second case)) :to-equal (third case)))))))

(describe "aitools.journal commit conflict repairs"
  (cl-weave:it-property "offers generated write and read conflict repairs in order"
      ((id (cl-weave:gen-string :min-length 1 :max-length 20 :alphabet "tx-123"))
       (path (cl-weave:gen-string :min-length 1 :max-length 20 :alphabet "r.txt abc漢é"))
       (root (cl-weave:gen-string :min-length 1 :max-length 20 :alphabet "/w abc")))
    (let* ((write (aitools.store.domain:make-conflict :path "w" :kind :write :base (%file "a") :current (%file "b")))
           (read (aitools.store.domain:make-conflict :path path :kind :read :base (%file "a") :current (%file "b")))
           (globals (list "--root" root))
           (repairs (commit-conflict-repairs id (list write read) :globals globals)))
      (expect (mapcar (lambda (r) (getf r :command)) repairs)
              :to-equal (list (aitools.protocol.domain:command-line "aitools" globals "tx" "rebase" id)
                              (aitools.protocol.domain:command-line "aitools" globals "read" path "--tx" id)
                              (aitools.protocol.domain:command-line "aitools" globals "tx" "commit" id "--ignore-stale-reads")))
      (expect (mapcar (lambda (r) (getf r :command)) (commit-conflict-repairs id (list write)))
              :to-equal (list (aitools.protocol.domain:command-line "aitools" "tx" "rebase" id))))))

(describe "aitools.journal tx replayer registry"
  (cl-weave:it-property "prefers a generated group command and falls back to its group"
      ((group-suffix (cl-weave:gen-string :min-length 0 :max-length 12 :alphabet "abc123"))
       (sub-suffix (cl-weave:gen-string :min-length 0 :max-length 12 :alphabet "abc123")))
    (let ((aitools.journal.application::*tx-replayers* (make-hash-table :test 'equal))
          (group (concatenate 'string "json" group-suffix))
          (sub (concatenate 'string "set" sub-suffix)))
      (register-tx-replayer group #'identity)
      (register-tx-replayer (concatenate 'string group "." sub) #'list)
      (expect (find-tx-replayer (list group sub "a.json")) :to-be #'list)
      (expect (find-tx-replayer (list "aitools" group sub "a.json")) :to-be #'list)
      (expect (find-tx-replayer (list group "fmt" "a.json")) :to-be #'identity)))
  (it "handles single-word and missing replayers"
    (let ((aitools.journal.application::*tx-replayers* (make-hash-table :test 'equal)))
      (register-tx-replayer "edit" #'values)
      (dolist (argv '(("aitools" "edit" "a") ("edit")))
        (expect (find-tx-replayer argv) :to-be #'values))
      (dolist (argv '(("write" "a") ("aitools") ()))
        (expect (find-tx-replayer argv) :to-be nil)))))
