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
  (cl-weave:it-property "renders generated edit argument lists"
      ((path (cl-weave:gen-string :min-length 1 :max-length 30 :alphabet "a.txt漢é"))
       (value (cl-weave:gen-string :min-length 0 :max-length 30 :alphabet "x yabc漢é")))
    (expect (argv-command-line (list "edit" path "--old" value))
            :to-equal (aitools.protocol.domain:command-line "aitools" "edit" path "--old" value)))
  (cl-weave:it-property "does not duplicate the prefix on generated undo argument lists"
      ((op (cl-weave:gen-string :min-length 1 :max-length 30 :alphabet "op-123")))
    (expect (argv-command-line (list "aitools" "undo" op))
            :to-equal (aitools.protocol.domain:command-line "aitools" "undo" op)))
  (it "quotes a recorded argument containing spaces"
    (expect (argv-command-line '("edit" "a.txt" "--old" "x y"))
            :to-equal "aitools edit a.txt --old 'x y'")))

(describe "aitools.journal history items"
  (cl-weave:it-property "preserves generated history fields"
      ((path (cl-weave:gen-string :min-length 1 :max-length 30 :alphabet "abc.txt漢é"))
       (source (cl-weave:gen-string :min-length 1 :max-length 30 :alphabet "abc.txt漢é"))
       (op (cl-weave:gen-string :min-length 1 :max-length 40 :alphabet "op-0123456789TZ"))
       (time (cl-weave:gen-string :min-length 1 :max-length 30 :alphabet "0123456789-:TZ")))
    (let* ((change (aitools.store.domain:make-change-result
                    :path path :action :moved :from source
                    :before (aitools.store.domain:absent-state) :after (%file "x")))
           (entry (aitools.store.domain:make-journal-entry
                   :op-id op :argv (list "move" source path) :time time :changes (list change)))
           (item (history-item entry)))
      (expect (member-value item "op_id") :to-equal op)
      (expect (member-value item "command") :to-equal (argv-command-line (list "move" source path)))
      (expect (member-value item "paths") :to-equal (if (equal path source) (list path) (list path source)))
      (expect (member-value item "time") :to-equal time)))
  (cl-weave:it-property "deduplicates a generated path when a move names it twice"
      ((path (cl-weave:gen-string :min-length 1 :max-length 30 :alphabet "abc.txt漢é")))
    (let* ((change (aitools.store.domain:make-change-result
                    :path path :action :moved :from path
                    :before (aitools.store.domain:absent-state) :after (%file "x")))
           (entry (aitools.store.domain:make-journal-entry
                   :op-id "op" :argv (list "move" path path) :time "time" :changes (list change))))
      (expect (member-value (history-item entry) "paths") :to-equal (list path))))
  (cl-weave:it-property "preserves the generated operation undone"
      ((op (cl-weave:gen-string :min-length 1 :max-length 40 :alphabet "op-0123456789TZ")))
    (let ((entry (aitools.store.domain:make-journal-entry
                  :op-id "undo" :argv (list "undo" op) :time "time" :changes nil :undoes op)))
      (expect (member-value (history-item entry) "undoes") :to-equal op)))
  (it "orders the history fields and omits undoes on an ordinary entry"
    (let* ((entry (aitools.store.domain:make-journal-entry :op-id "op" :argv '("edit")
                                                           :time "time" :changes nil))
           (item (history-item entry)))
      (expect (mapcar #'car (json-alist item))
              :to-equal '("op_id" "command" "paths" "time"))
      (expect (member-value item "undoes" :none) :to-be :none))))

(describe "aitools.journal tx path actions"
  (it "classifies every pair of entry kinds"
    (let* ((absent (aitools.store.domain:absent-state))
           (base (list absent (%file "a") (aitools.store.domain:directory-state #o755)
                       (aitools.store.domain:symlink-state "a")))
           (staged (list absent (%file "b") (aitools.store.domain:directory-state #o700)
                         (aitools.store.domain:symlink-state "b")))
           (expected '(("unchanged" "created" "created" "linked")
                       ("deleted" "modified" "modified" "linked")
                       ("deleted" "modified" "mode-changed" "linked")
                       ("deleted" "modified" "modified" "linked"))))
      (loop for before in base for row in expected do
        (loop for after in staged for action in row do
          (expect (tx-path-action
                   (aitools.store.domain:make-tx-path :path "p" :base before :staged after))
                  :to-equal action)))))
  (it "distinguishes unchanged states and metadata changes"
    (let* ((hash (aitools.kernel.domain:content-hash (bytes "a")))
           (file (aitools.store.domain:file-state hash #o644))
           (file-mode (aitools.store.domain:file-state hash #o755))
           (file-time (aitools.store.domain:file-state hash #o644 42))
           (directory (aitools.store.domain:directory-state #o755))
           (unspecified (aitools.store.domain:directory-state))
           (link (aitools.store.domain:symlink-state "a")))
      (dolist (case (list (list file file "unchanged")
                          (list file file-mode "mode-changed")
                          (list file file-time "mode-changed")
                          (list file-time file "unchanged")
                          (list directory directory "unchanged")
                          (list directory unspecified "unchanged")
                          (list unspecified directory "mode-changed")
                          (list link link "unchanged")))
        (expect (tx-path-action
                 (aitools.store.domain:make-tx-path :path "p" :base (first case) :staged (second case)))
                :to-equal (third case))))))

(describe "aitools.journal commit conflict repairs"
  (cl-weave:it-property "offers generated write and read conflict repairs in order"
      ((id (cl-weave:gen-string :min-length 1 :max-length 20 :alphabet "tx-123"))
       (path (cl-weave:gen-string :min-length 1 :max-length 20 :alphabet "r.txt abc漢é"))
       (root (cl-weave:gen-string :min-length 1 :max-length 20 :alphabet "/w abc")))
    (let* ((write (aitools.store.domain:make-conflict :path "w" :kind :write :base (%file "a") :current (%file "b")))
           (read (aitools.store.domain:make-conflict :path path :kind :read :base (%file "a") :current (%file "b")))
           (globals (list "--root" root)))
      (expect (mapcar (lambda (r) (getf r :command)) (commit-conflict-repairs id (list write read) :globals globals))
              :to-equal (list (aitools.protocol.domain:command-line "aitools" globals "tx" "rebase" id)
                              (aitools.protocol.domain:command-line "aitools" globals "read" path "--tx" id)
                              (aitools.protocol.domain:command-line "aitools" globals "tx" "commit" id "--ignore-stale-reads")))))
  (it "covers empty, write, read, multiple-read, and mixed conflicts"
    (let* ((write (aitools.store.domain:make-conflict :path "w" :kind :write :base (%file "a") :current (%file "b")))
           (read1 (aitools.store.domain:make-conflict :path "r1" :kind :read :base (%file "a") :current (%file "b")))
           (read2 (aitools.store.domain:make-conflict :path "r2" :kind :read :base (%file "a") :current (%file "b")))
           (rebase "aitools tx rebase tx-1")
           (reread1 "aitools read r1 --tx tx-1")
           (reread2 "aitools read r2 --tx tx-1")
           (commit "aitools tx commit tx-1 --ignore-stale-reads"))
      (dolist (case (list (list nil nil)
                          (list (list write) (list rebase))
                          (list (list read1) (list reread1 commit))
                          (list (list read1 read2) (list reread1 reread2 commit))
                          (list (list write read1 read2) (list rebase reread1 reread2 commit))))
        (expect (mapcar (lambda (r) (getf r :command))
                        (commit-conflict-repairs "tx-1" (first case)))
                :to-equal (second case))))))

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
