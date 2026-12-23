(in-package #:aitools.edit.test)

(defun candidate-texts (keys)
  "(values texts redactions) of the error KEYS' candidates, as the envelope
writer masks and counts them."
  (multiple-value-bind (masked count)
      (aitools.protocol.application:redact-json-value
       (coerce (getf keys :candidates) 'vector))
    (values (map 'list (lambda (candidate) (json-field candidate "text")) masked)
            count)))

(describe "aitools edit no-match candidates mask secrets before cutting them"
  (it "masks a URL password whose @ lies past the cut"
    (call-with-edit-workspace
     (lambda ()
       (put "conf.txt" (format nil "DB=postgres://admin:HUNTERPASS~A@db.example/x~%"
                               (make-string 420 :initial-element #\q)))
       (with-error (code message keys) (run "edit" '("conf.txt") :old "absent" :new "y")
         (expect code :to-equal "selection.no-match")
         (let ((text (json-field (first (getf keys :candidates)) "text")))
           (expect (search "postgres://admin:" text) :to-be-truthy)
           (expect (search "HUNTERPASS" text) :to-be nil)
           (expect (<= (length text) 400) :to-be t))
         (expect (nth-value 1 (candidate-texts keys)) :to-be 1))))))

(describe "aitools edit candidates mask a PEM body shown without its markers"
  (it-each (("no match" "zzz" "selection.no-match")
            ("several matches" "FAKE" "selection.ambiguous"))
      "masks the body lines on ~A"
      (label old expected)
    (declare (ignore label))
    (call-with-edit-workspace
     (lambda ()
       ;; A made-up block, not a key.
       (put "block.txt" (format nil "-----BEGIN PRIVATE KEY-----~%~
                                     FAKEFAKEFAKEFAKE0001~%FAKEFAKEFAKEFAKE0002~%~
                                     -----END PRIVATE KEY-----~%"))
       (with-error (code message keys) (run "edit" '("block.txt") :old old :new "y")
         (expect code :to-equal expected)
         (multiple-value-bind (texts redactions) (candidate-texts keys)
           (expect (find-if (lambda (text) (search "FAKEFAKE" text)) texts) :to-be nil)
           (expect (plusp redactions) :to-be t)))))))

(describe "aitools move-lines to a position inside the same file needs its hash"
  (it-each (("a match selector with before:" (:match "^a$" :expect-count "1" :to-position "before:3"))
            ("a between selector with after:" (:between ("^a$" "^b$") :to-position "after:3"))
            ("--to naming the source" (:match "^a$" :expect-count "1" :to "./m.txt" :to-position "after:3")))
      "refuses ~A without --expect-hash and accepts it with one"
      (label options)
    (declare (ignore label))
    (call-with-edit-workspace
     (lambda ()
       (put "m.txt" (format nil "a~%b~%c~%d~%"))
       (let ((before (snapshot)))
         (with-error (code message) (apply #'run "move-lines" '("m.txt") options)
           (expect code :to-equal "argument.invalid")
           (expect (search "--expect-hash m.txt=" message) :to-be-truthy))
         (expect-unchanged before))
       (expect (apply #'run "move-lines" '("m.txt") :expect-hash (list (hash "m.txt")) options)
               :to-be :ok)))))

(describe "aitools move-lines next to a symbol inside the same file needs its hash"
  (it-each (("after-symbol:b") ("before-symbol:a"))
      "refuses ~A without --expect-hash and accepts it with one"
      (position)
    (call-with-edit-workspace
     (lambda ()
       (put "m.lisp" (format nil "(defun a () 1)~%;; note~%(defun b () 2)~%"))
       (let ((before (snapshot))
             (options (list :match "^;; note" :expect-count "1" :to-position position)))
         (with-error (code message) (apply #'run "move-lines" '("m.lisp") options)
           (expect code :to-equal "argument.invalid")
           (expect (search "--expect-hash m.lisp=" message) :to-be-truthy))
         (expect-unchanged before)
         (expect (apply #'run "move-lines" '("m.lisp") :expect-hash (list (hash "m.lisp")) options)
                 :to-be :ok))))))

(describe "aitools tx rebase of an apply that deletes a symlink"
  (it "reports a conflict instead of resolving the link without a host"
    (call-with-edit-workspace
     (lambda ()
       (put "one.txt" (format nil "x~%"))
       (put "two.txt" (format nil "x~%"))
       (sb-posix:symlink "one.txt" (disk "l"))
       (let ((tx (begin-tx))
             (refusal nil))
         (setf *stdin* (bytes (format nil "--- a/l~%+++ /dev/null~%@@ -1 +0,0 @@~%-x~%")))
         (expect (run-in tx "apply" '() :stdin t) :to-be :ok)
         (sb-posix:unlink (disk "l"))
         (sb-posix:symlink "two.txt" (disk "l"))
         (expect (aitools.store.application:tx-rebase/k
                  (open-store *root*) tx
                  (lambda (record view commit reject)
                    (replay-record record view commit
                                   (lambda (code message &rest keys)
                                     (setf refusal (list code message))
                                     (apply reject code message keys))))
                  :on-rebased (lambda (paths) paths)
                  :on-conflict (lambda (conflicts) (declare (ignore conflicts)) :conflict)
                  :on-not-found (lambda () :not-found)
                  :on-busy (lambda () :busy))
                 :to-be :conflict)
         (expect (first refusal) :to-equal "refusal.target-changed")
         (expect (search "deleting it cannot be replayed" (second refusal)) :to-be-truthy))))))
