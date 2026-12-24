;;;;
;;;; `link` accepts and refuses the same targets directly and through a tx.
(in-package #:aitools.edit.test)

(defun link-outcome (route target link)
  "`link TARGET LINK` by ROUTE (:DIRECT or :TX, committed): :OK or the error code."
  (let ((tx (and (eq route :tx) (begin-tx))))
    (multiple-value-bind (kind code)
        (if tx (run-in tx "link" (list target link)) (run "link" (list target link)))
      (cond ((not (eq kind :ok)) code)
            ((null tx) :ok)
            (t (let ((outcome (commit-tx tx)))
                 (if (eq outcome :committed) :ok outcome)))))))

(defun expect-link-parity (setup target link expected)
  (dolist (route '(:direct :tx))
    (call-with-edit-workspace
     (lambda ()
       (put "a.txt" "a")
       (put "dir/b.txt" "b")
       (funcall setup)
       (expect (list route (link-outcome route target link)) :to-equal (list route expected))
       (expect (kind link) :to-be (if (eq expected :ok) :symlink :absent))))))

(defun outside-target ()
  (concatenate 'string (subseq *root* 0 (position #\/ *root* :from-end t)) "/secret"))

(describe "aitools link parity between a direct write and a tx"
  (it-each (("another symlink" "a.txt" "l1" "l1" "l2")
            ("a path below a directory symlink" "dir" "d" "d/b.txt" "l2")
            ("a name holding a backslash" nil nil "back\\slash" "l2")
            ("a name shaped like a drive path" nil nil "C:x" "l2"))
      "accepts ~A"
      (label first-target first-link target link)
    (declare (ignore label))
    (expect-link-parity (lambda ()
                          (when first-link
                            (sb-posix:symlink first-target (disk first-link))))
                        target link :ok))

  (it-each (("a parent step taken from a symlinked directory" "." "up" "up/../secret")
            ("a symlink that points outside" "../secret" "out" "out")
            ("a symlink into git metadata" ".git" "g" "g/config")
            ("a parent step past the root" nil nil "../secret")
            ("a symlink loop" "loop" "loop" "loop/x"))
      "refuses ~A"
      (label first-target first-link target)
    (declare (ignore label))
    (expect-link-parity (lambda ()
                          (put ".git/config" "c")
                          (when first-link
                            (sb-posix:symlink first-target (disk first-link))))
                        target "l2" "refusal.outside-workspace"))

  (it "refuses an absolute target outside the workspace by both routes"
    (dolist (route '(:direct :tx))
      (call-with-edit-workspace
       (lambda ()
         (expect (link-outcome route (outside-target) "l2")
                 :to-equal "refusal.outside-workspace")))))

  (it "resolves a target through symlinks staged earlier in the same tx"
    (call-with-edit-workspace
     (lambda ()
       (put "a.txt" "a")
       (let ((tx (begin-tx)))
         (expect (run-in tx "link" '("a.txt" "l1")) :to-be :ok)
         (expect (run-in tx "link" '("l1" "l2")) :to-be :ok)
         (expect (run-in tx "link" '("." "up")) :to-be :ok)
         (with-error (code) (run-in tx "link" '("up/../secret" "l3"))
           (expect code :to-equal "refusal.outside-workspace"))
         (expect (commit-tx tx) :to-be :committed)
         (expect (text "a.txt") :to-equal "a")
         (expect (sb-posix:readlink (disk "l2")) :to-equal "l1")
         (expect (kind "l3") :to-be :absent))))))

(defun put-separate-git-directory ()
  (put "meta/HEAD" "ref: refs/heads/main")
  (put "meta/config" "c")
  (put ".git" (format nil "gitdir: meta~%")))

(describe "aitools link into a git directory named by a gitdir file"
  (it-each (("the path itself" nil nil "meta/config")
            ("a symlink that leads there" "meta" "g" "g/config"))
      "refuses ~A by both routes"
      (label first-target first-link target)
    (declare (ignore label))
    (expect-link-parity (lambda ()
                          (put-separate-git-directory)
                          (when first-link
                            (sb-posix:symlink first-target (disk first-link))))
                        target "l2" "refusal.outside-workspace"))

  (it "refuses at commit when the git directory appeared after staging"
    (call-with-edit-workspace
     (lambda ()
       (put "meta/config" "c")
       (let ((tx (begin-tx)))
         (expect (run-in tx "link" '("meta/config" "l2")) :to-be :ok)
         (put-separate-git-directory)
         (expect (commit-tx tx) :to-equal "refusal.outside-workspace")
         (expect (kind "l2") :to-be :absent))))))

(defun absolute-mode (path)
  (logand (sb-posix:stat-mode (sb-posix:lstat path)) #o7777))

(describe "aitools writes under a mktemp directory"
  (it "creates only owner-accessible files and directories"
    (call-with-edit-workspace
     (lambda ()
       (let ((area (mktemp-path :dir t)))
         (flet ((in-area (name) (concatenate 'string area "/" name)))
           (expect (run "touch" (list (in-area "new"))) :to-be :ok)
           (expect (absolute-mode (in-area "new")) :to-be #o600)
           (expect (run "touch" (list (in-area "sub/deep/new"))) :to-be :ok)
           (expect (run "mkdir" (list (in-area "made"))) :to-be :ok)
           (loop for (mode copy) in '(("644" "plain") ("755" "tool"))
                 do (expect (run "chmod" (list (in-area "new")) :mode mode) :to-be :ok)
                    (expect (run "copy" (list (in-area "new") (in-area copy))) :to-be :ok))
           (expect (mapcar (lambda (name) (list name (absolute-mode (in-area name))))
                           '("sub" "sub/deep" "sub/deep/new" "made" "plain" "tool"))
                   :to-equal '(("sub" #o700) ("sub/deep" #o700)
                               ("sub/deep/new" #o600) ("made" #o700)
                               ("plain" #o600) ("tool" #o700))))))))

  (it "keeps workspace modes and an explicit chmod in the area"
    (call-with-edit-workspace
     (lambda ()
       (expect (run "touch" '("new.txt")) :to-be :ok)
       (expect (mode "new.txt") :to-be #o644)
       (let ((file (concatenate 'string (mktemp-path :dir t) "/new")))
         (expect (run "touch" (list file)) :to-be :ok)
         (expect (run "chmod" (list file) :mode "640") :to-be :ok)
         (expect (absolute-mode file) :to-be #o640))))))

(describe "aitools link over a symlink replaced in the same tx"
  (it "accepts a path through a symlink that pointed outside before the tx replaced it"
    (dolist (route '(:direct :tx))
      (call-with-edit-workspace
       (lambda ()
         (put "dir/b.txt" "b")
         (sb-posix:symlink "../secret" (disk "out"))
         (let ((tx (and (eq route :tx) (begin-tx))))
           (flet ((link-to (target link &rest options)
                    (if tx
                        (apply #'run-in tx "link" (list target link) options)
                        (apply #'run "link" (list target link) options))))
             (expect (link-to "dir" "out" :overwrite t
                              :expect-hash (list (aitools.kernel.domain:content-hash
                                                (aitools.text.domain:encode-utf8 "../secret"))))
                     :to-be :ok)
             (expect (link-to "out/b.txt" "l2") :to-be :ok))
           (when tx
             (expect (commit-tx tx) :to-be :committed))
           (expect (sb-posix:readlink (disk "l2")) :to-equal "out/b.txt")))))))

(describe "aitools link over a symlink deleted in the same tx"
  (it "still refuses a path through it, since a commit writes before it deletes"
    (call-with-edit-workspace
     (lambda ()
       (sb-posix:symlink "../secret" (disk "out"))
       (let ((tx (begin-tx)))
         (expect (run-in tx "rm" '("out") :expect-hash
                         (list (aitools.kernel.domain:content-hash
                                (aitools.text.domain:encode-utf8 "../secret"))))
                 :to-be :ok)
         (with-error (code) (run-in tx "link" '("out/b.txt" "l2"))
           (expect code :to-equal "refusal.outside-workspace")))))))
