;;;;
;;;; Correspondence table rows 28-30: file operations and metadata.  Every
;;;; generated case writes the same twin tree to a/ (aitools) and o/ (the shell
;;;; command the row replaces), runs the operation on both, and compares
;;;; TREE-SNAPSHOT of the two trees; the shell tool decides every expected
;;;; value.  The clock- and umask-dependent touch/mktemp facts stay fixed.
(in-package #:aitools.e2e.test)

;; Modes whose group/other write bits are clear, so `cp`'s umask mask leaves
;; them unchanged and the old fixture's 0640 and default 0644 are included.
;; Directory modes stay at the host default, which both sides create alike.
(defparameter +twin-file-modes+ '(#o600 #o640 #o644 #o700 #o750 #o755))

(defun twin-name-generator (prefix)
  "Names with PREFIX, so the roles of a tree never collide."
  (cl-weave:gen-map (lambda (suffix) (concatenate 'string prefix suffix))
                    (cl-weave:gen-string :min-length 1 :max-length 5
                                         :alphabet "abcdefgh0123456789")))

(defun twin-content-generator ()
  "Text (empty and non-ASCII included) or arbitrary octets."
  (cl-weave:gen-one-of
   (cl-weave:gen-map #'octets
                     (cl-weave:gen-string :min-length 0 :max-length 16
                                          :alphabet (format nil "abcXYZ 09é日~%")))
   (cl-weave:gen-vector (cl-weave:gen-integer :min 0 :max 255) :min-length 0 :max-length 16)))

(defun put-twin-tree (workspace root sub file nested deep empty
                      content nested-content deep-content file-mode nested-mode deep-mode)
  "Write the same generated tree under a/ and o/."
  (dolist (side '("a" "o"))
    (put workspace (format nil "~A/~A/~A" side root file) content :mode file-mode)
    (put workspace (format nil "~A/~A/~A" side root nested) nested-content :mode nested-mode)
    (put workspace (format nil "~A/~A/~A/~A" side root sub deep) deep-content :mode deep-mode)
    (ensure-directories-exist (ws-path workspace (format nil "~A/~A/" side empty)))))

(defun twin-relative (root &rest names)
  (format nil "~A~{/~A~}" root names))

(defun twin-a (relative)
  (format nil "a/~A" relative))

(defun expect-same-file-operation (workspace tool script arguments)
  "Run SCRIPT (the row's shell command) in o/ and ARGUMENTS in the workspace,
then compare the two twin trees."
  (oracle workspace (list tool) (format nil "cd o && ~A" script) nil)
  (run-ok workspace arguments)
  (expect (tree-snapshot workspace "a/") :to-equalp (tree-snapshot workspace "o/")))

(defmacro define-twin-property ((row name &key foreign) (workspace) bindings &body body)
  "DEFINE-ROW-PROPERTY with the generated twin tree already in a/ and o/.
BODY sees TT-ROOT, TT-SUB, TT-FILE, TT-NESTED, TT-DEEP, TT-EMPTY, the three
contents and the three modes; BINDINGS are added after those bindings."
  `(define-row-property (,row ,name :foreign ,foreign) (,workspace)
     ((tt-root (twin-name-generator "r"))
      (tt-sub (twin-name-generator "s"))
      (tt-file (twin-name-generator "f"))
      (tt-nested (twin-name-generator "n"))
      (tt-deep (twin-name-generator "d"))
      (tt-empty (twin-name-generator "e"))
      (tt-content (twin-content-generator))
      (tt-nested-content (twin-content-generator))
      (tt-deep-content (twin-content-generator))
      (tt-file-mode (cl-weave:gen-member +twin-file-modes+))
      (tt-nested-mode (cl-weave:gen-member +twin-file-modes+))
      (tt-deep-mode (cl-weave:gen-member +twin-file-modes+))
      ,@bindings)
     (put-twin-tree ,workspace tt-root tt-sub tt-file tt-nested tt-deep tt-empty
                    tt-content tt-nested-content tt-deep-content
                    tt-file-mode tt-nested-mode tt-deep-mode)
     ,@body))

(describe "aitools e2e rows 28-30 generated file operations"
  (cl-weave:around-each (next)
    ;; A trial runs one aitools process, one shell operation and one tree
    ;; snapshot per side; the count is 6.
    (let ((cl-weave:*property-test-count* 6))
      (funcall next)))

  ;;; Row 28

  (define-twin-property (28 "cp is copy" :foreign ("cp")) (ws)
    ((tt-copy (twin-name-generator "c")))
    (let ((source (twin-relative tt-root tt-file))
          (destination (twin-relative tt-root tt-copy)))
      (expect-same-file-operation ws "cp" (format nil "cp ~A ~A" source destination)
                                  (list "copy" (twin-a source) (twin-a destination)))))

  (define-twin-property (28 "cp -r is copy --recursive" :foreign ("cp")) (ws)
    ((tt-copy (twin-name-generator "c")))
    (expect-same-file-operation ws "cp" (format nil "cp -r ~A ~A" tt-root tt-copy)
                                (list "copy" (twin-a tt-root) (twin-a tt-copy) "--recursive")))

  (define-twin-property (28 "mv is move" :foreign ("mv")) (ws)
    ((tt-copy (twin-name-generator "c")))
    (let ((source (twin-relative tt-root tt-file))
          (destination (twin-relative tt-root tt-copy)))
      (expect-same-file-operation ws "mv" (format nil "mv ~A ~A" source destination)
                                  (list "move" (twin-a source) (twin-a destination)))))

  (define-twin-property (28 "mv dir new is move" :foreign ("mv")) (ws)
    ((tt-copy (twin-name-generator "c")))
    (expect-same-file-operation ws "mv" (format nil "mv ~A ~A" tt-root tt-copy)
                                (list "move" (twin-a tt-root) (twin-a tt-copy))))

  (define-twin-property (28 "rm removes a file" :foreign ("rm")) (ws)
    ()
    (let ((source (twin-relative tt-root tt-file)))
      (expect-same-file-operation ws "rm" (format nil "rm ~A" source)
                                  (list "rm" (twin-a source)))))

  (define-twin-property (28 "rmdir removes an empty directory via rm" :foreign ("rmdir")) (ws)
    ()
    (expect-same-file-operation ws "rmdir" (format nil "rmdir ~A" tt-empty)
                                (list "rm" (twin-a tt-empty))))

  ;;; Row 29

  (define-twin-property (29 "mkdir -p is mkdir" :foreign ("mkdir")) (ws)
    ((tt-new (cl-weave:gen-list (twin-name-generator "n") :min-length 1 :max-length 3)))
    (let ((path (format nil "~{~A~^/~}" tt-new)))
      (expect-same-file-operation ws "mkdir" (format nil "mkdir -p ~A" path)
                                  (list "mkdir" (twin-a path)))))

  (define-twin-property (29 "chmod +x is chmod --exec" :foreign ("chmod")) (ws)
    ()
    (let ((source (twin-relative tt-root tt-file)))
      (expect-same-file-operation ws "chmod" (format nil "chmod +x ~A" source)
                                  (list "chmod" (twin-a source) "--exec"))))

  (define-twin-property (29 "chmod 644 is chmod --mode 0644" :foreign ("chmod")) (ws)
    ((tt-mode (cl-weave:gen-member +twin-file-modes+)))
    (let ((source (twin-relative tt-root tt-file))
          (mode (format nil "~4,'0O" tt-mode)))
      (expect-same-file-operation ws "chmod" (format nil "chmod ~A ~A" mode source)
                                  (list "chmod" (twin-a source) "--mode" mode))))

  ;; The mode-bit boundaries: the readable low-nine-bit values 0400 through 0777
  ;; are accepted, while a setuid/setgid/sticky value or a non-octal string is
  ;; refused (file-metadata-flows.lisp:3-16).  0000 is left out: the journal
  ;; hashes the content, and the owner can no longer read it afterwards.
  (define-row-case (29 "chmod --mode takes the low nine bits and refuses the rest" :foreign ("chmod")) (ws)
    (put ws "a.txt" (format nil "x~%") :mode #o644)
    (dolist (mode '(#o400 #o600 #o644 #o755 #o777))
      (run-ok ws (list "chmod" "a.txt" "--mode" (format nil "~4,'0O" mode)))
      (expect (file-mode ws "a.txt") :to-be mode))
    (dolist (mode '("1777" "1000" "999"))
      (expect (jget (aitools-envelope (aitools ws (list "chmod" "a.txt" "--mode" mode))) "error" "code")
              :to-equal "argument.invalid")))

  (define-twin-property (29 "ln -s is link" :foreign ("ln")) (ws)
    ((tt-link (twin-name-generator "l")))
    (let ((target (twin-relative tt-root tt-nested)))
      (expect-same-file-operation ws "ln" (format nil "ln -s ~A ~A" target tt-link)
                                  (list "link" target (twin-a tt-link)))))

  (define-twin-property (29 "ln -sf on an existing symlink is link --overwrite" :foreign ("ln")) (ws)
    ((tt-link (twin-name-generator "l")))
    (let ((old-target (twin-relative tt-root tt-file))
          (new-target (twin-relative tt-root tt-nested)))
      (shell ws (format nil "ln -s ~A a/~A && ln -s ~A o/~A"
                        old-target tt-link old-target tt-link))
      (oracle ws '("ln") (format nil "cd o && ln -sf ~A ~A" new-target tt-link) nil)
      (run-ok ws (list "link" new-target (twin-a tt-link) "--overwrite"
                       "--expect-hash"
                       (format nil "a/~A=~A" tt-link (info-hash ws (twin-a tt-link)))))
      (expect (tree-snapshot ws "a/") :to-equalp (tree-snapshot ws "o/"))))

  (define-twin-property (29 "touch creates what touch creates" :foreign ("touch")) (ws)
    ((tt-new (twin-name-generator "t")))
    ;; The new file's mode is the host umask fact the old example also carried
    ;; (0644 under the suite's 022); the clock fact stays in the fixed mtime
    ;; case below.
    (expect-same-file-operation ws "touch" (format nil "touch ~A" tt-new)
                                (list "touch" (twin-a tt-new))))

  ;; The clock fact: touch defaults to the host's current time
  ;; (docs/src/reference/commands/edit.md:456-465; file-metadata-flows.lisp:174-180
  ;; takes :edit-universal-now), so the frozen 2020 mtime must move forward.
  (define-row-case (29 "touch on an existing file moves its mtime forward as touch does" :foreign ("touch")) (ws)
    (put-twin-tree ws "dir" "sub" "f.txt" "g.txt" "h.txt" "emptydir"
                   (octets (format nil "file~%")) (octets (format nil "g~%"))
                   (octets (format nil "h~%")) #o640 #o644 #o644)
    (dolist (side '("a/dir/f.txt" "o/dir/f.txt"))
      (sb-posix:utimes (native (ws-path ws side)) 1577836800 1577836800))
    (oracle ws '("touch") "cd o && touch dir/f.txt" nil)
    (run-ok ws '("touch" "a/dir/f.txt"))
    (flet ((mtime (path) (sb-posix:stat-mtime (sb-posix:stat (native (ws-path ws path))))))
      (expect (> (mtime "a/dir/f.txt") 1577836800) :to-be (> (mtime "o/dir/f.txt") 1577836800))
      (expect (> (mtime "a/dir/f.txt") 1577836800) :to-be t))
    (expect (tree-snapshot ws "a/") :to-equalp (tree-snapshot ws "o/")))

  ;; The mode/size fact: mktemp.lisp:52-56 creates an empty file in the state
  ;; tmp/ area (docs/src/reference/commands/edit.md:480-493), and the host
  ;; mktemp creates the same 0600 empty file; the oracle stat fixes both.
  (define-row-case (29 "mktemp's empty private file is mktemp's" :foreign ("mktemp")) (ws)
    (let* ((expected (oracle ws '("mktemp" "stat")
                             "f=$(mktemp) && { stat -c '%a %s' \"$f\" 2>/dev/null || stat -f '%Lp %z' \"$f\"; } && rm \"$f\""
                             (format nil "600 0~%")))
           (path (jget (run-ok ws '("mktemp")) "path"))
           (stat (sb-posix:stat path)))
      (expect (format nil "~O ~D~%" (logand #o7777 (sb-posix:stat-mode stat)) (sb-posix:stat-size stat))
              :to-equal expected)))

  ;;; Row 30

  (define-row-property (30 "rename '\\.txt$' is find, then batch --atomic of moves" :foreign ("rename")) (ws)
    ((tt-prefix (cl-weave:gen-string :min-length 1 :max-length 4 :alphabet "abcdef"))
     (tt-count (cl-weave:gen-integer :min 2 :max 4))
     (tt-keep (cl-weave:gen-integer :min 0 :max 2))
     (tt-contents (cl-weave:gen-list (twin-content-generator) :min-length 6 :max-length 6)))
    (let ((texts (loop for index below tt-count collect (format nil "~A~D.txt" tt-prefix index)))
          (logs (loop for index below tt-keep collect (format nil "~A~D.log" tt-prefix index))))
      (loop for name in (append texts logs)
            for content in tt-contents
            do (put ws (format nil "a/~A" name) content)
               (put ws (format nil "o/~A" name) content))
      ;; The Perl rename keeps the row's reference; without it the fixed
      ;; renamed tree stands in, as the old example did.
      (if (and (tool-path "rename")
               (zerop (nth-value 1 (shell ws "rename --help 2>&1 | grep -q 'perlexpr\\|perl'"
                                          :expect-status :any))))
          (oracle ws '("rename") "cd o && rename 's/\\.txt$/.md/' *.txt" nil)
          (progn
            (note-oracle :fixed '("rename (Perl)"))
            (dolist (name texts)
              (rename-file (ws-path ws (format nil "o/~A" name))
                           (ws-path ws (format nil "o/~A.md"
                                               (subseq name 0 (- (length name) 4))))))))
      (let* ((found (mapcar (lambda (item) (jget item "path"))
                            (jlist (jget (run-ok ws '("find" "*.txt" "a")) "items"))))
             (moves (mapcar (lambda (path)
                              (vector "move" path
                                      (format nil "~A.md" (subseq path 0 (- (length path) 4)))))
                            found)))
        (expect (length found) :to-be tt-count)
        (run-ok ws '("batch" "--atomic" "--stdin")
                :stdin (with-output-to-string (stream)
                         (json-kit:write-json (coerce moves 'vector) stream)))
        (expect (tree-snapshot ws "a/") :to-equalp (tree-snapshot ws "o/"))))))
