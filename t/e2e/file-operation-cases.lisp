;;;;
;;;; Correspondence table rows 28-30: file operations and metadata.  Each
;;;; operation case writes the same twin tree to a/ (aitools) and o/ (the shell
;;;; command the row replaces), runs the operation on both, and compares
;;;; TREE-SNAPSHOT of the two trees; the shell tool decides every expected
;;;; value.  The clock- and umask-dependent touch/mktemp facts stay fixed, as
;;;; do the chmod and rename boundaries.
(in-package #:aitools.e2e.test)

;; Modes whose group/other write bits are clear, so `cp`'s umask mask leaves
;; them unchanged; 0640 and 0644 stay included, as do an empty, a binary and a
;; non-ASCII file.  Directory modes stay at the host default, which both sides
;; create alike.
(defun put-twin-trees (workspace)
  "The same representative tree under a/ and o/."
  (dolist (side '("a" "o"))
    (put workspace (format nil "~A/f.txt" side) (format nil "file~%") :mode #o640)
    (put workspace (format nil "~A/dir/g.bin" side) (vector 0 255 128 1) :mode #o600)
    (put workspace (format nil "~A/dir/sub/h.txt" side)
         (octets (format nil "h é日~%")) :mode #o755)
    (put workspace (format nil "~A/empty.txt" side) (octets "") :mode #o644)
    (ensure-directories-exist (ws-path workspace (format nil "~A/emptydir/" side)))))

(defun expect-same-file-operation (workspace tool script arguments)
  "Run SCRIPT (the row's shell command) in o/ and ARGUMENTS in the workspace,
then compare the two twin trees."
  (oracle workspace (list tool) (format nil "cd o && ~A" script) nil)
  (run-ok workspace arguments)
  (expect (tree-snapshot workspace "a/") :to-equalp (tree-snapshot workspace "o/")))

(defmacro define-file-operation-case ((row name foreign) script arguments)
  "Run the shell SCRIPT in o/ and aitools ARGUMENTS (paths under a/) on twin
trees, then compare the two trees entry by entry."
  `(define-row-case (,row ,name :foreign ,foreign) (ws)
     (put-twin-trees ws)
     (expect-same-file-operation ws ,(first foreign) ,script ,arguments)))

(describe "aitools e2e rows 28-30 file operations"
  ;;; Row 28

  (define-row-case (28 "cp is copy" :foreign ("cp")) (ws)
    (put-twin-trees ws)
    (dolist (name '("f.txt" "dir/g.bin" "empty.txt"))
      (let ((destination (format nil "~A.copy" name)))
        (expect-same-file-operation
         ws "cp" (format nil "cp ~A ~A" name destination)
         (list "copy" (format nil "a/~A" name) (format nil "a/~A" destination))))))

  (define-file-operation-case (28 "cp -r is copy --recursive" ("cp"))
    "cp -r dir dir2" '("copy" "a/dir" "a/dir2" "--recursive"))

  (define-file-operation-case (28 "mv is move" ("mv"))
    "mv dir/g.bin moved.bin" '("move" "a/dir/g.bin" "a/moved.bin"))

  (define-file-operation-case (28 "mv dir new is move" ("mv"))
    "mv dir renamed" '("move" "a/dir" "a/renamed"))

  (define-file-operation-case (28 "rm removes a file" ("rm"))
    "rm empty.txt" '("rm" "a/empty.txt"))

  (define-file-operation-case (28 "rm removes a file with content" ("rm"))
    "rm f.txt" '("rm" "a/f.txt"))

  (define-file-operation-case (28 "rmdir removes an empty directory via rm" ("rmdir"))
    "rmdir emptydir" '("rm" "a/emptydir"))

  ;;; Row 29

  (define-file-operation-case (29 "mkdir -p is mkdir" ("mkdir"))
    "mkdir -p new/deep/er" '("mkdir" "a/new/deep/er"))

  (define-file-operation-case (29 "chmod +x is chmod --exec" ("chmod"))
    "chmod +x f.txt" '("chmod" "a/f.txt" "--exec"))

  (define-file-operation-case (29 "chmod 644 is chmod --mode 0644" ("chmod"))
    "chmod 644 f.txt" '("chmod" "a/f.txt" "--mode" "0644"))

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

  (define-file-operation-case (29 "ln -s is link" ("ln"))
    "ln -s f.txt f.link" '("link" "f.txt" "a/f.link"))

  (define-row-case (29 "ln -sf on an existing symlink is link --overwrite" :foreign ("ln")) (ws)
    (put-twin-trees ws)
    (shell ws "ln -s f.txt a/l && ln -s f.txt o/l")
    (oracle ws '("ln") "cd o && ln -sf dir/g.bin l" nil)
    (run-ok ws (list "link" "dir/g.bin" "a/l" "--overwrite"
                     "--expect-hash" (format nil "a/l=~A" (info-hash ws "a/l"))))
    (expect (tree-snapshot ws "a/") :to-equalp (tree-snapshot ws "o/")))

  (define-file-operation-case (29 "touch creates what touch creates" ("touch"))
    "touch new.txt" '("touch" "a/new.txt"))

  ;; The clock fact: touch defaults to the host's current time
  ;; (docs/src/reference/commands/edit.md:456-465; file-metadata-flows.lisp:174-180
  ;; takes :edit-universal-now), so the frozen 2020 mtime must move forward.
  (define-row-case (29 "touch on an existing file moves its mtime forward as touch does" :foreign ("touch")) (ws)
    (put-twin-trees ws)
    (dolist (side '("a/f.txt" "o/f.txt"))
      (sb-posix:utimes (native (ws-path ws side)) 1577836800 1577836800))
    (oracle ws '("touch") "cd o && touch f.txt" nil)
    (run-ok ws '("touch" "a/f.txt"))
    (flet ((mtime (path) (sb-posix:stat-mtime (sb-posix:stat (native (ws-path ws path))))))
      (expect (> (mtime "a/f.txt") 1577836800) :to-be (> (mtime "o/f.txt") 1577836800))
      (expect (> (mtime "a/f.txt") 1577836800) :to-be t))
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

  (define-row-case (30 "rename '\\.txt$' is find, then batch --atomic of moves" :foreign ("rename")) (ws)
    (dolist (name '("a.txt" "b.txt" "c.txt" "keep.log" "other.log"))
      (put ws (format nil "a/~A" name) name)
      (put ws (format nil "o/~A" name) name))
    ;; The Perl rename keeps the row's reference; without it the fixed
    ;; renamed tree stands in.
    (if (and (tool-path "rename")
             (zerop (nth-value 1 (shell ws "rename --help 2>&1 | grep -q 'perlexpr\\|perl'"
                                        :expect-status :any))))
        (oracle ws '("rename") "cd o && rename 's/\\.txt$/.md/' *.txt" nil)
        (progn
          (note-oracle :fixed '("rename (Perl)"))
          (dolist (name '("a.txt" "b.txt" "c.txt"))
            (rename-file (ws-path ws (format nil "o/~A" name))
                         (ws-path ws (format nil "o/~A.md" (subseq name 0 (- (length name) 4))))))))
    (let* ((found (mapcar (lambda (item) (jget item "path"))
                          (jlist (jget (run-ok ws '("find" "*.txt" "a")) "items"))))
           (moves (mapcar (lambda (path)
                            (vector "move" path
                                    (format nil "~A.md" (subseq path 0 (- (length path) 4)))))
                          found)))
      (expect (length found) :to-be 3)
      (run-ok ws '("batch" "--atomic" "--stdin")
              :stdin (with-output-to-string (stream)
                       (json-kit:write-json (coerce moves 'vector) stream)))
      (expect (tree-snapshot ws "a/") :to-equalp (tree-snapshot ws "o/")))))
