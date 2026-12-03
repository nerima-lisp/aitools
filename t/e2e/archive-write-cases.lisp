(in-package #:aitools.e2e.test)

;;;; Correspondence table row 37: archive extraction and creation over a
;;;; representative source tree.

;; The source tree the row used to generate: text, binary, non-ASCII, empty and
;; large repetitive files, a nested path and three modes.  The zip writer
;; deflates an entry only when that is smaller than the original, so the short
;; entries store while the 2000-byte repetitive one takes method 8; a zip write
;; exercises both.
(defparameter +archive-write-large-text+
  (let ((line (format nil "~A~%" (make-string 49 :initial-element #\a))))
    (octets (format nil "~{~A~}" (make-list 40 :initial-element line)))))

(defparameter +archive-write-files+
  (list (list (list "a.txt") (octets (format nil "alpha~%")) #o644)
        (list (list "sub" "b.bin") (vector 0 255 128 1) #o600)
        (list (list "sub" "deep" "c.txt") (octets (format nil "é日~%")) #o755)
        (list (list "empty.txt") (octets "") #o644)
        (list (list "large.txt") +archive-write-large-text+ #o644)))

(defun archive-write-path-prefix-p (prefix path)
  (and (< (length prefix) (length path))
       (string= prefix path :end2 (length prefix))
       (char= (char path (length prefix)) #\/)))

(defun archive-write-put-tree (workspace files)
  "Write FILES under src/, skipping a file that would share a path, or be a
parent directory, of an earlier one. Returns the relative paths written."
  (let ((written '()))
    (dolist (file files)
      (destructuring-bind (components content mode) file
        (let ((relative (format nil "src/~{~A~^/~}" components)))
          (unless (some (lambda (path)
                          (or (string= path relative)
                              (archive-write-path-prefix-p path relative)
                              (archive-write-path-prefix-p relative path)))
                        written)
            (put workspace relative content :mode mode)
            (push relative written)))))
    (nreverse written)))

(defun archive-write-shell (workspace tools script)
  "Run SCRIPT with /bin/sh once every TOOL is on PATH, else take a counted skip."
  (let ((missing (missing-tools tools)))
    (when missing
      (skip (format nil "oracle unavailable: ~{~A~^, ~} not on PATH" missing))))
  (shell workspace script))

(defun archive-write-quote (text)
  (aitools.protocol.domain:shell-quote text))

(defun archive-write-expect-tree (workspace actual expected)
  (expect (tree-snapshot workspace actual) :to-equalp (tree-snapshot workspace expected)))

(defun archive-write-create (workspace format archive files)
  "Create ARCHIVE from the representative FILES, extract it with the reference
tool into a/, and compare that tree with the source tree. umask 000 makes the
extracted modes the stored ones, which is what aitools also writes."
  (archive-write-put-tree workspace files)
  (ecase format
    (:zip
     (run-ok workspace (list "archive" "create" "--format" "zip" archive "src"))
     (archive-write-shell workspace '("unzip")
                          (format nil "umask 000; unzip -q ~A -d a"
                                  (archive-write-quote archive)))
     (archive-write-expect-tree workspace "a/src/" "src/"))
    (:tar-gz
     (run-ok workspace (list "archive" "create" archive "src"))
     (archive-write-shell workspace '("tar")
                          (format nil "umask 000; mkdir a && tar -xzf ~A -C a"
                                  (archive-write-quote archive)))
     (archive-write-expect-tree workspace "a/src/" "src/"))))

(defun archive-write-extract (workspace format files)
  "Build a reference archive of the representative FILES, extract it with aitools
and with the reference tool, and compare both trees."
  (archive-write-put-tree workspace files)
  (ecase format
    (:zip
     (archive-write-shell workspace '("zip") "zip -qr ref.zip src")
     (run-ok workspace '("archive" "extract" "ref.zip" "--to" "a"))
     (archive-write-shell workspace '("unzip") "umask 000; unzip -q ref.zip -d o")
     (archive-write-expect-tree workspace "a/" "o/"))
    (:tar-gz
     (archive-write-shell workspace '("tar") "tar -czf ref.tgz src")
     (run-ok workspace '("archive" "extract" "ref.tgz" "--to" "a"))
     (archive-write-shell workspace '("tar") "umask 000; mkdir o && tar -xzf ref.tgz -C o")
     (archive-write-expect-tree workspace "a/" "o/"))))

(describe "aitools e2e row 37 archives"
  (define-row-case (37 "archive create's .gz decompresses to the source file" :foreign ("gzip")) (ws)
    (dolist (entry (list (cons "empty.gz" (octets ""))
                         (cons "binary.gz" (vector 0 255 128 1))
                         (cons "text.gz" (octets (format nil "é日~%")))))
      (put ws "src.txt" (cdr entry) :mode #o644)
      (run-ok ws (list "archive" "create" (car entry) "src.txt"))
      (expect (oracle ws '("gzip")
                      (format nil "gzip -dc ~A" (archive-write-quote (car entry)))
                      nil :octets t)
              :to-equalp (cdr entry))))

  (define-row-case (37 "archive create --format zip is what zip -r makes, read back by unzip" :foreign ("zip" "unzip")) (ws)
    (archive-write-create ws :zip "new.zip" +archive-write-files+))

  (define-row-case (37 "archive create's .tar.gz is what tar -czf makes, read back by tar -xzf" :foreign ("tar")) (ws)
    (archive-write-create ws :tar-gz "new.tar.gz" +archive-write-files+))

  (define-row-case (37 "unzip is archive extract --to" :foreign ("unzip")) (ws)
    (archive-write-extract ws :zip +archive-write-files+))

  (define-row-case (37 "tar -xzf is archive extract --to" :foreign ("tar")) (ws)
    (archive-write-extract ws :tar-gz +archive-write-files+)))
