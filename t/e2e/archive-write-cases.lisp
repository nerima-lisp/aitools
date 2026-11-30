(in-package #:aitools.e2e.test)

;;;; Correspondence table row 37: archive extraction and creation over a
;;;; generated source tree.

(defun archive-write-content-generator ()
  "Text (with tabs, newlines and Japanese), or binary bytes including NUL and
invalid UTF-8; the zero-length case produces an empty file."
  (cl-weave:gen-one-of
   (cl-weave:gen-string :min-length 0 :max-length 12
                        :alphabet (format nil "abcXYZ 09é日~C~C~C"
                                          #\Tab #\Newline #\Return))
   (cl-weave:gen-vector (cl-weave:gen-integer :min 0 :max 255)
                        :min-length 0 :max-length 12)))

(defun archive-write-name-generator ()
  "A path component: a generated stem with a generated extension or none."
  (cl-weave:gen-map (lambda (parts)
                      (concatenate 'string (first parts) (second parts)))
                    (cl-weave:gen-tuple
                     (cl-weave:gen-string :min-length 1 :max-length 5
                                          :alphabet "abcxyz09")
                     (cl-weave:gen-member (list "" ".txt" ".bin")))))

(defun archive-write-files-generator ()
  "Files as (PATH-COMPONENTS CONTENT MODE); components nest under src/."
  (cl-weave:gen-list
   (cl-weave:gen-tuple
    (cl-weave:gen-list (archive-write-name-generator)
                       :min-length 1 :max-length 3)
    (archive-write-content-generator)
    (cl-weave:gen-member (list #o600 #o644 #o755)))
   :min-length 1 :max-length 3))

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
  "Create ARCHIVE from the generated FILES, extract it with the reference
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
  "Build a reference archive of the generated FILES, extract it with aitools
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
  (cl-weave:around-each (next)
    ;; Archive creation is the expensive shape: each trial runs one aitools
    ;; command and one reference tool (extraction cases also build the
    ;; reference archive first).
    (let ((cl-weave:*property-test-count* 3))
      (funcall next)))

  (define-row-property (37 "archive create's .gz decompresses to the generated source file" :foreign ("gzip")) (ws)
      ((name (archive-write-name-generator))
       (stem (cl-weave:gen-string :min-length 1 :max-length 6 :alphabet "abcxyz09"))
       (content (archive-write-content-generator)))
    (let ((source (format nil "src/~A" name))
          (archive (format nil "~A.gz" stem)))
      (put ws source content :mode #o644)
      (run-ok ws (list "archive" "create" archive source))
      (expect (oracle ws '("gzip")
                      (format nil "gzip -dc ~A" (archive-write-quote archive))
                      nil :octets t)
              :to-equalp (file-octets ws source))))

  (define-row-property (37 "archive create --format zip is what zip -r makes, read back by unzip" :foreign ("zip" "unzip")) (ws)
      ((files (archive-write-files-generator))
       (stem (cl-weave:gen-string :min-length 1 :max-length 6 :alphabet "abcxyz09")))
    (archive-write-create ws :zip (format nil "~A.zip" stem) files))

  (define-row-property (37 "archive create's .tar.gz is what tar -czf makes, read back by tar -xzf" :foreign ("tar")) (ws)
      ((files (archive-write-files-generator))
       (stem (cl-weave:gen-string :min-length 1 :max-length 6 :alphabet "abcxyz09")))
    (archive-write-create ws :tar-gz (format nil "~A.tar.gz" stem) files))

  (define-row-property (37 "unzip is archive extract --to" :foreign ("unzip")) (ws)
      ((files (archive-write-files-generator)))
    (archive-write-extract ws :zip files))

  (define-row-property (37 "tar -xzf is archive extract --to" :foreign ("tar")) (ws)
      ((files (archive-write-files-generator)))
    (archive-write-extract ws :tar-gz files)))
