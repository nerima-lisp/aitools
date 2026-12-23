;;;;
;;;; What every search-context flow shares: resolving the workspace root
;;;; (`--root`, the git top, or the working directory), the `--tx` read-through (a staged path is
;;;; read from the tx, directory listings get the tx's additions and
;;;; deletions, and the walk reads the tx's .gitignore), the common scan
;;;; options, and file reads with the binary check.
(in-package #:aitools.search.application)

(defstruct (session (:constructor %make-session (boundaries root root-argument overlay view staged)) (:copier nil) (:predicate nil))
  (boundaries nil :read-only t)
  (root nil :read-only t)
  (root-argument nil :read-only t)
  (overlay nil :read-only t)
  ;; The tx's STORE-VIEW and its staged states (relative path ->
  ;; ENTRY-STATE), or NIL outside a tx.
  (view nil :read-only t)
  (staged nil :type (or null hash-table) :read-only t))

(defun %result-fields (fields &optional next-commands)
  (append fields (when next-commands
                   (list (cons "next_commands" next-commands)))))

(defun %host (session)
  (cl-boundary-kit:boundary-context-require (session-boundaries session) :workspace-host))

(defun %root-path (session)
  (aitools.workspace.application:workspace-root-path (session-root session)))

(defun %ignore-source-name (source)
  (ecase source
    (:gitignore "gitignore")
    (:builtin "builtin")
    (:none "none")))

;;; Transaction overlay

;;; Session setup

(defun %now (boundaries)
  (let ((clock (cl-boundary-kit:boundary-context-require boundaries :search-universal-now)))
    (if clock (aitools.kernel.domain:universal-time-to-unix-seconds (funcall clock)) 0)))

;;; Paths

(defun %absolute (session path)
  "PATH (absolute, or relative to the working directory) made absolute and
normalized."
  (aitools.workspace.application:user-path-absolute (%host session) path))

(defun %start-paths (session paths)
  "Absolute scan starts for PATHS; with none, the working directory when it
lies inside the workspace, else the whole workspace."
  (if paths
      (mapcar (lambda (path) (%absolute session path)) paths)
      (let ((cwd (aitools.workspace.domain:normalize-path
                  (aitools.workspace.application:host-current-directory (%host session)))))
        (if (%relative session cwd)
            (list cwd)
            nil))))

(defun %relative (session absolute)
  "ABSOLUTE relative to the workspace root, or NIL when it lies outside.
Compared as the scan compares its starts (WORKSPACE-RELATIVE-PATH): the
working directory is a real path even when --root names the root through a
symlink."
  (aitools.workspace.application:workspace-relative-path (%host session) (session-root session) absolute))

;;; Scan options

(aitools.kernel.domain:define-flow (%argument-error message command &key on-error)
  (aitools.kernel.domain:flow-continue :on-error "argument.invalid" message
   :repairs (list (repair "inspect-schema" "Show this command's arguments and rules."
                          (format nil "aitools schema ~A" command)))))

(aitools.kernel.domain:define-flow
    (scan-options/k session command &key glob lang no-ignore skip-larger-than newer on-options on-error)
  "Validate common scan options and call ON-OPTIONS with scan keywords or
ON-ERROR. SKIP-LARGER-THAN is a size string; NEWER is a path or duration."
  (aitools.workspace.application:call-with-scan-options/k
   (%host session)
   :path-absolute (lambda (path) (%absolute session path))
   :current-time (lambda () (%now (session-boundaries session)))
   :language-predicate #'aitools.text.domain:language-path-predicate
   :language-names (aitools.text.domain:language-names)
   :glob glob :lang lang :no-ignore no-ignore
   :skip-larger-than skip-larger-than :newer newer
   :overlay (session-overlay session)
   :on-error (lambda (kind value names)
               (case kind
                 (:unknown-language
                  (aitools.kernel.domain:flow-continue :on-error "argument.invalid"
                   (format nil "unknown language ~A; known: ~{~A~^, ~}" value names)
                   :repairs (list (repair "use-known-language" "Use one of the known language names."
                                          (format nil "aitools ~A --lang ~A" command (first names))))))
                 (:invalid-size
                  (aitools.kernel.domain:flow-call
                      (%argument-error (format nil "--skip-larger-than: not a size: ~A" value) command)
                    (:on-error (code message &key repairs)
                      (aitools.kernel.domain:flow-continue :on-error code message :repairs repairs))))
                 (:invalid-newer
                  (aitools.kernel.domain:flow-call
                      (%argument-error
                       (format nil "--newer: ~A is neither an existing path nor a duration" value)
                       command)
                    (:on-error (code message &key repairs)
                      (aitools.kernel.domain:flow-continue :on-error code message :repairs repairs))))))
   :on-options (lambda (options)
                 (aitools.kernel.domain:flow-continue :on-options options))))

(defun %find-path-command (session path)
  "The command that looks for PATH's file name under the root SESSION was
opened with."
  (let ((root (session-root-argument session)))
    (command-line "aitools" (when root (list "--root" root))
                  "find" (aitools.workspace.domain:path-basename path))))

(aitools.kernel.domain:define-flow
    (scan-error session command reason path &key on-error)
  "Report a scan start rejected by workspace scan."
  (ecase reason
    (:outside-root
     (aitools.kernel.domain:flow-continue :on-error "argument.invalid"
      (format nil "~A is outside the workspace root" path)
      :repairs (list (repair "set-root" "Scan it as its own workspace."
                             (command-line (list "aitools" "--root" path command))))))
    (:not-found
     (aitools.kernel.domain:flow-continue :on-error "input.not-found"
      (format nil "~A does not exist" path)
      :repairs (list (repair "find-path" "Look for the path by name."
                             (%find-path-command session path)))))))
