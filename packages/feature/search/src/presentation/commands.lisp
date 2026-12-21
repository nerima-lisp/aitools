;;;;
;;;; The cl-cli commands `search`, `find`, `overview`, and `code
;;;; outline|defs|refs`. Each handler turns the parsed invocation into one
;;;; AITOOLS.SEARCH.APPLICATION flow call and returns the COMMAND-RESULT that
;;;; call produced. `--root` is the composition root's global option.
(in-package #:aitools.search.presentation)

(defun %schema (name &key scan-args)
  (let ((entry (find name aitools.data:*search-command-schemas*
                     :key (lambda (entry) (getf entry :name)) :test #'string=)))
    (aitools.protocol.domain:make-command-schema-from-plist name entry :args (append (getf entry :args) (when scan-args aitools.data:*search-scan-args*)))))

(defun %summary (name)
  (aitools.protocol.domain:command-schema-summary (%schema name)))

(defun %flag (name description)
  (make-option :name name :kind :flag :description description))

(defun %value (name description &rest keys)
  (apply #'make-option :name name :kind :value :description description keys))

(defun %limit-option (default)
  (%value "limit" "Maximum results returned." :type :integer :min 1 :default default))

(defun %tx-option ()
  (%value "tx" "Read through this tx." :value-name "TX"))

(defun %scan-options ()
  (mapcar (lambda (definition)
            (let* ((name (getf definition :name))
                   (detail (assoc name '(("glob" "Only paths matching this glob; repeatable." "GLOB")
                                         ("lang" "Only files of this language." "LANG")
                                         ("no-ignore" "Do not apply .gitignore or the builtin excludes." nil)
                                         ("skip-larger-than" "Skip files larger than this size." "SIZE")
                                         ("newer" "Only entries newer than this path or duration." "PATH|DURATION")
                                         ("tx" "Read through this tx." "TX")) :test #'string=)))
              (apply #'make-option :description (second detail)
                     (append definition (when (third detail) (list :value-name (third detail)))))))
          (aitools.protocol.domain:scan-option-definitions)))

(defun %scan-arguments (invocation)
  (list :glob (option-value invocation :glob)
        :lang (option-value invocation :lang)
        :no-ignore (and (option-value invocation :no-ignore) t)
        :skip-larger-than (option-value invocation :skip-larger-than)
        :newer (option-value invocation :newer)
        :tx (option-value invocation :tx)
        :root (option-value invocation :root)))

(defparameter *choice-keywords*
  '(("blocks" . :blocks) ("matches" . :matches) ("count" . :count) ("files" . :files)
    ("files-without-match" . :files-without-match) ("path" . :path) ("mtime" . :mtime) ("size" . :size)
    ("flat" . :flat)
    ("paths" . :paths) ("tree" . :tree) ("file" . :file) ("dir" . :directory) ("symlink" . :symlink))
  "The keyword each `--output`, `--sort`, and `--type` choice stands for.")

(defun %keyword (text)
  (and text (cdr (assoc text *choice-keywords* :test #'string=))))

;;; Search

(defun %path-values (invocation)
  (positional-value invocation :paths))

(defun %search-command (boundaries)
  (make-command
   :name "search" :description (%summary "search")
   ;; One :REST-P positional for the paths. cl-cli interleaves options with
   ;; a rest positional, so `--output count` is parsed as an option after the
   ;; first path rather than as a path named `--output`.
   :positionals (list (make-positional :key :pattern :name "pattern" :required-p nil)
                      (make-positional :key :paths :name "path" :rest-p t :required-p nil))
   :options (append
             (list (%flag "fixed" "Treat the pattern as literal text.")
                   (%flag "ignore-case" "Case-insensitive matching.")
                   (%flag "word" "Match only at word boundaries.")
                   (%flag "line-regexp" "Match only whole lines.")
                   (%value "pattern" "A pattern; repeat for any of several." :multiple-p t :value-name "PATTERN")
                   (%flag "stdin" "Read the pattern from standard input.")
                   (%flag "invert" "Select lines that do not match.")
                   (%flag "multiline" "Let matches span lines.")
                   (%value "context" "Context lines around each selected line." :type :integer :min 0 :default 2)
                   (%value "before" "Context lines before; overrides --context." :type :integer :min 0)
                   (%value "after" "Context lines after; overrides --context." :type :integer :min 0)
                   (%value "output" "Result shape." :default "blocks"
                           :choices '("blocks" "matches" "count" "files" "files-without-match"))
                   (%limit-option 15)
                   (%value "offset" "Results skipped." :type :integer :min 0 :default 0))
             (%scan-options))
   :handler
   (lambda (invocation)
     (let* ((positional (positional-value invocation :pattern))
            (rest (%path-values invocation))
            (option-patterns (option-value invocation :pattern))
            (stdin (and (option-value invocation :stdin) t))
            ;; With --pattern or --stdin every positional is a path.
            (patterns-elsewhere (or option-patterns stdin)))
       (apply #'aitools.protocol.application:run-command-flow #'aitools.search.application:search/k boundaries
              :patterns (if patterns-elsewhere option-patterns (and positional (list positional)))
              :paths (if (and patterns-elsewhere positional) (cons positional rest) rest)
              :stdin stdin
              :fixed (and (option-value invocation :fixed) t)
              :ignore-case (and (option-value invocation :ignore-case) t)
              :word (and (option-value invocation :word) t)
              :line-regexp (and (option-value invocation :line-regexp) t)
              :invert (and (option-value invocation :invert) t)
              :multiline (and (option-value invocation :multiline) t)
              :context (option-value invocation :context)
              :before (option-value invocation :before)
              :after (option-value invocation :after)
              :output (%keyword (option-value invocation :output))
              :limit
              (option-value invocation :limit) :offset (option-value invocation :offset)
              (%scan-arguments invocation))))))

;;; Find

(defun %find-command (boundaries)
  (make-command
   :name "find" :description (%summary "find")
   :positionals (list (make-positional :key :pattern :name "pattern" :required-p nil)
                      (make-positional :key :path :name "path" :required-p nil))
   :options (append
             (list (%value "type" "Only entries of this kind." :choices '("file" "dir" "symlink")) (%value "path" "Where to start; cannot be combined with the positional path.")
                   (%value "depth" "Maximum depth below the start." :type :integer :min 0)
                   (%value "sort" "Ordering." :choices '("path" "mtime" "size") :default "path")
                   (%value "min-size" "Minimum size." :value-name "SIZE")
                   (%value "max-size" "Maximum size." :value-name "SIZE")
                   (%flag "empty" "Only empty files and directories.")
                   (%flag "executable" "Only executable files.")
                   (%value "output" "flat, tree, or paths." :choices (quote ("flat" "tree" "paths")) :default "flat")
                   (%flag "sizes" "Sum file sizes into directories.")
                   (%limit-option 50)
                   (%value "offset" "Skip this many results." :type :integer :min 0 :default 0))
             (%scan-options))
   :handler
   (lambda (invocation)
     (let ((type (option-value invocation :type))
      (positional-path (positional-value invocation :path))
      (option-path (option-value invocation :path)))
  (if (and positional-path option-path)
      (aitools.protocol.application:call-with-command-result/k
       (lambda (&key on-error &allow-other-keys)
         (funcall on-error "argument.invalid" "--path cannot be combined with a positional path")))
      (apply #'aitools.protocol.application:run-command-flow #'aitools.search.application:find/k boundaries
             :pattern (positional-value invocation :pattern)
             :path (or option-path positional-path)
             :type (%keyword type)
             :depth (option-value invocation :depth)
             :sort (%keyword (option-value invocation :sort))
             :min-size (option-value invocation :min-size)
             :max-size (option-value invocation :max-size)
             :empty (and (option-value invocation :empty) t)
             :executable (and (option-value invocation :executable) t)
             :output (%keyword (option-value invocation :output))
             :sizes (and (option-value invocation :sizes) t)
             :limit (option-value invocation :limit)
             :offset (option-value invocation :offset)
             (%scan-arguments invocation)))))))

;;; Code and overview

(defun %outline-command (boundaries)
  (make-command
   :name "outline" :description (%summary "code.outline")
   :positionals (list (make-positional :key :path :name "path" :required-p t))
   :options (list (%limit-option 200) (%value "offset" "Skip this many results." :type :integer :min 0 :default 0) (%tx-option))
   :handler (lambda (invocation)
              (aitools.protocol.application:run-command-flow #'aitools.search.application:code-outline/k boundaries
                         :path (positional-value invocation :path)
                         :limit (option-value invocation :limit)
                         :offset (option-value invocation :offset)
                         :tx (option-value invocation :tx)
                         :root (option-value invocation :root)))))

(defun %defs-command (boundaries)
  (make-command
   :name "defs" :description (%summary "code.defs")
   :positionals (list (make-positional :key :name :name "name" :required-p t)
                      (make-positional :key :path :name "path" :required-p nil))
   :options (list (%flag "prefix" "Match names starting with NAME.")
                  (%value "kind" "Only definitions of this kind." :value-name "KIND")
                  (%limit-option 50) (%value "offset" "Skip this many results." :type :integer :min 0 :default 0) (%tx-option))
   :handler (lambda (invocation)
              (aitools.protocol.application:run-command-flow #'aitools.search.application:code-defs/k boundaries
                         :name (positional-value invocation :name)
                         :path (positional-value invocation :path)
                         :prefix (and (option-value invocation :prefix) t)
                         :kind (option-value invocation :kind)
                         :limit (option-value invocation :limit)
                         :offset (option-value invocation :offset)
                         :tx (option-value invocation :tx)
                         :root (option-value invocation :root)))))

(defun %refs-command (boundaries)
  (make-command
   :name "refs" :description (%summary "code.refs")
   :positionals (list (make-positional :key :name :name "name" :required-p t)
                      (make-positional :key :path :name "path" :required-p nil))
   :options (list (%limit-option 50) (%value "offset" "Skip this many results." :type :integer :min 0 :default 0) (%tx-option))
   :handler (lambda (invocation)
              (aitools.protocol.application:run-command-flow #'aitools.search.application:code-refs/k boundaries
                         :name (positional-value invocation :name)
                         :path (positional-value invocation :path)
                         :limit (option-value invocation :limit)
                         :offset (option-value invocation :offset)
                         :tx (option-value invocation :tx)
                         :root (option-value invocation :root)))))

(defun %overview-command (boundaries)
  (make-command
   :name "overview" :description (%summary "overview")
   :positionals (list (make-positional :key :path :name "path" :required-p nil))
   :options (list (%limit-option 30)
                  (%flag "no-ignore" "Include ignored files.")
                  (%tx-option))
   :handler (lambda (invocation)
              (aitools.protocol.application:run-command-flow #'aitools.search.application:overview/k boundaries
                         :path (positional-value invocation :path)
                         :limit (option-value invocation :limit)
                         :no-ignore (and (option-value invocation :no-ignore) t)
                         :tx (option-value invocation :tx)
                         :root (option-value invocation :root)))))
