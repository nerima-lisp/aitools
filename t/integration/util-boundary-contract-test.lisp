(in-package #:aitools.util.test)

(defun %util-source-directory ()
  (merge-pathnames "src/"
                   (asdf:system-source-directory "aitools/feature/util")))

(defun %util-lisp-files (directory)
  (append
   (remove-if-not (lambda (pathname)
                    (string-equal (or (pathname-type pathname) "") "lisp"))
                  (uiop:directory-files directory))
   (mapcan #'%util-lisp-files (uiop:subdirectories directory))))

(defun %util-production-files ()
  (cons (merge-pathnames "util.asd"
                         (asdf:system-source-directory "aitools/feature/util"))
        (%util-lisp-files (%util-source-directory))))

(defun %util-boundary-keys-in-form (form)
  (when (consp form)
    (append
     (when (and (eq (first form) 'cl-boundary-kit:boundary-context-require)
                (keywordp (third form)))
       (list (third form)))
     (%util-boundary-keys-in-form (car form))
     (%util-boundary-keys-in-form (cdr form)))))

(defun %util-required-boundary-keys ()
  (let ((keys '())
        (*package* (find-package '#:aitools.util.application))
        (*read-eval* nil)
        (eof (gensym "EOF")))
    (dolist (file (%util-lisp-files
                   (merge-pathnames "application/" (%util-source-directory))))
      (with-open-file (stream file)
        (loop for form = (read stream nil eof)
              until (eq form eof)
              do (setf keys
                       (nconc keys (%util-boundary-keys-in-form form))))))
    (remove-duplicates keys :test #'eq)))

(describe "aitools util boundary contract"
  (it "rejects legacy util adapter names and files"
    (let* ((source-files (%util-production-files))
           (legacy-adapter-symbols
             (list (concatenate (quote string) "util-" "port" "s")
                   (concatenate (quote string) "make-util-" "port" "s")
                   (concatenate (quote string) "make-util-" "port" "s-from-boundaries")
                   (concatenate (quote string) "make-production-util-" "port" "s")))
           (legacy-adapter-symbol-files
             (loop for file in source-files
                   when (some (lambda (symbol)
                                (search symbol (uiop:read-file-string file)
                                        :test #'char-equal))
                              legacy-adapter-symbols)
                     collect file))
           (legacy-adapter-files
             (remove-if-not (lambda (file)
                              (string-equal (or (pathname-name file) "")
                                            (concatenate (quote string) "port" "s")))
                            source-files)))
      (expect source-files :to-be-truthy)
      (expect legacy-adapter-symbol-files :to-equal nil)
      (expect legacy-adapter-files :to-equal nil)))

  (it "registers each capability required by util application"
    (let* ((required-keys (%util-required-boundary-keys))
           (expected-keys
             (list :util-random-octets :util-uuid-v4 :util-unix-ms
                   :util-read-file-octets :util-read-stdin-octets
                   :util-workspace-host :util-open-store))
           (workspace-host (cl-boundary-kit:make-boundary-context))
           (open-store (function identity))
           (boundaries
             (aitools.util.composition::make-util-dependencies
              :workspace-host workspace-host :open-store open-store)))
      (expect required-keys :to-be-truthy)
      (expect (length required-keys) :to-be (length expected-keys))
      (expect (every (lambda (key) (member key required-keys)) expected-keys)
              :to-be t)
      (expect (every (lambda (key) (member key expected-keys)) required-keys)
              :to-be t)
      (expect (cl-boundary-kit:boundary-context-require
               boundaries :util-workspace-host)
              :to-equal workspace-host)
      (expect (cl-boundary-kit:boundary-context-require
               boundaries :util-open-store)
              :to-equal open-store)
      (dolist (key (remove :util-workspace-host
                           (remove :util-open-store expected-keys)))
        (expect (functionp
                 (cl-boundary-kit:boundary-context-require boundaries key))
                :to-be t)))))

(describe "aitools.util.infrastructure os-random-source"
  (it-property "returns requested byte lengths and bounded random integers"
      ((size (gen-integer :min 0 :max 128))
       (limit (gen-integer :min 2 :max 10000)))
    (let ((source (aitools.util.infrastructure::make-os-random-source)))
      (unwind-protect
           (let ((bytes (cl-boundary-kit:random-source-bytes source size))
                 (number (cl-boundary-kit:random-source-random source limit)))
             (expect (length bytes) :to-be size)
             (expect (and (integerp number) (<= 0 number) (< number limit)) :to-be t))
        (when (aitools.util.infrastructure::%os-random-stream source)
          (close (aitools.util.infrastructure::%os-random-stream source))))))
  (it "handles minimum and large limits around machine-word boundaries"
    (let ((source (aitools.util.infrastructure::make-os-random-source)))
      (unwind-protect
           (progn
             (expect (cl-boundary-kit:random-source-random source 1) :to-be 0)
             (dolist (limit (list (1- (expt 2 64)) (expt 2 64) (1+ (expt 2 64))
                                  (1- (expt 2 100)) (expt 2 100) (1+ (expt 2 100))))
               (let ((number (cl-boundary-kit:random-source-random source limit)))
                 (expect (and (integerp number) (<= 0 number) (< number limit)) :to-be t))))
        (when (aitools.util.infrastructure::%os-random-stream source)
          (close (aitools.util.infrastructure::%os-random-stream source))))))
  (it-property "returns generated device bytes in sequence across draws"
      ((bytes (cl-weave:gen-list (gen-integer :min 0 :max 255)
                                  :min-length 256 :max-length 256))
       (split (gen-integer :min 0 :max 256)))
    (aitools.test.support:call-with-temporary-directory
     (lambda (directory)
       (let* ((path (uiop:native-namestring (merge-pathnames "random.bin" directory)))
              (aitools.util.infrastructure::+urandom-path+ path)
              (source (aitools.util.infrastructure::make-os-random-source)))
         (aitools.test.support:write-bytes
          path (coerce bytes (quote (vector (unsigned-byte 8)))))
         (unwind-protect
              (progn
                (expect (coerce (cl-boundary-kit:random-source-bytes source split) (quote list))
                        :to-equal (subseq bytes 0 split))
                (expect (coerce (cl-boundary-kit:random-source-bytes source (- 256 split)) (quote list))
                        :to-equal (subseq bytes split)))
           (when (aitools.util.infrastructure::%os-random-stream source)
             (close (aitools.util.infrastructure::%os-random-stream source))))))
     :prefix "aitools-process")))

(describe "aitools.util.infrastructure os-random-source errors"
  (it "reports a short read when its source reaches EOF"
    (let* ((aitools.util.infrastructure::+urandom-path+ "/dev/null")
           (source (aitools.util.infrastructure::make-os-random-source)))
      (unwind-protect
           (expect
            (handler-case
                (progn
                  (cl-boundary-kit:random-source-random source 2)
                  "no error")
              (error (condition) (princ-to-string condition)))
            :to-contain "short read from /dev/null")
        (when (aitools.util.infrastructure::%os-random-stream source)
          (close (aitools.util.infrastructure::%os-random-stream source)))))))
