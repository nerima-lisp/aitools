(in-package #:aitools.workspace.test)

(describe "workspace boundary adapter edge cases"
  (it "requires environment and working-directory objects"
    (expect (handler-case (progn (make-workspace-boundaries) nil)
              (error () t))
            :to-be-truthy)
    (expect (handler-case
                (progn (make-workspace-boundaries
                        :environment (cl-boundary-kit:make-test-environment))
                       nil)
              (error () t))
            :to-be-truthy))
  (it "expands the common operation macro"
    (expect
     (nth-value
      1
      (macroexpand-1
       '(aitools.workspace.application::define-workspace-operation
         sample-operation :workspace-stat (path) "Return a sample entry.")))
     :to-be-truthy))
  (it-property "uses the default inline ordered mapper for generated values"
    ((left (cl-weave:gen-integer :min -100000 :max 100000))
     (right (cl-weave:gen-integer :min -100000 :max 100000)))
    (let ((boundaries
            (make-workspace-boundaries
             :list-directory (function identity) :stat (function identity)
             :read-link (function identity) :read-octets (function identity)
             :environment (cl-boundary-kit:make-test-environment)
             :working-directory
             (cl-boundary-kit:make-working-directory :get-fn (lambda () "/"))
             :home-directory (function identity))))
      (expect (host-call-with-ordered-mapper
               boundaries (lambda (mapper) (funcall mapper (function 1+) (list left right))))
              :to-equal (list (1+ left) (1+ right)))))
  (it-property "preserves positive processor counts and defaults non-positive counts"
 ((count (cl-weave:gen-integer :min -100000 :max 100000)))
 (expect (aitools.workspace.infrastructure::%processor-count-or-one count)
         :to-be (if (plusp count) count 1)))
 (it "defaults absent and non-positive boundary counts"
 (dolist (count (list nil -1 0 1))
  (expect (aitools.workspace.infrastructure::%processor-count-or-one count) :to-be 1)))
  (it-property "maps generated values inline when the processor count is one"
    ((left (cl-weave:gen-integer :min -100000 :max 100000))
     (right (cl-weave:gen-integer :min -100000 :max 100000)))
    (let* ((scan-thread (cl-concurrent-kit:current-thread))
           (processor-count-calls 0)
           (processor-count (function aitools.workspace.infrastructure:processor-count)))
      (cl-weave:with-mocked-functions
          (((symbol-function (quote aitools.workspace.infrastructure:processor-count))
            (lambda ()
              (if (eq (cl-concurrent-kit:current-thread) scan-thread)
                  (progn (incf processor-count-calls) 1)
                  (funcall processor-count)))))
        (expect (aitools.workspace.infrastructure:call-with-ordered-mapper
                 (lambda (mapper) (funcall mapper (function 1+) (list left right))))
                :to-equal (list (1+ left) (1+ right))))
      (expect processor-count-calls :to-be 1)))
  (it "returns NIL when opendir rejects a regular file"
      (aitools.test.support:call-with-temporary-directory
       (lambda (directory)
         (let ((path (concatenate (quote string) (namestring directory) "entry")))
           (with-open-file (stream (sb-ext:parse-native-namestring path)
                                   :direction :output)
             (write-string "entry" stream))
           (expect
            (multiple-value-list
             (aitools.workspace.infrastructure::%list-directory path))
            :to-equal (quote (nil nil nil)))))))
  (it "omits a directory entry when lstat fails"
      (aitools.test.support:call-with-temporary-directory
       (lambda (directory)
         (let ((path (concatenate (quote string) (namestring directory) "entry")))
           (with-open-file (stream (sb-ext:parse-native-namestring path)
                                   :direction :output)
             (write-string "entry" stream))
           (cl-weave:with-mocked-functions
            (((symbol-function (quote sb-posix:lstat))
              (lambda (pathname)
                (declare (ignore pathname))
                (error "mock lstat failure"))))
            (expect
             (multiple-value-list
              (aitools.workspace.infrastructure::%list-directory (namestring directory)))
             :to-equal (quote (nil t nil))))))))
  (it "returns NIL when fstat fails after opening a file"
    (aitools.test.support:call-with-temporary-directory
     (lambda (directory)
       (let ((path (concatenate 'string (namestring directory) "entry")))
         (with-open-file (stream (sb-ext:parse-native-namestring path)
                                 :direction :output)
           (write-string "entry" stream))
         (let* ((scan-thread (cl-concurrent-kit:current-thread))
                (fstat #'sb-posix:fstat))
           (cl-weave:with-mocked-functions
               (((symbol-function 'sb-posix:fstat)
                 (lambda (fd)
                   (if (eq (cl-concurrent-kit:current-thread) scan-thread)
                       (error "mock fstat failure")
                       (funcall fstat fd)))))
             (expect (aitools.workspace.infrastructure:read-regular-file-octets path)
                     :to-be nil)))))))
  (it-property "normalizes generated default host home directories"
    ((name (gen-string :min-length 1 :max-length 20 :alphabet "testabcXYZ09漢é")))
    (let* ((scan-thread (cl-concurrent-kit:current-thread))
           (user-home (function host-kit:user-home-directory))
           (home (format nil "/home/~A" name)))
      (cl-weave:with-mocked-functions
          (((symbol-function (quote host-kit:user-home-directory))
            (lambda (&rest arguments)
              (if (eq (cl-concurrent-kit:current-thread) scan-thread)
                  (sb-ext:parse-native-namestring (concatenate (quote string) home "/"))
                  (apply user-home arguments)))))
        (expect (aitools.workspace.infrastructure::%home-directory) :to-equal home)))))
(defun read-bounded-test-stream (size stat-size limit)
  (let ((offset 0))
    (multiple-value-bind (octets status)
        (aitools.workspace.infrastructure::%read-stream-octets
         nil stat-size limit
         :reader (lambda (buffer stream)
                   (declare (ignore stream))
                   (let ((count (min (length buffer) (- size offset))))
                     (dotimes (index count)
                       (setf (aref buffer index) (mod (+ offset index) 256)))
                     (incf offset count)
                     count)))
      (values octets status offset))))

(describe "workspace bounded stream reads"
  (it-property "accepts generated streams exactly at their limit"
    ((limit (cl-weave:gen-integer :min 0 :max 1024)))
    (multiple-value-bind (octets status read-count) (read-bounded-test-stream limit limit limit)
      (expect status :to-be nil)
      (expect (length octets) :to-be limit)
      (expect (loop for byte across octets for index from 0
                    always (= byte (mod index 256))) :to-be-truthy)
      (expect read-count :to-be limit)))
  (it-property "rejects generated streams one byte above the read limit"
    ((limit (cl-weave:gen-integer :min 0 :max 1024)))
    (multiple-value-bind (octets status read-count) (read-bounded-test-stream (1+ limit) limit limit)
      (expect octets :to-be nil)
      (expect status :to-be :too-large)
      (expect read-count :to-be (1+ limit))))
  (it-property "rejects generated file sizes above the limit before reading"
    ((limit (cl-weave:gen-integer :min 0 :max 1024)))
    (multiple-value-bind (octets status read-count) (read-bounded-test-stream (1+ limit) (1+ limit) limit)
      (expect octets :to-be nil)
      (expect status :to-be :too-large)
      (expect read-count :to-be 0)))
  (it "checks small byte limits on both sides of the boundary"
    (dolist (limit (list 0 1 3))
      (dolist (size (list limit (1+ limit)))
        (let ((offset 0))
          (multiple-value-bind (octets status)
              (aitools.workspace.infrastructure::%read-stream-octets
               nil 0 limit
               :reader (lambda (buffer stream)
                         (declare (ignore stream))
                         (let ((count (min (length buffer) (- size offset))))
                           (incf offset count)
                           count)))
            (if (= size limit)
                (progn (expect (length octets) :to-be size)
                       (expect status :to-be nil))
                (progn (expect octets :to-be nil)
                       (expect status :to-be :too-large)))))))))

(describe "workspace bounded growing streams"
  (it-property "stops far larger streams after one byte past the limit"
    ((limit (cl-weave:gen-integer :min 0 :max 1024)))
    (multiple-value-bind (octets status read-count)
        (read-bounded-test-stream (+ limit 8192) limit limit)
      (expect octets :to-be nil)
      (expect status :to-be :too-large)
      (expect read-count :to-be (1+ limit)))))

(describe "workspace bounded stream limit boundary"
  (it "stops a much larger stream at four bytes when the limit is three"
    (multiple-value-bind (octets status read-count)
        (read-bounded-test-stream 8195 3 3)
      (expect octets :to-be nil)
      (expect status :to-be :too-large)
      (expect read-count :to-be 4))))

(describe "workspace boundary adapter finite cases"
  (it "preserves repeated values in the default mapper"
    (let ((boundaries
            (make-workspace-boundaries
             :list-directory #'identity :stat #'identity :read-link #'identity
             :read-octets #'identity
             :environment (cl-boundary-kit:make-test-environment)
             :working-directory (cl-boundary-kit:make-working-directory :get-fn (lambda () "/"))
             :home-directory #'identity)))
      (expect (host-call-with-ordered-mapper
               boundaries (lambda (mapper) (funcall mapper #'1+ '(1 1))))
              :to-equal '(2 2))))
  (it "preserves the first processor count above one"
    (expect (aitools.workspace.infrastructure::%processor-count-or-one 2) :to-be 2))
  (it "checks stream endpoints and oversized stat before reading"
    (dolist (limit '(0 1 1024))
      (multiple-value-bind (octets status read-count)
          (read-bounded-test-stream limit limit limit)
        (expect (length octets) :to-be limit)
        (expect status :to-be nil)
        (expect read-count :to-be limit))
      (progn
        (multiple-value-bind (octets status read-count)
            (read-bounded-test-stream (1+ limit) limit limit)
          (expect octets :to-be nil)
          (expect status :to-be :too-large)
          (expect read-count :to-be (1+ limit)))
        (multiple-value-bind (octets status read-count)
            (read-bounded-test-stream (1+ limit) (1+ limit) limit)
          (expect octets :to-be nil)
          (expect status :to-be :too-large)
          (expect read-count :to-be 0))))))
