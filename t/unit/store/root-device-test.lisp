(in-package #:aitools.store.test)

(describe "store workspace root compared with the filesystem root"
  (it-each (("work/file" :called) ("/dev/null" :called) ("work" :refused))
      "takes ~A for the filesystem root: ~A"
      (stands-in expected)
    (call-with-temp-store
     (lambda (store)
       (put-file store "file" "data")
       (let* ((root (store-root store))
              (stat (sb-posix:stat (cond ((string= stands-in "work") root)
                                         ((string= stands-in "/dev/null") stands-in)
                                         (t (disk-path store "file")))))
              (device (sb-posix:stat-dev (sb-posix:stat root))))
         (expect (and (= device (sb-posix:stat-dev stat)) t)
                 :to-be (and (string/= stands-in "/dev/null") t))
         (expect (cl-weave:with-mocked-functions
                     (((symbol-function 'sb-posix:stat)
                       (lambda (path &optional into) (declare (ignore path into)) stat)))
                   (handler-case
                       (aitools.store.infrastructure::%call-with-parent
                        root (disk-path store "file")
                        (lambda (fd name) (declare (ignore fd name)) :called))
                     (store-io-error () :refused)))
                 :to-be expected))))))
