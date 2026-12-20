;;;;
;;;; The production text boundary operations read regular files. Each read opens with
;;;; O_NONBLOCK and checks the type with fstat on the open descriptor, so a
;;;; FIFO or device named by an agent is refused instead of blocking the
;;;; process, and the checked file is the one read (no stat-then-open window).
;;;; Paths stay native strings (no CL pathname parsing), so names with `*`,
;;;; `?`, `[`, or `\` work. Bytes come out of read(2) directly into a buffer
;;;; sized from fstat, with no intervening fd-stream and its per-file input
;;;; buffer, so a whole-file read allocates about one byte of heap per input
;;;; byte instead of an order of magnitude more.
(in-package #:aitools.text.infrastructure)

(defconstant +read-buffer-size+ 65536)

(defun %posix-read (fd sap count &optional (read-function #'sb-posix:read))
  "read(2) of at most COUNT bytes into SAP, retrying interrupted calls. Other syscall errors propagate."
  (loop
    (handler-case (return (funcall read-function fd sap count))
      (sb-posix:syscall-error (condition)
        (unless (= (sb-posix:syscall-errno condition) sb-posix:eintr)
          (error condition))))))

(defun %read-fully (fd buffer start count)
  "Read up to COUNT bytes into BUFFER at START through read(2), looping over
short reads until COUNT bytes are in hand or end of file is reached. Return
the number of bytes read; a result below COUNT means end of file, since each
short read below that was already followed up to the next zero-length read."
  (let ((got 0))
    (sb-sys:with-pinned-objects (buffer)
      (loop while (< got count)
            for n = (%posix-read fd
                                 (sb-sys:sap+ (sb-sys:vector-sap buffer) (+ start got))
                                 (- count got))
            while (plusp n)
            do (incf got n)))
    got))

(defun %shrink (buffer count)
  "BUFFER when it already holds exactly COUNT bytes, else its COUNT-byte prefix."
  (if (= count (length buffer)) buffer (subseq buffer 0 count)))

(defun %call-with-regular-file (path function)
  "Call FUNCTION with an open descriptor and the fstat size when PATH is (or
links to) a regular file and return its values. Otherwise return NIL without
calling it, with a second value :UNREADABLE when PATH exists but could not be
opened or examined (EACCES and the like): only ENOENT and ENOTDIR mean the
file is not there. A NUL names no file: open(2) would stop the name there and
read another file."
  (when (find (code-char 0) path)
    (return-from %call-with-regular-file nil))
  (let ((fd (handler-case (sb-posix:open path (logior sb-posix:o-rdonly sb-posix:o-nonblock))
              (sb-posix:syscall-error (condition)
                (return-from %call-with-regular-file
                  (if (member (sb-posix:syscall-errno condition) (list sb-posix:enoent sb-posix:enotdir))
                      nil
                      (values nil :unreadable))))
              ;; A name the file system encoding cannot represent names no file.
              (error () (return-from %call-with-regular-file nil)))))
    (unwind-protect
         (let ((stat (handler-case (sb-posix:fstat fd)
                       (sb-posix:syscall-error () (return-from %call-with-regular-file (values nil :unreadable))))))
           (when (sb-posix:s-isreg (sb-posix:stat-mode stat))
             (funcall function fd (sb-posix:stat-size stat))))
      (sb-posix:close fd))))

(defun %read-grown (head fd first-byte &optional max-bytes)
  "Concatenate HEAD, the first byte already read past its fstat size, and the
rest of FD. When MAX-BYTES is given, stop after observing its first excess
byte and return (VALUES NIL :TOO-LARGE); otherwise read through EOF."
  (let ((chunks (list head)) (total (length head)))
    (let ((probe (make-array 1 :element-type '(unsigned-byte 8))))
      (setf (aref probe 0) first-byte)
      (push probe chunks)
      (incf total 1))
    (when (and max-bytes (> total max-bytes))
      (return-from %read-grown (values nil :too-large)))
    (loop
      (let* ((capacity (if max-bytes
                           (min +read-buffer-size+ (- (1+ max-bytes) total))
                           +read-buffer-size+))
             (chunk (make-array capacity :element-type '(unsigned-byte 8)))
             (n (%read-fully fd chunk 0 capacity)))
        (when (and max-bytes (> (+ total n) max-bytes))
          (return-from %read-grown (values nil :too-large)))
        (when (plusp n)
          (push (%shrink chunk n) chunks)
          (incf total n))
        (when (< n capacity) (return))))
    (let ((result (make-array total :element-type '(unsigned-byte 8))) (offset 0))
      (dolist (chunk (nreverse chunks) result)
        (replace result chunk :start1 offset)
        (incf offset (length chunk))))))

(defun %read-all (fd size &optional head &key max-bytes)
  "Every byte of the regular file behind FD, whose fstat size is SIZE, after
HEAD, the bytes already read from its start (none by default). With MAX-BYTES,
refuse an oversized fstat size before allocation and stop after reading at
most MAX-BYTES plus one byte if the file grows. Growth beyond the limit returns
(VALUES NIL :TOO-LARGE); unbounded reads retain the existing EOF behavior."
  (let ((start (if head (length head) 0)))
    (when (and max-bytes (> (max size start) max-bytes))
      (return-from %read-all (values nil :too-large)))
    (let* ((buffer (make-array (max size start) :element-type '(unsigned-byte 8)))
           (got (+ start (%read-fully fd buffer start (- (length buffer) start)))))
      (when head (replace buffer head))
      (if (< got size)
          (%shrink buffer got)
          (let* ((probe (make-array 1 :element-type '(unsigned-byte 8)))
                 (extra (%read-fully fd probe 0 1)))
            (if (zerop extra)
                buffer
                (if (and max-bytes (>= got max-bytes))
                    (values nil :too-large)
                    (%read-grown buffer fd (aref probe 0) max-bytes)))))))
)

(defun %file-size (path)
  (%call-with-regular-file path (lambda (fd size) (declare (ignore fd)) size)))

(defun %read-prefix (path count)
  (%call-with-regular-file path
                           (lambda (fd size)
                             (declare (ignore size))
                             (let* ((buffer (make-array count :element-type '(unsigned-byte 8)))
                                    (got (%read-fully fd buffer 0 count)))
                               (%shrink buffer got)))))

(defun %read-sniff-prefix (fd size count)
  (let* ((capacity (min count size))
         (buffer (make-array capacity :element-type '(unsigned-byte 8)))
         (used (%read-fully fd buffer 0 capacity)))
    (when (< used capacity)
      (return-from %read-sniff-prefix (%shrink buffer used)))
    (loop while (< used count)
          do (let ((probe (make-array 1 :element-type '(unsigned-byte 8))))
               (when (zerop (%read-fully fd probe 0 1))
                 (return))
               (let* ((new-capacity (min count (max (1+ used) (* 2 (max 1 capacity)))))
                      (expanded (make-array new-capacity :element-type '(unsigned-byte 8))))
                 (replace expanded buffer :end2 used)
                 (setf (aref expanded used) (aref probe 0)
                       buffer expanded capacity new-capacity)
                 (incf used)
                 (let ((read (%read-fully fd buffer used (- capacity used))))
                   (incf used read)
                   (when (< used capacity) (return))))))
    (%shrink buffer used)))

(defun %read-sniffed (path count continue-p &key max-bytes)
  (%call-with-regular-file path
                           (lambda (fd size)
                             (let* ((read-count (if max-bytes (min count (1+ max-bytes)) count))
                                    (prefix (%read-sniff-prefix fd size read-count))
                                    (continue (funcall continue-p prefix size)))
                               (cond ((not continue) prefix)
                                     ((and max-bytes (> (length prefix) max-bytes))
                                      (values nil :too-large))
                                     ((= (length prefix) read-count)
                                      (%read-all fd size prefix :max-bytes max-bytes))
                                     (t prefix))))))

(defun %read-octets (path &key max-bytes)
  (%call-with-regular-file path
                           (lambda (fd size)
                             (%read-all fd size nil :max-bytes max-bytes))))

(defun %read-range (path start end)
  "(VALUES octets size): the bytes [START, END) of PATH clamped to its fstat
size, read after one lseek so nothing before START is read."
  (%call-with-regular-file path
                           (lambda (fd size)
                             (let* ((end (min end size))
                                    (start (min start end))
                                    (buffer (make-array (- end start) :element-type '(unsigned-byte 8))))
                               (when (plusp start)
                                 (sb-posix:lseek fd start sb-posix:seek-set))
                               (values (%shrink buffer (%read-fully fd buffer 0 (length buffer))) size)))))

(defun %call-with-chunks (path chunk-size function)
  (%call-with-regular-file path
                           (lambda (fd size)
                             (declare (ignore size))
                             (loop
                               (let* ((buffer (make-array chunk-size :element-type '(unsigned-byte 8)))
                                      (n (%read-fully fd buffer 0 chunk-size)))
                                 (when (zerop n) (return))
                                 (when (eq (funcall function (%shrink buffer n)) :stop) (return))
                                 (when (< n chunk-size) (return))))
                             t)))

(defun make-host-text-source ()
  "The production boundary context over the real filesystem."
  (cl-boundary-kit:make-boundary-context
   :text-file-size (function %file-size)
   :text-read-prefix (function %read-prefix)
   :text-read-octets (function %read-octets)
   :text-call-with-chunks (function %call-with-chunks)
   :text-read-sniffed (function %read-sniffed)
   :text-read-range (function %read-range)))
