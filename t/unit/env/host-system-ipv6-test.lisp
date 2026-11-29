(in-package #:aitools.env.test)

(defun reference-ipv6 (groups)
  (let* ((runs
           (loop for start below 8
                 append (loop for end from (+ start 2) to 8
                              when (every (function zerop) (subseq groups start end))
                                collect (list start end))))
         (best
           (first
            (sort runs
                  (lambda (left right)
                    (let ((left-length (- (second left) (first left)))
                          (right-length (- (second right) (first right))))
                      (or (> left-length right-length)
                          (and (= left-length right-length)
                               (< (first left) (first right)))))))))
         (hex (mapcar (lambda (value) (format nil "~(~X~)" value)) groups)))
    (if best
        (format nil "~{~A~^:~}::~{~A~^:~}"
                (subseq hex 0 (first best))
                (subseq hex (second best)))
        (format nil "~{~A~^:~}" hex))))

(describe "IPv6 zero-run formatting"
  (cl-weave:it-property "compresses the first longest zero run in generated IPv6 groups"
      ((groups (cl-weave:gen-list
                (cl-weave:gen-one-of (cl-weave:gen-integer :min 0 :max 0)
                                     (cl-weave:gen-integer :min 1 :max 65535))
                :min-length 8 :max-length 8)))
    (expect (format-ipv6 groups) :to-equal (reference-ipv6 groups)))

  (it "covers every zero-group mask and explicit longest-run ties"
    (loop for mask below 256
          for groups = (loop for index below 8
                             collect (if (logbitp index mask) 0 (1+ index)))
          do (expect (format-ipv6 groups) :to-equal (reference-ipv6 groups)))
    (dolist (case (quote (((0 0 1 2 3 4 5 6) "::1:2:3:4:5:6")
                          ((1 0 0 2 0 0 3 4) "1::2:0:0:3:4")
                          ((1 0 0 2 0 0 0 3) "1:0:0:2::3")
                          ((1 2 3 4 5 6 0 0) "1:2:3:4:5:6::"))))
      (expect (format-ipv6 (first case)) :to-equal (second case)))))
