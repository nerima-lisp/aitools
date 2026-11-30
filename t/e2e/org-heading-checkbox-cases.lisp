;;;; Org heading checkbox edit e2e properties.
;;;;
;;;; Trial counts: the checkbox property runs 2 aitools processes per trial (a
;;;; write and its undo) and the double-toggle property 3, so this suite sets
;;;; 6; the two boundary shapes run one process each, and the four Emacs-oracle
;;;; cases spawn Emacs and stay fixed.
(in-package #:aitools.e2e.test)

(eval-when (:load-toplevel :execute)
  ;; IT-EACH and IT-PROPERTY bypass DEFINE-ORG-CASE: resolve at load time.
  (ensure-binary-resolved))

(defun heading-edit-box (state) (ecase state (:on "[X]") (:off "[ ]") (:trans "[-]")))
(defun heading-edit-flip (state) (if (eq state :on) :off :on))
(defun heading-edit-on-count (boxes) (count-if (lambda (box) (eq box :on)) boxes))

(defun heading-edit-cookie (kind done total)
  (if (eq kind :percent)
      (format nil "[~D%]" (if (zerop total) 0 (floor (* done 100) total)))
      (format nil "[~D/~D]" done total)))

(defun heading-edit-changed-lines (before after)
  "One-based numbers of the lines that differ between BEFORE and AFTER."
  (loop for old in (org-line-strings before)
        for new in (org-line-strings after)
        for number from 1
        unless (string= old new) collect number))

(describe "aitools e2e org heading checkbox edits"
  ;; Both properties toggle a generated checkbox tree; around-each sets trials; slowest spec 6,166 ms (Emacs) here (2026-12-01).
  (cl-weave:around-each (next)
    (let ((cl-weave:*property-test-count* 6)) (funcall next)))

  (cl-weave:it-property "org checkbox toggle flips the item and recomputes ancestor cookies"
      ((titles (cl-weave:gen-list
                (cl-weave:gen-string :min-length 1 :max-length 6 :alphabet "abcXYZ")
                :min-length 6 :max-length 6))
       (count (cl-weave:gen-integer :min 1 :max 5))
       (nested-p (cl-weave:gen-boolean))
       (leaf (cl-weave:gen-integer :min 1 :max 5))
       (parent-box (cl-weave:gen-member '(:off :on :trans)))
       (child-box (cl-weave:gen-member '(:off :on)))
       (item-boxes (cl-weave:gen-list (cl-weave:gen-member '(:off :on :trans))
                                      :min-length 5 :max-length 5))
       (kind (cl-weave:gen-member '(:count :percent :none)))
       (stale (cl-weave:gen-integer :min 0 :max 8))
       (unrelated-p (cl-weave:gen-boolean))
       (unrelated-box (cl-weave:gen-member '(:off :on))))
    (let* ((n (min count 5))
           (k (min leaf n))
           (states (subseq item-boxes 0 n))
           (top (if nested-p (cons parent-box (subseq states 1)) states))
           (target (if nested-p (if (= k 1) 2 (1+ k)) k))
           (child-after (if (and nested-p (= target 2))
                            (heading-edit-flip child-box) child-box))
           (parent-after (if (and nested-p (= target 2)) child-after parent-box))
           (after (if nested-p
                      (cons parent-after
                            (loop for i from 2 to n
                                  for box in (subseq states 1)
                                  collect (if (= target (1+ i))
                                              (heading-edit-flip box) box)))
                      (loop for i from 1 to n
                            for box in states
                            collect (if (= target i) (heading-edit-flip box) box))))
           (before-cookie (if (eq kind :none)
                              ""
                              (heading-edit-cookie kind (heading-edit-on-count top) n)))
           (after-cookie (if (eq kind :none)
                             ""
                             (heading-edit-cookie kind (heading-edit-on-count after) n)))
           (heading-title (if (eq kind :none)
                              (first titles)
                              (format nil "~A ~A" (first titles) before-cookie)))
           (after-title (if (eq kind :none)
                            (first titles)
                            (format nil "~A ~A" (first titles) after-cookie)))
           (unrelated (when unrelated-p
                        (list (format nil "** DONE ~A" (nth 5 titles))
                              (format nil "  - ~A Unrelated"
                                      (heading-edit-box unrelated-box)))))
           (source (format nil "~{~A~%~}"
                           (cons (format nil "* TODO ~A" heading-title)
                                 (append
                                  (when nested-p
                                    (list (format nil "  - ~A ~A [~D/9]"
                                                  (heading-edit-box parent-box)
                                                  (second titles) stale)
                                          (format nil "    - ~A ~A"
                                                  (heading-edit-box child-box)
                                                  (third titles))))
                                  (loop for i from (if nested-p 2 1) to n
                                        for box in (if nested-p (subseq states 1) states)
                                        collect (format nil "  - ~A ~A"
                                                        (heading-edit-box box)
                                                        (nth i titles)))
                                  unrelated)))))
      (with-hp-workspace ("org checkbox edit" ws)
        (put ws "edit.org" source)
        (let* ((original (file-octets ws "edit.org"))
               (envelope (org-ok ws (heading-edit-args
                                     '("checkbox" "toggle") "--heading-path"
                                     (hp-json heading-title 1) "--item" (princ-to-string target))
                                 "org checkbox toggle"))
               (lines (org-line-strings (file-text ws "edit.org"))))
          (expect (jget envelope "changed") :to-be t)
          (expect (heading-edit-changed-lines source (file-text ws "edit.org"))
                  :to-equal (sort (remove-duplicates
                                   (append (unless (string= before-cookie after-cookie) (list 1))
                                           (when nested-p (list 2))
                                           (list (1+ target))))
                                  #'<))
          (expect (nth 0 lines) :to-equal
                  (format nil "* TODO ~A" after-title))
          (when nested-p
            (expect (nth 1 lines) :to-equal
                    (format nil "  - ~A ~A ~A" (heading-edit-box parent-after)
                            (second titles)
                            (heading-edit-cookie
                             :count (if (eq child-after :on) 1 0) 1))))
          (expect (nth target lines) :to-equal
                  (if (and nested-p (= target 2))
                      (format nil "    - ~A ~A" (heading-edit-box child-after)
                              (third titles))
                      (format nil "  - ~A ~A"
                              (heading-edit-box (heading-edit-flip (nth (1- k) top)))
                              (nth k titles))))
          (org-assert-undo-restores ws "edit.org" envelope original)))))

  (cl-weave:it-property "org checkbox double toggle is the identity and a parent item reports no change"
      ((boxes (cl-weave:gen-list (cl-weave:gen-member '(:off :on))
                                 :min-length 3 :max-length 3))
       (target (cl-weave:gen-integer :min 1 :max 3))
       (children (cl-weave:gen-integer :min 1 :max 2)))
    (let* ((target (min target 3))
           (states (subseq boxes 0 3))
           (flipped (let ((copy (copy-list states)))
                      (setf (nth (1- target) copy)
                            (heading-edit-flip (nth (1- target) copy)))
                      copy))
           (headline (lambda (boxes)
                       (format nil "* TODO Target ~A"
                               (heading-edit-cookie :count
                                                    (heading-edit-on-count boxes) 3))))
           (document (lambda (boxes)
                       (format nil "~{~A~%~}"
                               (cons (funcall headline boxes)
                                     (loop for box in boxes
                                           for index from 1
                                           collect (format nil "  - ~A Item~D"
                                                           (heading-edit-box box) index)))))))
      (with-hp-workspace ("org checkbox repeat and parent" ws)
        (put ws "edit.org" (funcall document states))
        (let ((original (file-octets ws "edit.org"))
              (arguments (heading-edit-args '("checkbox" "toggle") "--match" "/TODO"
                                            "--item" (princ-to-string target))))
          (org-ok ws arguments "org checkbox toggle")
          (expect (file-text ws "edit.org") :to-equal (funcall document flipped))
          (org-ok ws arguments "org checkbox toggle")
          (expect (file-octets ws "edit.org") :to-equalp original))
        (put ws "edit.org"
             (format nil "~{~A~%~}"
                     (cons (format nil "* TODO Target [0/1]")
                           (cons (format nil "  - [ ] Parent ~A"
                                         (heading-edit-cookie :count 0 children))
                                 (loop for index from 1 to children
                                       collect (format nil "    - [ ] Child ~D"
                                                       index))))))
        (let ((before (file-octets ws "edit.org"))
              (result (org-ok ws (heading-edit-args
                                  '("checkbox" "toggle") "--heading-path"
                                  (hp-json "Target [0/1]" 1) "--item" "1")
                              "org checkbox toggle")))
          (expect (jget result "changed") :to-be nil)
          (expect (file-octets ws "edit.org") :to-equalp before))))))

(describe "aitools e2e org heading checkbox boundaries"
  ;; The old examples' fixed shapes: a heading with no cookie must not gain one,
  ;; and an unrelated checkbox under a child heading must not change the cookie.
  (cl-weave:it-each (("a heading without a cookie gains none"
                       "* TODO Target~%  - [ ] Item~%" "1"
                       "* TODO Target~%  - [X] Item~%")
                      ("an unrelated checkbox under a child heading"
                       "* TODO Target [0%]~%  - [ ] Parent [0/1]~%    - [ ] Child~%** DONE Other~%  - [ ] Unrelated~%" "2"
                       "* TODO Target [100%]~%  - [X] Parent [1/1]~%    - [X] Child~%** DONE Other~%  - [ ] Unrelated~%"))
      "~A"
      (label before item after)
    (with-hp-workspace (label ws)
      (put ws "edit.org" (format nil before))
      (org-ok ws (heading-edit-args '("checkbox" "toggle") "--match" "/TODO" "--item" item)
              "org checkbox toggle")
      (expect (file-text ws "edit.org") :to-equal (format nil after)))))

(describe "aitools e2e org heading checkbox Emacs oracle"
  ;; Emacs spawns a process whose output is the expected value: a host fact that
  ;; cannot be generated, so these four stay plain ITs. A missing Emacs takes
  ;; ORACLE's counted skip.
  (cl-weave:it-each (("two-level parent matches Emacs"
                       "* TODO Target [0/1]~%  - [ ] Parent [0/1]~%    - [ ] Child~%" "Child" "2"
                       "* TODO Target [1/1]~%  - [X] Parent [1/1]~%    - [X] Child~%")
                      ("three-level parents match Emacs"
                       "* TODO Target [0/1]~%  - [ ] Outer [0/1]~%    - [ ] Inner [0/1]~%      - [ ] Child~%" "Child" "3"
                       "* TODO Target [1/1]~%  - [X] Outer [1/1]~%    - [X] Inner [1/1]~%      - [X] Child~%")
                      ("partially checked parents match Emacs"
                       "* TODO Target [0/1]~%  - [ ] Outer [0/1]~%    - [ ] Inner [0/2]~%      - [ ] One~%      - [ ] Two~%" "One" "3"
                       "* TODO Target [0/1]~%  - [-] Outer [0/1]~%    - [-] Inner [1/2]~%      - [X] One~%      - [ ] Two~%")
                      ("unchecked parent matches Emacs"
                       "* TODO Target [1/1]~%  - [X] Parent [1/1]~%    - [X] Child~%" "Child" "2"
                       "* TODO Target [0/1]~%  - [ ] Parent [0/1]~%    - [ ] Child~%"))
      "~A"
      (label before target item fixed)
    (with-hp-workspace (label ws)
      (put ws "emacs.org" (format nil before))
      (put ws "edit.org" (format nil before))
      (let ((expected
              (oracle ws '("emacs")
                      (format nil "emacs -Q --batch --eval '(progn (require (quote org)) (find-file \"emacs.org\") (org-mode) (goto-char (point-min)) (search-forward ~S) (beginning-of-line) (org-toggle-checkbox) (save-buffer))' && cat emacs.org"
                              target)
                      (octets (format nil fixed)) :octets t)))
        (org-ok ws (heading-edit-args '("checkbox" "toggle") "--match" "/TODO" "--item" item)
                "org checkbox toggle")
        (expect (file-octets ws "edit.org") :to-equalp expected)))))
