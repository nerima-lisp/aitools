;;;; Org heading edit e2e properties.
;;;;
;;;; Trial counts: the priority and rename properties run 4 aitools processes
;;;; per trial and the tag property 6 (three writes and three undos), so this
;;;; suite sets 6; the four selection shapes run one process each.
(in-package #:aitools.e2e.test)

(eval-when (:load-toplevel :execute)
  ;; IT, IT-EACH and IT-PROPERTY bypass DEFINE-ORG-CASE: resolve at load time.
  (ensure-binary-resolved))

(defun heading-edit-args (operation &rest arguments)
  (org-write-time-args (append (list "org") operation (list "edit.org") arguments)))

(defun heading-edit-check (ws source node expected command arguments)
  "Run ARGUMENTS on SOURCE, assert only NODE's line changed to EXPECTED, then undo."
  (put ws "edit.org" source)
  (let* ((before (file-octets ws "edit.org"))
         (envelope (org-ok ws arguments command))
         (after (file-text ws "edit.org")))
    (org-assert-only-line-changed node source after)
    (expect (nth (1- (node-line node)) (org-line-strings after)) :to-equal expected)
    (org-assert-undo-restores ws "edit.org" envelope before)))

(describe "aitools e2e org heading edits"
  ;; Shared around-each: every property trial here runs 4 or 6 CLI processes; slowest spec 4,365 ms here (2026-12-01).
  (cl-weave:around-each (next)
    (let ((cl-weave:*property-test-count* 6)) (funcall next)))

  (cl-weave:it-property "org priority set and delete change only the addressed duplicate heading"
      ((title (cl-weave:gen-string :min-length 1 :max-length 6 :alphabet "abcXYZ"))
       (priority (cl-weave:gen-member '("A" "B" "C"))))
    (multiple-value-bind (source nodes)
        (org-make-tree (list (list :level 1 :title title :todo "DONE")
                             (list :level 1 :title title :todo "TODO"))
                       :preamble '("#+TODO: TODO | DONE"))
      (let* ((target (second nodes))
             (base (org-heading-line-text 1 title :todo "TODO"))
             (set-line (org-heading-line-text 1 title :todo "TODO"
                                             :priority (format nil "[#~A]" priority))))
        (with-hp-workspace ("org priority edits" ws)
          (heading-edit-check ws source target set-line "org priority set"
                              (heading-edit-args '("priority" "set") "--heading-path"
                                                 (org-path-json target) "--priority" priority))
          (heading-edit-check ws (org-replace-first source base set-line)
                              target base "org priority delete"
                              (heading-edit-args '("priority" "delete") "--heading-path"
                                                 (org-path-json target)))))))

  (cl-weave:it-property "org tag edits change only the addressed heading and deduplicate"
      ((titles (cl-weave:gen-list
                (cl-weave:gen-string :min-length 1 :max-length 6 :alphabet "abcXYZ")
                :min-length 4 :max-length 4)))
    (let ((parent (first titles)) (target (second titles))
          (inherited (format nil "i~A" (third titles)))
          (first (format nil "a~A" (third titles)))
          (second (format nil "b~A" (fourth titles)))
          (keep (format nil "k~A" (fourth titles))))
      (labels ((check (ws tags new-tags operation tag-text command)
                 (multiple-value-bind (source nodes)
                     (org-make-tree
                      (list (list :level 1 :title parent :tags (list inherited))
                            (list :level 2 :title target :todo "TODO" :tags tags))
                      :preamble '("#+TODO: TODO | DONE"))
                   (heading-edit-check
                    ws source (second nodes)
                    (org-heading-line-text 2 target :todo "TODO" :tags new-tags) command
                    (heading-edit-args operation "--heading-path"
                                       (org-path-json (second nodes)) "--tags" tag-text)))))
        (with-hp-workspace ("org tag edits" ws)
          (check ws nil (list first second) '("tags" "add")
                 (format nil "~A,~A,~A" first second second) "org tags add")
          (check ws (list first first keep) (list keep) '("tags" "remove")
                 (format nil "~A,~A" first inherited) "org tags remove")
          (check ws (list first second) (list second first) '("tags" "replace")
                 (format nil "~A,~A" second first) "org tags replace")))))

  (cl-weave:it-property "org heading rename retains TODO priority tags and cookies"
      ((titles (cl-weave:gen-list
                (cl-weave:gen-string :min-length 1 :max-length 6 :alphabet "abcXYZ")
                :min-length 2 :max-length 2))
       (priority (cl-weave:gen-member '("A" "B" "C")))
       (old-done (cl-weave:gen-integer :min 0 :max 2))
       (old-total (cl-weave:gen-integer :min 1 :max 3))
       (new-done (cl-weave:gen-integer :min 0 :max 4))
       (new-total (cl-weave:gen-integer :min 5 :max 9)))
    (let* ((old (first titles))
           ;; The "N" prefix keeps the new title distinct from the old one, so
           ;; the first rename always changes the heading line.
           (new (format nil "N~A" (second titles)))
           (tags (list (format nil "a~A" old) (format nil "b~A" new)))
           (old-cookie (format nil "[~D/~D]" (min old-done old-total) old-total))
           (new-cookie (format nil "[~D/~D]" new-done new-total)))
      (multiple-value-bind (source nodes)
          (org-make-tree (list (list :level 1 :title (format nil "~A ~A" old old-cookie)
                                     :todo "TODO" :priority (format nil "[#~A]" priority)
                                     :tags tags))
                         :preamble '("#+TODO: TODO | DONE"))
        (labels ((check (ws cookie title)
                   (heading-edit-check
                    ws source (first nodes)
                    (org-heading-line-text 1 (format nil "~A ~A" new cookie)
                                           :todo "TODO"
                                           :priority (format nil "[#~A]" priority)
                                           :tags tags)
                    "org heading rename"
                    (heading-edit-args '("heading" "rename") "--heading-path"
                                       (org-path-json (first nodes)) "--title" title))))
          (with-hp-workspace ("org heading rename" ws)
            (check ws old-cookie new)
            (check ws new-cookie (format nil "~A ~A" new new-cookie))))))))

(describe "aitools e2e org heading edit selections"
  ;; Four fixed shapes, one CLI process each.
  (cl-weave:it-each (("an absent TODO keyword" "org priority set" "selection.no-match"
                       (("priority" "set") "--match" "/DONE" "--priority" "A"))
                      ("an ambiguous --match" "org tags add" "selection.ambiguous"
                       (("tags" "add") "--match" "/TODO" "--tags" "x"))
                      ("an absent heading title" "org heading rename" "selection.no-match"
                       (("heading" "rename") "--heading-path"
                        "[{\"title\":\"Missing\",\"index\":1}]" "--title" "New"))
                      ("a checkbox item past the end" "org checkbox toggle" "selection.no-match"
                       (("checkbox" "toggle") "--heading-path"
                        "[{\"title\":\"One\",\"index\":1}]" "--item" "2")))
      "org heading edit reports ~A"
      (label command code arguments)
    (with-hp-workspace (label ws)
      (put ws "edit.org"
           (format nil "#+TODO: TODO | DONE~%* TODO One~%  - [ ] Item~%* TODO Two~%"))
      (let ((before (file-octets ws "edit.org")))
        (org-error ws (apply #'heading-edit-args arguments) command code)
        (expect (file-octets ws "edit.org") :to-equalp before)))))
