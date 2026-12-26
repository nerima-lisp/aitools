(in-package #:aitools.org.infrastructure)

(defun %org-selection-failure (kind message)
  (%failure kind message))

(defun %child-headlines (node)
  (loop for child in (org-kit:node-children node)
        if (eq (org-kit:node-type child) :headline) collect child
        else append (%child-headlines child)))

(defun %heading-at-path (engine entries)
  "The headline that ENTRIES (ORG-HEADING-PATH-ENTRY list) names, or NIL with
a reason. Titles and one-based indices follow ORG-KIT:NODE-HEADING-PATH, so a
`heading_path` reported by `org query` resolves to the headline it came from."
  (let ((parent (org-kit:document-root engine)))
    (dolist (entry entries parent)
      (let* ((title (aitools.org.domain:org-heading-path-entry-title entry))
             (index (aitools.org.domain:org-heading-path-entry-index entry))
             (same-title (remove-if-not
                          (lambda (child) (string= (org-kit:node-property child :raw-value "") title))
                          (%child-headlines parent))))
        (cond ((null same-title)
               (return (values nil (format nil "no heading titled ~S at this level of --heading-path" title))))
              ((> index (length same-title))
               (return (values nil (format nil "--heading-path index ~D is out of range: ~D heading~:P titled ~S at this level"
                                           index (length same-title) title)))))
        (setf parent (nth (1- index) same-title))))))

(defun %selector-failure (options)
  "A failure unless OPTIONS carries exactly one non-empty selector. An option
counts as given when it was passed at all, so an empty value is not absent."
  (let ((match (getf options :match))
        (heading-path (getf options :heading-path)))
    (cond
      ((and match heading-path)
       (%failure :argument "--match and --heading-path are mutually exclusive"))
      ((not (or match heading-path))
       (%failure :argument "exactly one of --match and --heading-path is required"))
      ((and match (not (and (stringp match) (plusp (length match)))))
       (%failure :argument "--match must be a non-empty string"))
      ((and heading-path (not (and (stringp heading-path) (plusp (length heading-path)))))
       (%failure :argument "--heading-path must be a non-empty string")))))

(defun %org-select-heading-node (engine options reference)
  "Resolve the single heading OPTIONS selects, by :HEADING-PATH or else :MATCH
at REFERENCE time. Return (values heading nil), or (values nil failure)."
  (let ((match (getf options :match))
        (heading-path (getf options :heading-path)))
    (cond
      (heading-path
       (multiple-value-bind (entries reason) (aitools.org.domain:parse-org-heading-path heading-path)
         (if reason
             (values nil (%failure :argument (format nil "--heading-path is invalid: ~A" reason)))
             (multiple-value-bind (heading missing) (%heading-at-path engine entries)
               (if heading
                   (values heading nil)
                   (values nil (%org-selection-failure :selection-no-match missing)))))))
      (t
       (handler-case (let ((matches (org-kit:query-match-at engine match reference)))
                       (cond
                         ((null matches) (values nil (%org-selection-failure :selection-no-match "no heading matches --match")))
                         ((cdr matches) (values nil (%org-selection-failure :selection-ambiguous "more than one heading matches --match")))
                         (t (values (first matches) nil))))
         (org-kit:org-resource-limit-error ()
           (values nil (%failure :too-large "Org selection exceeded a resource limit")))
         (org-kit:org-query-error (condition)
           (values nil (%query-syntax-failure match condition)))
         (org-kit:org-kit-error ()
           (values nil (%failure :internal "Org selection failed"))))))))

(defun %org-selected-heading (engine options)
  (let ((failure (%selector-failure options)))
    (when failure
      (return-from %org-selected-heading (values nil nil nil failure))))
  (multiple-value-bind (at context reference failure)
      (%explicit-time-values (getf options :at) (getf options :tz) (getf options :dst-policy))
    (when failure
      (return-from %org-selected-heading (values nil nil nil failure)))
    (multiple-value-bind (heading failure)
        (%org-select-heading-node engine options reference)
      (if failure
          (values nil nil nil failure)
          (values heading at context nil)))))

(defun %org-edit-condition-failure (condition)
  (case (org-kit:org-edit-error-reason condition)
    (:ambiguous-target (%failure :selection-ambiguous "the selected Org value is ambiguous"))
    (:target-not-found (%failure :not-found "the selected Org value does not exist"))
    (:invalid-value (%failure :argument "an Org edit argument is invalid"))
    (:blocked (%failure :syntax "the selected TODO entry is blocked"))
    (otherwise (%failure :internal "Org edit failed"))))

(defun %org-kind-keyword (kind)
  (cond
    ((and (stringp kind) (string= kind "scheduled")) :scheduled)
    ((and (stringp kind) (string= kind "deadline")) :deadline)
    ((and (stringp kind) (string= kind "closed")) :closed)))

(defun %org-kind-name (kind)
  (case kind
    (:scheduled "scheduled")
    (:deadline "deadline")
    (:closed "closed")))

(defun %planning-markers (kind)
  (case kind
    (:scheduled "SCHEDULED:")
    (:deadline "DEADLINE:")
    (:closed "CLOSED:")))

(defun %heading-section (heading)
  (find :section (org-kit:node-children heading) :key #'org-kit:node-type))

(defun %heading-planning-node (heading)
  (let ((section (%heading-section heading)))
    (when section
      (find :planning (org-kit:node-children section) :key #'org-kit:node-type))))

(defun %planning-horizontal-space-p (character)
  (member character '(#\Space #\Tab)))

(defun %planning-line-marker (source start end)
  (let ((offset (position-if-not #'%planning-horizontal-space-p source :start start :end end)))
    (when offset
      (loop for marker in '("SCHEDULED:" "DEADLINE:" "CLOSED:")
            for marker-end = (+ offset (length marker))
            when (and (<= marker-end end)
                      (string-equal marker source :start2 offset :end2 marker-end))
              return (values marker offset)))))

(defun %planning-marker-count (engine heading marker)
  "Return how often MARKER occurs on the planning line of HEADING and, when it
is repeated, the source offset of its second occurrence."
  (let ((section (%heading-section heading)))
    (unless section
      (return-from %planning-marker-count 0))
    (let* ((source (org-kit:document-text engine))
           (start (org-kit:node-begin section))
           (end (org-kit:node-end section))
           (line-end (or (position #\Newline source :start start :end end) end))
           (line-start (nth-value 1 (%planning-line-marker source start line-end))))
      (unless line-start
        (return-from %planning-marker-count 0))
      (loop with position = line-start
            with repeated = nil
            for found = (search marker source :start2 position :end2 line-end :test #'char-equal)
            while found
            count t into total
            when (= total 2) do (setf repeated found)
            do (setf position (+ found (length marker)))
            finally (return (values total repeated))))))

(defun %planning-syntax-failure (engine offset message)
  (multiple-value-bind (line column) (org-kit:offset-line-column engine offset)
    (%failure :syntax message :line line :column column :offset offset)))

(defun %planning-duplicate-failure (engine heading kind)
  (let* ((marker (%planning-markers kind))
         (offset (nth-value 1 (%planning-marker-count engine heading marker))))
    (when offset
      (%planning-syntax-failure
       engine offset (format nil "the planning line of the selected heading repeats ~A" marker)))))

(defun %planning-node-at (engine offset)
  (org-kit:map-nodes
   (lambda (node)
     (when (and (eq (org-kit:node-type node) :planning)
                (= (org-kit:node-begin node) offset))
       (return-from %planning-node-at node)))
   (org-kit:document-root engine))
  nil)

(defun %lost-repeated-planning-failure (engine updated heading kind)
  (let ((planning (%heading-planning-node heading)))
    (when planning
      (loop with updated-planning = :unchecked
            for other in '(:scheduled :deadline :closed)
            for marker = (%planning-markers other)
            for offset = (and (not (eq other kind))
                              (org-kit:node-property planning other)
                              (nth-value 1 (%planning-marker-count engine heading marker)))
            when offset
              do (when (eq updated-planning :unchecked)
                   (setf updated-planning (%planning-node-at updated (org-kit:node-begin planning))))
                 (unless (and updated-planning (org-kit:node-property updated-planning other))
                   (return (%planning-syntax-failure
                            engine offset
                            (format nil "the edit would discard the repeated planning value for ~A" marker))))))))

(defun %planning-promotion-failure (engine heading kind)
  (let* ((planning (%heading-planning-node heading))
         (timestamp (and planning (org-kit:node-property planning kind))))
    (when timestamp
      (let* ((source (org-kit:document-text engine))
             (next-line (org-kit:node-end planning))
             (next-marker (nth-value 1 (%planning-line-marker source next-line (length source))))
             (value-start (org-kit:node-begin timestamp))
             (value-end (org-kit:node-end timestamp)))
        (when next-marker
          (multiple-value-bind (marker start)
              (%planning-line-marker source (org-kit:node-begin planning) value-start)
            (let* ((newline (position #\Newline source :start value-end))
                   (end (if (and (> newline value-end) (char= (char source (1- newline)) #\Return))
                            (1- newline)
                            newline)))
              (when (and (equal marker (%planning-markers kind))
                         (not (position-if-not #'%planning-horizontal-space-p source
                                               :start (+ start (length marker)) :end value-start))
                         (not (position-if-not #'%planning-horizontal-space-p source
                                               :start value-end :end end)))
                (%planning-syntax-failure
                 engine next-marker "the deletion would turn a body line into a planning line")))))))))

(defun %org-todo-edit (engine options)
  (multiple-value-bind (heading at context failure) (%org-selected-heading engine options)
    (when failure
      (return-from %org-todo-edit
        (values nil nil failure)))
    (handler-case (multiple-value-bind (result transition) (org-kit:transition-heading-todo engine heading (getf options :state) :at at :time-context context :note (getf options :note) :preserve-scheduled-p t)
                    (values (org-kit:edit-result-updated-document result)
                            (list (cons "previous_state" (org-kit:transition-result-previous-state transition)) (cons "new_state" (org-kit:transition-result-new-state transition)))
                            nil))
      (org-kit:org-edit-error (condition)
        (values nil nil (%org-edit-condition-failure condition)))
      (org-kit:org-time-error ()
        (values nil nil (%failure :argument "TODO time context is invalid")))
      (org-kit:org-resource-limit-error ()
        (values nil nil (%failure :too-large "TODO edit exceeded a resource limit")))
      (org-kit:org-kit-error ()
        (values nil nil (%failure :internal "TODO edit failed"))))))

(defun %org-property-edit (engine options delete-p)
  (multiple-value-bind (heading at context failure) (%org-selected-heading engine options)
    (declare (ignore at context))
    (when failure
      (return-from %org-property-edit
        (values nil nil failure)))
    (let ((name (getf options :name)))
      (handler-case (let ((updated
                           (if delete-p
                               (org-kit:remove-property engine heading name)
                               (org-kit:set-property engine heading name (getf options :value)))))
                      (values updated (list (cons "property" name)) nil))
        (org-kit:org-edit-error (condition)
          (if (and delete-p (eq (org-kit:org-edit-error-reason condition) :target-not-found))
              (values engine (list (cons "property" name)) nil)
              (values nil nil (%org-edit-condition-failure condition))))
        (org-kit:org-resource-limit-error ()
          (values nil nil (%failure :too-large "property edit exceeded a resource limit")))
        (org-kit:org-kit-error ()
          (values nil nil (%failure :internal "property edit failed")))))))

(defun %org-planning-edit (engine options delete-p)
  (multiple-value-bind (heading at context failure) (%org-selected-heading engine options)
    (declare (ignore at context))
    (when failure
      (return-from %org-planning-edit
        (values nil nil failure)))
    (let* ((kind (%org-kind-keyword (getf options :kind)))
           (timestamp (getf options :timestamp)))
      (unless kind
        (return-from %org-planning-edit
          (values nil nil (%failure :argument "planning --kind is invalid"))))
      (progn
        (unless delete-p
          (multiple-value-bind (view timestamp-failure)
              (validate-planning-timestamp (getf options :kind) timestamp)
            (when timestamp-failure
              (return-from %org-planning-edit
                (values nil nil timestamp-failure)))
            (setf timestamp (canonical-planning-timestamp timestamp view))))
        (let ((invalid (or (%planning-duplicate-failure engine heading kind)
                           (and delete-p (%planning-promotion-failure engine heading kind)))))
          (when invalid
            (return-from %org-planning-edit
              (values nil nil invalid)))))
      (handler-case (let* ((updated
                              (if delete-p
                                  (org-kit:remove-planning engine heading kind)
                                  (org-kit:set-planning engine heading kind timestamp)))
                             (lost (%lost-repeated-planning-failure engine updated heading kind)))
                        (if lost
                            (values nil nil lost)
                            (values updated
                                    (append (list (cons "kind" (%org-kind-name kind)))
                                            (unless delete-p (list (cons "timestamp" timestamp))))
                                    nil)))
        (org-kit:org-edit-error (condition)
          (if (and delete-p (eq (org-kit:org-edit-error-reason condition) :target-not-found))
              (values engine (list (cons "kind" (%org-kind-name kind))) nil)
              (values nil nil (%org-edit-condition-failure condition))))
        (org-kit:org-time-error ()
          (values nil nil (%failure :argument "--timestamp is not valid for this command")))
        (org-kit:org-resource-limit-error ()
          (values nil nil (%failure :too-large "planning edit exceeded a resource limit")))
        (org-kit:org-kit-error ()
          (values nil nil (%failure :internal "planning edit failed")))))))
