(in-package #:aitools.org.infrastructure)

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
             (start (org-kit:node-begin planning))
             (value-start (org-kit:node-begin timestamp))
             (value-end (org-kit:node-end timestamp)))
        (when (and next-marker
                   (equal (%planning-line-marker source start value-start) (%planning-markers kind)))
          (let* ((newline (position #\Newline source :start value-end))
                 (end (if (and (> newline value-end) (char= (char source (1- newline)) #\Return))
                          (1- newline)
                          newline)))
            (unless (position-if-not #'%planning-horizontal-space-p source :start value-end :end end)
              (%planning-syntax-failure
               engine next-marker "the deletion would turn a body line into a planning line"))))))))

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
