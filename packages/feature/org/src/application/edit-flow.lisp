(in-package #:aitools.org.application)
(defmacro %org-write-flow-call (call)
  `(aitools.kernel.domain:flow-call
    ,call
    (:on-ok (fields)
      (aitools.kernel.domain:flow-continue :on-ok fields))
    (:on-partial (fields)
      (aitools.kernel.domain:flow-continue :on-partial fields))
    (:on-error (code message &key candidates diagnostics conflicts repairs)
      (aitools.kernel.domain:flow-continue :on-error code message
                                           :candidates candidates
                                           :diagnostics diagnostics
                                           :conflicts conflicts
                                           :repairs repairs))))

(aitools.kernel.domain:define-flow (%org-write-flow boundaries path command operation options &key prepare-options root lock-timeout dry-run tx display-argv expect-count expect-hash on-ok on-error on-partial no-diff max-diff-lines) (declare (ignore expect-count expect-hash) (type function on-ok on-error on-partial))
                                   (%org-write-flow-call (%org-write-result boundaries path command operation options :prepare-options prepare-options :root root :lock-timeout lock-timeout :dry-run dry-run :tx tx :display-argv display-argv :no-diff no-diff :max-diff-lines max-diff-lines)))

(aitools.kernel.domain:define-flow (org-todo-set/k boundaries &key path match heading-path state note at tz dst-policy root lock-timeout dry-run tx display-argv expect-count expect-hash on-ok on-error on-partial no-diff max-diff-lines) (declare (type function on-ok on-error on-partial))
                                   (%org-write-flow-call (%org-write-flow boundaries
                                                     path
                                                     "org.todo.set"
                                                     :todo-set
                                                     (list :match match :heading-path heading-path :state state :note note :at at :tz tz :dst-policy dst-policy)
                                                     :root
                                                     root
                                                     :lock-timeout
                                                     lock-timeout
                                                     :dry-run
                                                     dry-run
                                                     :tx
                                                     tx
                                                     :display-argv
                                                     display-argv
                                                     :expect-count
                                                     expect-count
                                                     :expect-hash
                                                     expect-hash :no-diff no-diff :max-diff-lines max-diff-lines)))

(aitools.kernel.domain:define-flow (org-property-set/k boundaries &key path match heading-path name value at tz dst-policy root lock-timeout dry-run tx display-argv expect-count expect-hash on-ok on-error on-partial no-diff max-diff-lines) (declare (type function on-ok on-error on-partial))
                                   (%org-write-flow-call (%org-write-flow boundaries
                                                     path
                                                     "org.property.set"
                                                     :property-set
                                                     (list :match match :heading-path heading-path :name name :value value :at at :tz tz :dst-policy dst-policy)
                                                     :root
                                                     root
                                                     :lock-timeout
                                                     lock-timeout
                                                     :dry-run
                                                     dry-run
                                                     :tx
                                                     tx
                                                     :display-argv
                                                     display-argv
                                                     :expect-count
                                                     expect-count
                                                     :expect-hash
                                                     expect-hash :no-diff no-diff :max-diff-lines max-diff-lines)))

(aitools.kernel.domain:define-flow (org-property-delete/k boundaries &key path match heading-path name at tz dst-policy root lock-timeout dry-run tx display-argv expect-count expect-hash on-ok on-error on-partial no-diff max-diff-lines) (declare (type function on-ok on-error on-partial))
                                   (%org-write-flow-call (%org-write-flow boundaries
                                                     path
                                                     "org.property.delete"
                                                     :property-delete
                                                     (list :match match :heading-path heading-path :name name :at at :tz tz :dst-policy dst-policy)
                                                     :root
                                                     root
                                                     :lock-timeout
                                                     lock-timeout
                                                     :dry-run
                                                     dry-run
                                                     :tx
                                                     tx
                                                     :display-argv
                                                     display-argv
                                                     :expect-count
                                                     expect-count
                                                     :expect-hash
                                                     expect-hash :no-diff no-diff :max-diff-lines max-diff-lines)))

(aitools.kernel.domain:define-flow (org-planning-set/k boundaries &key path match heading-path kind timestamp at tz dst-policy root lock-timeout dry-run tx display-argv expect-count expect-hash on-ok on-error on-partial no-diff max-diff-lines) (declare (type function on-ok on-error on-partial))
                                   (%org-write-flow-call (%org-write-flow boundaries
                                                     path
                                                     "org.planning.set"
                                                     :planning-set
                                                     (list :match match :heading-path heading-path :kind kind :timestamp timestamp :at at :tz tz :dst-policy dst-policy)
                                                     :root
                                                     root
                                                     :lock-timeout
                                                     lock-timeout
                                                     :dry-run
                                                     dry-run
                                                     :tx
                                                     tx
                                                     :display-argv
                                                     display-argv
                                                     :expect-count
                                                     expect-count
                                                     :expect-hash
                                                     expect-hash :no-diff no-diff :max-diff-lines max-diff-lines)))

(aitools.kernel.domain:define-flow (org-planning-delete/k boundaries &key path match heading-path kind at tz dst-policy root lock-timeout dry-run tx display-argv expect-count expect-hash on-ok on-error on-partial no-diff max-diff-lines) (declare (type function on-ok on-error on-partial))
                                   (%org-write-flow-call (%org-write-flow boundaries
                                                     path
                                                     "org.planning.delete"
                                                     :planning-delete
                                                     (list :match match :heading-path heading-path :kind kind :at at :tz tz :dst-policy dst-policy)
                                                     :root
                                                     root
                                                     :lock-timeout
                                                     lock-timeout
                                                     :dry-run
                                                     dry-run
                                                     :tx
                                                     tx
                                                     :display-argv
                                                     display-argv
                                                     :expect-count
                                                     expect-count
                                                     :expect-hash
                                                     expect-hash :no-diff no-diff :max-diff-lines max-diff-lines)))

(aitools.kernel.domain:define-flow (org-clock-in/k boundaries &key path match heading-path at tz dst-policy root lock-timeout dry-run tx display-argv expect-count expect-hash on-ok on-error on-partial no-diff max-diff-lines) (declare (type function on-ok on-error on-partial))
                                   (%org-write-flow-call (%org-write-flow boundaries
                                                     path
                                                     "org.clock.in"
                                                     :clock-in
                                                     (list :match match :heading-path heading-path :at at :tz tz :dst-policy dst-policy)
                                                     :root
                                                     root
                                                     :lock-timeout
                                                     lock-timeout
                                                     :dry-run
                                                     dry-run
                                                     :tx
                                                     tx
                                                     :display-argv
                                                     display-argv
                                                     :expect-count
                                                     expect-count
                                                     :expect-hash
                                                     expect-hash :no-diff no-diff :max-diff-lines max-diff-lines)))

(aitools.kernel.domain:define-flow (org-clock-out/k boundaries &key path match heading-path at tz dst-policy root lock-timeout dry-run tx display-argv expect-count expect-hash on-ok on-error on-partial no-diff max-diff-lines) (declare (type function on-ok on-error on-partial))
                                   (%org-write-flow-call (%org-write-flow boundaries
                                                     path
                                                     "org.clock.out"
                                                     :clock-out
                                                     (list :match match :heading-path heading-path :at at :tz tz :dst-policy dst-policy)
                                                     :root
                                                     root
                                                     :lock-timeout
                                                     lock-timeout
                                                     :dry-run
                                                     dry-run
                                                     :tx
                                                     tx
                                                     :display-argv
                                                     display-argv
                                                     :expect-count
                                                     expect-count
                                                     :expect-hash
                                                     expect-hash :no-diff no-diff :max-diff-lines max-diff-lines)))

(aitools.kernel.domain:define-flow (org-table-align/k boundaries &key path table root lock-timeout dry-run tx display-argv on-ok on-error on-partial expect-count expect-hash no-diff max-diff-lines) (declare (ignore expect-count expect-hash) (type function on-ok on-error on-partial))
                                   (%org-write-flow-call (%org-write-flow boundaries
                                                     path
                                                     "org.table.align"
                                                     :table-align
                                                     (list :table table)
                                                     :root
                                                     root
                                                     :lock-timeout
                                                     lock-timeout
                                                     :dry-run
                                                     dry-run
                                                     :tx
                                                     tx
                                                     :display-argv
                                                     display-argv :no-diff no-diff :max-diff-lines max-diff-lines)))

(aitools.kernel.domain:define-flow (org-table-sort/k boundaries &key path table column type order start end root lock-timeout dry-run tx display-argv on-ok on-error on-partial expect-count expect-hash no-diff max-diff-lines) (declare (ignore expect-count expect-hash) (type function on-ok on-error on-partial))
                                   (%org-write-flow-call (%org-write-flow boundaries
                                                     path
                                                     "org.table.sort"
                                                     :table-sort
                                                     (list :table table :column column :type type :order order :start start :end end)
                                                     :root
                                                     root
                                                     :lock-timeout
                                                     lock-timeout
                                                     :dry-run
                                                     dry-run
                                                     :tx
                                                     tx
                                                     :display-argv
                                                     display-argv :no-diff no-diff :max-diff-lines max-diff-lines)))

(aitools.kernel.domain:define-flow (org-table-recalculate/k boundaries &key path table root lock-timeout dry-run tx display-argv on-ok on-error on-partial expect-count expect-hash no-diff max-diff-lines) (declare (ignore expect-count expect-hash) (type function on-ok on-error on-partial))
                                   (%org-write-flow-call (%org-write-flow boundaries
                                                     path
                                                     "org.table.recalculate"
                                                     :table-recalculate
                                                     (list :table table)
                                                     :root
                                                     root
                                                     :lock-timeout
                                                     lock-timeout
                                                     :dry-run
                                                     dry-run
                                                     :tx
                                                     tx
                                                     :display-argv
                                                     display-argv :no-diff no-diff :max-diff-lines max-diff-lines)))
(aitools.kernel.domain:define-flow (org-heading-edit/k boundaries &key path match heading-path command operation priority tags title item
                        at tz dst-policy root lock-timeout dry-run tx display-argv expect-count expect-hash
                        on-ok on-error on-partial no-diff max-diff-lines) (declare (type function on-ok on-error on-partial))
  (%org-write-flow-call (%org-write-flow boundaries path command operation
                    (list :match match :heading-path heading-path :priority priority :tags tags :title title :item item
                          :at at :tz tz :dst-policy dst-policy)
                    :root root :lock-timeout lock-timeout :dry-run dry-run :tx tx
                    :display-argv display-argv :expect-count expect-count :expect-hash expect-hash :no-diff no-diff :max-diff-lines max-diff-lines)))

(aitools.kernel.domain:define-flow (org-capture/k boundaries &key path match heading-path target title body at tz dst-policy root lock-timeout dry-run tx display-argv expect-count expect-hash on-ok on-error on-partial no-diff max-diff-lines) (declare (ignore expect-count expect-hash) (type function on-ok on-error on-partial))
  (%org-write-flow-call (%org-write-flow boundaries path "org.capture" :capture
                                        (list :match match :heading-path heading-path :target target
                                              :title title :body body :at at :tz tz :dst-policy dst-policy)
                                        :root root :lock-timeout lock-timeout :dry-run dry-run
                                        :tx tx :display-argv display-argv :no-diff no-diff :max-diff-lines max-diff-lines)))
