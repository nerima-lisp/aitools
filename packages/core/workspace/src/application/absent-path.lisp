(in-package #:aitools.workspace.application)

(defun %absent-path-anchor (host path)
  "The nearest existing ancestor of PATH when PATH is proven absent: that
ancestor lists completely and holds no entry for the next component. NIL when
PATH exists or its absence cannot be proven."
  (unless (host-stat host path)
    (loop for child = path then parent
          for parent = (path-parent child)
          while parent
          when (host-stat host parent)
            return (multiple-value-bind (entries readable-p complete-p)
                       (host-list-directory host parent)
                     (and readable-p
                          complete-p
                          (not (find (path-basename child) entries
                                     :key #'workspace-entry-name :test #'string=))
                          parent)))))
