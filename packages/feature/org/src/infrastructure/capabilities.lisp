(in-package #:aitools.org.infrastructure)

(defun make-production-org-capabilities
    (&key workspace-host text-source open-store &allow-other-keys)
  (list (cons :workspace-host workspace-host)
        (cons :text-source text-source)
        (cons :org-max-input-bytes
              (org-kit:limit-value *org-kit-limits* :max-input-length))
        (cons :open-store open-store)
        (cons :org-parse (function parse-org-octets))
        (cons :org-outline (function outline-org-document))
        (cons :org-query (lambda (&rest arguments) (%with-prepared-org-time (function query-org-document) arguments)))
        (cons :org-export (function export-org-document))
        (cons :org-write (function write-org-octets))
        (cons :org-edit (function edit-org-document))
        (cons :org-archive (function archive-org-documents))
        (cons :org-agenda (lambda (&rest arguments) (%with-prepared-org-time (function agenda-org-document) arguments)))
        (cons :org-clock-report (lambda (&rest arguments) (%with-prepared-org-time (function clock-report-org-document) arguments)))))
