;;;;
;;;; Schema text for the structured document and table commands.
(in-package #:aitools.data)

(defparameter *document-format-choices* (list "json" "yaml" "toml"))

(defparameter *inspect-table-read-args*
  '((:name "--format" :type "enum" :choices ("csv" "tsv" "jsonl" "json" "ws" "sep" "lines")
     :description "Table format; default from the extension, then the content (ws, sep, lines are never guessed).")
    (:name "--delimiter" :type "string" :description "With --format sep: the fixed separator string (cut -d).")
    (:name "--pointer" :type "string" :description "With --format json: RFC 6901 pointer to the array of rows.")
    (:name "--no-header" :type "flag" :description "Treat the first row as data; columns are named 1, 2, ...")
    (:name "--ws-columns" :type "integer"
     :description "With --format ws: split into at most N columns, the last keeping the rest of the line (awk's $N). Without it every whitespace run splits.")
    (:name "--where" :type "string" :repeatable t
     :description "<column><op><value>, op one of = != < <= > >= ~ (regex); repeat for AND. Columns by name or 1-based number. A string column compares as text. In csv, tsv, ws, and sep, a column of numbers that holds one outside the double range or too long to read fails with argument.invalid and those rows in diagnostics, except for ~ and for = or != with such a number, which compare as text.")
    (:name "--encoding" :type "string" :description "Decode with utf-8 (utf8), shift_jis (shift-jis, sjis, cp932, windows-31j, ms932), euc-jp (eucjp, euc_jp), iso-8859-1 (iso8859-1, latin1, latin-1), utf-16le (utf16le), or utf-16be (utf16be); names are case-insensitive."))
  "Reading options shared by `table read` and `table agg`.")

(defun %document-format-arg (description)
  (list :name "--format"
        :type "enum"
        :choices *document-format-choices*
        :description description))

(defmacro %inspect-format-read-schema (name summary description args output-fields errors)
  `(list :name ,name
         :summary ,summary
         :description ,description
         :args ,args
         :output-fields ,output-fields
         :error-codes ,errors))

(defun %inspect-format-read-schemas (group format)
  (let ((read-errors '("argument.invalid" "input.not-found" "input.syntax-error"
                       "input.unsupported-format" "input.unsupported-value"
                       "refusal.not-a-file" "environment.busy" "environment.io")))
    (list
     (%inspect-format-read-schema
      (format nil "~A.get" group)
      (format nil "Get a value from a ~A." format)
      (concatenate 'string
                   "Use RFC 6901 pointers. Values rendered as JSON longer than --max-bytes "
                   "are returned as a preview with truncated:true (status partial, exit 3).")
      (list (list :name "path" :kind "positional" :type "string" :required t
                  :description (format nil "~A file." format))
            '(:name "pointer" :kind "positional" :type "string" :required t
              :description "RFC 6901 pointer.")
            (%document-format-arg "Document format; defaults from the path extension.")
            '(:name "--max-bytes" :type "size" :default "16KiB"
              :description "Largest rendered value returned.")
            '(:name "--keys" :type "flag"
              :description "Return the object's keys or the array's indexes.")
            '(:name "--raw" :type "flag"
              :description "Return a string value unescaped."))
      '((:name "pointer" :description "The pointer asked for.")
        (:name "type" :description "object, array, string, number, boolean, or null.")
        (:name "length" :description "Elements, keys, or characters; null for other types.")
        (:name "value" :description "The value (default).")
        (:name "keys" :description "With --keys.")
        (:name "text" :description "With --raw.")
        (:name "value_preview" :description "The start of a value longer than --max-bytes.")
        (:name "truncated" :description "True when --max-bytes cut the value.")
        (:name "approx_tokens" :description "ceil(characters of the returned value / 4).")
        (:name "next_commands" :description "Narrower reads when truncated."))
      read-errors)
     (%inspect-format-read-schema
      (format nil "~A.select" group)
      (format nil "Filter, sort, and project a ~A array." format)
      (concatenate 'string
                   "Operators are =, !=, <, <=, >, >=, and ~ (regex on strings). "
                   "--where <rel-pointer><op><json-value> repeats for AND. The right side is JSON "
                   "when it parses as JSON, otherwise it is a string. "
                   "A missing member satisfies only !=.")
      (list (list :name "path" :kind "positional" :type "string" :required t
                  :description (format nil "~A file." format))
            '(:name "pointer" :kind "positional" :type "string" :required t
              :description "Pointer to the array.")
            (%document-format-arg "Document format; defaults from the path extension.")
            '(:name "--where" :type "string" :repeatable t
              :description "Condition on each element.")
            '(:name "--pick" :type "string" :repeatable t
              :description "Relative pointer to return instead of the element.")
            '(:name "--sort-by" :type "string"
              :description "Relative pointer to order by.")
            '(:name "--desc" :type "flag" :description "Descending order.")
            '(:name "--output" :type "enum" :choices ("items" "count")
              :default "items" :description "Sets mode.")
            '(:name "--limit" :type "integer" :default 50
              :description "Maximum items returned."))
      '((:name "mode" :description "items or count.")
        (:name "items" :description "[{pointer,value}] of the selected elements.")
        (:name "count" :description "Selected elements, in count mode.")
        (:name "total" :description "Selected elements, in items mode.")
        (:name "truncated" :description "True when --limit cut items (status partial, exit 3)."))
      read-errors)
     (%inspect-format-read-schema
      (format nil "~A.diff" group)
      (format nil "List value changes between two ~A files." format)
      (concatenate 'string
                   "Values are compared after conversion to JSON. Key order is ignored; numbers "
                   "compare by value, and array elements compare by index.")
      (list (list :name "a" :kind "positional" :type "string" :required t
                  :description (format nil "Old ~A file." format))
            (list :name "b" :kind "positional" :type "string" :required t
                  :description (format nil "New ~A file." format))
            (%document-format-arg "Apply this format to both files; otherwise use each path extension.")
            '(:name "--limit" :type "integer" :default 100
              :description "Maximum operations returned."))
      '((:name "identical" :description "No differences.")
        (:name "ops" :description "[{op,pointer,old?,new?}], op add, remove, or replace.")
        (:name "total" :description "Number of operations.")
        (:name "truncated" :description "True when --limit cut ops (status partial, exit 3)."))
      read-errors))))

(defparameter *inspect-format-command-schemas*
  `(,@(%inspect-format-read-schemas "doc" "structured document")
    (:name "table.read"
     :summary "Read rows of a CSV, TSV, JSONL, JSON, whitespace, separator, or line table."
     :description "Columns get a type (integer, number, boolean, string, null; mixed for JSON sources). ws splits each line on whitespace runs, awk-style, so rows may differ in width; --ws-columns N bounds the fields and keeps the rest of the line in the last column. A first row made only of distinct, non-numeric cells is the header unless --no-header."
     :args ((:name "path" :kind "positional" :type "string" :required t :description "Table file.")
            (:name "--columns" :type "string" :description "Comma-separated column names or 1-based numbers.")
            (:name "--range" :type "string" :description "Rows S:E, S:, or N (1-based, after --where).")
            (:name "--limit" :type "integer" :default 50 :description "Maximum rows returned.")
            ,@*inspect-table-read-args*)
     :output-fields ((:name "format" :description "The format read.")
                     (:name "columns" :description "[{name,type}] of the returned columns.")
                     (:name "start_row" :description "Number of the first returned row.")
                     (:name "rows" :description "Arrays of cell values in column order.")
                     (:name "total_rows" :description "Rows after --where.")
                     (:name "truncated" :description "True when --limit stopped before the range end (status partial, exit 3).")
                     (:name "next_commands" :description "The command reading the next rows."))
     :error-codes ("argument.invalid" "input.not-found" "input.syntax-error" "input.unsupported-format"
                   "refusal.not-a-file" "environment.busy" "environment.io"))
    (:name "table.agg"
     :summary "Group table rows and count, sum, average, or take min, max, or distinct counts."
     :description "Without --group-by all rows form one group. --sum, --avg, --min, --max need a numeric column; other values fail with the offending rows in diagnostics. count is reported with --count or when no other aggregate is asked for. Groups are in key order unless --sort."
     :args ((:name "path" :kind "positional" :type "string" :required t :description "Table file.")
            (:name "--group-by" :type "string" :repeatable t :description "Grouping column (repeatable).")
            (:name "--count" :type "flag" :description "Rows per group.")
            (:name "--sum" :type "string" :description "Column to sum.")
            (:name "--avg" :type "string" :description "Column to average.")
            (:name "--min" :type "string" :description "Column to take the minimum of.")
            (:name "--max" :type "string" :description "Column to take the maximum of.")
            (:name "--distinct" :type "string" :description "Column whose distinct values are counted.")
            (:name "--min-count" :type "integer" :description "Only groups with at least this many rows.")
            (:name "--sort" :type "string" :description "Output column to order by: count, sum, avg, min, max, distinct, or a --group-by column.")
            (:name "--desc" :type "flag" :description "Descending order.")
            (:name "--limit" :type "integer" :default 50 :description "Maximum groups returned.")
            ,@*inspect-table-read-args*)
     :output-fields ((:name "format" :description "The format read.")
                     (:name "groups" :description "[{key:{column:value},count?,sum?,avg?,min?,max?,distinct?}].")
                     (:name "total_groups" :description "Groups after --min-count.")
                     (:name "truncated" :description "True when --limit cut groups (status partial, exit 3)."))
     :error-codes ("argument.invalid" "input.not-found" "input.syntax-error" "input.unsupported-format"
                   "refusal.not-a-file" "environment.busy" "environment.io")))
  "The read commands of the structured document and table groups.")

(export '(*inspect-table-read-args* *inspect-format-command-schemas* *document-format-choices*))
