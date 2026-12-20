;;;;
;;;; The dependency-direction check (docs/src/reference/architecture.org):
;;;; scans every context's source for the
;;;; packages it depends on and fails on one the layer table does not allow.
;;;; A dependency is a package-qualified symbol in code, or a package
;;;; designator in a DEFPACKAGE's :USE, :IMPORT-FROM, :SHADOWING-IMPORT-FROM
;;;; or :LOCAL-NICKNAMES clause. Each layer has an allow-list: a package the
;;;; list does not name is a violation, so a new kit or host package has to be
;;;; added here with its reason rather than slipping through unnoticed.
;;;; Qualified symbols are found by a text scan after comments, strings and
;;;; character literals are blanked (see %STRIP-PROSE), so prose that merely
;;;; mentions a package is not counted; DEFPACKAGE and IN-PACKAGE forms are
;;;; read with the Lisp reader.
(in-package #:cl-user)

(defpackage #:aitools.integration.structure-test
  (:use #:cl)
  (:shadowing-import-from #:cl-weave #:describe)
  (:import-from #:cl-weave #:it #:expect))

(in-package #:aitools.integration.structure-test)

(defparameter *core-contexts* '("kernel" "protocol" "workspace" "text" "store"))
(defparameter *feature-contexts* (quote ("search" "inspect" "edit" "journal" "process" "org" "env" "md" "util" "net" "similarity")))
(defparameter *all-contexts* (append *core-contexts* *feature-contexts*))

(defun context-package-name (context layer)
  (format nil "AITOOLS.~:@(~A~).~:@(~A~)" context layer))

(defparameter *always-allowed-packages*
  ;; AITOOLS.DATA holds every context's table data (data is kept separate
  ;; from logic); it is loaded before any library file and
  ;; contains no logic, so each layer may read its own tables from it.
  '("CL" "COMMON-LISP" "KEYWORD" "AITOOLS.DATA"))

(defparameter *effectful-host-packages*
  ;; These host effects remain confined to infrastructure. CL-BOUNDARY-KIT
  ;; objects and fakes are also available in application.
  '("HOST-KIT" "PROCESS-KIT" "CL-CONCURRENT-KIT"
    "SB-POSIX" "SB-ALIEN" "SB-BSD-SOCKETS" "SB-EXT" "SB-INT" "SB-SYS"
    "SB-GRAY" "SB-UNIX" "UIOP"))
(defparameter *application-effectful-boundary-constructors*
  ;; Host adapter defaults belong in composition; application contexts only narrow caller capabilities.
  (list "MAKE-ARGS" "MAKE-CLOCK" "MAKE-CONSOLE" "MAKE-ENVIRONMENT"
        "MAKE-FILESYSTEM" "MAKE-HOST-INFO" "MAKE-PROCESS-BOUNDARY"
        "MAKE-RANDOM-SOURCE" "MAKE-SLEEPER" "MAKE-SYSTEM-BOUNDARY"
        "MAKE-TEMP-PATH-SOURCE" "MAKE-UUID-SOURCE" "MAKE-WORKING-DIRECTORY"))

(defparameter *symbol-allowances*
  ;; (layers package symbol reason): a layer may use named symbols outside its package list.
  '(((:domain :application) "SB-EXT" "STRING-TO-OCTETS"
     "pure UTF-8 encoding; no portable equivalent in CL")
    ((:domain :application) "SB-EXT" "OCTETS-TO-STRING"
     "pure UTF-8 decoding; no portable equivalent in CL")
    ((:application) "SB-INT" "CHARACTER-DECODING-ERROR"
     "the condition OCTETS-TO-STRING signals on invalid UTF-8")
    ((:domain) "SB-UNICODE" "NORMALIZE-STRING" "pure Unicode normalization")
    ((:domain) "SB-EXT" "FLOAT-INFINITY-P"
     "pure float classification for refusing non-finite JSON numbers")
    ((:domain) "SB-EXT" "FLOAT-NAN-P"
     "pure float classification for refusing non-finite JSON numbers")
    ((:composition :application :infrastructure) "CL-BOUNDARY-KIT" "MAKE-BOUNDARY-CONTEXT"
     "infrastructure bundles production adapters into boundary contexts; application may repackage caller-held capabilities for narrower callees; composition owns production wiring; domain receives values and stays free of capabilities")
    ((:composition :application :infrastructure) "CL-BOUNDARY-KIT" "BOUNDARY-CONTEXT-WITH"
     "infrastructure bundles production adapters into boundary contexts; application may repackage caller-held capabilities for narrower callees; composition owns production wiring; domain receives values and stays free of capabilities")))

(defvar *context-symbol-allowances*)

(defun allowed-package-names (context layer core-or-feature)
  "The packages a file at CONTEXT/LAYER may depend on, per the layer table in
docs/src/reference/architecture.org. CORE-OR-FEATURE is :CORE or :FEATURE, the file's own placement
under packages/core/ or packages/feature/ (a fixture's made-up context name
is in neither context list)."
  (let ((own (context-package-name context layer))
        (core-domains (mapcar (lambda (c) (context-package-name c :domain)) *core-contexts*)))
    (append
     *always-allowed-packages*
     (list own)
     (ecase layer
       (:domain (append core-domains (cond ((member context (quote ("inspect" "edit")) :test (function string=)) (quote ("YAML-KIT" "CL-TOML-KIT"))) ((string= context "md") (quote ("CL-MARKDOWN-KIT" "CL-PARSER-KIT"))) ((string= context "similarity") (quote ("CL-TEXT-SIMILARITY-KIT")))) (quote ("CL-REGEX-KIT" "JSON-KIT" "CL-CODEC-KIT" "CRYPTO-KIT" "CL-DATE-KIT" "DEFLATE-KIT"))))
       (:application
        ;; Core contexts may reach only core applications; feature contexts may
        ;; reach every application. Both may pass boundary values to adapters.
        (append (list (context-package-name context :domain)
                      "CL-BOUNDARY-KIT")
                core-domains
                (mapcar (lambda (c) (context-package-name c :application))
                        (if (eq core-or-feature :core) *core-contexts* *all-contexts*))))
       (:infrastructure
        (append (list (context-package-name context :domain)
                      (context-package-name context :application)
                      "CL-BOUNDARY-KIT")
                *effectful-host-packages*
                ;; Documented deviation: the envelope writer serializes with
                ;; json-kit (packages/core/protocol/src/infrastructure/json-writer.lisp).
                (and (string= own "AITOOLS.PROTOCOL.INFRASTRUCTURE") '("JSON-KIT"))))
       (:presentation
        (list (context-package-name context :application)
              "AITOOLS.PROTOCOL.DOMAIN" "AITOOLS.PROTOCOL.APPLICATION" "CL-CLI"))
       (:composition
        (list (context-package-name context :presentation)
              (context-package-name context :infrastructure)
              "AITOOLS/CLI"))))))

(defun symbol-allowed-p (context layer package symbol)
  (or (find-if (lambda (entry)
                 (destructuring-bind (layers entry-package entry-symbol reason) entry
                   (declare (ignore reason))
                   (and (member layer layers) (string= package entry-package)
                        (string= symbol entry-symbol))))
               *symbol-allowances*)
      (find-if (lambda (entry)
                 (destructuring-bind (entry-context layers entry-package entry-symbol reason) entry
                   (declare (ignore reason))
                   (and (string= context entry-context) (member layer layers)
                        (string= package entry-package) (string= symbol entry-symbol))))
               *context-symbol-allowances*)))

(defun application-effectful-boundary-symbol-p (context layer package symbol)
  (declare (ignore context))
  (and (eq layer :application)
       (string= package "CL-BOUNDARY-KIT")
       (member symbol *application-effectful-boundary-constructors* :test (function string=))))

(defun %aitools-context (package-name)
  "The context segment of an AITOOLS.<CONTEXT>.<LAYER> package name, or NIL."
  (let ((parts (uiop:split-string package-name :separator ".")))
    (and (= (length parts) 3) (string= (first parts) "AITOOLS") (second parts))))

;;; ------------------------------------------------------- text scanning

;;; --------------------------------------------------------------- tests

(defun repository-root ()
  (asdf:system-source-directory "aitools"))

(defun fixture-violations (name)
  (scan-source-tree (merge-pathnames (format nil "t/integration/fixtures/~A/" name)
                                     (asdf:system-source-directory "aitools/test"))))

(describe "aitools structure test (dependency direction)"
  (it "finds no layer violations in the real source tree"
    (expect (scan-source-tree (repository-root)) :to-equal nil))

  (it "allows process stream adapters only in infrastructure"
    (let* ((relative "packages/feature/process/src/infrastructure/runner.lisp")
           (pathname (merge-pathnames relative (repository-root))))
      (expect (scan-file pathname relative "process" :infrastructure :feature nil)
              :to-equal nil)
      ;; Reclassify real effectful code: unrelated placement errors must not
      ;; substitute for the two host-package violations this policy requires.
      (dolist (layer '(:domain :application))
        (let ((violations (scan-file pathname relative "process" layer :feature nil)))
          (dolist (reference '("SB-GRAY:FUNDAMENTAL-CHARACTER-INPUT-STREAM"
                               "SB-UNIX:UNIX-SIMPLE-POLL"))
            (let ((expected (format nil "~A, which process/~(~A~) may not depend on"
                                    reference layer)))
              (expect (not (null (some (lambda (violation) (search expected violation))
                                      violations)))
                      :to-equal t)))))))

  (it "fails on a domain file that reaches an effectful kit"
    (expect (fixture-violations "violation-effectful-kit-from-domain")
            :to-equal '("packages/core/fixture/src/domain/bad.lisp:5: HOST-KIT:READ-FILE, which fixture/domain may not depend on")))

  (it "fails on a core file that reaches into a feature context"
    (expect (fixture-violations "violation-core-reaches-feature")
            :to-equal '("packages/core/fixture/src/application/bad.lisp:6: AITOOLS.SEARCH.APPLICATION:DO-SEARCH, which fixture/application may not depend on")))

  (it "fails on an application file that reaches another context's domain directly"
    (expect (fixture-violations "violation-application-reaches-domain")
            :to-equal '("packages/feature/fixture-feature/src/application/bad.lisp:7: AITOOLS.SEARCH.DOMAIN:SOMETHING, which fixture-feature/application may not depend on")))

  (it "fails on a package the layer's allow-list does not name"
    (expect (fixture-violations "violation-unknown-package")
            :to-equal '("packages/core/fixture/src/domain/bad.lisp:5: UIOP:READ-FILE-STRING, which fixture/domain may not depend on")))

  (it "fails on defpackage :use, :import-from, :shadowing-import-from and :local-nicknames designators"
    (expect (fixture-violations "violation-defpackage-clauses")
            :to-equal '("packages/core/fixture/src/domain/bad.lisp:10: HOST-KIT:READ-FILE, which fixture/domain may not depend on"
                        "packages/core/fixture/src/domain/package.lisp:3: :import-from PROCESS-KIT:RUN, which fixture/domain may not depend on"
                        "packages/core/fixture/src/domain/package.lisp:3: :local-nicknames HOST-KIT, which fixture/domain may not depend on"
                        "packages/core/fixture/src/domain/package.lisp:3: :shadowing-import-from FIXTURE-MISSING-KIT:STATUS, which fixture/domain may not depend on"
                        "packages/core/fixture/src/domain/package.lisp:3: :use CL-CLI, which fixture/domain may not depend on")))

  (it "fails on another context's internal symbol even where its package is allowed"
    (expect (fixture-violations "violation-internal-symbol")
            :to-equal '("packages/feature/fixture-feature/src/application/bad.lisp:5: AITOOLS.KERNEL.DOMAIN::HELPER is an internal symbol of another context")))

  (it "fails on an in-package that does not match the file's directory"
    (expect (fixture-violations "violation-in-package")
            :to-equal '("packages/core/fixture/src/domain/bad.lisp:3: in-package AITOOLS.FIXTURE.APPLICATION, but a file in fixture/domain must be in AITOOLS.FIXTURE.DOMAIN")))

  (it "allows JSON-KIT in protocol infrastructure only"
    (expect (fixture-violations "violation-json-kit-infrastructure")
            :to-equal '("packages/core/store/src/infrastructure/bad.lisp:5: JSON-KIT:PARSE, which store/infrastructure may not depend on")))

  (it "passes on a domain file using only what its layer allows"
    (expect (fixture-violations "clean-domain") :to-equal nil))
  (it "allows boundary constructors in composition, application, and infrastructure only"
    (let* ((composition-relative
             "packages/feature/edit/src/composition/context-registration.lisp")
           (application-relative
             "packages/feature/edit/src/application/write-plan.lisp")
           (infrastructure-relative
             "packages/core/text/src/infrastructure/host-source.lisp")
           (composition-path
             (merge-pathnames composition-relative (repository-root)))
           (application-path
             (merge-pathnames application-relative (repository-root)))
           (infrastructure-path
             (merge-pathnames infrastructure-relative (repository-root)))
           (constructors
             (quote ("MAKE-BOUNDARY-CONTEXT" "BOUNDARY-CONTEXT-WITH"))))
      (expect (scan-file composition-path composition-relative
                         "edit" :composition :feature nil)
              :to-equal nil)
      (expect (scan-file application-path application-relative
                         "edit" :application :feature nil)
              :to-equal nil)
      (expect (scan-file infrastructure-path infrastructure-relative
                         "text" :infrastructure :core nil)
              :to-equal nil)
      (dolist (symbol constructors)
        (dolist (layer (quote (:composition :application :infrastructure)))
          (expect (symbol-allowed-p "edit" layer "CL-BOUNDARY-KIT" symbol)
                  :to-be-truthy))
        (let* ((reference (format nil "CL-BOUNDARY-KIT:~A" symbol))
               (expected
                 (format nil "~A, which edit/domain may not depend on" reference))
               (violations
                 (scan-file composition-path composition-relative
                            "edit" :domain :feature nil)))
          (expect (not (symbol-allowed-p "edit" :domain "CL-BOUNDARY-KIT" symbol))
                  :to-be-truthy)
          (expect (some (lambda (violation) (search expected violation)) violations)
                  :to-be-truthy))))))

(defun dead-code-fixture-scan (name)
  (let* ((root (merge-pathnames
                (format nil "t/integration/fixtures/~A/" name)
                (repository-root)))
         (records (%liveness-files root)))
    (values records (scan-dead-code-tree root records))))

