(require :asdf)

(let* ((fixture-directory
         (make-pathname :name nil :type nil :defaults *load-truename*))
       (source-root (truename (merge-pathnames "../../../" fixture-directory)))
       (fasl-directory (uiop:getenv "AITOOLS_E2E_NET_CLI_FASL")))
  (unless (and fasl-directory (plusp (length fasl-directory)))
    (error "AITOOLS_E2E_NET_CLI_FASL is required."))
  (asdf:initialize-output-translations
   (list :output-translations
         (list t
               (list (uiop:ensure-directory-pathname fasl-directory)
                     :**/ :*.*.*))
         :ignore-inherited-configuration))
  (asdf:initialize-source-registry
   (list :source-registry (list :directory source-root) :inherit-configuration))
  (asdf:load-system "aitools/cli"))

(defun net-e2e-http-send (method uri timeout)
  (declare (ignore timeout))
  (cond
    ((string= method "GET")
     (let ((response-mode
             (or (uiop:getenv "AITOOLS_E2E_NET_RESPONSE_MODE") "")))
       (list :status 200
             :headers '(("Content-Type" . "text/plain"))
             :body
             (sb-ext:string-to-octets
              (cond
                ((string= response-mode "lines")
                 (format nil "first~%second~%"))
                ((string= response-mode "long-line")
                 (concatenate
                  'string
                  (make-string 16385 :initial-element #\x)
                  (string #\Newline)))
                ((string= response-mode "body")
                 ;; The body case returns exactly the octets the caller names:
                 ;; AITOOLS_E2E_NET_RESPONSE_BODY is the body text, and
                 ;; AITOOLS_E2E_NET_RESPONSE_NEWLINE=1 appends one final LF.
                 (let ((body
                         (or (uiop:getenv "AITOOLS_E2E_NET_RESPONSE_BODY") "")))
                   (if (string= (or (uiop:getenv "AITOOLS_E2E_NET_RESPONSE_NEWLINE")
                                    "")
                                "1")
                       (concatenate 'string body (string #\Newline))
                       body)))
                (t
                 (format nil "fixture response~%")))
              :external-format :utf-8)
             :url uri)))
    ((string= method "HEAD")
     (list :status 200
           :headers '(("Content-Type" . "text/plain"))
           :body #()
           :url uri))
    (t
     (error "Unexpected net HTTP method ~S." method))))

(defun net-e2e-ascii-digit-p (character)
  (char<= #\0 character #\9))

(defun net-e2e-ascii-hex-digit-p (character)
  (or (net-e2e-ascii-digit-p character)
      (char<= #\a character #\f)
      (char<= #\A character #\F)))

(defun net-e2e-parse-ipv4 (text)
  "TEXT as the four octets of a dotted quad."
  (let ((parts (uiop:split-string text :separator '(#\.))))
    (unless (and (= (length parts) 4)
                 (every (lambda (part)
                          (and (<= 1 (length part) 3)
                               (every #'net-e2e-ascii-digit-p part)))
                        parts))
      (error "AITOOLS_E2E_NET_LOOKUP_A is not a dotted quad: ~S." text))
    (coerce (mapcar (lambda (part)
                      (let ((value (parse-integer part)))
                        (unless (<= 0 value 255)
                          (error "AITOOLS_E2E_NET_LOOKUP_A octet is out of range: ~S."
                                 text))
                        value))
                    parts)
            '(vector (unsigned-byte 8)))))

(defun net-e2e-parse-ipv6 (text)
  "TEXT as eight colon-separated 16-bit groups, without compression."
  (let ((groups (uiop:split-string text :separator '(#\:))))
    (unless (and (= (length groups) 8)
                 (every (lambda (group)
                          (and (<= 1 (length group) 4)
                               (every #'net-e2e-ascii-hex-digit-p group)))
                        groups))
      (error "AITOOLS_E2E_NET_LOOKUP_AAAA is not eight hex groups: ~S." text))
    (coerce (loop for group in groups
                  for value = (parse-integer group :radix 16)
                  append (list (ldb (byte 8 8) value)
                               (ldb (byte 8 0) value)))
            '(vector (unsigned-byte 8)))))

(defun net-e2e-lookup (host)
  (let ((mode (or (uiop:getenv "AITOOLS_E2E_NET_LOOKUP_MODE") "")))
    (cond
      ((string= mode "stall")
       (unless (string= host "stall.fixture.invalid")
         (error "Unexpected stalled resolver host ~S." host))
       (let* ((marker (uiop:getenv "AITOOLS_E2E_NET_LOOKUP_MARKER"))
              (port (uiop:getenv "AITOOLS_E2E_NET_LOOKUP_PORT"))
              (socket
                (make-instance 'sb-bsd-sockets:inet-socket :type :stream :protocol :tcp))
              (stream nil))
         (unless marker
           (error "AITOOLS_E2E_NET_LOOKUP_MARKER is required in stall mode."))
         (unless port
           (error "AITOOLS_E2E_NET_LOOKUP_PORT is required in stall mode."))
         (with-open-file (output marker :direction :output :if-exists :supersede)
           (write (get-universal-time) :stream output)
           (terpri output))
         (unwind-protect
              (progn
                (sb-bsd-sockets:socket-connect socket #(127 0 0 1) (parse-integer port))
                (setf stream
                      (sb-bsd-sockets:socket-make-stream
                       socket :input t :output nil :element-type '(unsigned-byte 8)
                       :buffering :none :auto-close nil))
                (read-byte stream nil nil))
           (when stream
             (close stream))
           (sb-bsd-sockets:socket-close socket))
         nil))
      ((string= mode "loopback")
       (unless (string= host "stall.fixture.invalid")
         (error "Unexpected loopback resolver host ~S." host))
       (list (cons :inet #(127 0 0 1))))
      ((string= mode "resolved")
       (unless (string= host "fixture.example")
         (error "Unexpected fixture resolver host ~S." host))
       (list (cons :inet #(192 0 2 7))
             (cons :inet6 #(32 1 13 184 0 0 0 0 0 0 0 0 0 0 0 1))))
      ((string= mode "records")
       (let ((expected-host (uiop:getenv "AITOOLS_E2E_NET_LOOKUP_HOST"))
             (a (uiop:getenv "AITOOLS_E2E_NET_LOOKUP_A"))
             (aaaa (uiop:getenv "AITOOLS_E2E_NET_LOOKUP_AAAA")))
         (unless (and expected-host a aaaa)
           (error "AITOOLS_E2E_NET_LOOKUP_HOST, _A, and _AAAA are required in records mode."))
         (unless (string= host expected-host)
           (error "Unexpected records resolver host ~S." host))
         (list (cons :inet (net-e2e-parse-ipv4 a))
               (cons :inet6 (net-e2e-parse-ipv6 aaaa)))))
      (t
       (error "AITOOLS_E2E_NET_LOOKUP_MODE is required.")))))

(defun net-e2e-dependencies (&rest arguments)
  (declare (ignore arguments))
  (let* ((http-mode
           (or (uiop:getenv "AITOOLS_E2E_NET_HTTP_MODE") "fixture"))
         (boundaries (cl-boundary-kit:make-boundary-context))
         (resolver
           (aitools.net.infrastructure:make-os-resolver
            :lookup-function #'net-e2e-lookup))
         (http-send
           (if (member http-mode '("transport" "unavailable") :test #'string=)
               (aitools.net.infrastructure:make-http-requester resolver)
             #'net-e2e-http-send)))
    (setf boundaries
          (cl-boundary-kit:boundary-context-with
           boundaries :net-http-send http-send))
    (cl-boundary-kit:boundary-context-with
     boundaries :net-resolve resolver)))

(defun net-e2e-image-entry-point ()
  (let ((registration
          (assoc :net aitools/cli::*context-command-registrations*)))
    (unless registration
      (error "The net context registration is unavailable."))
    (setf (third registration) (function net-e2e-dependencies)))
  (setf aitools/cli::*application*
        (multiple-value-list (aitools/cli::build-app)))
  (if (string= (or (uiop:getenv "AITOOLS_E2E_NET_HTTP_MODE") "") "unavailable")
      (let ((aitools.net.infrastructure::*http-client-send-function*
              (lambda (&rest arguments)
                (declare (ignore arguments))
                (error
                 (make-condition 'http-kit:http-unsupported-feature
                                 :message "fixture feature unavailable"
                                 :feature :fixture)))))
        (aitools/cli::image-entry-point))
    (aitools/cli::image-entry-point)))

(defmethod asdf:output-files :around
    ((operation asdf:program-op)
     (system (eql (asdf:find-system "aitools/cli"))))
  (declare (ignore operation system))
  (let ((target (uiop:getenv "AITOOLS_E2E_NET_CLI_OUTPUT")))
    (unless (and target (plusp (length target)))
      (error "AITOOLS_E2E_NET_CLI_OUTPUT is required."))
    (values (list (pathname target)) t)))

(progn
  (setf (asdf/system:component-entry-point (asdf:find-system "aitools/cli"))
        "CL-USER::NET-E2E-IMAGE-ENTRY-POINT")
  (asdf:operate 'asdf:program-op "aitools/cli"))
