(in-package #:aitools.net.test)

(describe "aitools net decoded body limit integration"
  (it "accepts decoded bodies up to the limit and rejects the next byte"
    (aitools.test.support:call-with-temporary-directory
     (lambda (directory)
       (multiple-value-bind (ca-certificate ca-key)
           (%https-test-certificate directory "trusted")
         (multiple-value-bind (server-certificate server-key)
             (%https-test-signed-certificate
              directory "trusted-server" ca-certificate ca-key
              "localhost" "DNS:localhost,IP:127.0.0.1")
           (let* ((script
                    (format nil "~{~A~%~}"
  (list "import gzip, http.server, ssl, sys"
        "class Handler(http.server.BaseHTTPRequestHandler):"
        " def do_GET(self):"
        "  body = gzip.compress(bytes([120]) * int(self.path[1:]))"
        "  self.send_response(200)"
        "  self.send_header(\"Content-Encoding\", \"gzip\")"
        "  self.send_header(\"Content-Length\", str(len(body)))"
        "  self.end_headers()"
        "  self.wfile.write(body)"
        " def log_message(self, *args): pass"
        "server = http.server.ThreadingHTTPServer((\"127.0.0.1\", 0), Handler)"
        "context = ssl.SSLContext(ssl.PROTOCOL_TLS_SERVER)"
        "context.load_cert_chain(sys.argv[1], sys.argv[2])"
        "server.socket = context.wrap_socket(server.socket, server_side=True)"
        "print(server.server_port, flush=True)"
        "server.serve_forever()")))
                  (server (sb-ext:run-program "python3.14"
                                              (list "-c" script
                                                    (namestring server-certificate)
                                                    (namestring server-key))
                                              :search t :wait nil :output :stream :error nil)))
             (unwind-protect
                  (let ((port (parse-integer (read-line (sb-ext:process-output server)))))
                    (%https-test-call-with-trust-anchor
                     ca-certificate
                     (lambda ()
                       (dolist (size (list (1- (* 16 1024 1024))
                                           (* 16 1024 1024)
                                           (1+ (* 16 1024 1024))))
                         (multiple-value-bind (kind response detail)
                             (%https-test-outcome
                              (%https-test-requester) "GET"
                              (format nil "https://localhost:~D/~D" port size) 5d0)
                           (if (> size (* 16 1024 1024))
                               (progn
                                 (expect kind :to-be :error)
                                 (expect response :to-equal "refusal.too-large"))
                               (progn
                                 (%https-test-expect-success "compressed GET" kind response detail)
                                 (expect (getf response :status) :to-be 200)
                                 (expect (length (getf response :body)) :to-be size))))))))
               (%https-test-stop-server server)))))))))
