(in-package :cl-user)
(defpackage dexador-test
  (:use :cl
        :rove)
  (:import-from :clack.test
                :*clack-test-port*
                :*clack-test-access-port*
                :port-available-p
                :localhost))
(in-package :dexador-test)

(defun random-port ()
  "Return a port number not in use from 50000 to 60000."
  ;; IGNORE-ERRORS: binding can fail with errors clack.test doesn't handle,
  ;; e.g. WSAEACCES when the port is in a Windows excluded port range (Hyper-V).
  (loop for port from (+ 50000 (random 1000)) upto 60000
        if (ignore-errors (port-available-p port))
          return port))

(defmacro testing-app ((desc &key use-connection-pool) app &body body)
  ;; Disable clack.test's own port picking: its PORT-AVAILABLE-P chokes on
  ;; Windows excluded port ranges, so choose the port with ours instead.
  `(let* ((clack.test:*random-port* nil)
          (*clack-test-port* (random-port))
          (clack.test:*clack-test-access-port* *clack-test-port*))
     (clack.test:testing-app ,desc ,app
       ;; Clack's TESTING-APP sets dex:*use-connection-pool* to NIL,
       ;; but we need to change it in some tests
       (let ((dex:*use-connection-pool* ,use-connection-pool))
         (dex:clear-connection-pool)
         ,@body))))

;;; A loopback server on raw usocket sockets, for tests that need exact
;;; control over the bytes on the wire.

(defun crlf-text (&rest lines)
  "LINES joined with CRLF, followed by an empty line (end of a head)."
  (format nil "~{~A~C~C~}~C~C"
          (loop for l in lines collect l collect #\Return collect #\Newline)
          #\Return #\Newline))

(defun read-request-head (stream)
  "Octets up to CRLFCRLF as a string, or NIL at EOF."
  (let ((out (make-string-output-stream))
        (tail '()))
    (loop for b = (read-byte stream nil nil)
          do (unless b (return-from read-request-head nil))
             (write-char (code-char b) out)
             (setf tail (last (append tail (list b)) 4))
             (when (equal tail '(13 10 13 10))
               (return (get-output-stream-string out))))))

(defun skip-request-body (head stream)
  "Read and drop the body of a request with a Content-Length."
  (let ((start (search "content-length:" head :test #'char-equal)))
    (when start
      (loop repeat (parse-integer head :start (+ start 15) :junk-allowed t)
            do (read-byte stream nil nil)))))

(defun call-with-raw-server (respond fn)
  "Run a loopback server. RESPOND is called with each request head and the
connection number, and returns a response string, :SILENT (say nothing
for 3 seconds), :CLOSE (hang up) or (RESPONSE :CLOSE) (send RESPONSE,
then hang up). FN is called with the port and a cons
whose car is the request log, newest first, as (connection-number . head)."
  (let* ((server (usocket:socket-listen "127.0.0.1" 0
                                        :reuse-address t
                                        :element-type '(unsigned-byte 8)))
         (port (usocket:get-local-port server))
         (log (list nil))
         (n 0)
         (acceptor
           (bt:make-thread
            (lambda ()
              (ignore-errors
               (loop
                 (let ((client (usocket:socket-accept server))
                       (conn (incf n)))
                   (bt:make-thread
                    (lambda ()
                      (ignore-errors
                       (unwind-protect
                            (let ((s (usocket:socket-stream client)))
                              (loop for head = (read-request-head s)
                                    while head
                                    do (push (cons conn head) (car log))
                                       (skip-request-body head s)
                                       (let ((answer (funcall respond head conn)))
                                         (case answer
                                           (:silent (sleep 3) (return))
                                           (:close (return))
                                           (t (write-sequence (babel:string-to-octets
                                                               (if (consp answer) (first answer) answer))
                                                              s)
                                              (finish-output s)
                                              ;; (RESPONSE :CLOSE): hang up after the response.
                                              (when (consp answer) (return)))))))
                         (usocket:socket-close client))))))))))))
    (unwind-protect (funcall fn port log)
      (usocket:socket-close server)
      (ignore-errors (bt:destroy-thread acceptor)))))

(defmacro with-proxy-capable-backend (() &body body)
  "Run BODY with a proxy-testable backend. These tests proxy to loopback
origins, which WinHTTP always bypasses, so use usocket on Windows.
The winhttp backend is covered by dexador-integration-test instead."
  #-windows `(progn ,@body)
  #+windows `(let ((dex:*dexador-backend* :usocket))
               ,@body))

(defun proxied-by (headers)
  "Which test proxy served the response, or NIL when it was direct."
  (gethash dexador-test.proxy:+proxied-by-header+ headers))

(deftest normal-case-tests
  (testing-app ("normal case")
      (lambda (env)
        `(200 (:content-length ,(length (getf env :request-uri))) (,(getf env :request-uri))))
    (testing "GET"
      (multiple-value-bind (body code headers)
          (dex:get (localhost "/foo")
                   :headers '((:x-foo . "ppp")))
        (ok (eql code 200))
        (ok (equal body "/foo"))
        (ok (equal (gethash "content-length" headers) "4"))))
    (testing "HEAD"
      (multiple-value-bind (body code)
          (dex:head (localhost "/foo"))
        (ok (eql code 200))
        (ok (equal body ""))))
    (testing "PUT"
      (multiple-value-bind (body code)
          (dex:put (localhost "/foo"))
        (ok (eql code 200))
        (ok (equal body "/foo"))))
    (testing "DELETE"
      (multiple-value-bind (body code)
          (dex:delete (localhost "/foo"))
        (ok (eql code 200))
        (ok (equal body "/foo"))))))

(deftest host-header-tests
  (testing-app ("Host header")
      (lambda (env)
        (let ((host (gethash "host" (getf env :headers))))
          `(200 (:content-length ,(length host)) (,host))))
    (testing "userinfo in the URI is not sent in the Host header"
      (let ((uri (quri:uri (localhost "/"))))
        (setf (quri:uri-userinfo uri) "user:pass")
        (multiple-value-bind (body code)
            (dex:get uri)
          (ok (eql code 200))
          (ok (equal body (quri:uri-authority (quri:uri (localhost "/"))))))))))

(deftest proxy-http-tests
  #+windows
  (skip "Skipped proxy tests on Windows")
  #-windows
  (testing-app ("proxy (http) case")
      ;; The app plays the proxy: it echoes the Host header and the request
      ;; target, which is in absolute-form for a request to a proxy
      ;; (RFC 9112 section 3.2.2).
      (lambda (env)
        (let ((body (format nil "~A~%~A"
                            (gethash "host" (getf env :headers))
                            (getf env :request-uri))))
          `(200 (:content-length ,(length body)) (,body))))
    (testing "GET"
      (multiple-value-bind (body code)
          (dex:get "http://lisp.org/foo"
                   :headers '((:x-foo . "ppp"))
                   :proxy (localhost))
        (ok (eql code 200))
        (ok (equal body (format nil "lisp.org~%http://lisp.org/foo")))))
    (testing "GET with a port and a query"
      (multiple-value-bind (body code)
          (dex:get "http://lisp.org:8080/foo?a=1&b=2"
                   :proxy (localhost))
        (ok (eql code 200))
        (ok (equal (subseq body (1+ (position #\Newline body)))
                   "http://lisp.org:8080/foo?a=1&b=2"))))
    (testing "a direct request keeps the origin-form"
      (multiple-value-bind (body code)
          (dex:get (localhost "/foo?a=1"))
        (ok (eql code 200))
        (ok (equal (subseq body (1+ (position #\Newline body))) "/foo?a=1"))))
    (testing "HEAD"
      (multiple-value-bind (body code)
          (dex:head "http://lisp.org/foo"
                    :proxy (localhost))
        (ok (eql code 200))
        (ok (equal body ""))))
    (testing "PUT"
      (multiple-value-bind (body code)
          (dex:put "http://lisp.org/foo"
                   :proxy (localhost))
        (ok (eql code 200))
        (ok (equal body (format nil "lisp.org~%http://lisp.org/foo")))))
    (testing "DELETE"
      (multiple-value-bind (body code)
          (dex:delete "http://lisp.org/foo"
                      :proxy (localhost))
        (ok (eql code 200))
        (ok (equal body (format nil "lisp.org~%http://lisp.org/foo")))))))

(deftest proxy-forwarding-tests
  (with-proxy-capable-backend ()
    (testing-app ("proxy (http) case")
        (lambda (env)
          (let ((body (format nil "~A~%~A"
                              (gethash "host" (getf env :headers))
                              (getf env :request-uri))))
            `(200 (:content-length ,(length body)) (,body))))
      (dexador-test.proxy:with-test-proxy (proxy)
        (let ((proxy-url (dexador-test.proxy:test-proxy-url proxy))
              (expected (format nil "~A~%/foo"
                                (quri:uri-authority (quri:uri (localhost))))))
          (testing "GET"
            (multiple-value-bind (body code headers)
                (dex:get (localhost "/foo")
                         :headers '((:x-foo . "ppp"))
                         :proxy proxy-url)
              (ok (eql code 200))
              (ok (equal body expected))
              (ok (equal (proxied-by headers) "cl-test-proxy"))))
          (testing "HEAD"
            (multiple-value-bind (body code headers)
                (dex:head (localhost "/foo") :proxy proxy-url)
              (ok (eql code 200))
              (ok (equal body ""))
              (ok (equal (proxied-by headers) "cl-test-proxy"))))
          (testing "PUT"
            (multiple-value-bind (body code headers)
                (dex:put (localhost "/foo") :proxy proxy-url)
              (ok (eql code 200))
              (ok (equal body expected))
              (ok (equal (proxied-by headers) "cl-test-proxy"))))
          (testing "DELETE"
            (multiple-value-bind (body code headers)
                (dex:delete (localhost "/foo") :proxy proxy-url)
              (ok (eql code 200))
              (ok (equal body expected))
              (ok (equal (proxied-by headers) "cl-test-proxy"))))
          (testing "the proxy received absolute-form request targets"
            (ok (every (lambda (line)
                         (search " http://" line))
                       (dexador-test.proxy:test-proxy-requests proxy)))))))))

(deftest proxy-auth-tests
  (with-proxy-capable-backend ()
    (testing-app ("proxy (Basic auth) case")
        (lambda (env)
          (declare (ignore env))
          '(200 (:content-length 2) ("OK")))
      (dexador-test.proxy:with-test-proxy (proxy :basic-auth '("proxyuser" . "proxypass"))
        (testing "no credentials -> 407"
          (handler-case
              (progn (dex:get (localhost "/") :proxy (dexador-test.proxy:test-proxy-url proxy))
                     (fail "Expected HTTP-REQUEST-PROXY-AUTHENTICATION-REQUIRED"))
            (dex:http-request-proxy-authentication-required (e)
              (ok (eql (dex:response-status e) 407)))))
        (testing "wrong credentials -> 407"
          (handler-case
              (progn (dex:get (localhost "/")
                              :proxy (dexador-test.proxy:test-proxy-url proxy :userinfo "proxyuser:wrong"))
                     (fail "Expected HTTP-REQUEST-PROXY-AUTHENTICATION-REQUIRED"))
            (dex:http-request-proxy-authentication-required (e)
              (ok (eql (dex:response-status e) 407)))))
        (testing "user:pass@host proxy URL sends Proxy-Authorization"
          (multiple-value-bind (body code headers)
              (dex:get (localhost "/")
                       :proxy (dexador-test.proxy:test-proxy-url proxy :userinfo "proxyuser:proxypass"))
            (ok (eql code 200))
            (ok (equal body "OK"))
            (ok (equal (proxied-by headers) "cl-test-proxy"))))))))

(deftest proxy-bypass-tests
  (with-proxy-capable-backend ()
    (testing-app ("proxy bypass (*no-proxy*) case")
        (lambda (env)
          (declare (ignore env))
          '(200 (:content-length 2) ("OK")))
      (dexador-test.proxy:with-test-proxy (proxy)
        (let ((dex:*default-proxy* (dexador-test.proxy:test-proxy-url proxy)))
          (testing "*default-proxy* routes through the proxy"
            (multiple-value-bind (body code headers) (dex:get (localhost "/"))
              (declare (ignore body))
              (ok (eql code 200))
              (ok (equal (proxied-by headers) "cl-test-proxy"))))
          (testing "*no-proxy* pattern bypasses the proxy"
            (let ((dex:*no-proxy* "127.0.0.0/8,localhost"))
              (multiple-value-bind (body code headers) (dex:get (localhost "/"))
                (declare (ignore body))
                (ok (eql code 200))
                (ok (null (proxied-by headers)))))))))))

(deftest winhttp-ntlm-auth-tests
  #-windows
  (skip "NTLM authentication tests target the winhttp backend (Windows only)")
  #+windows
  (let ((dex:*dexador-backend* :winhttp))
    (flet ((url (server)
             (format nil "http://127.0.0.1:~D/" (dexador-test.ntlm:ntlm-server-port server))))
      (testing "the strongest authentication scheme is selected"
        (ok (eq (dexador.backend.winhttp::select-auth-scheme-from-mask
                 (logior dexador.backend.winhttp::+WINHTTP_AUTH_SCHEME_BASIC+
                         dexador.backend.winhttp::+WINHTTP_AUTH_SCHEME_NTLM+))
                :ntlm)))
      (testing "autologon defaults to the intranet zone"
        (ok (= (dexador.backend.winhttp::autologon-policy-value)
               dexador.backend.winhttp::+WINHTTP_AUTOLOGON_SECURITY_LEVEL_MEDIUM+)))
      (testing "explicit NTLM credentials complete the challenge/resend handshake"
        (dexador-test.ntlm:with-ntlm-server (server)
          (multiple-value-bind (body code)
              (dex:get (url server) :basic-auth (cons "user" "pass") :force-string t)
            (ok (eql code 200))
            (ok (equal body "SSO-OK"))
            ;; Full handshake over one kept-alive connection: Type 1 then Type 3.
            (ok (equal (dexador-test.ntlm:ntlm-server-message-types server) '(1 3))))))
      (testing "single sign-on engages NTLM with the logged-on credentials"
        (dexador-test.ntlm:with-ntlm-server (server)
          ;; :LOW is required here because the stub listens on an IP address;
          ;; the default :MEDIUM policy only releases credentials to intranet
          ;; zone *names*. Production code should keep :MEDIUM.
          (let ((dex:*winhttp-autologon-policy* :low))
            ;; The loopback logon token can't finish NTLM against a 127.0.0.1 fake,
            ;; but the client must at least offer NTLM (a Type 1) using default
            ;; credentials -- that is the single-sign-on path being exercised.
            (ignore-errors (dex:get (url server)))
            (ok (member 1 (dexador-test.ntlm:ntlm-server-message-types server))))))
      (testing "*use-default-credentials* nil leaves the challenge unanswered"
        (dexador-test.ntlm:with-ntlm-server (server)
          (let ((dex:*use-default-credentials* nil))
            (handler-case
                (progn (dex:get (url server))
                       (fail "Expected HTTP-REQUEST-UNAUTHORIZED"))
              (dex:http-request-unauthorized (e)
                (ok (eql (dex:response-status e) 401)))))
          (ok (null (dexador-test.ntlm:ntlm-server-message-types server)))))
      (testing "so does the :high policy"
        (dexador-test.ntlm:with-ntlm-server (server)
          (let ((dex:*winhttp-autologon-policy* :high))
            (ok (signals (dex:get (url server)) 'dex:http-request-unauthorized)))
          (ok (null (dexador-test.ntlm:ntlm-server-message-types server))))))))

(deftest proxy-resolution-tests
  (testing "single environment proxy remains a fallback for both schemes"
    (let ((http-only (dexador.util::make-environment-proxy nil "http://p-http:8080" nil))
          (https-only (dexador.util::make-environment-proxy "http://p-https:8080" nil nil))
          (http-and-all (dexador.util::make-environment-proxy
                         nil "http://p-http:8080" "http://p-all:1080")))
      (ok (equal (dexador.util:resolve-proxy "https://example.com/" http-only)
                 "http://p-http:8080"))
      (ok (equal (dexador.util:resolve-proxy "http://example.com/" https-only)
                 "http://p-https:8080"))
      (ok (equal (dexador.util:resolve-proxy "http://example.com/" http-and-all)
                 "http://p-http:8080"))
      (ok (equal (dexador.util:resolve-proxy "https://example.com/" http-and-all)
                 "http://p-all:1080"))))
  (testing "per-scheme proxy alist"
    (let ((cfg '(("https" . "http://p-https:8080")
                 ("http"  . "http://p-http:8080")
                 ("https://special.example.com" . "http://p-host:9090")
                 ("*"     . "http://p-all:1080"))))
      (ok (equal (dexador.util:resolve-proxy "https://api.example.com/x" cfg) "http://p-https:8080"))
      (ok (equal (dexador.util:resolve-proxy "http://api.example.com/x" cfg) "http://p-http:8080"))
      (ok (equal (dexador.util:resolve-proxy "https://special.example.com/y" cfg) "http://p-host:9090")
          "per-host key wins over per-scheme")
      (ok (equal (dexador.util:resolve-proxy "ftp://files.example.com/z" cfg) "http://p-all:1080")
          "falls back to \"*\"")))
  (testing "IPv6 per-host proxy keys (bare and bracketed)"
    (let ((bare '(("https://::1" . "http://p-bare:1")
                  ("https" . "http://p-https:1")))
          (bracketed '(("https://[::1]" . "http://p-bracket:1")
                       ("https" . "http://p-https:1"))))
      (ok (equal (dexador.util:resolve-proxy "https://[::1]/" bare) "http://p-bare:1")
          "bare scheme://host key matches bracketed URI host")
      (ok (equal (dexador.util:resolve-proxy "https://[::1]/" bracketed) "http://p-bracket:1")
          "bracketed scheme://host key matches")))
  (testing "format-host-port brackets IPv6"
    (ok (equal (dexador.util:format-host-port "example.com" 8080) "example.com:8080"))
    (ok (equal (dexador.util:format-host-port "::1" 8080) "[::1]:8080"))
    (ok (equal (dexador.util:format-host-port "[::1]" 8080) "[::1]:8080")))
  (testing "absolute-form request target omits userinfo"
    (let ((line (babel:octets-to-string
                 (fast-io:with-fast-output (buffer)
                   (dexador.util:write-first-line
                    :get (quri:uri "http://user:pass@example.com/path?q=1#fragment")
                    1.1 buffer t)))))
      (ok (equal line (format nil "GET http://example.com/path?q=1 HTTP/1.1~C~C"
                              #\Return #\Newline)))))
  (testing "string proxy applies to every scheme (backward compatible)"
    (ok (equal (dexador.util:resolve-proxy "https://x.com/" "http://oneproxy:3128") "http://oneproxy:3128"))
    (ok (null (dexador.util:resolve-proxy "https://x.com/" nil)))
    (ok (null (dexador.util:resolve-proxy "https://x.com/" '(("http" . "http://p:1"))))
        "unmatched scheme yields NIL, not an error"))
  (testing "NO_PROXY host matching"
    (ok (dexador.util:host-bypassed-p "example.com" "example.com"))
    (ok (dexador.util:host-bypassed-p "api.example.com" ".example.com"))
    (ok (dexador.util:host-bypassed-p "api.example.com" "example.com"))
    (ng (dexador.util:host-bypassed-p "notexample.com" "example.com") "suffix must align on a dot")
    (ok (dexador.util:host-bypassed-p "anything.net" "*") "\"*\" bypasses all")
    (ok (dexador.util:host-bypassed-p "example.com" "example.com:443") ":port in pattern is ignored")
    (ok (dexador.util:host-bypassed-p "a.foo.org" '("bar.com" ".foo.org")) "list form")
    (ng (dexador.util:host-bypassed-p "a.foo.org" nil)))
  (testing "NO_PROXY IP and CIDR matching"
    (ok (dexador.util:host-bypassed-p "127.0.0.1" "127.0.0.1"))
    (ok (dexador.util:host-bypassed-p "127.0.0.1" "127.0.0.1:8080") ":port on an IP pattern is ignored")
    (ok (dexador.util:host-bypassed-p "10.1.2.3" "10.0.0.0/8"))
    (ok (dexador.util:host-bypassed-p "192.168.1.7" "no-match.com, 192.168.0.0/16"))
    (ng (dexador.util:host-bypassed-p "11.1.2.3" "10.0.0.0/8"))
    (ng (dexador.util:host-bypassed-p "10.1.2.3" "example.com") "IP host never matches a hostname pattern")
    (ng (dexador.util:host-bypassed-p "1.2.3.4" "2.3.4") "IP host requires IP/CIDR match, not a suffix")
    (ok (dexador.util:host-bypassed-p "::1" "::1"))
    (ok (dexador.util:host-bypassed-p "[::1]" "::1") "bracketed URL form of the host")
    (ok (dexador.util:host-bypassed-p "::1" "0:0:0:0:0:0:0:1") "IPv6 compared numerically")
    (ok (dexador.util:host-bypassed-p "fd12:3456::1" "fd00::/8"))
    (ng (dexador.util:host-bypassed-p "2001:db8::1" "fd00::/8"))
    (ok (dexador.util:host-bypassed-p "::1" "::/127") "network written as the unspecified address")
    (ok (dexador.util:host-bypassed-p "2001:db8::1" "::/0"))
    (ng (dexador.util:host-bypassed-p "127.0.0.1" "::1") "no cross-family match"))
  (testing "resolve-proxy honors no-proxy (bypass yields NIL)"
    (let ((dexador.util:*no-proxy* "internal.example.com"))
      (ok (null (dexador.util:resolve-proxy "https://internal.example.com/" "http://p:8080")))
      (ok (equal (dexador.util:resolve-proxy "https://external.com/" "http://p:8080") "http://p:8080")))))

(deftest proxy-socks5-tests
  #+windows
  (skip "SOCKS5 proxy tests are skipped")
  #-windows
  (testing-app ("proxy (socks5) case")
      (flet ((check (uri in out)
               (flexi-streams:with-input-from-sequence (in in)
                 (equalp
                  (flexi-streams:with-output-to-sequence (out :element-type '(unsigned-byte 8))
                    (dexador.backend.usocket::ensure-socks5-connected in out (quri:uri uri) :get))
                  out))))
        (ok (check "http://example.com/"
               #(5 0
                 5 0 0  1  0 0 0 0  0 0)
               #(5 1 0
                 5 1 0  3 11 101 120 97 109 112 108 101 46 99 111 109  0 80)))
        (ok (check "https://example.com/"
               #(5 0
                 5 0 0  1  0 0 0 0  0 0)
               #(5 1 0
                 5 1 0  3 11 101 120 97 109 112 108 101 46 99 111 109  1 187)))
        (ok (check "http://example.com:8080/"
               #(5 0
                 5 0 0  1  0 0 0 0  0 0)
               #(5 1 0
                 5 1 0  3 11 101 120 97 109 112 108 101 46 99 111 109  31 144)))
        (ok (check "https://example.com:8080/"
               #(5 0
                 5 0 0  1  0 0 0 0  0 0)
               #(5 1 0
                 5 1 0  3 11 101 120 97 109 112 108 101 46 99 111 109  31 144)))
        (ok (check "http://example.com/"
                   #(5 0
                     5 0 0  4  0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0  0 0)
                   #(5 1 0
                     5 1 0  3 11 101 120 97 109 112 108 101 46 99 111 109  0 80)))
        (ok (check "http://example.com/"
                   #(5 0
                     5 0 0  3  1 0  0 0)
                   #(5 1 0
                     5 1 0  3 11 101 120 97 109 112 108 101 46 99 111 109  0 80)))
        (handler-case
            (check "http://example.com/"
                   #(4)
                   #())
          (dex:socks5-proxy-request-failed ()
            (ok t)))
        (handler-case
            (check "http://example.com/"
                   #(5 255)
                   #())
          (dex:socks5-proxy-request-failed ()
            (ok t))))

      #+needs-Tor-running-on-localhost
      (let ((proxy "socks5://127.0.0.1:9150"))
        (testing "SOCKS5 GET"
          (multiple-value-bind (body code)
              (dex:get "http://duskgytldkxiuqc6.onion/" :proxy proxy)
            (declare (ignore body))
            (ok (eql code 200))))
        (testing "SOCKS5 GET with SSL"
          (multiple-value-bind (body code)
              (dex:get "https://www.facebookcorewwwi.onion/" :proxy proxy)
            (declare (ignore body))
            (ok (eql code 200)))))))

(defun proxy-from-environment-with (&rest variables)
  "What dexador reads from the environment when HTTPS_PROXY, HTTP_PROXY and
REQUEST_METHOD have the values in the plist VARIABLES (empty when not given)."
  (let* ((names '("HTTPS_PROXY" "HTTP_PROXY" "REQUEST_METHOD" "ALL_PROXY"
                  "https_proxy" "http_proxy" "all_proxy"))
         (saved (mapcar #'uiop:getenv names)))
    (unwind-protect
         (progn
           (dolist (name names)
             (setf (uiop:getenv name)
                   (or (getf variables (intern name :keyword)) "")))
           (dexador.util::proxy-from-environment))
      (loop for name in names
            for value in saved
            do (setf (uiop:getenv name) (or value ""))))))

(deftest proxy-from-environment
  #+windows
  (skip "Skipped proxy tests on Windows")
  #-windows
  (let ((https "http://https.example:3128")
        (http "http://http.example:3128"))
    (testing "HTTPS_PROXY comes first, then HTTP_PROXY"
      (ok (equal https (proxy-from-environment-with :https_proxy https :http_proxy http)))
      (ok (equal http (proxy-from-environment-with :http_proxy http)))
      (ok (null (proxy-from-environment-with))))
    (testing "an empty variable is treated as not set"
      (ok (equal http (proxy-from-environment-with :https_proxy "" :http_proxy http)))
      (ok (null (proxy-from-environment-with :https_proxy "" :http_proxy ""))))
    (testing "HTTP_PROXY is ignored in a CGI program"
      (ok (null (proxy-from-environment-with :http_proxy http :request_method "GET")))
      (ok (equal https (proxy-from-environment-with :https_proxy https :http_proxy http
                                                    :request_method "GET"))))))

(deftest environment-proxy-per-scheme
  (let* ((https "http://https.example:3128")
         (http "http://http.example:3128")
         (dexador.util::*environment-proxy* `(("https" . ,https) ("http" . ,http)))
         (dexador.util::*proxy-from-environment* https)
         (dexador.util:*no-proxy* nil))
    (ok (equal https (dexador.util:resolve-proxy "https://example.com/" https)))
    (ok (equal http (dexador.util:resolve-proxy "http://example.com/" https))
        "each scheme uses its own variable")
    (ok (equal https (dexador.util:resolve-proxy "http://example.com/" (copy-seq https)))
        "a URL the user gave is used for every scheme")
    (ok (null (dexador.util:resolve-proxy "http://example.com/" nil))
        "NIL means no proxy")))

(defun default-proxy-after-image-restore (at-load at-start &key (set nil setp))
  "The value of *DEFAULT-PROXY* after the image restore hook ran. AT-LOAD is
what the environment gave when dexador was loaded and AT-START what it gives
when the image starts. With SET, the user changed *DEFAULT-PROXY* in between."
  (let* ((dexador.util::*proxy-from-environment* at-load)
         (dexador.util:*default-proxy* (if setp set at-load))
         (original (fdefinition 'dexador.util::proxy-from-environment)))
    (unwind-protect
         (progn
           (setf (fdefinition 'dexador.util::proxy-from-environment)
                 (lambda () at-start))
           (dexador.util::restore-default-proxy)
           dexador.util:*default-proxy*)
      (setf (fdefinition 'dexador.util::proxy-from-environment) original))))

(deftest default-proxy-on-image-restore
  (let ((build "http://build.example:3128")
        (run "http://run.example:3128"))
    (testing "the hook is registered"
      (ok (member 'dexador.util::restore-default-proxy uiop:*image-restore-hook*))
      #+sbcl
      (ok (member 'dexador.util::restore-default-proxy sb-ext:*init-hooks*)))
    (testing "a value that came from the environment is read again"
      (ok (equal run (default-proxy-after-image-restore nil run)))
      (ok (equal run (default-proxy-after-image-restore build run)))
      (ok (null (default-proxy-after-image-restore build nil))))
    (testing "a value the user set is kept"
      (ok (equal "http://mine.example:8080"
                 (default-proxy-after-image-restore build run
                                                    :set "http://mine.example:8080")))
      (ok (null (default-proxy-after-image-restore build run :set nil))
          "NIL still means no proxy")
      (ok (equal build (default-proxy-after-image-restore
                        build run :set (copy-seq build)))))
    (testing "known limit: NIL set when the environment gave NIL is read again"
      (ok (equal run (default-proxy-after-image-restore nil run :set nil))))))

(deftest proxy-connect-refused-tests
  #+windows
  (skip "Skipped proxy tests on Windows")
  #-windows
  (dolist (status '("502 Bad Gateway" "407 Proxy Authentication Required"))
    (testing (format nil "the proxy answers CONNECT with ~A" status)
      (call-with-raw-server
       (lambda (head conn)
         (declare (ignore head conn))
         (concatenate 'string
                      (crlf-text (format nil "HTTP/1.1 ~A" status)
                                 "Content-Length: 4")
                      "nope"))
       (lambda (port log)
         (let ((c (handler-case
                      (dex:get "https://origin.test/"
                               :proxy (format nil "http://127.0.0.1:~D" port)
                               :use-connection-pool nil)
                    (error (e) e))))
           (ok (typep c 'dex:http-proxy-connect-failed)
               (format nil "~A: ~A" (type-of c) c))
           (when (typep c 'dex:http-proxy-connect-failed)
             (ok (= (parse-integer status :junk-allowed t) (dex:response-status c)))
             (ok (equal (subseq status 4) (dex:proxy-connect-reason c))))
           (ok (search "CONNECT origin.test:443" (cdr (first (car log)))))))))))

(deftest redirection-tests
  (testing-app ("redirection")
      (lambda (env)
        (let ((id (parse-integer (subseq (getf env :path-info) 1))))
          (cond
            ((= id 3)
             '(200 (:content-length 2) ("OK")))
            ((<= 300 id 399)
             `(,id (:location "/200") ()))
            ((= id 200)
             (let ((method (princ-to-string (getf env :request-method))))
               `(200 (:content-length ,(length method))
                     (,method))))
            (t
             `(302 (:location ,(format nil "/~D" (1+ id))) ())))))
    (testing "redirect"
      (multiple-value-bind (body code headers)
          (dex:get (localhost "/1"))
        (ok (eql code 200))
        (ok (equal body "OK"))
        (ok (equal (gethash "content-length" headers)
                   (princ-to-string 2)))))
    (testing "not enough redirect"
      (multiple-value-bind (body code headers)
          (dex:get (localhost "/1") :max-redirects 0)
        (declare (ignore body))
        (ok (eql code 302))
        (ok (equal (gethash "location" headers) "/2"))))
    (testing "exceed max redirect"
      (multiple-value-bind (body code headers)
          (dex:get (localhost "/4") :max-redirects 7)
        (declare (ignore body))
        (ok (eql code 302))
        (ok (equal (gethash "location" headers) "/12"))))
    (testing "POST redirects as GET"
      (multiple-value-bind (body code headers uri)
          (dex:post (localhost "/301"))
        (declare (ignore headers))
        (ok (eql code 200))
        (ok (equal body "GET"))
        (ok (equal (quri:uri-path uri) "/200"))))
    (testing "POST redirects as POST for 307"
      (multiple-value-bind (body code headers uri)
          (dex:post (localhost "/307"))
        (declare (ignore headers))
        (ok (eql code 200))
        (ok (equal body "POST"))
        (ok (equal (quri:uri-path uri) "/200"))))))

(deftest cross-host-redirect-credential-stripping-tests
  ;; Outer server: target that echoes back the Authorization header (or empty string)
  (testing-app ("cross-host redirect target")
      (lambda (env)
        (let ((auth (or (gethash "authorization" (getf env :headers)) "")))
          `(200 (:content-length ,(length auth)) (,auth))))
    (let ((target-port *clack-test-port*))
      ;; Inner server: redirects all requests to the target server (different port = different host)
      (testing-app ("cross-host redirect origin")
          (lambda (env)
            (declare (ignore env))
            `(302 (:location ,(format nil "http://127.0.0.1:~A/" target-port)) ()))
        (let ((dexador.util:*default-proxy* nil))
          (testing "basic-auth is stripped on cross-host redirect"
            (multiple-value-bind (body code)
                (dex:get (localhost "/") :basic-auth '("user" . "pass"))
              (ok (eql code 200))
              (ok (equal body "") "Authorization header must not reach the target")))
          (testing "bearer-auth is stripped on cross-host redirect"
            (multiple-value-bind (body code)
                (dex:get (localhost "/") :bearer-auth "my-secret-token")
              (ok (eql code 200))
              (ok (equal body "") "Authorization header must not reach the target")))
          (testing "keyword :authorization header is stripped on cross-host redirect"
            (multiple-value-bind (body code)
                (dex:get (localhost "/") :headers '((:authorization . "Bearer explicit")))
              (ok (eql code 200))
              (ok (equal body "") "Authorization header must not reach the target")))
          (testing "string Authorization header is stripped on cross-host redirect"
            (multiple-value-bind (body code)
                (dex:get (localhost "/") :headers '(("Authorization" . "Bearer string-key")))
              (ok (eql code 200))
              (ok (equal body "") "Authorization header must not reach the target"))))))))

(deftest same-host-redirect-credential-preservation-tests
  ;; Single server: /redirect-post returns 301 to /echo-auth; /echo-auth echoes Authorization header
  (testing-app ("same-host redirect credential preservation")
      (lambda (env)
        (cond
          ((string= (getf env :path-info) "/redirect-post")
           '(301 (:location "/echo-auth") ()))
          ((string= (getf env :path-info) "/echo-auth")
           (let ((auth (or (gethash "authorization" (getf env :headers)) "")))
             `(200 (:content-length ,(length auth)) (,auth))))
          (t '(404 () ()))))
    (let ((dexador.util:*default-proxy* nil))
      (testing "basic-auth preserved on same-host POST 301 redirect (method-change case)"
        (multiple-value-bind (body code)
            (dex:post (localhost "/redirect-post") :basic-auth '("user" . "pass"))
          (ok (eql code 200))
          (ok (not (equal body "")) "Authorization header must be preserved on same-host redirect"))))))

(deftest content-disposition-tests
  #+windows
  (skip "Content-Disposition tests are skipped")
  #-windows
  (testing "content-disposition"
    (ok (equal (dexador.backend.usocket::content-disposition "upload" #P"data/plain-file.txt")
               (format nil "Content-Disposition: form-data; name=\"upload\"; filename=\"plain-file.txt\"~C~C"
                       #\Return #\Newline))
        "ASCII file name")
    (ok (equal (dexador.backend.usocket::content-disposition "upload" #P"data/plain file.txt")
               (format nil "Content-Disposition: form-data; name=\"upload\"; filename=\"plain file.txt\"~C~C"
                       #\Return #\Newline))
        "ASCII file name with space")
    #+ecl
    (skip "Skipped because UTF-8 pathname is not allowed on ECL")
    #-ecl
    (ok (equal (dexador.backend.usocket::content-disposition "upload" #P"data/foo-あいうえお.txt")
               (format nil "Content-Disposition: form-data; name=\"upload\"; filename*=UTF-8''foo-%E3%81%82%E3%81%84%E3%81%86%E3%81%88%E3%81%8A.txt~C~C"
                       #\Return #\Newline))
        "UTF-8 file name")
    (ok (equal (dexador.backend.usocket::content-disposition "title" "ignore")
               (format nil "Content-Disposition: form-data; name=\"title\"~C~C"
                       #\Return #\Newline))
        "string value")))

;; SBCL replaces LF with CRLF when reading from a stream on Windows
(defun replace-crlf-to-lf (string)
  (ppcre:regex-replace-all (format nil "~C~C" #\Return #\Newline)
                           string
                           (format nil "~C" #\Newline)))

(deftest post-request-tests
  (testing-app ("POST request")
      (lambda (env)
        (cond
          ((string= (getf env :path-info) "/upload")
           (let ((buf (make-array (getf env :content-length)
                                  :element-type '(unsigned-byte 8))))
             (read-sequence buf (getf env :raw-body))
             `(200 ()
                   (,(replace-crlf-to-lf (babel:octets-to-string buf))))))
          (t
           (let ((req (lack.request:make-request env)))
             `(200 ()
                   (,(with-output-to-string (s)
                       (loop for (k . v) in (lack.request:request-body-parameters req)
                             do (format s "~&~A: ~A~%"
                                        k
                                        (cond
                                          ((and (consp v)
                                                (streamp (car v)))
                                           (let* ((buf (make-array 1024 :element-type '(unsigned-byte 8)))
                                                  (n (read-sequence buf (car v))))
                                             (replace-crlf-to-lf (babel:octets-to-string (subseq buf 0 n)))))
                                          ((consp v)
                                           (car v))
                                          (t v)))))))))))
    (testing "content in alist"
      (multiple-value-bind (body code headers)
          (dex:post (localhost)
                    :content '(("name" . "Eitaro")
                               ("email" . "e.arrows@gmail.com")))
        (declare (ignore headers))
        (ok (eql code 200))
        (ok (equal body (format nil "name: Eitaro~%email: e.arrows@gmail.com~%")))))
    (testing "string content"
      (multiple-value-bind (body code headers)
          (dex:post (localhost "/upload")
                    :content "this is string data")
        (declare (ignore headers))
        (ok (eql code 200))
        (ok (equal body "this is string data"))))
    (testing "octets content"
      (multiple-value-bind (body code headers)
          (dex:post (localhost "/upload")
                    :content (babel:string-to-octets "this is octet data"))
        (declare (ignore headers))
        (ok (eql code 200))
        (ok (equal body "this is octet data"))))
    (testing "multipart"
      (multiple-value-bind (body code)
          (dex:post (localhost)
                    :content `(("title" . "Road to Lisp")
                               ("body" . ,(asdf:system-relative-pathname :dexador #P"t/data/quote.txt"))))
        (ok (eql code 200))
        (ok (equal body
                   (format nil "title: Road to Lisp~%body: \"Within a couple weeks of learning Lisp I found programming in any other language unbearably constraining.\" -- Paul Graham, Road to Lisp~2%")))))
    (testing "multipart-boundary-added"
      (multiple-value-bind (body code)
          (dex:post (localhost)
                    :content `(("title" . "Road to Lisp")
			       ("body" . ,(asdf:system-relative-pathname :dexador #P"t/data/quote.txt"))))
        (ok (eql code 200))
        (ok (equal body
                   (format nil "title: Road to Lisp~%body: \"Within a couple weeks of learning Lisp I found programming in any other language unbearably constraining.\" -- Paul Graham, Road to Lisp~2%")))))
    (testing "multipart-boundary-test-added-even-if-content-type-specified"
      (multiple-value-bind (body code)
          (dex:post (localhost)
		    :headers '((:content-type . "multipart/form-data"))
                    :content `(("title" . "Road to Lisp")
			       ("body" . ,(asdf:system-relative-pathname :dexador #P"t/data/quote.txt"))))
        (ok (eql code 200))
        (ok (equal body
                   (format nil "title: Road to Lisp~%body: \"Within a couple weeks of learning Lisp I found programming in any other language unbearably constraining.\" -- Paul Graham, Road to Lisp~2%")))))
    (testing "upload"
      (multiple-value-bind (body code)
          (dex:post (localhost "/upload")
                    :content (asdf:system-relative-pathname :dexador #P"t/data/quote.txt"))
        (ok (eql code 200))
        (ok (equal body
                   (format nil "\"Within a couple weeks of learning Lisp I found programming in any other language unbearably constraining.\" -- Paul Graham, Road to Lisp~%")))))))

(deftest content-type-header-tests
  (flet ((post-and-get-head (headers)
           (call-with-raw-server
            (lambda (head conn)
              (declare (ignore head conn))
              (concatenate 'string
                           (crlf-text "HTTP/1.1 200 OK" "Content-Length: 2" "Connection: close")
                           "ok"))
            (lambda (port log)
              (dex:post (format nil "http://127.0.0.1:~D/post" port)
                        :content (babel:string-to-octets "raw bytes")
                        :headers headers
                        :use-connection-pool nil :keep-alive nil)
              (cdr (first (car log)))))))
    (testing "a Content-Type header with a NIL value: the body goes out without one"
      (let ((head (post-and-get-head '(("content-type" . nil)))))
        (ok (and head (not (search "content-type" head :test #'char-equal)))
            (format nil "request head: ~S" head))
        (ok (and head (search "Content-Length: 9" head :test #'char-equal)))))
    (testing "a Content-Type shorter than \"multipart/\""
      (let ((head (post-and-get-head '(("content-type" . "text/xml")))))
        (ok (and head (search "Content-Type: text/xml" head :test #'char-equal))
            (format nil "request head: ~S" head))))))

(deftest http-request-failed-tests
  (testing-app ("HTTP request failed")
      (lambda (env)
        (if (string= (getf env :path-info) "/404")
            '(404 (:x-foo 0) ("Not Found"))
            '(500 (:x-bar 1) ("Internal Server Error"))))
    (handler-case
        (progn
          (dex:get (localhost))
          (fail "Must raise an error DEX:HTTP-REQUEST-FAILED"))
      (dex:http-request-failed (e)
        (pass "Raise DEX:HTTP-REQUEST-FAILED error")
        (ok (eql (dex:response-status e) 500)
            "response status is 500")
        (ok (equal (dex:response-body e) "Internal Server Error")
            "response body is \"Internal Server Error\"")
        (ok (equal (gethash "x-bar" (dex:response-headers e))
                   "1"))))
    (handler-case
        (progn
          (dex:get (localhost "/404"))
          (fail "Must raise an error DEX:HTTP-REQUEST-NOT-FOUND"))
      (dex:http-request-not-found (e)
        (pass "Raise DEX:HTTP-REQUEST-FAILED error")
        (ok (eql (dex:response-status e) 404)
            "response status is 404")
        (ok (equal (dex:response-body e) "Not Found")
            "response body is \"Not Found\"")
        (ok (equal (gethash "x-foo" (dex:response-headers e))
                   "0"))))))

(deftest connection-closed-before-response-tests
  (testing "the server reads the request and closes the connection"
    (call-with-raw-server
     (lambda (head conn)
       (declare (ignore head conn))
       :close)
     (lambda (port log)
       (declare (ignore log))
       (ok (signals (dex:get (format nil "http://127.0.0.1:~D/" port)
                             :use-connection-pool nil :keep-alive nil)
                    'end-of-file))))))

(deftest body-delimited-by-connection-close
  (loop for (name . body-lines) in '(("one line" "hello")
                                     ("a blank line inside" "para 1" "" "para 2" "")
                                     ("empty"))
        for body = (format nil (format nil "~~{~~A~~^~C~C~~}" #\Return #\Newline) body-lines)
        do (dolist (version '("HTTP/1.0" "HTTP/1.1"))
             (testing (format nil "~A, ~A" version name)
               (call-with-raw-server
                (lambda (head conn)
                  (declare (ignore head conn))
                  (list (concatenate 'string
                                     (crlf-text (format nil "~A 200 OK" version)
                                                "Content-Type: text/plain")
                                     body)
                        :close))
                (lambda (port log)
                  (let ((dex:*use-connection-pool* t)
                        (url (format nil "http://127.0.0.1:~D/" port)))
                    (dex:clear-connection-pool)
                    (ok (equal body (dex:get url)))
                    (ok (equal body (dex:get url)))
                    (ok (= 2 (length (car log))))
                    #-windows
                    (assert-pool-items-count-is 0))))))))

(deftest using-cookies-tests
  (testing-app ("Using cookies")
      (lambda (env)
        (list (if (string= (getf env :path-info) "/302")
                  302
                  200)
              ;; mixi.jp
              '(:set-cookie "_auid=a8acafbaef245a806f6a308506dc95c8; path=/; expires=Mon, 10-Jul-2017 12:32:47 GMT"
                ;; sourceforge
                :set-cookie2 "VISITOR=55a11217d3179d198af1d003; expires=\"Tue, 08-Jul-2025 12:54:47 GMT\"; httponly; Max-Age=315360000; Path=/")
              '("ok")))
    (let ((cookie-jar (cl-cookie:make-cookie-jar)))
      (ok (eql (length (cl-cookie:cookie-jar-cookies cookie-jar)) 0) "0 cookies")
      (dex:head (localhost) :cookie-jar cookie-jar)
      (ok (eql (length (cl-cookie:cookie-jar-cookies cookie-jar)) 2) "2 cookies")
      (dex:head (localhost) :cookie-jar cookie-jar))

    ;; 302
    (let ((cookie-jar (cl-cookie:make-cookie-jar)))
      (ok (eql (length (cl-cookie:cookie-jar-cookies cookie-jar)) 0) "0 cookies")
      (dex:head (localhost "/302") :cookie-jar cookie-jar)
      (ok (eql (length (cl-cookie:cookie-jar-cookies cookie-jar)) 2) "2 cookies")
      (dex:head (localhost "/302") :cookie-jar cookie-jar))))

(deftest verbose-tests
  (testing-app ("verbose")
      (lambda (env)
        (declare (ignore env))
        '(200 () ("ok")))
    (ok (dex:get (localhost) :verbose t))
    ;; The WinHTTP backend ignores :verbose.
    #-windows
    (flet ((verbose-output (&rest args)
             (with-output-to-string (*standard-output*)
               (apply #'dex:get (localhost) :verbose t args))))
      (testing "basic-auth is redacted"
        (let ((output (verbose-output :basic-auth '("user" . "pass"))))
          (ok (search "Authorization: Basic " output))
          (ng (search "dXNlcjpwYXNz" output))))
      (testing "bearer-auth is redacted"
        (let ((output (verbose-output :bearer-auth "secret-token")))
          (ok (search "Authorization: Bearer " output))
          (ng (search "secret-token" output))))
      (testing "Authorization header given in :headers is redacted"
        (let ((output (verbose-output :headers '(("authorization" . "Token secret-token")))))
          (ok (search "Token " output))
          (ng (search "secret-token" output))))
      (testing "Proxy-Authorization is redacted"
        (let ((output (with-output-to-string (*standard-output*)
                        (dex:get "http://example.com/"
                                 :verbose t
                                 :proxy (format nil "http://proxyuser:proxypass@127.0.0.1:~D"
                                                *clack-test-port*)))))
          (ok (search "Proxy-Authorization: Basic " output))
          (ng (search (base64:string-to-base64-string "proxyuser:proxypass") output))))
      (testing "other headers are kept"
        (let ((output (verbose-output :headers '((:x-foo . "bar")))))
          (ok (search "X-Foo: bar" output)))))))

(deftest want-stream-tests
  (testing-app ("want-stream")
      (lambda (env)
        (declare (ignore env))
        '(200 (:content-type "text/plain") ("hi")))
    ;; decoding stream
    (let ((body (dex:get (localhost) :want-stream t :keep-alive nil)))
      #+windows
      (ok (typep body 'stream))
      #-windows
      (ok (typep body 'dexador.decoding-stream:decoding-stream)
          "body is a decoding stream")
      (ok (subtypep (stream-element-type body) 'babel:unicode-char)
          "body is a character stream")
      (let ((buf (make-string 2)))
        (read-sequence buf body)
        (ok (equal buf "hi"))))
    ;; binary stream
    (let ((body (dex:get (localhost) :want-stream t :force-binary t :keep-alive nil)))
      (ok (typep body 'stream) "body is a stream")
      (ok (open-stream-p body) "body is open")
      (ok (subtypep (stream-element-type body) '(unsigned-byte 8))
          "body is a octets stream")
      (let ((buf (make-array 2 :element-type '(unsigned-byte 8))))
        (read-sequence buf body)
        (ok (equal (babel:octets-to-string buf) "hi"))))))

(deftest big-body-with-want-stream-tests
  (testing-app ("big body with want-stream")
      (lambda (env)
        (declare (ignore env))
        `(200 (:content-type "application/json; charset=utf-8"
               :content-length 748)
              ("[{\"name\":\"allow-statement-in-has-a\",\"commit\":{\"sha\":\"d58b3c96503786c64eb2dba22980ebb14010bdbf\",\"url\":\"https://api.github.com/repos/fukamachi/datafly/commits/d58b3c96503786c64eb2dba22980ebb14010bdbf\"}},{\"name\":\"fix-has-a\",\"commit\":{\"sha\":\"4bcea61e84402317ab49605918972983a1511e6a\",\"url\":\"https://api.github.com/repos/fukamachi/datafly/commits/4bcea61e84402317ab49605918972983a1511e6a\"}},{\"name\":\"jojo\",\"commit\":{\"sha\":\"d2b753e7fdd0dbeada9721380cf410186a85535b\",\"url\":\"https://api.github.com/repos/fukamachi/datafly/commits/d2b753e7fdd0dbeada9721380cf410186a85535b\"}},{\"name\":\"master\",\"commit\":{\"sha\":\"d2b753e7fdd0dbeada9721380cf410186a85535b\",\"url\":\"https://api.github.com/repos/fukamachi/datafly/commits/d2b753e7fdd0dbeada9721380cf410186a85535b\"}}]")))
    ;; decoding stream
    (let ((body (dex:get (localhost) :want-stream t)))
      #+windows
      (ok (typep body 'stream))
      #-windows
      (ok (typep body 'dexador.decoding-stream:decoding-stream)
          "body is a decoding stream")
      (ok (subtypep (stream-element-type body) 'babel:unicode-char)
          "body is a character stream")
      (let ((buf (make-string 1024)))
        (ok (eql (read-sequence buf body) 748))))))

(deftest redirection-for-want-stream-tests
  (testing-app ("redirection for want-stream")
      (lambda (env)
        (if (string= (getf env :path-info) "/index.html")
            '(200 () ("ok"))
            '(307 (:location "/index.html"
                   :transfer-encoding "chunked") (""))))
    (let ((body (dex:get (localhost) :want-stream t)))
      (ok body))))

(deftest no-body-tests
  (testing-app ("no body")
    (lambda (env)
      (let ((path (getf env :path-info)))
        (if (string= path "/204")
            '(204 () ())
            '(200 () ()))))
  ;; no Content-Length and no Transfer-Encoding
  (multiple-value-bind (body status headers)
      (dex:get (localhost))
    (ok (equal body ""))
    (ok (eql status 200))
    (ok (null (gethash "content-length" headers)))
    (ok (null (gethash "transfer-encoding" headers))))
  ;; 204 No Content
  (multiple-value-bind (body status headers)
      (dex:get (localhost "/204"))
    (ok (eql status 204))
    (ok (equal body ""))
    (ok (null (gethash "content-length" headers)))
    (ok (null (gethash "transfer-encoding" headers))))))

(defvar *json* "{\"name\":\"Eitaro Fukamachi\",\"name_ja\":\"深町英太郎\",\"login\":true}")
(deftest json-tests
  (testing-app ("JSON")
      (lambda (env)
        (declare (ignore env))
        `(200 (:content-type "application/json") (,*json*)))
    (multiple-value-bind (body status)
        (dex:get (localhost))
      (ok (equal body *json*)
          "JSON is returned as a string")
      (ok (eql status 200)))
    (let ((babel:*default-character-encoding* :cp932))
      ;; Test if the JSON encoding
      (multiple-value-bind (body status)
          (dex:get (localhost))
        (ok (equal body *json*)
            "The default encoding is UTF-8 though babel:*default-character-encoding* is different")
        (ok (eql status 200))))))

(deftest keep-alive-tests
  (testing-app ("keep-alive")
      (lambda (env)
        (declare (ignore env))
        '(200 () ("hi")))
    (let ((headers (nth-value 2 (dex:get (localhost)))))
      (ok (or (null (gethash "connection" headers))
              (string-equal (gethash "connection" headers) "keep-alive"))))
    (let ((headers (nth-value 2 (dex:get (localhost) :keep-alive nil))))
      (ok (equalp (gethash "connection" headers) "close")))
    (multiple-value-bind (b status response-headers uri opaque-socket-stream)
        (dex:get (localhost) :keep-alive t :use-connection-pool nil)
      (declare (ignorable b status response-headers uri opaque-socket-stream))
      #+windows
      (ok (null opaque-socket-stream) "no socket stream")
      #-windows
      (ok (open-stream-p opaque-socket-stream) "stream is kept alive")
      (ok (= status 200) "success")
      #-windows
      (multiple-value-bind (b2 status2 response-headers2 uri2 opaque-socket-stream2)
          (dex:get (localhost) :keep-alive t :use-connection-pool nil :stream opaque-socket-stream)
        (declare (ignorable b2 response-headers2 uri2))
        (ok (eql opaque-socket-stream opaque-socket-stream2) "stream is re-used")
        (ok (open-stream-p opaque-socket-stream2) "stream is kept alive")
        (ok (close opaque-socket-stream) "stream can be closed")
        (ok (= status2 200) "success")
        (multiple-value-bind (b3 status3 response-headers3 uri3 opaque-socket-stream3)
            (dex:get (localhost) :keep-alive t :use-connection-pool nil :stream opaque-socket-stream2)
          (declare (ignorable b3 uri3))
          (member (gethash "connection" response-headers3) '(nil "keep-alive") :test #'equalp)
          (ok (= status3 200) "success")
          (ok (not (eql opaque-socket-stream3 opaque-socket-stream2)) "passing in closed stream works"))))))

(defun assert-pool-items-count-is (expected-count)
  (let ((count (dexador.connection-cache::lru-pool-num-elts dexador:*connection-pool*)))
    (ok (= count
           expected-count)
        (format nil "Pool items count should be equal to ~A (real value is ~A)"
                expected-count
                count))))

(defun assert-connection-header-is (headers expected-value)
  (let ((value (gethash "connection" headers)))
    (ok (equalp value expected-value)
        (format nil "\"Connection\" header should be equal to ~S (real value is ~S)"
                expected-value
                value))))


(deftest connection-pool-and-errors
  ;; Here we are checking the situation when server returns 400 error and
  ;; in the second case also requests connection interruption.
  ;; Previously, this second case lead to an error when closed connection
  ;; was returned to the pool.
  #+windows
  (skip "Skipped because connection pool is not used on Windows.")
  #-windows
  (let ((success-count 0)
        (error-count 0)
        (error-and-close-count 0))
    (flet ((assert-success-count (expected)
             (ok (= success-count expected)
                 (format nil "Expected success-count to be ~S (real value is ~S)"
                         expected success-count)))
           (assert-error-count (expected)
             (ok (= error-count expected)
                 (format nil "Expected error-count to be ~S (real value is ~S)"
                         expected error-count)))
           (assert-error-and-close-count (expected)
             (ok (= error-and-close-count expected)
                 (format nil "Expected error-and-close-count to be ~S (real value is ~S)"
                         expected error-and-close-count))))
      (testing-app ("connection-pool-and-errors" :use-connection-pool t)
          (lambda (env)
            (let ((path (getf env :path-info)))
              (cond
                ((string= path "/error-and-close")
                 (incf error-and-close-count)
                 '(400
                   (:connection "close")
                   ("")))
                ((string= path "/error")
                 (incf error-count)
                 '(400
                   nil
                   ("")))
                (t
                 (incf success-count)
                 '(200
                   nil
                   (""))))))
        (testing "Initial pool state"
          (assert-pool-items-count-is 0))

        (testing "Successful requests leave one connect in the pool"
          (loop repeat 10
                do (dex:get (localhost "/")))
          (assert-pool-items-count-is 1)
          (assert-success-count 10)
          (assert-error-count 0)
          (assert-error-and-close-count 0))

        (testing "Repetitive success and error requests should not populate pool with connections"
          (loop repeat 10
                do (dex:get (localhost "/"))
                   (ok (rove:signals (dex:get (localhost "/error"))
                           'dex:http-request-bad-request)))
          (assert-success-count 20)
          (assert-error-count 10)
          (assert-error-and-close-count 0)
          ;; Previously, because of the bug, connections count was 8 (maximum)
          (assert-pool-items-count-is 1))

        (testing "If server requests connection close on error, connection should not be returned to the pool."
          (loop repeat 10
                do (dex:get (localhost "/"))
                   ;; Previously, because of the another bug, other error was signaled,
                   ;; because dexador retried and error with a new connection,
                   ;; but closed it before the second attempt, because server response
                   ;; has "Connection: close" header:
                   (ok (rove:signals (dex:get (localhost "/error-and-close"))
                           'dex:http-request-bad-request)))

          (assert-success-count 30)
          (assert-error-count 10)
          (assert-error-and-close-count 10)
          (assert-pool-items-count-is 0))))))


(deftest read-timeout-on-a-reused-connection
  #+windows
  (skip "Skipped on Windows")
  #-windows
  (testing "a read timeout on a pooled connection does not resend the request"
    (call-with-raw-server
     (lambda (head conn)
       (declare (ignore conn))
       (if (search "/slow" head)
           :silent
           (concatenate 'string (crlf-text "HTTP/1.1 200 OK" "Content-Length: 2") "ok")))
     (lambda (port log)
       (let ((dex:*connection-pool* (dex:make-connection-pool))
             (base (format nil "http://127.0.0.1:~D" port)))
         (ok (equal "ok" (dex:get (format nil "~A/" base) :read-timeout 1 :force-string t)))
         (let* ((start (get-internal-real-time))
                (c (handler-case (dex:get (format nil "~A/slow" base) :read-timeout 1)
                     (error (e) e)))
                (secs (/ (- (get-internal-real-time) start) internal-time-units-per-second))
                (slow (count-if (lambda (e) (search "/slow" (cdr e))) (car log))))
           (ok (typep c 'error) (format nil "~A" (type-of c)))
           (ok (< secs 1.8) (format nil "after ~,1F s" secs))
           (ok (= 1 (length (remove-duplicates (mapcar #'car (car log)))))
               "/slow went out on the pooled connection")
           (ok (= 1 slow) (format nil "/slow sent ~D time(s)" slow))))))))

(deftest deflate-compression-tests
  (testing-app ("deflate compression")
      (lambda (env)
        (declare (ignore env))
        `(200 (:content-encoding "deflate" :content-type "text/plain")
              ,(asdf:system-relative-pathname :dexador #p"t/data/test.zlib")))
    (let ((body (dex:get (localhost))))
      (ok (equal body "Deflate test string.")))))

(deftest gzip-compression-tests
  (testing-app ("gzip compression")
      (lambda (env)
        (declare (ignore env))
        `(200 (:content-encoding "gzip" :content-type "text/plain")
              ,(asdf:system-relative-pathname :dexador #p"t/data/test.gz")))
    (let ((body (dex:get (localhost))))
      (ok (equal body "Gzip test string.")))))

(deftest unread-character-tests
  (ok (eql #\u2602
           (with-open-file (stream (asdf:system-relative-pathname
                                     :dexador #p"t/data/umb.bin")
                                   :element-type '(unsigned-byte 8))
             (let ((decoding-stream
                     (dexador.decoding-stream:make-decoding-stream stream)))
               (peek-char nil decoding-stream)
               (read-char decoding-stream))))))

(deftest keep-alive-stream/decoding-stream
    (with-open-file (stream0 (asdf:system-relative-pathname
                              :dexador #p"t/data/bug139.txt")
                             :element-type '(unsigned-byte 8))
      (let* ((len (file-length stream0))
             (stream1 (dexador.keep-alive-stream:make-keep-alive-stream stream0 :end len
                                                                                :chunked-stream nil))
             (stream2 (dexador.decoding-stream:make-decoding-stream stream1)))
        (ok (= (length
                (loop for c = (read-char stream2 nil :eof)
                      until (eq c :eof)
                      collect c)) len)))))

(deftest connection-cache-test
  (let ((dexador.connection-cache:*connection-pool* (dexador.connection-cache:make-connection-pool 2)))
    ;; Make sure empty cache works
    (ok (null (dexador.connection-cache:steal-connection "some-host")))
    (dexador.connection-cache:clear-connection-pool)
    ;; Make sure push / steal works
    (dexador.connection-cache:push-connection "host1" "host1-socket")
    (ok (string= (dexador.connection-cache:steal-connection "host1") "host1-socket"))
    ;; Make sure steal actually removed the connection
    (ok (null (dexador.connection-cache:steal-connection "host1")))
    ;; Check to make sure multiple elements with the same key work
    (dexador.connection-cache:push-connection "host1" "host1-socket1")
    (dexador.connection-cache:push-connection "host1" "host1-socket2")
    (let ((result1 (dexador.connection-cache:steal-connection "host1"))
          (result2 (dexador.connection-cache:steal-connection "host1")))
      (ok (and (stringp result1) (stringp result2) (not (string= result1 result2)))))
    ;; make sure hash table stays clean
    (ok (zerop (hash-table-count (dexador.connection-cache::lru-pool-hash-table dexador.connection-cache::*connection-pool*))))
    ;; make sure maximum connections is obeyed and least recently used element is evicted
    (dexador.connection-cache:push-connection "host1" "host1-socket1")
    (dexador.connection-cache:push-connection "host2" "host2-socket")
    (dexador.connection-cache:push-connection "host2" "host2-socket")
    (ok (null (dexador.connection-cache:steal-connection "host1")))
    (ok (string= (dexador.connection-cache:steal-connection "host2") "host2-socket"))
    (ok (string= (dexador.connection-cache:steal-connection "host2") "host2-socket"))
    (ok (null (dexador.connection-cache:steal-connection "host2")))
    ;; Make sure clear-connection-pool works and callbacks are called
    (let ((called nil))
      (dexador.connection-cache:push-connection "host1" "host1-socket1" (lambda (s) (declare (ignore s)) (setf called t)))
      (dexador.connection-cache:clear-connection-pool)
      (ok called)
      (setf called nil)
      (dexador.connection-cache:push-connection "host1" "host1-socket" (lambda (s) (declare (ignore s))  (setf called "host1")))
      (dexador.connection-cache:push-connection "host2" "host2-socket" (lambda (s) (declare (ignore s)) (setf called "host2")))
      (dexador.connection-cache:push-connection "host3" "host3-socket" (lambda (s) (declare (ignore s)) (setf called "host3")))
      (ok (string= called "host1"))
      (dexador.connection-cache:push-connection "host4" "host4-socket" (lambda (s) (declare (ignore s)) (setf called "host4")))
      (ok (string= called "host2")))))

(deftest keep-alive-stream-close
    "Issue #150, close on keep alive stream does"
    (with-open-file (stream0 (asdf:system-relative-pathname
                              :dexador #p"t/data/bug139.txt")
                             :element-type '(unsigned-byte 8))
      (let* ((len (file-length stream0))
	     (fake-cache nil)
             (stream (dexador.keep-alive-stream:make-keep-alive-stream
		      stream0 :end len :chunked-stream nil
			      :on-close-or-eof (lambda (underlying-stream abort)
						 (declare (ignorable abort))
						 (when underlying-stream
						   (push underlying-stream fake-cache))))))
	(ok (not (null (open-stream-p stream))))
	(ok (null fake-cache))
	(close stream)
	(ok (open-stream-p (car fake-cache)))
	(ok (null (open-stream-p stream))))))

(deftest multipart-content
  "When not using chunked encoding, multipart-content-length should be correct!"
  (let ((test `(("var" "hello")
		("var2" ,(make-array 15 :element-type '(unsigned-byte 8))
			:content-type "application/octet-stream"))))
    (ok (= (length
	    (flexi-streams:with-output-to-sequence (str)
	      (dexador.body:write-multipart-content test "BLARG" str)))
	   (dexador.body:multipart-content-length test "BLARG")))))

(deftest restarts
  (let ((call 0))
    (testing-app ("ok for every 5 times")
        (lambda (env)
          (cond
            ((equal (getf env :path-info) "/404")
             `(404 () ("not found")))
            ((zerop (mod (incf call) 5))
             `(200 () ("ok")))
            (t `(422 () ("ng")))))
      (testing "retry-request"
        (let ((retry (dex:retry-request 2 :interval 0)))
          (handler-case
              (handler-bind ((dex:http-request-failed retry))
                (dex:get (localhost "/")))
            (dex:http-request-failed ()
              (ok (= call 3)))))
        (handler-bind ((dex:http-request-failed #'dex:retry-request))
          (multiple-value-bind (body code headers)
              (dex:get (localhost "/"))
            (declare (ignore body headers))
            (ok (eql code 200))
            (ok (= call 5)))))
      (testing "ignore-and-continue"
        (handler-bind ((dex:http-request-not-found #'dex:ignore-and-continue))
          (multiple-value-bind (body code headers)
              (dex:get (localhost "/404"))
            (declare (ignore body headers))
            (ok (eql code 404))
            (ok (= call 5)))
          (ok (signals (dex:get (localhost "/"))
                       'dex:http-request-failed)))))))
;;;; Request transport ownership, without sockets or TLS.

(define-condition abandoned-request (serious-condition) ())
(define-condition abandoned-stream-close-error (error) ())

(defclass recording-http-stream
    (trivial-gray-streams:fundamental-binary-input-stream
     trivial-gray-streams:fundamental-binary-output-stream
     trivial-gray-streams:fundamental-character-input-stream
     trivial-gray-streams:fundamental-character-output-stream)
  ((input :initarg :input :initform #() :reader recording-input)
   (position :initform 0 :accessor recording-position)
   (output :initform (make-array 0 :element-type '(unsigned-byte 8)
                                 :adjustable t :fill-pointer 0)
           :reader recording-output)
   (reads :initform 0 :accessor recording-reads)
   (listens :initform 0 :accessor recording-listens)
   (closes :initform nil :accessor recording-closes)
   (on-read :initarg :on-read :initform nil :reader recording-on-read)
   (fail-close :initarg :fail-close :initform nil :reader recording-fail-close)))

(defmethod stream-element-type ((stream recording-http-stream))
  '(unsigned-byte 8))
(defmethod trivial-gray-streams:stream-read-byte ((stream recording-http-stream))
  (incf (recording-reads stream))
  (when (recording-on-read stream)
    (funcall (recording-on-read stream)))
  (if (< (recording-position stream) (length (recording-input stream)))
      (prog1 (aref (recording-input stream) (recording-position stream))
        (incf (recording-position stream)))
      :eof))
(defmethod trivial-gray-streams:stream-read-char ((stream recording-http-stream))
  (let ((byte (trivial-gray-streams:stream-read-byte stream)))
    (if (eq byte :eof) :eof (code-char byte))))
(defmethod trivial-gray-streams:stream-listen ((stream recording-http-stream))
  (incf (recording-listens stream))
  (< (recording-position stream) (length (recording-input stream))))
(defmethod trivial-gray-streams:stream-write-byte ((stream recording-http-stream) byte)
  (vector-push-extend byte (recording-output stream))
  byte)
(defmethod trivial-gray-streams:stream-write-char ((stream recording-http-stream) char)
  (trivial-gray-streams:stream-write-byte stream (char-code char))
  char)
(defmethod trivial-gray-streams:stream-write-sequence
    ((stream recording-http-stream) sequence start end &key)
  (loop for index from start below end
        for element = (elt sequence index)
        do (trivial-gray-streams:stream-write-byte
            stream (if (characterp element) (char-code element) element)))
  sequence)
(defmethod trivial-gray-streams:stream-read-sequence
    ((stream recording-http-stream) sequence start end &key)
  (loop for index from start below end
        for byte = (trivial-gray-streams:stream-read-byte stream)
        when (eq byte :eof) return index
        do (setf (elt sequence index)
                 (if (stringp sequence) (code-char byte) byte))
        finally (return end)))

(defmethod trivial-gray-streams:stream-force-output ((stream recording-http-stream)) nil)
(defmethod trivial-gray-streams:stream-finish-output ((stream recording-http-stream)) nil)
(defmethod close ((stream recording-http-stream) &key abort)
  (push abort (recording-closes stream))
  (call-next-method)
  (when (recording-fail-close stream)
    (error 'abandoned-stream-close-error))
  t)

(defun recording-response (&optional (body "abcdef") (status "200 OK"))
  (babel:string-to-octets
   (format nil "HTTP/1.1 ~A~C~CContent-Length: ~D~C~CContent-Type: application/octet-stream~C~CConnection: keep-alive~C~C~C~C~A"
           status #\Return #\Newline (length body) #\Return #\Newline
           #\Return #\Newline #\Return #\Newline #\Return #\Newline body)
   :encoding :utf-8))

(defmacro with-recording-pool (&body body)
  `(let ((dexador.connection-cache:*connection-pool*
           (dexador.connection-cache:make-connection-pool))
         (dexador.connection-cache:*use-connection-pool* t))
     (unwind-protect (progn ,@body)
       (dexador.connection-cache:clear-connection-pool))))

#-windows
(defun request-from-recording-pool (stream)
  (dexador.connection-cache:push-connection "http://ownership.test" stream #'close)
  (dexador.backend.usocket:request
   "http://ownership.test/" :proxy nil :want-stream t
   :keep-alive t :use-connection-pool t))

#-windows
(deftest abandoned-request-closes-stream-abortively
  (dolist (keep-alive '(nil t))
    (let* ((original (make-condition 'abandoned-request))
           (stream (make-instance 'recording-http-stream
                                 :on-read (lambda () (error original))))
           (caught (handler-case
                       (dexador.backend.usocket:request
                        "http://ownership.test/" :proxy nil :stream stream
                        :want-stream t :keep-alive keep-alive :use-connection-pool nil)
                     (abandoned-request (condition) condition))))
      (ok (eq caught original) "The original read condition escapes")
      (ok (equal (recording-closes stream) '(t)) "Abandoned transport is abort-closed once")
      (ok (not (open-stream-p stream)) "The abandoned transport is closed"))))

#-windows
(deftest abandoned-request-preserves-condition-when-close-fails
  (let* ((original (make-condition 'abandoned-request))
         (stream (make-instance 'recording-http-stream :fail-close t
                               :on-read (lambda () (error original))))
         (caught (handler-case
                     (dexador.backend.usocket:request
                      "http://ownership.test/" :proxy nil :stream stream
                      :want-stream t :keep-alive nil :use-connection-pool nil)
                   (serious-condition (condition) condition))))
    (ok (eq caught original) "Cleanup failure must not replace the read condition")
    (ok (equal (recording-closes stream) '(t)) "Failing cleanup was abortive")))

#-windows
(deftest abandoned-request-preserves-throw-when-close-fails
  (let* ((stream (make-instance 'recording-http-stream :fail-close t
                               :on-read (lambda () (throw 'abandoned-request :escaped))))
         (result (handler-case
                     (catch 'abandoned-request
                       (dexador.backend.usocket:request
                        "http://ownership.test/" :proxy nil :stream stream
                        :want-stream t :keep-alive nil :use-connection-pool nil))
                   (error (condition) condition))))
    (ok (eq result :escaped) "Cleanup failure must not replace THROW")
    (ok (equal (recording-closes stream) '(t)) "Failing cleanup was abortive")))

#-windows
(deftest pooled-stream-abort-close-does-not-repool
  (with-recording-pool
    (let* ((stream (make-instance 'recording-http-stream :input (recording-response)))
           (body (request-from-recording-pool stream))
           (reads (recording-reads stream))
           (listens (recording-listens stream)))
      (ok (streamp body) "The request handed off a response stream")
      (ok (null (recording-closes stream)) "Request did not dispose the handed-off stream")
      (close body :abort t)
      (ok (= reads (recording-reads stream)) "Abort does not drain unread body bytes")
      (ok (= listens (recording-listens stream)) "Abort does not probe input availability")
      (ok (equal (recording-closes stream) '(t)) "Abort reaches the underlying transport")
      (ok (not (open-stream-p stream)) "Aborted transport is closed")
      (ok (null (dexador.connection-cache:steal-connection "http://ownership.test"))
          "Aborted transport was not returned to the pool"))))

#-windows
(deftest pooled-stream-normal-close-reuses-transport
  (with-recording-pool
    (let* ((stream (make-instance 'recording-http-stream :input (recording-response)))
           (body (request-from-recording-pool stream))
           (reads (recording-reads stream)))
      (close body)
      (ok (> (recording-reads stream) reads) "Normal close drains remaining body bytes")
      (ok (null (recording-closes stream)) "Normal close leaves transport open")
      (ok (open-stream-p stream))
      (ok (eq stream (dexador.connection-cache:steal-connection "http://ownership.test"))
          "The exact transport is available for reuse")
      (close stream :abort t))))

#-windows
(deftest pooled-stream-eof-returns-transport-once
  (with-recording-pool
    (let* ((stream (make-instance 'recording-http-stream :input (recording-response)))
           (body (request-from-recording-pool stream)))
      (ok (equal (loop for byte = (read-byte body nil nil) while byte collect byte)
                 '(97 98 99 100 101 102)))
      (ok (eq :eof (read-byte body nil :eof)))
      (close body)
      (ok (null (recording-closes stream)) "EOF leaves the reusable transport open")
      (ok (eq stream (dexador.connection-cache:steal-connection "http://ownership.test")))
      (ok (null (dexador.connection-cache:steal-connection "http://ownership.test"))
          "EOF and subsequent CLOSE do not duplicate pool entries")
      (close stream :abort t))))

#-windows
(deftest unpooled-response-stream-caller-ownership
  (dolist (keep-alive '(nil t))
    (let* ((stream (make-instance 'recording-http-stream :input (recording-response)))
           (body (dexador.backend.usocket:request
                  "http://ownership.test/" :proxy nil :stream stream :want-stream t
                  :keep-alive keep-alive :use-connection-pool nil)))
      (ok (streamp body))
      (ok (null (recording-closes stream)) "The caller owns the handed-off body")
      (close body :abort t)
      (ok (equal (recording-closes stream) '(t))))))

#-windows
(deftest error-response-stream-caller-ownership
  (let* ((stream (make-instance 'recording-http-stream
                               :input (recording-response "abcdef" "404 Not Found")))
         (condition (handler-case
                        (dexador.backend.usocket:request
                         "http://ownership.test/" :proxy nil :stream stream :want-stream t
                         :keep-alive nil :use-connection-pool nil)
                      (dexador.error:http-request-failed (condition) condition)))
         (body (dexador.error:response-body condition)))
    (ok (streamp body))
    (ok (null (recording-closes stream)) "HTTP error response body belongs to the caller")
    (ok (= (read-byte body) 97) "The error body is readable after unwind")
    (close body :abort t)
    (ok (equal (recording-closes stream) '(t)))))

;;;; Ownership at redirect and conversion boundaries.

(defun recording-redirect (location &optional (connection "keep-alive"))
  (babel:string-to-octets
   (format nil "HTTP/1.1 302 Found~C~CLocation: ~A~C~CContent-Length: 0~C~CConnection: ~A~C~C~C~C"
           #\Return #\Newline location #\Return #\Newline #\Return #\Newline
           connection #\Return #\Newline #\Return #\Newline)))

#-windows
(deftest cross-origin-redirect-relinquishes-transferred-transport
  (dolist (target-fails '(nil t))
    (with-recording-pool
      (let* ((original (make-condition 'abandoned-request))
             (old (make-instance 'recording-http-stream
                                 :input (recording-redirect "http://target.test/")))
             (new (make-instance 'recording-http-stream :input (recording-response)
                                 :on-read (when target-fails (lambda () (error original))))))
        (dexador.connection-cache:push-connection "http://ownership.test" old #'close)
        (dexador.connection-cache:push-connection "http://target.test" new #'close)
        (let ((result (handler-case
                          (dexador.backend.usocket:request
                           "http://ownership.test/" :proxy nil :want-stream t
                           :keep-alive t :use-connection-pool t)
                        (abandoned-request (condition) condition))))
          (ok (if target-fails (eq original result) (streamp result))
              "The recursive result or original failure escapes")
          (ok (null (recording-closes old)) "The transferred transport was not closed")
          (ok (open-stream-p old) "The transferred transport is open")
          (ok (eq old (dexador.connection-cache:steal-connection "http://ownership.test"))
              "The old pool owns the original transport")
          (if target-fails
              (ok (equal (recording-closes new) '(t)) "The failed target is disposed once")
              (close result :abort t))
          (close old :abort t))))))

#-windows
(deftest cross-origin-failed-transfer-retains-ownership
  (with-recording-pool
    (let* ((stream (make-instance 'recording-http-stream
                                  :input (recording-redirect "http://target.test/")
                                  :fail-close t))
           (caught (handler-case
                       (dexador.backend.usocket:request
                        "http://ownership.test/" :proxy nil :stream stream
                        :want-stream t :use-connection-pool nil)
                     (abandoned-stream-close-error (condition) condition))))
      (ok (typep caught 'abandoned-stream-close-error) "Failed disposal escapes")
      (ok (equal (recording-closes stream) '(t nil))
          "A failed ordinary disposal retains ownership for guarded abort")
      (ok (null (dexador.connection-cache:steal-connection "http://ownership.test")))
      (ok (not (open-stream-p stream))))))

#-windows
(deftest conversion-failure-aborts-owned-transport
  (dolist (mode '(:error :throw))
    (dolist (keep-alive '(nil t))
      (with-recording-pool
        (let* ((bytes (recording-response))
               (threshold (- (length bytes) 6))
               (original (make-condition 'simple-error :format-control "Conversion failed"))
               (stream nil))
          (setf stream
                (make-instance 'recording-http-stream :input bytes
                               :on-read (lambda ()
                                          (when (>= (recording-position stream) threshold)
                                            (if (eq mode :throw)
                                                (throw 'conversion :escaped)
                                                (error original))))))
          (dexador.connection-cache:push-connection "http://ownership.test" stream #'close)
          (let ((caught (handler-case
                            (catch 'conversion
                              (dexador.backend.usocket:request
                               "http://ownership.test/" :proxy nil :want-stream t
                               :force-string t :keep-alive keep-alive :use-connection-pool t))
                          (error (condition) condition))))
            (ok (eq caught (if (eq mode :throw) :escaped original))
                "Conversion preserves the exact ERROR or THROW value")
            (ok (equal (recording-closes stream) '(t)) "Failed conversion aborts once")
            (ok (not (open-stream-p stream)))
            (ok (null (dexador.connection-cache:steal-connection "http://ownership.test")))))))))

#-windows
(deftest handoff-controls-keep-transport-open
  (dolist (status '("200 OK" "400 Bad Request" "500 Internal Server Error"))
    (with-recording-pool
      (let* ((stream (make-instance 'recording-http-stream
                                    :input (recording-response "abcdef" status)))
             (body (handler-case (request-from-recording-pool stream)
                     (dexador.error:http-request-failed (condition)
                       (dexador.error:response-body condition)))))
        (ok (streamp body))
        (ok (null (recording-closes stream)) "Normal and HTTP-error bodies own live transports")
        (ok (= 97 (read-byte body)))
        (close body :abort t)
        (ok (equal (recording-closes stream) '(t)))))))

#-windows
(deftest same-origin-method-redirect-preserves-single-owner
  (dolist (outcome '(:success :error :throw :http-error))
    (let* ((redirect (recording-redirect "/target"))
           (original (make-condition 'abandoned-request))
           (stream nil))
      (setf stream
            (make-instance 'recording-http-stream
                           :input (concatenate '(vector (unsigned-byte 8)) redirect
                                               (recording-response "abcdef"
                                                 (if (eq outcome :http-error)
                                                     "500 Internal Server Error" "200 OK")))
                           :on-read (lambda ()
                                      (when (>= (recording-position stream) (length redirect))
                                        (case outcome
                                          (:error (error original))
                                          (:throw (throw 'redirect :escaped)))))))
      (let ((result (handler-case
                        (catch 'redirect
                          (dexador.backend.usocket:request
                           "http://ownership.test/" :proxy nil :method :post :stream stream
                           :want-stream t :keep-alive t :use-connection-pool nil))
                      (abandoned-request (condition) condition)
                      (dexador.error:http-request-failed (condition)
                        (dexador.error:response-body condition)))))
        (cond
          ((member outcome '(:success :http-error))
           (ok (streamp result))
           (ok (null (recording-closes stream)) "The redirected body owns the transport")
           (ok (open-stream-p stream))
           (ok (= 97 (read-byte result)))
           (close result :abort t)
           (ok (equal (recording-closes stream) '(t))))
          (t
           (ok (eq result (if (eq outcome :throw) :escaped original)))
           (ok (equal (recording-closes stream) '(t)) "Recursive failure disposes only once")
           (ok (not (open-stream-p stream)))))))))

#-windows
(deftest buffered-conversion-failure-discards-transport
  (with-recording-pool
    (let* ((bytes (babel:string-to-octets
                   (format nil "HTTP/1.1 200 OK~C~CContent-Length: 8~C~CContent-Encoding: gzip~C~CConnection: keep-alive~C~C~C~Cnot-gzip"
                           #\Return #\Newline #\Return #\Newline #\Return #\Newline
                           #\Return #\Newline #\Return #\Newline)))
           (stream (make-instance 'recording-http-stream :input bytes)))
      (dexador.connection-cache:push-connection "http://ownership.test" stream #'close)
      (let ((caught (handler-case
                        (dexador.backend.usocket:request
                         "http://ownership.test/" :proxy nil :want-stream nil
                         :keep-alive t :use-connection-pool t)
                      (error (condition) condition))))
        (ok (typep caught 'error) "Buffered decompression fails")
        (ok (equal (recording-closes stream) '(t)) "Buffered conversion failure aborts")
        (ok (not (open-stream-p stream)))
        (ok (null (dexador.connection-cache:steal-connection "http://ownership.test")))))))

#-windows
(deftest cross-origin-disabled-global-pool-disposes-transport
  (dolist (local-pooling '(nil t))
    (with-recording-pool
      (let* ((dexador.backend.usocket::*default-proxy* nil)
             (stream (make-instance 'recording-http-stream
                        :input (recording-redirect "http://target.test/")
                        :on-read (lambda ()
                                   (setf dexador.connection-cache:*use-connection-pool* nil
                                         ;; Recursive REQUEST parses this default before
                                         ;; acquiring a transport. No socket is opened.
                                         dexador.backend.usocket::*default-proxy*
                                         "http://proxy.test:invalid/")))))
        (when local-pooling
          (dexador.connection-cache:push-connection "http://ownership.test" stream #'close))
        (let ((caught (handler-case
                          (dexador.backend.usocket:request
                           "http://ownership.test/" :want-stream t :keep-alive t
                           :use-connection-pool local-pooling
                           :stream (unless local-pooling stream))
                        (error (condition) condition))))
          (ok (typep caught 'error) "Recursive proxy parsing fails before socket acquisition")
          (ok (equal (recording-closes stream) '(nil))
              "Disabled admission disposes the old transport before releasing ownership")
          (ok (not (open-stream-p stream)))
          (setf dexador.connection-cache:*use-connection-pool* t)
          (ok (null (dexador.connection-cache:steal-connection "http://ownership.test")))
          (when (open-stream-p stream) (close stream :abort t)))))))

;;; LISTEN on keep-alive body streams. WIRE-STREAM holds the octets the
;;; server has sent so far; a read past them would block on a socket, so
;;; it signals WOULD-BLOCK instead.

(define-condition would-block (error) ())

(defclass wire-stream (trivial-gray-streams:fundamental-binary-input-stream)
  ((octets :initarg :octets :accessor wire-octets)
   (pos :initform 0 :accessor wire-pos)
   (closed :initform nil :accessor wire-closed)))

(defun make-wire (string)
  (make-instance 'wire-stream :octets (babel:string-to-octets string)))

(defun wire-send (wire string)
  (setf (wire-octets wire)
        (concatenate '(vector (unsigned-byte 8))
                     (wire-octets wire) (babel:string-to-octets string))))

(defmethod stream-element-type ((stream wire-stream)) '(unsigned-byte 8))

(defmethod open-stream-p ((stream wire-stream)) (not (wire-closed stream)))

(defmethod close ((stream wire-stream) &key abort)
  (declare (ignore abort))
  (setf (wire-closed stream) t))

(defmethod trivial-gray-streams:stream-listen ((stream wire-stream))
  (< (wire-pos stream) (length (wire-octets stream))))

(defmethod trivial-gray-streams:stream-read-byte ((stream wire-stream))
  (unless (< (wire-pos stream) (length (wire-octets stream)))
    (error 'would-block))
  (prog1 (aref (wire-octets stream) (wire-pos stream))
    (incf (wire-pos stream))))

(defmethod trivial-gray-streams:stream-read-sequence ((stream wire-stream) seq start end &key)
  (loop for i from start below end
        do (setf (elt seq i) (read-byte stream))
        finally (return end)))

(defun read-string (stream n)
  (let ((buf (make-array n :element-type '(unsigned-byte 8))))
    (babel:octets-to-string buf :end (read-sequence buf stream))))

#-windows
(defun chunked-body (wire &key (keep-alive t))
  (dexador.backend.usocket::convert-body
   wire nil nil nil t t nil keep-alive
   #'dexador.keep-alive-stream:keep-alive-stream-close-underlying-stream))

(defun listen* (stream)
  "LISTEN, or :BLOCKED if it read past the octets on the wire."
  (handler-case (listen stream)
    (would-block () :blocked)))

(deftest keep-alive-stream-listen
  (testing "Content-Length body"
    (let* ((wire (make-wire "hello"))
           (body (dexador.keep-alive-stream:make-keep-alive-stream wire :end 10)))
      (ok (listen body) "octets on the wire")
      (ok (equal "hello" (read-string body 5)))
      (ok (not (listen body)) "server holds back the rest")
      (wire-send wire "world")
      (ok (listen body))
      (ok (equal "world" (read-string body 5)))
      (ok (not (listen body)) "false after END octets")))
  #-windows
  (testing "chunked body"
    (let* ((crlf (format nil "~C~C" #\Return #\Newline))
           (wire (make-wire (format nil "5~Ahello~A" crlf crlf)))
           (body (chunked-body wire)))
      (ok (listen body) "first chunk is on the wire")
      (ok (eql (char-code #\h) (read-byte body)))
      (ok (listen body) "rest of the chunk is buffered")
      (ok (equal "ello" (read-string body 4)))
      (ok (not (listen* body)) "server holds back the next chunk: false, no read")
      (wire-send wire (format nil "5~Aworld~A0~A~A" crlf crlf crlf crlf))
      (ok (listen body) "next chunk is on the wire")
      (ok (equal "world" (read-string body 5)))
      (ok (not (listen* body)) "false at the last chunk")
      (ok (eql :eof (read-byte body nil :eof)))
      (ok (not (listen body)) "false at EOF")))
  #-windows
  (testing "chunk-size line arriving octet by octet"
    (let* ((crlf (format nil "~C~C" #\Return #\Newline))
           (wire (make-wire (format nil "2~Ahi" crlf)))
           (body (chunked-body wire)))
      (ok (equal "hi" (read-string body 2)))
      ;; CRLF of the first chunk, then "10" CRLF: a chunk of 16 octets.
      (loop for char across (format nil "~A10~A" crlf crlf)
            do (wire-send wire (string char))
               (ok (not (listen* body)) (format nil "false after ~S" char)))
      (wire-send wire "0")
      (ok (eq t (listen* body)) "true with the first octet of the chunk")
      (ok (eq t (listen* body)) "and on the next call")
      (wire-send wire (format nil "123456789abcdef~A" crlf))
      (ok (equal "0123456789abcdef" (read-string body 16)) "no octet lost")
      (ok (not (listen* body)))))
  #-windows
  (testing "chunk extensions"
    (let* ((crlf (format nil "~C~C" #\Return #\Newline))
           (wire (make-wire (format nil "2;a=b~Ahi~A3 ; c=\"d\"~Ayou~A" crlf crlf crlf crlf)))
           (body (chunked-body wire)))
      (handler-bind ((warning #'muffle-warning)) ; chunga warns about extensions
        (ok (listen* body))
        (ok (equal "hi" (read-string body 2)))
        (ok (listen* body))
        (ok (equal "you" (read-string body 3)))
        (ok (not (listen* body))))))
  #-windows
  (testing "last chunk and trailers"
    (let* ((crlf (format nil "~C~C" #\Return #\Newline))
           (wire (make-wire (format nil "2~Ahi~A0~AX-Trailer: 1~A~A" crlf crlf crlf crlf crlf)))
           (body (chunked-body wire)))
      (ok (equal "hi" (read-string body 2)))
      (ok (not (listen* body)) "false: only the last chunk is left")
      (ok (not (wire-closed wire)))
      (ok (eql :eof (read-byte body nil :eof)))
      (ok (= (wire-pos wire) (length (wire-octets wire))) "trailers were read")
      (ok (wire-closed wire) "ON-CLOSE-OR-EOF ran")
      (ok (not (listen body)))))
  #-windows
  (testing "reads return the same octets with LISTEN as without"
    (let* ((crlf (format nil "~C~C" #\Return #\Newline))
           (chunks '("a" "0123456789abcdefg" "xyz"))
           (expected (format nil "~{~A~}" chunks))
           (text (format nil "~{~A~}0~A~A"
                         (loop for chunk in chunks
                               collect (format nil "~X~A~A~A" (length chunk) crlf chunk crlf))
                         crlf crlf))
           ;; (first-octet end read-before) for each chunk: wire offsets of its
           ;; first and one past its last octet, and body octets before it.
           (layout (loop with offset = 0 and before = 0
                         for chunk in chunks
                         for first = (+ offset (length (format nil "~X" (length chunk))) 2)
                         collect (list first (+ first (length chunk)) before)
                         do (setf offset (+ first (length chunk) 2))
                            (incf before (length chunk))))
           (failures '()))
      (ok (equal expected
                 (let ((body (chunked-body (make-wire text))))
                   (read-string body 100)))
          "without LISTEN")
      ;; The server stops after SPLIT octets, then sends the rest.
      (loop for split from 0 to (length text)
            for wire = (make-wire (subseq text 0 split))
            for body = (chunked-body wire)
            for out = (make-string-output-stream)
            for complete = (loop for (nil end nil) in layout
                                 for chunk in chunks
                                 while (<= end split)
                                 sum (length chunk))
            for next-first = (first (find complete layout :key #'third))
            do (flet ((check (what value)
                        (unless value (push (list split what) failures))))
                 (dotimes (i complete)
                   (check :listen-before-read (eq t (listen* body)))
                   (write-char (code-char (read-byte body)) out))
                 (dotimes (i 2)
                   (check :listen-at-split
                          (eq (listen* body)
                              (and next-first (< next-first split)))))
                 (wire-send wire (subseq text split))
                 (loop for listening = (listen* body)
                       for byte = (read-byte body nil :eof)
                       until (eql byte :eof)
                       do (check :listen-after-split (eq t listening))
                          (write-char (code-char byte) out)
                       finally (check :listen-at-last-chunk (null listening)))
                 (check :octets (equal expected (get-output-stream-string out)))
                 (check :wire-read-to-end (= (wire-pos wire) (length (wire-octets wire))))))
      (ok (null failures) "at every split of the response")))
  (testing "chunked body on a chunga stream made by the caller"
    (let* ((crlf (format nil "~C~C" #\Return #\Newline))
           (wire (make-wire (format nil "2~Ahi~A2~Ayo~A" crlf crlf crlf crlf)))
           (chunga (chunga:make-chunked-stream wire))
           (body (progn
                   (setf (chunga:chunked-stream-input-chunking-p chunga) t)
                   (dexador.keep-alive-stream:make-keep-alive-stream wire :chunked-stream chunga))))
      (ok (eql (char-code #\h) (read-byte body)))
      (ok (listen body) "rest of the chunk is buffered")
      (ok (eql (char-code #\i) (read-byte body)))
      (ok (not (listen* body)) "only chunga's buffer is looked at")
      (ok (equal "yo" (read-string body 2)))))
  #-windows
  (testing "chunked body without keep-alive"
    (let* ((crlf (format nil "~C~C" #\Return #\Newline))
           (wire (make-wire (format nil "2~Ahi~A" crlf crlf)))
           (body (chunked-body wire :keep-alive nil)))
      (ok (equal "hi" (read-string body 2)))
      (ok (not (listen* body)) "false, no read")
      (wire-send wire (format nil "0~A~A" crlf crlf))
      (ok (eql :eof (read-byte body nil :eof)))
      (ok (wire-closed wire) "connection closed at EOF"))))

#-windows
(deftest keep-alive-stream-listen-socket
  ;; Two chunks in one write, then the server keeps the connection open.
  (call-with-raw-server
   (lambda (head conn)
     (declare (ignore head conn))
     (let ((crlf (format nil "~C~C" #\Return #\Newline)))
       (format nil "~A9~Adata: 1~%~%~A9~Adata: 2~%~%~A"
               (crlf-text "HTTP/1.1 200 OK"
                          "Content-Type: text/event-stream"
                          "Transfer-Encoding: chunked")
               crlf crlf crlf crlf)))
   (lambda (port log)
     (declare (ignore log))
     (let ((body (dex:get (format nil "http://127.0.0.1:~A/" port)
                          :want-stream t :force-binary t)))
       (unwind-protect
            (flet ((wait-for-listen ()
                     (loop repeat 500
                           thereis (listen body)
                           do (sleep 0.01))))
              (ok (wait-for-listen) "first chunk")
              (ok (equal (format nil "data: 1~%~%") (read-string body 9)))
              (ok (wait-for-listen) "second chunk, at the chunk boundary")
              (ok (eql (char-code #\d) (read-byte body)))
              (ok (equal (format nil "ata: 2~%~%") (read-string body 8)))
              (sleep 0.2)
              (ok (not (listen body)) "the CRLF after the chunk is not input"))
         (close body :abort t))))))

(defun short-body-result (response &rest args)
  "Ask a loopback server that answers RESPONSE and closes; read the whole
   body (a stream body too). Returns the body or the condition."
  (call-with-raw-server
   (lambda (head conn)
     (declare (ignore head conn))
     (list response :close))
   (lambda (port log)
     (declare (ignore log))
     (handler-case
         (let ((body (apply #'dex:get (format nil "http://127.0.0.1:~D/" port)
                            :force-binary t args)))
           (if (streamp body)
               (with-open-stream (s body)
                 (let ((buf (make-array 200 :element-type '(unsigned-byte 8))))
                   (subseq buf 0 (read-sequence buf s))))
               body))
       (error (e) e)))))

(deftest short-body-is-end-of-file
  #+windows
  (skip "Windows: WinHTTP backend")
  #-windows
  (let ((length-close (concatenate 'string
                                   (crlf-text "HTTP/1.1 200 OK" "Content-Length: 100" "Connection: close")
                                   "0123456789"))
        (length-keep-alive (concatenate 'string
                                        (crlf-text "HTTP/1.1 200 OK" "Content-Length: 100")
                                        "0123456789"))
        (chunked (format nil "~Aa~C~C0123456789~C~C64~C~C0123"
                         (crlf-text "HTTP/1.1 200 OK" "Transfer-Encoding: chunked")
                         #\Return #\Newline #\Return #\Newline #\Return #\Newline)))
    (loop for (name response want-stream keep-alive)
            in `(("Content-Length, close" ,length-close nil nil)
                 ("Content-Length, close, stream" ,length-close t nil)
                 ("Content-Length, keep-alive, stream" ,length-keep-alive t t)
                 ("chunked" ,chunked nil nil)
                 ("chunked, stream" ,chunked t nil))
          do (testing (format nil "~A: the server closes before the end of the body: END-OF-FILE" name)
               (let ((result (short-body-result response :want-stream want-stream
                                                         :keep-alive keep-alive
                                                         :use-connection-pool keep-alive)))
                 (ok (typep result 'end-of-file) (format nil "~A: ~A" (type-of result) result)))))))

(deftest whole-body-reads-in-full
  #+windows
  (skip "Windows: WinHTTP backend")
  #-windows
  (let ((length-close (concatenate 'string
                                   (crlf-text "HTTP/1.1 200 OK" "Content-Length: 10" "Connection: close")
                                   "0123456789"))
        (chunked (concatenate 'string
                              (crlf-text "HTTP/1.1 200 OK" "Transfer-Encoding: chunked")
                              (crlf-text "a" "0123456789" "0"))))
    (loop for (name response want-stream)
            in `(("Content-Length" ,length-close nil)
                 ("Content-Length, stream" ,length-close t)
                 ("chunked" ,chunked nil)
                 ("chunked, stream" ,chunked t))
          do (testing (format nil "~A: a body that arrives whole reads in full" name)
               (let ((result (short-body-result response :want-stream want-stream
                                                         :keep-alive nil :use-connection-pool nil)))
                 (ok (equalp (babel:string-to-octets "0123456789") result)
                     (format nil "~S" result)))))))

(deftest no-body-after-a-304-whatever-content-length-says
  #+windows
  (skip "Windows: WinHTTP backend")
  #-windows
  (testing "304 with Content-Length 100 and no body, then close: an empty body"
    (let ((response (crlf-text "HTTP/1.1 304 Not Modified" "Content-Length: 100" "Connection: close")))
      (ok (equalp #() (short-body-result response :keep-alive nil :use-connection-pool nil)))
      (ok (equalp #() (short-body-result response :want-stream t :keep-alive nil
                                                  :use-connection-pool nil))))))

(defun short-body-on-a-pooled-connection (response)
  "GET / (a complete keep-alive response, so the connection is pooled), then
   POST / on that connection; the server answers RESPONSE to the POST and
   closes. Returns the POST's result or condition, and the connections the
   POST was received on."
  (call-with-raw-server
   (lambda (head conn)
     (declare (ignore conn))
     (if (eql 0 (search "POST" head))
         (list response :close)
         (concatenate 'string (crlf-text "HTTP/1.1 200 OK" "Content-Length: 2") "ok")))
   (lambda (port log)
     (let ((dex:*connection-pool* (dex:make-connection-pool))
           (url (format nil "http://127.0.0.1:~D/" port)))
       (dex:get url)
       (values (handler-case (dex:post url :content "x" :force-binary t)
                 (error (e) e))
               (loop for (conn . head) in (car log)
                     when (eql 0 (search "POST" head))
                       collect conn))))))

(deftest short-body-on-a-pooled-connection-is-not-resent
  #+windows
  (skip "Windows: WinHTTP backend")
  #-windows
  (let ((length-keep-alive (concatenate 'string
                                        (crlf-text "HTTP/1.1 200 OK" "Content-Length: 100")
                                        "0123456789"))
        (chunked (format nil "~Aa~C~C0123456789~C~C64~C~C0123"
                         (crlf-text "HTTP/1.1 200 OK" "Transfer-Encoding: chunked")
                         #\Return #\Newline #\Return #\Newline #\Return #\Newline)))
    (loop for (name response) in `(("Content-Length" ,length-keep-alive)
                                   ("chunked" ,chunked))
          do (testing (format nil "~A: the server answered, then closed before the end of the body" name)
               (multiple-value-bind (result posts) (short-body-on-a-pooled-connection response)
                 (ok (typep result 'end-of-file) (format nil "~A: ~A" (type-of result) result))
                 (ok (equal '(1) posts)
                     (format nil "POST received on connection(s) ~S" posts)))))))

(deftest stale-pooled-connection-is-retried
  #+windows
  (skip "Windows: WinHTTP backend")
  #-windows
  (testing "the server closes a pooled connection before the response head: one retry"
    (call-with-raw-server
     (lambda (head conn)
       (if (and (= conn 1) (search "/second" head))
           :close
           (concatenate 'string (crlf-text "HTTP/1.1 200 OK" "Content-Length: 2") "ok")))
     (lambda (port log)
       (let ((dex:*connection-pool* (dex:make-connection-pool))
             (base (format nil "http://127.0.0.1:~D" port)))
         (ok (equal "ok" (dex:get (format nil "~A/" base) :force-string t)))
         (ok (equal "ok" (dex:get (format nil "~A/second" base) :force-string t)))
         (ok (equal '(2 1) (loop for (conn . head) in (car log)
                                 when (search "/second" head)
                                   collect conn))
             "/second went out on the pooled connection, then on a new one"))))))
