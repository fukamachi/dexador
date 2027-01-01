(in-package :cl-user)
(defpackage dexador.util
  (:use :cl)
  (:import-from :fast-io
                :with-fast-output
                :fast-write-byte
                :fast-write-sequence)
  (:import-from :quri
                :uri-path
                :uri-query
                :uri-host
                :uri-port
                :uri-scheme
                :render-uri)
  (:import-from :usocket
                :ipv6-host-to-vector)
  (:export :*default-connect-timeout*
           :*default-read-timeout*
           :*verbose*
           :*default-proxy*
           :*no-proxy*
           :*use-system-proxy*
           :*use-default-credentials*
           :*winhttp-autologon-policy*
           :resolve-proxy
           :host-bypassed-p
           :strip-ipv6-brackets
           :format-host-port
           :*not-verify-ssl*
           :defun-speedy
           :defun-careful
           :octets
           :ascii-string-to-octets
           :+crlf+
           :*default-user-agent*
           :write-first-line
           :write-header
           :with-header-output
           :write-connect-header
           :make-random-string))
(in-package :dexador.util)

(defvar *default-connect-timeout* 10)
(defvar *default-read-timeout* 10)
(defvar *verbose* nil)
(defvar *not-verify-ssl* nil)

(defun getenv-nonempty (&rest names)
  (loop for name in names
        thereis (let ((v (uiop:getenv name)))
                  (and v (plusp (length v)) v))))

(defun make-environment-proxy (https http all)
  (unless all
    (cond
      ((and https (null http))
       (setf http https))
      ((and http (null https))
       (setf https http))))
  (remove nil (list (and https (cons "https" https))
                    (and http (cons "http" http))
                    (and all (cons "*" all)))))

(defun environment-proxy ()
  "The proxies given by the environment: an alist mapping \"https\"/\"http\"/\"*\" to proxy
URLs, in this order, or NIL."
  ;; A CGI server sets HTTP_PROXY from the Proxy header of a request
  ;; ("httpoxy"), so it is not trusted in a CGI program. The names of
  ;; environment variables have no case on Windows, so neither is http_proxy.
  (let ((cgi (getenv-nonempty "REQUEST_METHOD"))
        (https (getenv-nonempty "https_proxy" "HTTPS_PROXY"))
        (all (getenv-nonempty "all_proxy" "ALL_PROXY")))
    (make-environment-proxy https
                            (or #-windows (getenv-nonempty "http_proxy")
                                (and (not cgi)
                                     (getenv-nonempty "HTTP_PROXY")))
                            all)))

(defvar *environment-proxy* (environment-proxy)
  "The proxies per scheme, used while *DEFAULT-PROXY* has its value from the environment.")

;; The tests replace this function.
(declaim (notinline proxy-from-environment))
(defun proxy-from-environment ()
  (cdr (first (environment-proxy))))

(defvar *proxy-from-environment* (proxy-from-environment)
  "The value *DEFAULT-PROXY* last got from the environment.")

(defvar *default-proxy* *proxy-from-environment*
  "The default value of PROXY in calls to dexador: NIL (no proxy), a proxy URL string used
 for every scheme, or an alist mapping \"http\"/\"https\"/\"scheme://host\"/\"*\" (or \"all\")
 to proxy URLs. Honors *NO-PROXY*. A proxy URL may carry credentials as user:pass@host and
 may use the socks5:// scheme.
 Defaults to a URL from the environment variable https_proxy, http_proxy or all_proxy.
 Unless this value is changed, each scheme uses its own variable. If only one
 scheme-specific variable is set, it is used for both schemes.
 An empty variable is treated as not set, and HTTP_PROXY is ignored in a CGI program.
 A saved image reads the variables again when it starts, unless the value was changed
 before the image was saved. On implementations other than SBCL, only an executable
 built with UIOP or ASDF does.")

(defvar *use-system-proxy* t
  "Windows/WinHTTP backend only: when T (default) and no proxy is given explicitly
(via :PROXY or *DEFAULT-PROXY*), requests use the system proxy configuration --
per-user WinINet settings (registry / Internet Options), PAC scripts and WPAD
auto-discovery. Set to NIL to always connect directly unless a proxy is given.
This is a behavior change from older Dexador releases, which always connected
directly on Windows.")

(defvar *use-default-credentials* t
  "Windows/WinHTTP backend only: when T (default), Negotiate (Kerberos) and NTLM
challenges from servers and proxies are answered with the logged-on user's
credentials (single sign-on) when no explicit credentials were given. The hosts
that receive those credentials are controlled by *WINHTTP-AUTOLOGON-POLICY*
(default :MEDIUM = intranet zone only). Set to NIL to never send them.")

(defvar *winhttp-autologon-policy* :medium
  "Windows/WinHTTP backend only: when *USE-DEFAULT-CREDENTIALS* is true, which
hosts may receive the logged-on credentials for Negotiate/NTLM.
  :MEDIUM — intranet zone only (WinHTTP default; safe for corporate SSO)
  :LOW    — any host (unsafe: any WWW-Authenticate: NTLM challenger can solicit
            a Type 3 / relay; use only in controlled environments)
  :HIGH   — never (same as *USE-DEFAULT-CREDENTIALS* = NIL)
Ignored when *USE-DEFAULT-CREDENTIALS* is NIL (always treated as :HIGH).")

(defvar *no-proxy-from-environment* (getenv-nonempty "no_proxy" "NO_PROXY")
  "The value *NO-PROXY* last got from the environment.")

(defvar *no-proxy* *no-proxy-from-environment*
  "Hosts that bypass the proxy: a comma/space-separated string or a list of patterns.
\"*\" bypasses every host. An IP host is compared against IP and CIDR patterns
(e.g. \"10.0.0.0/8\", \"::1\"); any other host matches a pattern exactly or as a domain
suffix. Defaults from the no_proxy / NO_PROXY environment variable.")

(defun restore-default-proxy ()
  "Read the proxy from the environment again when a saved image starts.
A value the user set is kept: only the one that came from the environment
is replaced. A NIL set before the image was saved cannot be told from a
NIL that came from an environment without the variables, and is replaced.
The same goes for *NO-PROXY*."
  (when (eq *default-proxy* *proxy-from-environment*)
    (setf *environment-proxy* (environment-proxy)
          *proxy-from-environment* (proxy-from-environment)
          *default-proxy* *proxy-from-environment*))
  (when (eq *no-proxy* *no-proxy-from-environment*)
    (setf *no-proxy-from-environment* (getenv-nonempty "no_proxy" "NO_PROXY")
          *no-proxy* *no-proxy-from-environment*)))

;; Executables built with UIOP or ASDF (UIOP:DUMP-IMAGE, PROGRAM-OP).
(uiop:register-image-restore-hook 'restore-default-proxy nil)

;; UIOP does not run its hooks in an image saved with SAVE-LISP-AND-DIE, or
;; in a core that is not executable.
#+sbcl
(pushnew 'restore-default-proxy sb-ext:*init-hooks*)

(defun strip-ipv6-brackets (host)
  "Strip RFC 2732 brackets: \"[::1]\" -> \"::1\"."
  (if (and (plusp (length host))
           (char= (char host 0) #\[))
      (let ((close (position #\] host)))
        (if close
            (subseq host 1 close)
            host))
      host))

(defun format-host-port (host port)
  "HOST:PORT, with IPv6 hosts in RFC 2732 brackets: \"[::1]:8080\"."
  (let ((host (strip-ipv6-brackets host)))
    (if (find #\: host)
        (format nil "[~A]:~A" host port)
        (format nil "~A:~A" host port))))
(defun parse-ip-address (string)
  "Parse an IPv4 or IPv6 literal into (VALUES address-integer total-bits),
or NIL when STRING is not an IP literal."
  (let ((string (strip-ipv6-brackets string)))
    (if (find #\: string)
        ;; usocket rejects the two-character unspecified address "::".
        (let ((bytes (ignore-errors (ipv6-host-to-vector
                                     (if (string= string "::") "0::" string)))))
          (when bytes
            (values (reduce (lambda (acc byte) (logior (ash acc 8) byte))
                            bytes :initial-value 0)
                    128)))
        (let ((parts (uiop:split-string string :separator ".")))
          (when (= (length parts) 4)
            (loop with address = 0
                  for part in parts
                  for byte = (and (<= 1 (length part) 3)
                                  (every #'digit-char-p part)
                                  (parse-integer part))
                  unless (and byte (<= byte 255))
                    do (return nil)
                  do (setf address (logior (ash address 8) byte))
                  finally (return (values address 32))))))))

(defun ip-in-network-p (address total-bits pattern)
  "Test an IP against a CIDR network like \"10.0.0.0/8\" or \"2001:db8::/32\"."
  (let ((slash (position #\/ pattern)))
    (when slash
      (multiple-value-bind (network network-bits)
          (parse-ip-address (subseq pattern 0 slash))
        (let ((prefix (ignore-errors (parse-integer (subseq pattern (1+ slash))))))
          (and network
               (eql total-bits network-bits)
               (integerp prefix)
               (<= 0 prefix network-bits)
               (= (ash address (- prefix network-bits))
                  (ash network (- prefix network-bits)))))))))

(defun ip-matches-pattern-p (address total-bits pattern)
  "Test an IP against a CIDR network or an IP literal (compared numerically,
so \"::1\" matches \"0:0:0:0:0:0:0:1\"). A :port suffix in PATTERN is ignored."
  (if (find #\/ pattern)
      (ip-in-network-p address total-bits pattern)
      (multiple-value-bind (pattern-address pattern-bits)
          (parse-ip-address
           (let ((colon (position #\: pattern)))
             (if (and colon (not (find #\: pattern :start (1+ colon))))
                 (subseq pattern 0 colon) ; single colon: an IPv4 :port suffix
                 pattern)))
        (and pattern-address
             (eql total-bits pattern-bits)
             (= address pattern-address)))))

(defun hostname-matches-pattern-p (host pattern)
  "Test a hostname against a NO_PROXY pattern: exact match or domain suffix.
A leading dot and any :port in PATTERN are ignored."
  (let* ((dotless (string-left-trim "." pattern))
         (pattern (subseq dotless 0 (position #\: dotless))))
    (or (string-equal host pattern)
        (let ((pl (length pattern))
              (hl (length host)))
          (and (plusp pl)
               (> hl pl)
               (char= (char host (- hl pl 1)) #\.)
               (string-equal pattern (subseq host (- hl pl))))))))

(defun host-bypassed-p (host no-proxy)
  "True if HOST should bypass the proxy according to NO-PROXY (NO_PROXY semantics).
NO-PROXY is a comma/space-separated string or a list of patterns. \"*\" bypasses
everything. An IP host matches IP/CIDR patterns; a hostname matches exactly or as a
domain suffix."
  (when (and host no-proxy)
    (let ((host (strip-ipv6-brackets host))
          (patterns (if (listp no-proxy)
                        no-proxy
                        (remove "" (mapcar (lambda (s) (string-trim '(#\Space #\Tab) s))
                                           (uiop:split-string no-proxy :separator ", "))
                                :test #'string=))))
      (multiple-value-bind (address total-bits) (parse-ip-address host)
        (some (lambda (pattern)
                (and (plusp (length pattern))
                     (or (string= pattern "*")
                         (if address
                             (ip-matches-pattern-p address total-bits pattern)
                             (hostname-matches-pattern-p host pattern)))))
              patterns)))))

(defun normalize-proxy (proxy)
  "Normalize PROXY to the alist form: a URL string becomes ((\"*\" . url))."
  (etypecase proxy
    (null nil)
    (string (list (cons "*" proxy)))
    (list proxy)))

(defun proxy-for-uri (uri proxy)
  "Select the proxy URL for URI from the scheme/host alist PROXY.
The most specific key wins: \"scheme://host\", then scheme, then \"*\"/\"all\".
IPv6 hosts are looked up both bare and bracketed so either key form matches."
  (let* ((scheme (uri-scheme uri))
         (host (and (uri-host uri) (strip-ipv6-brackets (uri-host uri))))
         (host-key (and scheme host (format nil "~A://~A" scheme host)))
         (bracketed-key (and scheme host (find #\: host)
                             (format nil "~A://[~A]" scheme host))))
    (cdr (or (and host-key (assoc host-key proxy :test #'string-equal))
             (and bracketed-key (assoc bracketed-key proxy :test #'string-equal))
             (and scheme (assoc scheme proxy :test #'string-equal))
             (assoc "*" proxy :test #'string-equal)
             (assoc "all" proxy :test #'string-equal)))))

(defun resolve-proxy (uri proxy &optional (no-proxy *no-proxy*))
  "Return the effective proxy URL string for URI, or NIL.
PROXY is NIL, a URL string, or a scheme/host alist (see *DEFAULT-PROXY*). The value that
*DEFAULT-PROXY* got from the environment stands for the proxies per scheme given there.
Returns NIL when URI's host matches NO-PROXY."
  (let ((u (quri:uri uri)))
    (unless (host-bypassed-p (uri-host u) no-proxy)
      (proxy-for-uri u (if (eq proxy *proxy-from-environment*)
                           *environment-proxy*
                           (normalize-proxy proxy))))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *speedy-declaration* '(declare (optimize (speed 3) (safety 0) (space 0) (compilation-speed 0))))
  (defvar *careful-declaration* '(declare (optimize (speed 3) (safety 2)))))

(defmacro defun-speedy (name lambda-list &body body)
  `(progn
     (declaim (notinline ,name))
     (defun ,name ,lambda-list
       ,*speedy-declaration*
       ,@body)))

(defmacro defun-careful (name lambda-list &body body)
  `(progn
     (declaim (notinline ,name))
     (defun ,name ,lambda-list
       ,*careful-declaration*
       ,@body)))

(deftype octets (&optional (len '*)) `(simple-array (unsigned-byte 8) (,len)))

(declaim (ftype (function (simple-string) octets) ascii-string-to-octets))
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun-speedy %ascii-string-to-octets (string)
    (let ((result (make-array (length string) :element-type '(unsigned-byte 8))))
      (declare (type octets result))
      (dotimes (i (length string) result)
        (declare (type fixnum i))
        (setf (aref result i)
              (char-code (aref string i))))))

  (defun-speedy ascii-string-to-octets (string)
    (%ascii-string-to-octets string))

  (define-compiler-macro ascii-string-to-octets (&whole form string)
    (if (constantp string)
        (%ascii-string-to-octets string)
        form))

  (declaim (type octets +crlf+))
  (defvar +crlf+ (ascii-string-to-octets (format nil "~C~C" #\Return #\Newline))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *dexador-version*
    (asdf:component-version (asdf:find-system :dexador)))

  (defparameter *default-user-agent*
    (format nil "Dexador/~A (~A~@[ ~A~]); ~A;~@[ ~A~]"
            *dexador-version*
            (or (lisp-implementation-type) "Common Lisp")
            (or (lisp-implementation-version) "")
            (or #-clisp (software-type)
                #+(or win32 mswindows) "Windows"
                #-(or win32 mswindows) "Unix")
            (or #-clisp (software-version)))))

(defparameter *header-buffer* nil)

(defun write-first-line (method uri version &optional (buffer *header-buffer*) absolute-form)
  "Write the request line. When ABSOLUTE-FORM is true, the request target is
written as scheme://host[:port]/path?query (without userinfo), as a request
to an HTTP proxy requires (RFC 9112 section 3.2.2)."
  (fast-write-sequence (ascii-string-to-octets (string method)) buffer)
  (fast-write-byte #.(char-code #\Space) buffer)
  (when absolute-form
    (fast-write-sequence (ascii-string-to-octets
                          (format nil "~(~A~)://~A"
                                  (quri:uri-scheme uri)
                                  (quri:uri-authority (quri:copy-uri uri :userinfo nil))))
                         buffer))
  (fast-write-sequence (ascii-string-to-octets
                         (format nil "~A~:[~;~:*?~A~]"
                                 (or (uri-path uri) "/")
                                 (uri-query uri)))
                       buffer)
  (fast-write-byte #.(char-code #\Space) buffer)
  (fast-write-sequence (ecase version
                         (1.1 (ascii-string-to-octets "HTTP/1.1"))
                         (1.0 (ascii-string-to-octets "HTTP/1.0")))
                       buffer)
  (fast-write-sequence +crlf+ buffer))

(defun write-header-field (name buffer)
  (fast-write-sequence (if (typep name 'octets)
                           name
                           (ascii-string-to-octets (string-capitalize name)))
                       buffer))

(defun write-header-value (value buffer)
  (fast-write-sequence (if (typep value 'octets)
                           value
                           (ascii-string-to-octets (princ-to-string value)))
                       buffer))

(defun write-header (name value &optional (buffer *header-buffer*))
  (write-header-field name buffer)
  (fast-write-sequence (ascii-string-to-octets ": ") buffer)
  (write-header-value value buffer)
  (fast-write-sequence +crlf+ buffer))

(define-compiler-macro write-header (name value &optional (buffer '*header-buffer*))
  `(progn
     ,(if (and (constantp name)
               (typep name '(or keyword string)))
          `(fast-write-sequence (ascii-string-to-octets ,(string-capitalize name)) ,buffer)
          `(write-header-field ,name ,buffer))
     (fast-write-sequence (ascii-string-to-octets ": ") ,buffer)
     ,(if (constantp value)
          `(fast-write-sequence (ascii-string-to-octets ,(string value)) ,buffer)
          `(write-header-value ,value ,buffer))
     (fast-write-sequence +crlf+ ,buffer)))

(defmacro with-header-output ((buffer &optional output) &body body)
  `(with-fast-output (,buffer ,output)
     (declare (ignorable ,buffer))
     (let ((*header-buffer* ,buffer))
       ,@body)))

(defun write-connect-header (uri version buffer &optional proxy-auth)
  (fast-write-sequence (ascii-string-to-octets "CONNECT") buffer)
  (fast-write-byte #.(char-code #\Space) buffer)
  (fast-write-sequence (ascii-string-to-octets (format nil "~A:~A"
                                                       (uri-host uri)
                                                       (uri-port uri)))
                       buffer)
  (fast-write-byte #.(char-code #\Space) buffer)
  (fast-write-sequence (ecase version
                         (1.1 (ascii-string-to-octets "HTTP/1.1"))
                         (1.0 (ascii-string-to-octets "HTTP/1.0")))
                       buffer)
  (fast-write-sequence +crlf+ buffer)
  (fast-write-sequence (ascii-string-to-octets "Host:") buffer)
  (fast-write-byte #.(char-code #\Space) buffer)
  (fast-write-sequence (ascii-string-to-octets (format nil "~A:~A"
                                                       (uri-host uri)
                                                       (uri-port uri)))
                       buffer)
  (when proxy-auth
    (fast-write-sequence +crlf+ buffer)
    (fast-write-sequence (ascii-string-to-octets "Proxy-Authorization:") buffer)
    (fast-write-byte #.(char-code #\Space) buffer)
    (fast-write-sequence (ascii-string-to-octets proxy-auth) buffer))
  (fast-write-sequence +crlf+ buffer)
  (fast-write-sequence +crlf+ buffer))

(defun-speedy make-random-string (&optional (length 12))
  (declare (type fixnum length))
  (let ((result (make-string length)))
    (declare (type simple-string result))
    (dotimes (i length result)
      (setf (aref result i)
            (ecase (random 5)
              ((0 1) (code-char (+ #.(char-code #\a) (random 26))))
              ((2 3) (code-char (+ #.(char-code #\A) (random 26))))
              ((4) (code-char (+ #.(char-code #\0) (random 10)))))))))
