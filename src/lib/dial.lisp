;;;; dial.lisp --- how the organism reaches a peer by name: every address the
;;;; name resolves to, IPv6 first, raced with a stagger; the first to connect
;;;; wins.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; usocket connects to the first address a name resolves to, and that is
;;;; always an IPv4 one (GET-HOSTS-BY-NAME answers the A records, then the
;;;; AAAA). Every outbound client in the image dials through
;;;; USOCKET:SOCKET-CONNECT with a hostname -- dexador for the provider POST,
;;;; the listing GET, the update poller, websearch, MCP over HTTP;
;;;; websocket-driver for a channel's gateway socket -- so the whole organism was
;;;; IPv4-only on a dual-stack host, while curl and every browser prefer IPv6
;;;; and fall back (RFC 8305, happy eyeballs).
;;;;
;;;; Without this, on a 464XLAT carrier (NAT64 prefix 64:ff9b::/96): the
;;;; IPv4 side would drop every packet over 1280 bytes with no ICMP back, so
;;;; a request body longer than one segment would die at the server as a TLS
;;;; `bad record mac' alert -- the "tls failure" every turn would show --
;;;; while the same 400 KB body over IPv6 would go through every time,
;;;; seconds apart. On wifi both families would be fine.
;;;;
;;;; The policy is the race the RFC describes, at the one seam every client
;;;; already passes through: USOCKET:SOCKET-CONNECT is encapsulated (the
;;;; idiom hook.lisp and store.lisp use) so a hostname with two or more
;;;; addresses is dialed as a race -- IPv6 first, the next address started
;;;; *DIAL-STAGGER-SECONDS* later unless one has answered, the first socket
;;;; wins and a later one is closed -- and everything else (a literal
;;;; address, a unix path, a name with one address) passes straight through.

(in-package #:nodecode.kernel)

(defparameter *dial-stagger-seconds* 0.25
  "How long the race gives one connection attempt before the next address
is started beside it: RFC 8305's connection attempt delay.")

(defun encapsulate-afresh (name type advice)
  "ADVICE around NAME as its TYPE encapsulation, in place of one a reload left."
  (when (sb-int:encapsulated-p name type)
    (sb-int:unencapsulate name type))
  (sb-int:encapsulate name type advice))

(defun dial-order (addresses)
  "ADDRESSES (octet vectors, 16 long for IPv6, 4 for IPv4) interleaved by
family, IPv6 first: v6, v4, v6, v4, ..."
  (let ((six (remove-if-not (lambda (address) (= (length address) 16)) addresses))
        (four (remove-if (lambda (address) (= (length address) 16)) addresses)))
    (loop while (or six four)
          when six collect (pop six)
          when four collect (pop four))))

(defstruct (dial-race (:constructor make-dial-race (count)))
  "One race: the winner, the failures so far, and the semaphore each
attempt signals when it is over."
  (winner nil)
  (failures '())
  (count 0)
  (done (bt2:make-semaphore :name "dial")))

(access (race dial-race))

(defun start-dial-attempt (race connect index address)
  "Run (CONNECT ADDRESS) on its own thread: a socket takes the race if no
one has, or is closed; a failure is recorded under INDEX; either way the
race's semaphore is signalled once."
  (spawn "dial"
    (with-cleanup ((bt2:signal-semaphore (dial-race-done race)))
      (handler-case
          (let ((socket (funcall connect address)))
            (unless (null (sb-ext:compare-and-swap race.winner nil socket))
              (ignore-errors (usocket:socket-close socket))))
        (error (condition)
          (sb-ext:atomic-push (cons index condition) race.failures))))))

(defun abandon-dial (race &aux (landed (sb-ext:compare-and-swap race.winner nil :abandoned)))
  "Mark RACE as left by its caller, closing a socket that landed meanwhile."
  (when (typep landed 'usocket:usocket)
    (ignore-errors (usocket:socket-close landed))))

(defun dial (connect addresses &aux (pending (coerce addresses 'list))
                                    (race (make-dial-race (length pending)))
                                    (won nil))
  "The first socket (CONNECT ADDRESS) answers for one of ADDRESSES, tried in
order: each attempt runs on its own thread, the next starts
*DIAL-STAGGER-SECONDS* after the last unless one has already answered, a
socket that arrives after the winner is closed, and when every attempt has
failed the failure of the last address is what the caller sees."
  ;; A caller that leaves early -- a deadline, an interrupt -- abandons the
  ;; race, and an attempt that lands after that closes what it opened.
  (with-cleanup ((unless won (abandon-dial race)))
    (loop
      (when pending
        (start-dial-attempt race connect (- race.count (length pending)) (pop pending)))
      (bt2:wait-on-semaphore race.done
                             :timeout (and pending *dial-stagger-seconds*))
      (let ((winner race.winner))
        (when (typep winner 'usocket:usocket)
          (setf won t)
          (return winner)))
      (when (and (null pending)
                 (= (length race.failures) race.count))
        (error (cdr (first (sort (copy-list race.failures) #'> :key #'car))))))))

(defun dial-through (next host port &rest args)
  "USOCKET:SOCKET-CONNECT's advice: a hostname that resolves to two or more
addresses is raced through DIAL; everything else goes straight to NEXT."
  ;; A literal address and a name with one address resolve to a single
  ;; vector and pass through; a unix path is not a string. The addresses are
  ;; handed to NEXT as vectors, so no attempt resolves the name again.
  (let ((addresses (and (stringp host) (usocket:get-hosts-by-name host))))
    (if (< (length addresses) 2)
        (apply next host port args)
        (dial (lambda (address) (apply next address port args))
              (dial-order addresses)))))

(encapsulate-afresh 'usocket:socket-connect 'dial #'dial-through)

;;; --- a refused dial answers at once -------------------------------------------
;;; usocket's connect with a timeout -- every client here passes one -- starts
;;; the connect non-blocking and polls SB-BSD-SOCKETS:SOCKET-PEERNAME until the
;;; socket has a peer or the timeout passes. A connect the peer refused leaves
;;; getpeername answering ENOTCONN, which is also what a connect still in flight
;;; answers, and the refusal waits unread in SO_ERROR. Without this, a port
;;; nothing listens on would wait for the whole timeout, where curl says
;;; `connection refused' at once.

(defun peername-or-connect-failure (next socket)
  "SB-BSD-SOCKETS:SOCKET-PEERNAME's advice: a socket whose connect failed
signals that failure, read from SO_ERROR (ECONNREFUSED, EHOSTUNREACH, ...),
in place of the `not connected' getpeername answers for it; a socket with
nothing pending fails as NEXT does."
  (handler-bind ((sb-bsd-sockets:socket-error
                   (lambda-ignoring (condition)
                     (let ((errno (ignore-errors (sb-bsd-sockets:sockopt-error socket))))
                       (when (and errno (plusp errno))
                         (sb-bsd-sockets:socket-error "connect" errno))))))
    (funcall next socket)))

(encapsulate-afresh 'sb-bsd-sockets:socket-peername 'connect-failure #'peername-or-connect-failure)

;;; --- a handshake that fails closes its socket ---------------------------------
;;; dexador connects the socket and then shakes hands over it (MAKE-SSL-STREAM)
;;; before its request's own cleanup holds either. A handshake that signals --
;;; a reset, an SSL error, a caller's deadline -- left the connected socket
;;; open with nothing referring to it, a descriptor until exit. Every retry on
;;; a flaky link leaked one; a process whose descriptors are spent resolves no
;;; name, so it hears of no release and reaches no provider (a launchd agent
;;; on macOS has 256).

(defun close-unless-secured (next stream &rest args)
  "DEXADOR's MAKE-SSL-STREAM advice: STREAM, the connected socket's, is closed
when the handshake does not answer -- an error, a deadline, an interrupt."
  (let ((secured nil))
    (unwind-protect (multiple-value-prog1 (apply next stream args) (setf secured t))
      (unless secured (ignore-errors (close stream :abort t))))))

;; Windows' dexador speaks WinHTTP and opens no socket of its own.
(when-let (backend (find-package "DEXADOR.BACKEND.USOCKET"))
  (encapsulate-afresh (find-symbol "MAKE-SSL-STREAM" backend) 'close-unless-secured #'close-unless-secured))

;;; --- a TLS close that fails still lets its socket go ---------------------------
;;; cl+ssl's CLOSE flushes, sends close_notify (SSL_shutdown), and only then
;;; frees the session and closes the socket under it. When the flush or the
;;; shutdown signalled, the free and the socket's close never ran: the socket
;;; stayed open with nothing referring to it, a descriptor until exit, and no
;;; collection closes it. Every severed wss took that path: SEVER-WEBSOCKET
;;; shuts the socket down, the reader's close then fails its SSL_shutdown
;;; (`shutdown while in init'), and websocket-driver ignores the error: a
;;; channel's platform socket at each reconnect, a provider's line. The
;;; long-running gateways on one box held 8 to 169 such sockets each
;;; (2026-12-22).
(defmethod close :around ((stream cl+ssl::ssl-stream) &key abort)
  "CL+SSL's CLOSE of STREAM, with its session freed and its socket closed
even when the polite close -- the flush, the close_notify -- signals or is cut
short; what it signalled still reaches the caller."
  (if abort
      (call-next-method)
      (let ((released nil))
        (unwind-protect (multiple-value-prog1 (call-next-method) (setf released t))
          (unless released
            (ignore-errors (call-next-method stream :abort t)))))))

;;; --- one client TLS context ---------------------------------------------------
;;; dexador makes a context for every HTTPS connection it opens, and a
;;; context's :DEFAULT verify location is the system's whole CA bundle parsed
;;; into a store of its own -- some 140 certificates of small allocations,
;;; parsed again for every request and held for as long as the connection
;;; lives, a pooled one included. OpenSSL shares
;;; one context between connections and threads, so each verify mode gets one,
;;; and a caller's free drops the reference handed to it, never the store.

(defvar *client-contexts* '()
  "(VERIFY-MODE . SSL_CTX) the shared client contexts, one per verify mode.")

(defvar *client-contexts-lock* (bt2:make-lock :name "tls client contexts"))

;;; On Windows OpenSSL's default location is a directory nobody fills: the
;;; machine's roots are in its certificate store, so a context that verifies
;;; there trusted nothing and refused every peer (a TLS socket of the image's
;;; own, as the WebSocket API's, where dexador's HTTP speaks WinHTTP). Each
;;; shared context takes the store's ROOT and CA certificates, as Python's
;;; ssl.load_default_certs does.

#+win32
(defun add-windows-system-certificates (context)
  "Add the certificates of Windows' ROOT and CA system stores to CONTEXT's
store => how many it took."
  (cffi:load-foreign-library "crypt32.dll")
  (let ((store (cffi:foreign-funcall "SSL_CTX_get_cert_store" :pointer context :pointer))
        (added 0))
    (dolist (name '("ROOT" "CA") added)
      (let ((system (cffi:with-foreign-string (wide name :encoding :utf-16le)
                      (cffi:foreign-funcall "CertOpenSystemStoreW" :pointer (cffi:null-pointer)
                                                                   :pointer wide :pointer))))
        (unless (cffi:null-pointer-p system)
          (unwind-protect
               (cffi:with-foreign-object (cursor :pointer)
                 ;; CERT_CONTEXT: dwCertEncodingType, then pbCertEncoded and
                 ;; cbCertEncoded at pointer alignment
                 (loop for certificate = (cffi:foreign-funcall "CertEnumCertificatesInStore"
                                                              :pointer system :pointer (or certificate (cffi:null-pointer))
                                                              :pointer)
                       until (cffi:null-pointer-p certificate)
                       when (logtest 1 (cffi:mem-ref certificate :uint32)) ; X509_ASN_ENCODING
                         do (setf (cffi:mem-ref cursor :pointer)
                                  (cffi:mem-ref certificate :pointer (cffi:foreign-type-size :pointer)))
                            (let ((x509 (cffi:foreign-funcall "d2i_X509" :pointer (cffi:null-pointer) :pointer cursor
                                                              :long (cffi:mem-ref certificate :uint32
                                                                                  (* 2 (cffi:foreign-type-size :pointer)))
                                                              :pointer)))
                              (unless (cffi:null-pointer-p x509)
                                (when (= 1 (cffi:foreign-funcall "X509_STORE_add_cert" :pointer store :pointer x509 :int))
                                  (incf added))
                                (cffi:foreign-funcall "X509_free" :pointer x509 :void)))))
            (cffi:foreign-funcall "CertCloseStore" :pointer system :uint32 0 :int)
            ;; a certificate the store held already left an error queued
            (cffi:foreign-funcall "ERR_clear_error" :void)))))))

;;; A Mac release carries Mozilla's roots as lib/cert.pem beside its OpenSSL
;;; (tools/build/openssl/build.sh): an OpenSSL of the release's own has no
;;; Homebrew cert.pem to find, and the system's /etc/ssl/cert.pem, the default
;;; location it reads, is as old as the Mac's last update. Each shared context
;;; takes both. SSL_CERT_FILE, when it is set, still names the default.

(defun carried-roots (&optional (folder (ignore-errors (runtime-directory))))
  "The CA bundle the release carries in the lib/ folder of FOLDER (the
executable's), or NIL when it carries none."
  (and folder (probe-file (merge-pathnames "lib/cert.pem" folder))))

(defun add-carried-roots (context &optional (roots (carried-roots)))
  "Add the certificates of ROOTS, a PEM bundle, to CONTEXT's store => T when
they loaded, NIL when there is no bundle or OpenSSL refused it."
  (when roots
    (prog1 (= 1 (cffi:foreign-funcall "SSL_CTX_load_verify_locations"
                                      :pointer context
                                      :string (uiop:native-namestring roots)
                                      :pointer (cffi:null-pointer)
                                      :int))
      ;; a certificate the default location held already left an error queued
      (cffi:foreign-funcall "ERR_clear_error" :void))))

(defun shared-client-context (next &rest args &key (verify-location :default) &allow-other-keys)
  "CL+SSL:MAKE-CONTEXT's advice: a context asked for by verify mode and the
system's default location alone is that mode's shared one, with a reference
of its own for the caller to free; any other ask is NEXT's, a fresh context."
  ;; A named location stays fresh: the file a caller names may be rewritten
  ;; between asks, and a cached store would keep the one before.
  (if (or (not (eq verify-location :default))
          (loop for key in args by #'cddr
                thereis (not (member key '(:verify-mode :verify-location)))))
      (apply next args)
      (bt2:with-lock-held (*client-contexts-lock*)
        (let* ((mode (getf args :verify-mode))
               (context (or (cdr (assoc mode *client-contexts*))
                            (let ((fresh (apply next args)))
                              #+win32 (ignore-errors (add-windows-system-certificates fresh))
                              (ignore-errors (add-carried-roots fresh))
                              (cdar (push (cons mode fresh) *client-contexts*))))))
          (cffi:foreign-funcall "SSL_CTX_up_ref" :pointer context :int)
          context))))

(defun forget-client-contexts ()
  "Drop the shared contexts before a dump: a foreign pointer outlives nothing."
  (setf *client-contexts* '()))

(encapsulate-afresh 'cl+ssl:make-context 'shared #'shared-client-context)
(pushnew 'forget-client-contexts sb-ext:*save-hooks*)

;;; --- one HTTP exchange ------------------------------------------------------
;;; Every client that reads a status as a fact -- a 4xx/5xx the caller words,
;;; never a signal -- goes through HTTP; only a transport failure (DNS, TLS, a
;;; timeout) signals. BODY-TEXT is the one way a body of any shape becomes text.

(defun decode-octets (octets &optional content-type)
  "OCTETS as text: utf-8 with replacement, or latin-1 when CONTENT-TYPE says
so. Nothing here signals on a bad byte."
  (sb-ext:octets-to-string
   (coerce octets '(simple-array (unsigned-byte 8) (*)))
   :external-format (if (and content-type
                             (cl-ppcre:scan "(?i)charset=\"?(iso-8859-1|latin-?1|windows-1252)"
                                            content-type))
                        :latin-1
                        '(:utf-8 :replacement #\?))))

(defun body-text (body &optional (limit 65536))
  "BODY -- a string, octets, a character or binary stream, or NIL -- as text,
a stream read for at most LIMIT elements and kept as far as it arrived when
the connection dies mid-read: this feeds failure copy, so a prefix always
beats nothing."
  (typecase body
    (null "")
    (string body)
    (vector (decode-octets body))
    (stream
     (let* ((binary (ignore-errors (subtypep (stream-element-type body) 'integer)))
            (type (if binary '(unsigned-byte 8) 'character))
            (chunk (make-array (min limit 65536) :element-type type))
            (whole (make-array 0 :element-type type :adjustable t :fill-pointer 0)))
       (with-handlers ((error () nil))
         (loop for end = (read-sequence chunk body :end (min (length chunk)
                                                            (- limit (length whole))))
               while (plusp end)
               do (loop for i below end do (vector-push-extend (aref chunk i) whole))))
       (if binary (decode-octets whole) (coerce whole 'string))))
    (t (princ-to-string body))))

(defun read-capped (stream max-bytes deadline)
  "Read binary STREAM into an octet vector of at most MAX-BYTES. => (values
OCTETS TRUNCATED-P); past DEADLINE, an internal-real-time, it signals."
  (let ((buffer (make-array 65536 :element-type '(unsigned-byte 8)))
        (octets (make-array 0 :element-type '(unsigned-byte 8)
                              :adjustable t :fill-pointer 0)))
    (loop
      (let ((end (read-sequence buffer stream)))
        (when (zerop end) (return (values octets nil)))
        (let* ((start (fill-pointer octets))
               (take (min end (- max-bytes start))))
          (adjust-array octets (+ start take) :fill-pointer (+ start take))
          (replace octets buffer :start1 start :end2 take)
          (when (> end take)
            (return (values octets t))))
        (when (> (get-internal-real-time) deadline)
          (error "fetch exceeded its time limit"))))))

(define-condition http-timeout (sb-sys:deadline-timeout error)
  ((host :initarg :host :reader http-timeout-host)
   (limit :initarg :limit :reader http-timeout-limit))
  (:report (lambda (condition stream)
             (format stream "~a did not answer within ~a second~:p"
                     (http-timeout-host condition) (http-timeout-limit condition))))
  (:documentation "An HTTP exchange past its TIMEOUT: a deadline's timeout
that is an error too, so a caller's handler for either takes it."))

;;; --- WinHTTP's failures, in the transport vocabulary -------------------------
;;; On Windows dexador speaks WinHTTP, which resolves, connects and handshakes
;;; on its own: a request that fails below HTTP there is one WINHTTP::WIN-ERROR
;;; carrying an ERROR_WINHTTP_* code, never the usocket or cl+ssl condition
;;; the transport vocabulary (NLE::+TRANSPORT-FAILURES+) and every handler that
;;; tells a refusal from a host not found are written against. A request
;;; WITH-WINHTTP-FAILURES-NAMED is told each code's own class instead.

(define-condition name-not-resolved (usocket:ns-error) ()
  (:report (lambda (condition stream)
             (format stream "~a: name not resolved" (usocket:host-or-ip condition))))
  (:documentation "A name WinHTTP did not resolve (ERROR_WINHTTP_NAME_NOT_RESOLVED,
12007): not found, or the resolver failed for now. WinHTTP says one code for
both, so the next lookup may succeed."))

(define-condition tls-refused (error)
  ((host :initarg :host :initform nil :reader tls-refused-host))
  (:report (lambda (condition stream)
             (format stream "~@[~a: ~]TLS handshake refused" (tls-refused-host condition))))
  (:documentation "A TLS handshake WinHTTP refused (ERROR_WINHTTP_SECURE_FAILURE,
12175): a certificate it does not trust -- expired, self-signed, another
host's -- or a protocol it does not speak. WinHTTP says one code for all."))

(defparameter +winhttp-failures+
  '((12002 . :timeout) (12007 . name-not-resolved) (12029 . usocket:connection-refused-error)
    (12030 . usocket:connection-reset-error) (12175 . tls-refused))
  "(CODE . CLASS) for each WinHTTP failure below HTTP that the transport
vocabulary has a class for: ERROR_WINHTTP_TIMEOUT, _NAME_NOT_RESOLVED,
_CANNOT_CONNECT (a refusal: a port nothing listens on), _CONNECTION_ERROR
(the connection reset) and _SECURE_FAILURE. :TIMEOUT is a timeout's class
for its caller (WINHTTP-FAILURE).")

(defun winhttp-failure (code url &optional timeout
                        &aux (class (cdr (assoc code +winhttp-failures+)))
                        (host (or (ignore-errors (quri:uri-host (quri:uri url))) url)))
  "The condition the WinHTTP error CODE is in the transport vocabulary, for a
request to URL, or NIL when +WINHTTP-FAILURES+ names no class for it. A
timeout is HTTP-TIMEOUT when TIMEOUT, the seconds the request was given,
is known, else USOCKET:TIMEOUT-ERROR."
  (case class
    ((nil) nil)
    (:timeout (if timeout
                  (make-condition 'http-timeout :host host :limit timeout)
                  (make-condition 'usocket:timeout-error :socket nil)))
    (name-not-resolved (make-condition class :host-or-ip host))
    (tls-refused (make-condition class :host host))
    (t (make-condition class :socket nil))))

(defmacro with-winhttp-failures-named ((url &key timeout) &body body)
  "Run BODY, a dexador request to URL. On Windows a WinHTTP failure it
signals is signalled as its class in the transport vocabulary
(WINHTTP-FAILURE, TIMEOUT the seconds it was given), so a caller reads it
as it reads the same failure on every other platform; a code with no class
stays WinHTTP's own. Elsewhere BODY runs as it is."
  (declare (ignorable url timeout))
  #-win32 `(progn ,@body)
  #+win32 (alexandria:with-gensyms (to seconds)
            `(let ((,to ,url) (,seconds ,timeout))
               (handler-bind ((winhttp::win-error
                                (lambda (condition)
                                  (let ((named (winhttp-failure (winhttp::win-error-code condition) ,to ,seconds)))
                                    (when named (error named))))))
                 ,@body))))

;;; --- the proxy a dial goes through ------------------------------------------
;;; dexador reads HTTPS_PROXY once, when it loads, into DEX:*DEFAULT-PROXY*:
;;; in a dumped binary that is the build machine's environment, never the
;;; launch's. A process run behind a proxy -- a sandbox that leaves it no
;;; network of its own but one proxy -- names it in its environment, so every
;;; dial asks PROXY-FOR, which reads the environment at the call.

(defun proxy-environment-value (&rest names)
  "The first of the environment variables NAMES that is set and not blank,
trimmed; NIL when none is."
  (loop for name in names
        for value = (string-trim '(#\Space #\Tab #\Newline #\Return) (or (uiop:getenv name) ""))
        when (plusp (length value)) return value))

(defun ipv4-octets (text)
  "TEXT's four octets as a list when it is a dotted IPv4 literal, else NIL."
  (let ((parts (uiop:split-string text :separator ".")))
    (when (= 4 (length parts))
      (loop for part in parts
            for octet = (and (plusp (length part)) (<= (length part) 3)
                             (every #'digit-char-p part) (parse-integer part))
            unless (and octet (<= octet 255)) return nil
            collect octet))))

(defun ipv4-integer (octets)
  "OCTETS, four of them, as one 32-bit integer."
  (reduce (lambda (sum octet) (+ (* sum 256) octet)) octets :initial-value 0))

(defun loopback-host-p (host)
  "Whether HOST names this machine's loopback: no host at all, localhost or a
name under it, 127.0.0.0/8, or ::1."
  (let ((host (string-downcase (string-trim "[]" (or host "")))))
    (or (zerop (length host))
        (string= host "localhost")
        (uiop:string-suffix-p host ".localhost")
        (member host '("::1" "0:0:0:0:0:0:0:1") :test #'string=)
        (eql 127 (first (ipv4-octets host))))))

(defun no-proxy-entry-covers-p (entry host port)
  "Whether ENTRY, one item of a NO_PROXY list, covers HOST (lower case, no
brackets) at PORT: `*'; an IPv4 literal or CIDR; a bracketed or bare IPv6
literal; or a name, which covers itself and every name under it, a leading
dot or `*.' allowed. A `:PORT' after an IPv4 or a name, or after a
bracketed IPv6 literal, limits the entry to that port."
  (let* ((entry (string-downcase entry))
         (colons (count #\: entry))
         (bracket-end (and (plusp (length entry)) (char= #\[ (char entry 0)) (position #\] entry)))
         (split (cond (bracket-end (and (< (1+ bracket-end) (length entry))
                                        (char= #\: (char entry (1+ bracket-end)))
                                        (1+ bracket-end)))
                      ((= colons 1) (position #\: entry))))
         (name (string-trim "[]" (if split (subseq entry 0 split) entry)))
         (only-port (and split (parse-integer entry :start (1+ split) :junk-allowed t))))
    (when (or (null only-port) (eql only-port port))
      (let ((slash (position #\/ name)))
        (cond ((string= name "*") t)
              (slash
               (let ((network (ipv4-octets (subseq name 0 slash)))
                     (bits (parse-integer name :start (1+ slash) :junk-allowed t))
                     (address (ipv4-octets host)))
                 (when (and network address bits (<= 0 bits 32))
                   (let ((shift (- 32 bits)))
                     (= (ash (ipv4-integer network) (- shift))
                        (ash (ipv4-integer address) (- shift)))))))
              ((or (ipv4-octets name) (find #\: name)) (string= name host))
              (t
               (let ((name (string-left-trim "." (if (uiop:string-prefix-p "*." name)
                                                    (subseq name 2)
                                                    name))))
                 (and (plusp (length name))
                      (or (string= name host)
                          (uiop:string-suffix-p host (concatenate 'string "." name)))))))))))

(defun proxy-for (url &optional explicit)
  "The proxy a dial to URL goes through: EXPLICIT when given; else none for
a loopback host, or for a host the environment's NO_PROXY (no_proxy) list
covers; else HTTPS_PROXY (https_proxy) for https and wss, HTTP_PROXY
(http_proxy) for http and ws, then ALL_PROXY (all_proxy); NIL when none is
set. The environment is read at every call."
  (or explicit
      (let* ((uri (ignore-errors (quri:uri url)))
             (scheme (string-downcase (or (and uri (quri:uri-scheme uri)) "")))
             (host (string-downcase (string-trim "[]" (or (and uri (quri:uri-host uri)) ""))))
             (port (and uri (quri:uri-port uri)))
             (exempt (proxy-environment-value "NO_PROXY" "no_proxy")))
        (unless (or (loopback-host-p host)
                    (and exempt
                         (some (lambda (entry)
                                 (let ((entry (string-trim '(#\Space #\Tab) entry)))
                                   (and (plusp (length entry))
                                        (no-proxy-entry-covers-p entry host port))))
                               (uiop:split-string exempt :separator ","))))
          (if (member scheme '("https" "wss") :test #'string=)
              (proxy-environment-value "HTTPS_PROXY" "https_proxy" "ALL_PROXY" "all_proxy")
              (proxy-environment-value "HTTP_PROXY" "http_proxy" "ALL_PROXY" "all_proxy"))))))

(defun forget-build-proxy ()
  "Drop the proxy dexador read from the build machine's environment: every
dial in this image asks PROXY-FOR instead."
  (setf dex:*default-proxy* nil))

(forget-build-proxy)
(pushnew 'forget-build-proxy sb-ext:*init-hooks*)

;;; --- headers on a bodyless request --------------------------------------------
;;; dexador's usocket backend handles a NIL CONTENT by writing only
;;; `Content-Length: 0' and skips :CONTENT-TYPE in both its body dispatch and
;;; its custom-headers loop, so a caller's Content-Type is dropped whenever
;;; CONTENT is NIL and every GET or HEAD goes out carrying `Content-Length: 0'.
;;; APIs that read Content-Length as a payload marker reject that with 415.
;;; Passing `("Content-Length" . nil)' to dexador does not suppress it either:
;;; usocket treats a nil length as chunked and writes `Transfer-Encoding:
;;; chunked'. Windows' dexador speaks WinHTTP, which already keeps Content-Type
;;; and omits Content-Length on GET and HEAD, so this advice is usocket-only.

(defvar *empty-body-header-fix* nil
  "State for an enclosing DEXADOR.BACKEND.USOCKET:REQUEST while its
headers-data buffer is built: NIL outside, or a plist tracking the one-shot
transition from WRITE-FIRST-LINE to the next FINISH-OUTPUT-BUFFER.")

(defun header-value-octets (value)
  "VALUE as octets, matching dexador's WRITE-HEADER-VALUE."
  (if (typep value '(array (unsigned-byte 8) (*)))
      (coerce value '(simple-array (unsigned-byte 8) (*)))
      (sb-ext:string-to-octets (princ-to-string value) :external-format :latin-1)))

(defun split-header-lines (octets)
  "Split CRLF-terminated HTTP header block OCTETS into line octet vectors."
  (loop with len = (length octets)
        with start = 0
        for pos = (loop for i from start below (1- len)
                        when (and (= (aref octets i) 13)
                                  (= (aref octets (1+ i)) 10))
                          return i)
        while pos
        collect (subseq octets start pos)
        do (setf start (+ pos 2))))

(defun header-line-matches-p (line target &key prefix)
  "True when header line octet vector LINE equals (or, with PREFIX, starts
with) ASCII string TARGET, case-insensitively."
  (and (if prefix (>= (length line) (length target)) (= (length line) (length target)))
       (loop for i below (length target)
             always (char-equal (code-char (aref line i)) (char target i)))))

(defun fix-empty-body-headers (octets content-type omit-content-length)
  "Adjust dexador's serialized header block OCTETS: drop the default
`Content-Length: 0' line when OMIT-CONTENT-LENGTH is true, and append
`Content-Type: <CONTENT-TYPE>' when CONTENT-TYPE is non-nil and absent."
  (let* ((lines (split-header-lines octets))
         (kept (if omit-content-length
                   (remove-if (lambda (line) (header-line-matches-p line "content-length: 0")) lines)
                   lines))
         (has-ct (some (lambda (line) (header-line-matches-p line "content-type:" :prefix t)) kept))
         (final (if (and content-type (not has-ct))
                    (append kept
                            (list (concatenate '(simple-array (unsigned-byte 8) (*))
                                               (sb-ext:string-to-octets "Content-Type: " :external-format :latin-1)
                                               (header-value-octets content-type))))
                    kept))
         (total (loop for line in final sum (+ (length line) 2)))
         (out (make-array total :element-type '(unsigned-byte 8))))
    (loop with offset = 0
          for line in final
          do (replace out line :start1 offset)
             (incf offset (length line))
             (setf (aref out offset) 13
                   (aref out (1+ offset)) 10)
             (incf offset 2))
    out))

(defun empty-body-header-request (next uri &rest args
                                  &key (method :get) content headers &allow-other-keys)
  "DEXADOR.BACKEND.USOCKET:REQUEST's advice: arm header adjustment when
CONTENT is NIL and either HEADERS names a Content-Type or METHOD is GET/HEAD
without an explicit Content-Length."
  (if (and (null content) (listp headers))
      (let* ((raw-ct (cdr (assoc :content-type headers :test #'string-equal)))
             (ct (and raw-ct (or (not (stringp raw-ct)) (plusp (length raw-ct))) raw-ct))
             (cl (assoc :content-length headers :test #'string-equal))
             (te (assoc :transfer-encoding headers :test #'string-equal))
             (chunked (or (and te (equalp (cdr te) "chunked"))
                          (and cl (null (cdr cl)))))
             (omit-cl (and (member method '(:get :head) :test #'string-equal)
                           (null cl)
                           (not chunked))))
        (if (or ct omit-cl)
            (let ((*empty-body-header-fix*
                    (list :phase :before-first-line
                          :first-line-buffer nil
                          :content-type ct
                          :omit-content-length omit-cl)))
              (apply next uri args))
            (apply next uri args)))
      (apply next uri args)))

(defun track-first-line-buffer (next method uri version &optional (buffer nil buffer-p))
  "DEXADOR.UTIL:WRITE-FIRST-LINE's advice: record the first-line buffer so
only the headers-data buffer immediately after it is adjusted."
  (let ((state *empty-body-header-fix*))
    (when (and state (eq (getf state :phase) :before-first-line))
      (setf (getf state :phase) :first-line
            (getf state :first-line-buffer) (if buffer-p buffer dexador.util::*header-buffer*))))
  (if buffer-p
      (funcall next method uri version buffer)
      (funcall next method uri version)))

(defun adjust-finished-header-buffer (next buffer)
  "FAST-IO:FINISH-OUTPUT-BUFFER's advice: adjust the armed request's
headers-data buffer once and disarm before cookies or response reads."
  (let ((result (funcall next buffer))
        (state *empty-body-header-fix*))
    (when state
      (case (getf state :phase)
        (:first-line
         (when (eq buffer (getf state :first-line-buffer))
           (setf (getf state :phase) :headers
                 (getf state :first-line-buffer) nil)))
        (:headers
         (setf (getf state :phase) nil)
         (when (typep result '(simple-array (unsigned-byte 8) (*)))
           (setf result (fix-empty-body-headers result
                                                (getf state :content-type)
                                                (getf state :omit-content-length)))))))
    result))

(when-let (backend (find-package "DEXADOR.BACKEND.USOCKET"))
  (encapsulate-afresh (find-symbol "REQUEST" backend) 'empty-body-headers #'empty-body-header-request)
  (encapsulate-afresh 'dexador.util:write-first-line 'empty-body-headers #'track-first-line-buffer)
  (encapsulate-afresh 'fast-io:finish-output-buffer 'empty-body-headers #'adjust-finished-header-buffer))

(defun http (method url &key headers content (timeout 30) (connect-timeout (min 10 timeout))
                              max-bytes binary stream pool proxy (max-redirects 5) &aux clipped)
  "One HTTP exchange that answers every status as a value. => (values BODY
STATUS HEADERS TRUNCATED-P). TIMEOUT seconds bound the whole exchange on a
wall clock -- the connect, the TLS handshake, the headers and, unless
STREAM, the body; past them it signals HTTP-TIMEOUT. A failure below HTTP is
its class in the transport vocabulary on every platform, WinHTTP's included
(WITH-WINHTTP-FAILURES-NAMED)."
  ;; METHOD a keyword, HEADERS an alist, CONTENT what dexador sends (a string,
  ;; octets, a multipart alist). BODY is dexador's -- text, or octets with
  ;; BINARY -- or with STREAM the open response stream the caller reads and
  ;; closes. With MAX-BYTES (an integer, or a function of the response headers
  ;; answering one) the body is streamed under that cap and a TIMEOUT-second
  ;; wall clock: BODY is an octet vector, TRUNCATED-P true when the wire had
  ;; more. A failed status's streamed BODY is its text, the first 2 KiB of it.
  ;; MAX-REDIRECTS defaults to five; zero requires the original endpoint's answer.
  ;; POOL keeps the connection (localhost control and platform REST reuse
  ;; theirs), PROXY names one. Without POOL the exchange asks the peer to
  ;; close: dexador hands a kept-alive connection back to its caller to close
  ;; or pool, and before a refused status it hands it to nobody, so one kept
  ;; alive here would sit in CLOSE-WAIT, a descriptor per exchange, until the
  ;; process can open no file at all. The wall clock is SBCL's deadline, which
  ;; every fd wait feels: dexador's :read-timeout is SO_RCVTIMEO, which a TLS
  ;; stream on SBCL never feels, so without it a peer that stalls mid-handshake
  ;; or mid-headers held a hub read for minutes.
  ;; Under a deadline the exchange is given what is left of it (WAIT-SECONDS),
  ;; and running out of that spends it (STEP-RAN-OUT).
  (multiple-value-setq (timeout clipped) (wait-seconds timeout))
  (setf connect-timeout (min connect-timeout timeout))
  (handler-bind ((sb-sys:deadline-timeout
                   (lambda (condition)
                     (unless (typep condition 'http-timeout)
                       (step-ran-out clipped)
                       (error 'http-timeout :host (or (ignore-errors (quri:uri-host (quri:uri url))) url)
                                            :limit timeout)))))
    (sb-sys:with-deadline (:seconds timeout)
      (handler-case
          (bind (((body status response-headers _ socket)
                  (with-winhttp-failures-named (url :timeout timeout)
                    (dex:request url :method method :headers headers :content content
                                     :connect-timeout connect-timeout :read-timeout timeout
                                     :max-redirects max-redirects :use-connection-pool pool :keep-alive (and pool t)
                                     :proxy (proxy-for url proxy)
                                     :want-stream (or stream (and max-bytes t))
                                     :force-binary (or binary (and max-bytes t))))))
            (if max-bytes
                (with-cleanup ((when (streamp body) (ignore-errors (close body :abort t)))
                               (when (streamp socket) (ignore-errors (close socket :abort t))))
                  (multiple-value-bind (octets truncated)
                      (read-capped body
                                   (if (functionp max-bytes)
                                       (funcall max-bytes response-headers)
                                       max-bytes)
                                   (deadline-after timeout))
                    (values octets status response-headers truncated)))
                (values body status response-headers nil)))
        (dex:http-request-failed (condition)
          (let ((body (dex:response-body condition)))
            (with-cleanup ((when (streamp body) (ignore-errors (close body :abort t))))
              (values (if (streamp body) (body-text body 2048) body) (dex:response-status condition)
                      (dex:response-headers condition) nil))))))))

;;; --- server-sent events -------------------------------------------------------

(defun read-events (stream on-event &key limit idle)
  "Read the server-sent events on STREAM -- characters, or octets read as
UTF-8 one at a time -- calling ON-EVENT with each event's `data:' lines
joined by newlines, until it answers true or the stream ends; other fields
and comments are skipped, past LIMIT characters the read signals, and so
does IDLE seconds without a line -- a comment is a line, so a server's ping
keeps the stream alive."
  (let ((stream (if (ignore-errors (subtypep (stream-element-type stream) 'integer))
                    (flexi-streams:make-flexi-stream stream :external-format :utf-8)
                    stream))
        (data '())
        (count 0))
    (flet ((dispatch ()
             (and data (funcall on-event (format nil "~{~a~^~%~}" (reverse (shiftf data '()))))))
           (next-line ()
             ;; A deadline, not dexador's :read-timeout: that is SO_RCVTIMEO,
             ;; which a TLS stream on SBCL never feels -- cl+ssl sets the fd
             ;; non-blocking and parks in WAIT-UNTIL-FD-USABLE, which only a
             ;; deadline bounds. Without this, a half-open connection would hold
             ;; the read open indefinitely. The read alone is under it: ON-EVENT
             ;; may run for as long as it needs.
             (if idle
                 (handler-case (sb-sys:with-deadline (:seconds idle) (read-line stream nil nil))
                   (sb-sys:deadline-timeout ()
                     (error "event stream silent for ~a seconds" idle)))
                 (read-line stream nil nil))))
      (loop for line = (next-line)
            while line
            do (when (and limit (> (incf count (1+ (length line))) limit))
                 (error "event stream over ~:d characters" limit))
               (let ((line (string-right-trim '(#\Return) line)))
                 (cond ((zerop (length line)) (when (dispatch) (return)))
                       ((uiop:string-prefix-p "data:" line)
                        (push (string-left-trim " " (subseq line 5)) data))))
            finally (dispatch)))))

;;; --- a client socket ended from another thread ----------------------------------
;;; A websocket-driver client reads on a thread of its own, and anything that
;;; drops a socket -- a stop, a supervisor that heard nothing, a replaced
;;; line, a shell on its way out -- runs somewhere else. Every client needs
;;; the one safe way to do that: the channels' platform sockets, the link
;;; cell's line to its relay, and a shell's own link to its gateway.

(defun sever-websocket (ws &key (grace-seconds 3))
  "Disconnect WS from ANY thread without touching its stream state."
  ;;
  ;; WSD:CLOSE-CONNECTION is reader-thread-only: called from anywhere else it
  ;; CLOSEs the transport stream under the parked reader — on a TLS client that
  ;; is SSL_free racing SSL_read (a libssl memory fault that
  ;; would corrupt malloc/OpenSSL locks and wedge process exit) — and then
  ;; DESTROY-THREADs the reader. On a plain socket that reader is left waiting
  ;; on an fd that is no longer one: poll(2) answers "invalid" at once, SBCL
  ;; takes that for "not ready" and asks again, and the reader spins there,
  ;; inside libc, where no interruption may unwind it -- so the destroy waits
  ;; out its whole bound (two seconds on every quit of a shell), on a number
  ;; the next open may hand to something else. This sever instead shutdown(2)s
  ;; the socket fd: the parked read wakes with EOF while every stream/SSL
  ;; structure stays valid, and the reader runs wsd's own close path on
  ;; itself, tearing the stream down exactly once on the thread that uses it.
  ;; We wait up to GRACE-SECONDS for that self-close.
  ;;
  ;; With no live reader (never connected, reader already self-closed, or
  ;; called ON the reader) no concurrent stream user exists, so the plain
  ;; WSD:CLOSE-CONNECTION is safe. For a client whose handshake failed it
  ;; only marks it closed: the failed handshake closed its own socket
  ;; (WSD:START-CONNECTION's :AROUND).
  (when ws
    (let ((reader (ignore-errors
                    (websocket-driver.ws.client::read-thread ws))))
      (cond
        ((eq (wsd:ready-state ws) :closed))
        ((or (null reader)
             (not (bt2:thread-alive-p reader))
             (eq reader (bt2:current-thread)))
         (ignore-errors (wsd:close-connection ws)))
        (t
         ;; The raw socket fd under the transport stream, TLS or plain.
         (let* ((stream (ignore-errors (wsd:socket ws)))
                (raw (if (typep stream 'cl+ssl::ssl-stream)
                         (cl+ssl::ssl-stream-socket stream)
                         stream))
                (fd (and (streamp raw) (cl+ssl:stream-fd raw))))
           (when (integerp fd)
             (sb-alien:alien-funcall
              (sb-alien:extern-alien
               "shutdown" (function sb-alien:int sb-alien:int sb-alien:int))
              fd 2)))
         ;; Asked every millisecond: the reader closes within one of the
         ;; shutdown, and a shell's quit is what waits here.
         (wait-until (lambda () (eq (wsd:ready-state ws) :closed))
                     (deadline-after grace-seconds) 0.001)
         (unless (eq (wsd:ready-state ws) :closed)
           (warn "ws sever: reader did not close within ~as; abandoning"
                 grace-seconds))))))
  t)

;;; --- a wss handshake keeps cl+ssl's check flag to itself -----------------------
;;; websocket-driver's client sets cl+ssl's process-wide check flag,
;;; (SETF CL+SSL:SSL-CHECK-VERIFY-P), before every wss handshake, though its
;;; own stream names its :VERIFY. The flag outlived the connection and is
;;; every later TLS stream's default: one that names no :VERIFY then checked
;;; its peer against cl+ssl's global context, which on Windows trusts no
;;; root. After one nodecode.ai round on its WebSocket (provider-websocket.lisp),
;;; or a channel's or the link line's socket, the release feed's own socket
;;; was refused `tls certificate rejected' at every reconnect until a restart.

;;; --- a handshake nobody answers ends ----------------------------------------------
;;; websocket-driver reads the upgrade's answer with no bound of its own. A
;;; process that holds its listening socket and answers nothing -- frozen,
;;; stopped, wedged in its runtime -- still has the kernel complete every TCP
;;; connect into its backlog, so the dial succeeded and the read waited for
;;; ever: a shell sat on `setting up...' with no word of why, and the
;;; reconnect ladder that would have said it never ran (2026-12-02, a gateway
;;; frozen on macOS). Every client handshake -- a shell's, `nodecode rpc',
;;; ACP, a provider's line -- now ends in an error its caller already
;;; handles.

(defparameter *websocket-handshake-seconds* 10
  "How long a WebSocket client's handshake -- the dial, TLS, the upgrade's
answer -- may take before it is given up as unanswered.")

(define-condition websocket-handshake-timeout (error)
  ((seconds :initarg :seconds :reader websocket-handshake-timeout-seconds))
  (:report (lambda (condition stream)
             (format stream "the WebSocket handshake had no answer in ~as"
                     (websocket-handshake-timeout-seconds condition)))))

#+win32
(defun call-interrupted-past (seconds thunk on-time)
  "THUNK, with this thread interrupted to call ON-TIME when THUNK still runs
SECONDS on."
  ;; On Windows neither a deadline nor shutdown(2) nor SO_RCVTIMEO wakes a
  ;; read parked on a socket; an interruption does (probed 2026-12-02 on the
  ;; winbox guest). An interruption that lands after THUNK returned finds
  ;; DONE and does nothing.
  (let* ((thread sb-thread:*current-thread*)
         (finished (bt2:make-semaphore :name "websocket handshake finished"))
         (done nil)
         (watcher (bt2:make-thread
                   (lambda ()
                     (unless (or (bt2:wait-on-semaphore finished :timeout seconds) done)
                       (ignore-errors
                        (sb-thread:interrupt-thread
                         thread (lambda () (unless done (funcall on-time)))))))
                   :name "websocket handshake bound")))
    (unwind-protect (funcall thunk)
      (setf done t)
      (bt2:signal-semaphore finished)
      (bt2:join-thread watcher))))

(defun call-with-handshake-bound (client thunk)
  "THUNK, CLIENT's handshake, bounded by *WEBSOCKET-HANDSHAKE-SECONDS*: past it
the socket the handshake opened is closed and WEBSOCKET-HANDSHAKE-TIMEOUT, an
ERROR, is signaled. A deadline of an enclosing form that falls first is that
form's, and passes through."
  ;; A deadline ends the dial, TLS and a parked read where SBCL's fd waits
  ;; feel it; on Windows a parked read does not, and an interruption ends it.
  ;; The read thread the handshake starts runs under neither: it begins after.
  (let* ((seconds *websocket-handshake-seconds*)
         (outer sb-impl::*deadline*)
         (ends (+ (get-internal-real-time)
                  (round (* seconds internal-time-units-per-second)))))
    (flet ((give-up ()
             (ignore-errors (close (wsd:socket client) :abort t))
             (error 'websocket-handshake-timeout :seconds seconds)))
      (sb-sys:with-deadline (:seconds seconds)
        ;; When our deadline won over any enclosing one, SBCL bound a fresh
        ;; *DEADLINE* struct. Trust that identity rather than the clock: a
        ;; futex wait (%CONDITION-WAIT in DIAL) can wake and signal
        ;; DEADLINE-TIMEOUT a microsecond before GET-INTERNAL-REAL-TIME reaches
        ;; ENDS. When an enclosing deadline fell first (*DEADLINE* is still
        ;; OUTER), let it pass through until ENDS (covering a caller that
        ;; defers a shorter outer deadline, like CALL-WITH-WATCHED-DEADLINE).
        (let ((ours (not (eq sb-impl::*deadline* outer))))
          (handler-bind ((sb-sys:deadline-timeout
                           (lambda (condition)
                             (declare (ignore condition))
                             (when (or ours (>= (get-internal-real-time) ends))
                               (give-up)))))
            #-win32 (funcall thunk)
            #+win32 (call-interrupted-past seconds thunk #'give-up)))))))

(defmethod wsd:start-connection :around ((client websocket-driver.ws.client:client)
                                         &key &allow-other-keys)
  "The handshake with cl+ssl's check flag bound for it alone -- what
websocket-driver sets there ends with the handshake -- bounded in
time (CALL-WITH-HANDSHAKE-BOUND), and its socket closed when it fails."
  (let ((cl+ssl::*ssl-check-verify-p* cl+ssl::*ssl-check-verify-p*)
        (ended nil))
    (unwind-protect
         (multiple-value-prog1 (call-with-handshake-bound client #'call-next-method)
           (setf ended t))
      (unless (or ended (not (eq (wsd:ready-state client) :connecting)))
        (ignore-errors (close (wsd:socket client) :abort t))))))

;;; --- a handshake that fails closes its socket ------------------------------------
;;; A client whose handshake signals after its connect -- an answer that is
;;; no upgrade (`Unexpected response code: 200'), a TLS failure, a reset --
;;; is still :CONNECTING, and websocket-driver's CLOSE-CONNECTION, for a
;;; client in that state, only marks it closed: the method that closes the
;;; socket never runs, and no collection closes it either. Each such client
;;; kept its connection ESTABLISHED, then CLOSE_WAIT once the peer gave up,
;;; a descriptor until exit -- a gateway that reconnects to its channels for
;;; days held one per refused upgrade. The handshake's own thread closes what
;;; it opened as the error leaves it (the :AROUND above); a TLS handshake that
;;; fails had not yet stored its socket on the client, so cl+ssl's closes the
;;; socket it was handed, as dexador's does (CLOSE-UNLESS-SECURED).

(encapsulate-afresh 'cl+ssl:make-ssl-client-stream 'close-unless-secured #'close-unless-secured)
