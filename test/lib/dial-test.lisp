;;;; dial-test.lisp --- reaching a peer by name: the order, the race, the
;;;; fallback, the stagger, the deadline, the advice on usocket's connect,
;;;; and a refusal under its timeout.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; The race is exercised against a connect function the test writes -- an
;;;; address answers at once, fails at once, or answers late -- so every
;;;; branch is deterministic and no network is touched; the advice itself is
;;;; proved on loopback, where "localhost" carries both families on any
;;;; host whose /etc/hosts names ::1.

(in-package #:nodecode.test)

(defclass dial-test-socket (usocket:usocket)
  ((label :initarg :label :reader dial-test-socket-label)
   (closed :initform nil :accessor dial-test-socket-closed)))

(defmethod usocket:socket-close ((socket dial-test-socket))
  (setf (dial-test-socket-closed socket) t))

(defparameter *dial-six* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 1))
(defparameter *dial-four* (make-array 4 :element-type '(unsigned-byte 8) :initial-element 10))

(defun dial-socket (label)
  "A fake socket named LABEL, for a connect to answer with."
  (make-instance 'dial-test-socket :label label))

(defmacro dial-race (six four)
  "NLK:DIAL over *DIAL-SIX* and *DIAL-FOUR*, the connect to each answering what
its form does -- at once, late, or by signalling."
  `(nlk:dial (lambda (address) (if (equalp address *dial-six*) ,six ,four))
             (list *dial-six* *dial-four*)))

(defmacro with-dialled-listener ((socket listen-host dial-host) &body body)
  "BODY with SOCKET dialled by name to DIAL-HOST at the port a fresh listener on
LISTEN-HOST took, both closed on the way out."
  `(let ((listener (usocket:socket-listen ,listen-host 0 :reuse-address t)))
     (nlk:with-cleanup ((usocket:socket-close listener))
       (let ((,socket (usocket:socket-connect ,dial-host (usocket:get-local-port listener))))
         (nlk:with-cleanup ((usocket:socket-close ,socket))
           ,@body)))))

(deftest dial-order-puts-ipv6-first-and-interleaves ()
  (let ((four-b (make-array 4 :element-type '(unsigned-byte 8) :initial-element 20))
        (six-b (make-array 16 :element-type '(unsigned-byte 8) :initial-element 2)))
    (is (equalp (list *dial-six* *dial-four* six-b four-b)
                (nlk:dial-order (list *dial-four* four-b *dial-six* six-b))))
    (is (equalp (list *dial-four* four-b) (nlk:dial-order (list *dial-four* four-b))))
    (is (null (nlk:dial-order '())))))

(deftest dial-answers-the-first-address-when-it-connects-at-once
    (let ((nlk:*dial-stagger-seconds* 0.1) (tried-four nil)))
  (let ((socket (dial-race (dial-socket "six") (progn (setf tried-four t) (dial-socket "four")))))
    (is (equal "six" (dial-test-socket-label socket)))
    (sleep 0.3)
    (is (not tried-four) "the second address is never tried once the first answers")))

(deftest dial-falls-back-at-once-when-the-first-address-fails
    (let ((nlk:*dial-stagger-seconds* 0.5) (start (get-internal-real-time))))
  (let ((socket (dial-race (error 'usocket:host-unreachable-error) (dial-socket "four"))))
    (is (equal "four" (dial-test-socket-label socket)))
    (is (< (nlk:elapsed-ms start) 400) "a failure starts the next address before the stagger")))

(deftest dial-starts-the-next-address-after-the-stagger-and-closes-the-late-one
    (let ((nlk:*dial-stagger-seconds* 0.1) (start (get-internal-real-time)) (late nil)))
  (let ((socket (dial-race (progn (sleep 0.5) (setf late (dial-socket "six")))
                           (dial-socket "four"))))
    (is (equal "four" (dial-test-socket-label socket)))
    (let ((elapsed (nlk:elapsed-ms start)))
      (is (and (<= 80 elapsed) (< elapsed 450)) (format nil "won at the stagger, not before or at the late answer: ~d ms" elapsed)))
    (sleep 0.6)
    (is-present (late "the late attempt still completed")
      (is (dial-test-socket-closed late) "the late socket is closed, not leaked"))))

(deftest dial-signals-the-last-addresss-failure-when-every-attempt-fails
    (let ((nlk:*dial-stagger-seconds* 0.1)))
  (is (signals-error usocket:connection-refused-error
        (dial-race (error 'usocket:host-unreachable-error)
                   (error 'usocket:connection-refused-error)))))

(deftest dial-honours-the-callers-deadline-and-closes-what-lands-after
    (let ((nlk:*dial-stagger-seconds* 0.1) (start (get-internal-real-time)) (landed nil)))
  (is (signals-error sb-sys:deadline-timeout
        (sb-sys:with-deadline (:seconds 0.15)
          (dial-race (progn (sleep 0.5) (setf landed (dial-socket "six")))
                     (progn (sleep 0.5) (dial-socket "four"))))))
  (is (< (nlk:elapsed-ms start) 400) "the deadline cut the wait")
  (sleep 0.7)
  (is-present (landed "the abandoned attempt still completed")
    (is (dial-test-socket-closed landed) "a socket landing after the caller left is closed")))

(deftest dial-advice-passes-a-literal-address-straight-through ()
  (with-dialled-listener (socket "127.0.0.1" "127.0.0.1")
    (is-shape socket (usocket:usocket-p is) (usocket:get-peer-address equalp #(127 0 0 1)))))

(deftest dial-advice-races-a-dual-stack-name-ipv6-first-and-falls-back ()
  ;; Only where "localhost" carries both families; a single-stack host has
  ;; nothing to race and the advice passes the name through.
  (let ((addresses (usocket:get-hosts-by-name "localhost")))
    (cond ((and (find 16 addresses :key #'length) (find 4 addresses :key #'length))
           (with-dialled-listener (socket "::1" "localhost")
             (is (= 16 (length (usocket:get-peer-address socket))) "a listener on ::1 alone is reached: IPv6 is tried, not skipped"))
           (with-dialled-listener (socket "127.0.0.1" "localhost")
             (is (= 4 (length (usocket:get-peer-address socket))) "a listener on 127.0.0.1 alone is reached: IPv6 refused, IPv4 taken")))
          (t (is (= 1 (length (remove-duplicates addresses :test #'equalp))) "single-stack localhost: nothing to race")))))

(defun closed-loopback-port (&aux (listener (usocket:socket-listen "127.0.0.1" 0 :reuse-address t)))
  "A loopback port a listener just held and gave back: nothing listens there."
  (prog1 (usocket:get-local-port listener)
    (usocket:socket-close listener)))

(deftest dial-a-port-nothing-listens-on-is-refused-at-once-under-a-timeout
    (let ((port (closed-loopback-port)) (start (get-internal-real-time))))
  ;; Every client here dials with a timeout, and usocket's timed connect
  ;; polls getpeername, which answers a refused connect `not connected' --
  ;; the answer of one still in flight -- until the timeout.
  (is (signals-error usocket:connection-refused-error
        (usocket:socket-connect "127.0.0.1" port :timeout 10)))
  (is (< (nlk:elapsed-ms start) 2000) "the refusal ends the dial, not the 10 s timeout")
  (let ((socket (make-instance 'sb-bsd-sockets:inet-socket :type :stream :protocol :tcp)))
    (nlk:with-cleanup ((sb-bsd-sockets:socket-close socket))
      (is (signals-error sb-bsd-sockets:not-connected-error
            (sb-bsd-sockets:socket-peername socket)) "a socket that never dialed is still just not connected"))))

(deftest dial-a-failed-tls-handshake-closes-its-socket ()
  ;; A peer that answers a TLS hello in plain text fails dexador's handshake;
  ;; the socket dexador connected must close with it, which the peer reads as
  ;; the end of the stream, or a reset when the reply sat unread. A socket left
  ;; open holds the read to its deadline.
  (let ((listener (usocket:socket-listen "127.0.0.1" 0 :reuse-address t :element-type '(unsigned-byte 8))))
    (nlk:with-cleanup ((usocket:socket-close listener))
      (let* ((url (format nil "https://127.0.0.1:~d/" (usocket:get-local-port listener)))
             (client (bt2:make-thread (lambda () (handler-case (progn (dex:get url :connect-timeout 5 :read-timeout 5 :use-connection-pool nil :keep-alive nil) :answered) (error () :failed)))
                                      :name "tls to a plain peer"))
             (peer (usocket:socket-accept listener :element-type '(unsigned-byte 8))))
        (nlk:with-cleanup ((usocket:socket-close peer))
          (let ((stream (usocket:socket-stream peer)))
            (write-sequence (sb-ext:string-to-octets (format nil "HTTP/1.1 400 Bad Request~C~C~C~C" #\Return #\Newline #\Return #\Newline)) stream)
            (finish-output stream)
            (is (eq :failed (bt2:join-thread client)) "the handshake fails")
            (is (eq :closed (handler-case (sb-sys:with-deadline (:seconds 5) (loop while (read-byte stream nil nil)) :closed) (sb-sys:deadline-timeout () :still-open) (stream-error () :closed))) "the client's socket closed (or reset) with its handshake")))))))

(deftest dial-http-without-a-pool-leaves-no-connection-open ()
  ;; A peer that answers keep-alive and then waits: NLK:HTTP without POOL must
  ;; end the connection once the answer is in, for a 200 and for a refused
  ;; status alike, which the peer reads as the end of the stream. A connection
  ;; left open is a descriptor held until the peer gives up, and then one in
  ;; CLOSE-WAIT for as long as the process lives.
  (dolist (status '(200 404))
    (let ((listener (usocket:socket-listen "127.0.0.1" 0 :reuse-address t :element-type '(unsigned-byte 8))))
      (nlk:with-cleanup ((usocket:socket-close listener))
        (let* ((url (format nil "http://127.0.0.1:~d/" (usocket:get-local-port listener)))
               (client (bt2:make-thread (lambda () (handler-case (nth-value 1 (nlk:http :get url :timeout 5)) (error () :failed)))
                                        :name "http without a pool"))
               (peer (usocket:socket-accept listener :element-type '(unsigned-byte 8))))
          (nlk:with-cleanup ((usocket:socket-close peer))
            (let ((stream (usocket:socket-stream peer)))
              (loop with tail = '() for byte = (read-byte stream nil nil)
                    while byte
                    do (setf tail (last (append tail (list byte)) 4))
                    until (equal tail '(13 10 13 10)))
              (write-sequence (sb-ext:string-to-octets (format nil "HTTP/1.1 ~d X~C~CContent-Length: 2~C~C~C~Cok" status #\Return #\Newline #\Return #\Newline #\Return #\Newline) :external-format :latin-1) stream)
              (finish-output stream)
              (is (eql status (bt2:join-thread client)) (format nil "the ~d answer comes back as a value" status))
              (is (eq :closed (handler-case (sb-sys:with-deadline (:seconds 3) (loop while (read-byte stream nil nil)) :closed) (sb-sys:deadline-timeout () :still-open) (stream-error () :closed))) (format nil "after a ~d the client's connection is closed, not kept" status)))))))))

(deftest dial-http-is-cut-at-its-timeout-however-slowly-its-peer-answers ()
  ;; A peer that trickles its headers a line at a time never lets one read
  ;; wait long, so a per-read timeout -- all dexador has, and over TLS not
  ;; even that -- never fires. TIMEOUT is the whole exchange's wall clock,
  ;; capped body or not, and what it signals any handler of a deadline or of
  ;; an error takes.
  (dolist (cap '(nil 1000))
    (let ((listener (usocket:socket-listen "127.0.0.1" 0 :reuse-address t :element-type '(unsigned-byte 8))))
      (nlk:with-cleanup ((usocket:socket-close listener))
        (let* ((url (format nil "http://127.0.0.1:~d/" (usocket:get-local-port listener)))
               (start (get-internal-real-time))
               (client (bt2:make-thread (lambda ()
                                          (handler-case (progn (nlk:http :get url :timeout 1 :max-bytes cap) :answered)
                                            (error (condition) condition)))
                                        :name "http to a trickling peer"))
               (peer (usocket:socket-accept listener :element-type '(unsigned-byte 8))))
          (nlk:with-cleanup ((usocket:socket-close peer))
            (let ((stream (usocket:socket-stream peer)))
              (ignore-errors
               (write-sequence (sb-ext:string-to-octets (format nil "HTTP/1.1 200 OK~C~C" #\Return #\Newline)) stream)
               (loop repeat 20 while (bt2:thread-alive-p client)
                     do (finish-output stream)
                        (sleep 0.25)
                        (write-sequence (sb-ext:string-to-octets (format nil "X-Slow: a~C~C" #\Return #\Newline)) stream)))
              (let ((outcome (bt2:join-thread client)))
                (is (typep outcome 'nlk::http-timeout) (format nil "cap ~a: ~a" cap outcome))
                (is (typep outcome 'sb-sys:deadline-timeout) "a deadline's handler takes it too")
                (is (< (nlk:elapsed-ms start) 3000) "cut at its one second, not the peer's five")))))))))

#+win32
(deftest dial-a-default-context-on-windows-trusts-the-systems-roots ()
  ;; OpenSSL's default location on Windows is empty: the roots come from the
  ;; system store, or a socket of the image's own verifies against nothing.
  (cl+ssl:ensure-initialized)
  (with-saved-globals ((nlk::*client-contexts* '()))
    (let* ((context (cl+ssl:make-context :verify-mode cl+ssl:+ssl-verify-peer+ :verify-location :default))
           (objects (cffi:foreign-funcall "X509_STORE_get0_objects"
                                          :pointer (cffi:foreign-funcall "SSL_CTX_get_cert_store"
                                                                         :pointer context :pointer)
                                          :pointer)))
      (is (> (cffi:foreign-funcall "OPENSSL_sk_num" :pointer objects :int) 10) "the store holds the system's roots")
      (cl+ssl::ssl-ctx-free context))))

(deftest dial-client-contexts-share-one-store-per-verify-mode ()
  ;; Every HTTPS connection dexador opens asks for a context: at the default
  ;; location it is one per verify mode, and a caller's free leaves it whole.
  (cl+ssl:ensure-initialized)
  (with-saved-globals ((nlk::*client-contexts* '()))
    (flet ((ask (mode) (cl+ssl:make-context :verify-mode mode :verify-location :default)))
      (let ((a (ask cl+ssl:+ssl-verify-peer+)) (b (ask cl+ssl:+ssl-verify-peer+))
            (none (ask cl+ssl:+ssl-verify-none+)))
        (is (cffi:pointer-eq a b) "one store for every verifying connection")
        (is (not (cffi:pointer-eq a none)) "another mode, another context")
        (cl+ssl::ssl-ctx-free a)
        (cl+ssl::ssl-ctx-free b)
        (let ((ssl (cl+ssl::ssl-new (ask cl+ssl:+ssl-verify-peer+))))
          (is (not (cffi:null-pointer-p ssl)) "both callers freed theirs and it still serves")
          (cl+ssl::ssl-free ssl))))
    (is-present (bundle (find-if #'probe-file '("/etc/ssl/certs/ca-certificates.crt"
                                                "/etc/pki/tls/certs/ca-bundle.crt"
                                                "/etc/ssl/ca-bundle.pem" "/etc/ssl/cert.pem")))
      "a CA bundle file to name"
      (let ((one (cl+ssl:make-context :verify-location bundle))
            (two (cl+ssl:make-context :verify-location bundle)))
        (is (not (cffi:pointer-eq one two)) "a named location is fresh: its file may change")))))

(defun context-root-count (context)
  "How many certificates and CRLs CONTEXT's store holds."
  (cffi:foreign-funcall "OPENSSL_sk_num"
                        :pointer (cffi:foreign-funcall "X509_STORE_get0_objects"
                                                       :pointer (cffi:foreign-funcall "SSL_CTX_get_cert_store"
                                                                                      :pointer context :pointer)
                                                       :pointer)
                        :int))

(deftest a-shared-context-takes-the-roots-the-release-carries ()
  ;; A Mac release opens an OpenSSL of its own, which has no Homebrew
  ;; cert.pem to read, so it carries Mozilla's roots as lib/cert.pem beside
  ;; the executable (tools/build/openssl/build.sh). Each shared context loads
  ;; them on top of the default location; a release that carries none loads
  ;; nothing more, and a file OpenSSL refuses leaves no error queued for the
  ;; next call on the thread to read as its own.
  ;; The bundle is the suite's own one-certificate CA (test/engine), so the
  ;; test needs no system bundle, which Windows has none of.
  (let ((bundle (asdf:system-relative-pathname :nodecode "test/engine/loopback-ca.pem")))
    (with-temp-trees ((release "release"))
      (is (null (nlk::carried-roots release)) "a release without lib/cert.pem carries no roots")
      (let ((carried (merge-pathnames "lib/cert.pem" release)))
        (ensure-directories-exist carried)
        (uiop:copy-file bundle carried)
        (is (equal (truename carried) (nlk::carried-roots release)) "lib/cert.pem beside the executable"))
      (let ((context (cl+ssl::ssl-ctx-new (cl+ssl::tls-method))))
        (unwind-protect
             (progn
               (is (null (nlk::add-carried-roots context nil)) "no bundle, nothing loaded")
               (is (zerop (context-root-count context)) "an empty store stays empty")
               (is (eq t (nlk::add-carried-roots context (nlk::carried-roots release))) "the carried bundle loads")
               (is (= 1 (context-root-count context)) "its root is in the store")
               (let ((junk (merge-pathnames "junk.pem" release)))
                 (with-open-file (out junk :direction :output :if-exists :supersede)
                   (write-string "no certificate here" out))
                 (is (null (nlk::add-carried-roots context junk)) "a file that is no bundle is refused")
                 (is (zerop (cffi:foreign-funcall "ERR_peek_error" :unsigned-long)) "and leaves no error queued")))
          (cl+ssl::ssl-ctx-free context))))))

(defun parse-raw-request-headers (raw)
  "Split RAW (an HTTP request up to CRLF CRLF) into (values REQUEST-LINE HEADERS),
an alist of (LOWERCASE-NAME . VALUE)."
  (let* ((crlf (format nil "~C~C" #\Return #\Newline))
         (lines (loop with start = 0
                      for at = (search crlf raw :start2 start)
                      while at
                      collect (subseq raw start at)
                      do (setf start (+ at 2))))
         (headers (loop for line in (rest lines)
                        for colon = (position #\: line)
                        when colon
                          collect (cons (string-downcase (subseq line 0 colon))
                                        (string-trim '(#\Space #\Tab) (subseq line (1+ colon)))))))
    (values (first lines) headers)))

(defun read-http-request-head (stream)
  "Read STREAM up to CRLF CRLF and return (values REQUEST-LINE HEADERS)."
  (let ((bytes (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
    (loop for byte = (read-byte stream nil nil)
          while byte
          do (vector-push-extend byte bytes)
          until (and (>= (length bytes) 4)
                     (= (aref bytes (- (length bytes) 4)) 13)
                     (= (aref bytes (- (length bytes) 3)) 10)
                     (= (aref bytes (- (length bytes) 2)) 13)
                     (= (aref bytes (- (length bytes) 1)) 10)))
    (parse-raw-request-headers (sb-ext:octets-to-string bytes :external-format :latin-1))))

(defun capture-http-request (call)
  "Listen on loopback, run CALL with the URL, and answer (values STATUS REQUEST-LINE HEADERS)."
  (let ((listener (usocket:socket-listen "127.0.0.1" 0 :reuse-address t :element-type '(unsigned-byte 8))))
    (nlk:with-cleanup ((usocket:socket-close listener))
      (let* ((url (format nil "http://127.0.0.1:~d/probe" (usocket:get-local-port listener)))
             (client (bt2:make-thread (lambda ()
                                        (handler-case (nth-value 1 (funcall call url))
                                          (error (condition) condition)))
                                      :name "http header capture"))
             (peer (usocket:socket-accept listener :element-type '(unsigned-byte 8))))
        (nlk:with-cleanup ((usocket:socket-close peer))
          (let ((stream (usocket:socket-stream peer)))
            (multiple-value-bind (request-line headers) (read-http-request-head stream)
              (write-sequence (sb-ext:string-to-octets
                               (format nil "HTTP/1.1 200 OK~C~CContent-Length: 0~C~CConnection: close~C~C~C~C"
                                       #\Return #\Newline #\Return #\Newline #\Return #\Newline #\Return #\Newline)
                               :external-format :latin-1)
                              stream)
              (finish-output stream)
              (values (bt2:join-thread client) request-line headers))))))))

(deftest dial-http-empty-body-keeps-content-type-and-omits-get-content-length ()
  ;; dexador's usocket backend drops a caller's Content-Type whenever CONTENT is
  ;; NIL and still writes Content-Length: 0 on every GET and HEAD. An API that
  ;; reads Content-Length as a payload marker rejects a plain GET with 415.
  (flet ((header-values (headers name)
           (loop for (key . value) in headers
                 when (string= key name) collect value)))
    (dolist (method '(:get :head))
      (multiple-value-bind (status _ headers)
          (capture-http-request (lambda (url) (nlk:http method url :timeout 5)))
        (declare (ignore _))
        (is (eql 200 status) (format nil "plain ~a succeeds" method))
        (is (null (header-values headers "content-length")) (format nil "plain ~a sends no Content-Length" method))
        (is (null (header-values headers "transfer-encoding")) (format nil "plain ~a sends no Transfer-Encoding" method))
        (is (null (header-values headers "content-type")) (format nil "plain ~a sends no Content-Type" method)))
      (multiple-value-bind (status _ headers)
          (capture-http-request (lambda (url)
                                  (nlk:http method url :headers (list (cons "Content-Type" "application/json")) :timeout 5)))
        (declare (ignore _))
        (is (eql 200 status) (format nil "~a with Content-Type succeeds" method))
        (is (equal '("application/json") (header-values headers "content-type")) (format nil "~a keeps Content-Type without body" method))
        (is (null (header-values headers "content-length")) (format nil "~a with Content-Type sends no Content-Length" method))))
    (multiple-value-bind (status _ headers)
        (capture-http-request (lambda (url)
                                (nlk:http :get url :headers (list (cons :content-type "application/json") (cons "X-Note" "Content-Length: 0")) :timeout 5)))
      (declare (ignore _))
      (is (eql 200 status) "keyword Content-Type succeeds")
      (is (equal '("application/json") (header-values headers "content-type")) "keyword Content-Type is kept")
      (is (equal '("Content-Length: 0") (header-values headers "x-note")) "a custom header mentioning Content-Length: 0 survives")
      (is (null (header-values headers "content-length")) "and no Content-Length header goes out"))
    (multiple-value-bind (status _ headers)
        (capture-http-request (lambda (url)
                                (nlk:http :post url :headers (list (cons "Content-Type" "application/json")) :timeout 5)))
      (declare (ignore _))
      (is (eql 200 status) "POST with Content-Type and nil body succeeds")
      (is (equal '("application/json") (header-values headers "content-type")) "POST keeps Content-Type without body")
      (is (equal '("0") (header-values headers "content-length")) "POST without body keeps Content-Length: 0"))
    (multiple-value-bind (status _ headers)
        (capture-http-request (lambda (url) (nlk:http :post url :timeout 5)))
      (declare (ignore _))
      (is (eql 200 status) "plain POST without body succeeds")
      (is (equal '("0") (header-values headers "content-length")) "plain POST keeps Content-Length: 0")
      (is (null (header-values headers "content-type")) "plain POST adds no Content-Type"))
    (multiple-value-bind (status _ headers)
        (capture-http-request (lambda (url)
                                (nlk:http :get url :headers (list (cons "Content-Type" "application/x-www-form-urlencoded")) :timeout 5)))
      (declare (ignore _))
      (is (eql 200 status) "form-urlencoded GET with nil body succeeds")
      (is (equal '("application/x-www-form-urlencoded") (header-values headers "content-type")) "form-urlencoded Content-Type is sent once")
      (is (null (header-values headers "content-length")) "form-urlencoded GET sends no Content-Length"))
    (multiple-value-bind (status _ headers)
        (capture-http-request (lambda (url)
                                (nlk:http :post url :headers (list (cons "Content-Type" "multipart/form-data")) :timeout 5)))
      (declare (ignore _))
      (is (eql 200 status) "multipart POST with nil body succeeds")
      (is (= 1 (length (header-values headers "content-type"))) "multipart Content-Type is sent once"))
    (multiple-value-bind (status _ headers)
        (capture-http-request (lambda (url)
                                (nlk:http :post url :headers (list (cons "Content-Type" "application/json"))
                                                :content "{\"ok\":true}" :timeout 5)))
      (declare (ignore _))
      (is (eql 200 status) "POST with a JSON body succeeds")
      (is (equal '("application/json") (header-values headers "content-type")) "POST with body keeps Content-Type once")
      (is (equal '("11") (header-values headers "content-length")) "POST with body keeps exact Content-Length"))
    #-win32
    (multiple-value-bind (status _ headers)
        (capture-http-request (lambda (url)
                                (nlk:http :get url :headers (list (cons "Content-Length" 0)) :timeout 5)))
      (declare (ignore _))
      (is (eql 200 status) "explicit Content-Length on GET succeeds")
      (is (equal '("0") (header-values headers "content-length")) "caller's explicit Content-Length on GET is respected"))
    #-win32
    (multiple-value-bind (status _ headers)
        (capture-http-request (lambda (url)
                                (nlk:http :get url :headers (list (cons "Content-Type" "application/json"))
                                               :content (make-array 0 :element-type '(unsigned-byte 8)) :timeout 5)))
      (declare (ignore _))
      (is (eql 200 status) "explicit empty octet body on GET succeeds")
      (is (equal '("application/json") (header-values headers "content-type")) "explicit empty octet body keeps Content-Type")
      (is (equal '("0") (header-values headers "content-length")) "explicit empty octet body keeps Content-Length: 0"))))

(deftest dial-http-empty-body-headers-survive-redirects ()
  ;; Both a same-host redirect (reused header buffer) and a cross-port redirect
  ;; (recursive backend call, including POST -> 303 -> GET) must keep
  ;; Content-Type and omit Content-Length on the GET hop.
  (flet ((header-values (headers name)
           (loop for (key . value) in headers
                 when (string= key name) collect value)))
    (let ((listener (usocket:socket-listen "127.0.0.1" 0 :reuse-address t :element-type '(unsigned-byte 8))))
      (nlk:with-cleanup ((usocket:socket-close listener))
        (let* ((url (format nil "http://127.0.0.1:~d/start" (usocket:get-local-port listener)))
               (client (bt2:make-thread
                        (lambda ()
                          (handler-case
                              (nth-value 1 (nlk:http :get url
                                                     :headers (list (cons "Content-Type" "application/json")) :timeout 5))
                            (error (condition) condition)))
                        :name "http same-host redirect capture"))
               (peer1 (usocket:socket-accept listener :element-type '(unsigned-byte 8))))
          (nlk:with-cleanup ((usocket:socket-close peer1))
            (let ((s1 (usocket:socket-stream peer1)))
              (multiple-value-bind (line1 headers1) (read-http-request-head s1)
                (write-sequence (sb-ext:string-to-octets
                                 (format nil "HTTP/1.1 302 Found~C~CLocation: /final~C~CContent-Length: 0~C~CConnection: close~C~C~C~C"
                                         #\Return #\Newline #\Return #\Newline #\Return #\Newline #\Return #\Newline #\Return #\Newline)
                                 :external-format :latin-1)
                                s1)
                (finish-output s1)
                (let ((peer2 (usocket:socket-accept listener :element-type '(unsigned-byte 8))))
                  (nlk:with-cleanup ((usocket:socket-close peer2))
                    (let ((s2 (usocket:socket-stream peer2)))
                      (multiple-value-bind (line2 headers2) (read-http-request-head s2)
                        (write-sequence (sb-ext:string-to-octets
                                         (format nil "HTTP/1.1 200 OK~C~CContent-Length: 0~C~CConnection: close~C~C~C~C"
                                                 #\Return #\Newline #\Return #\Newline #\Return #\Newline #\Return #\Newline)
                                         :external-format :latin-1)
                                        s2)
                        (finish-output s2)
                        (is (eql 200 (bt2:join-thread client)) "same-host GET -> 302 -> GET completes")
                        (is (uiop:string-prefix-p "GET /start " line1) "first hop hits /start")
                        (is (equal '("application/json") (header-values headers1 "content-type")) "first GET hop sends Content-Type")
                        (is (null (header-values headers1 "content-length")) "first GET hop omits Content-Length")
                        (is (uiop:string-prefix-p "GET /final " line2) "second hop hits /final")
                        (is (equal '("application/json") (header-values headers2 "content-type")) "same-host redirect keeps Content-Type")
                        (is (null (header-values headers2 "content-length")) "same-host redirect omits Content-Length")))))))))))
    (let ((first-listener (usocket:socket-listen "127.0.0.1" 0 :reuse-address t :element-type '(unsigned-byte 8)))
          (second-listener (usocket:socket-listen "127.0.0.1" 0 :reuse-address t :element-type '(unsigned-byte 8))))
      (nlk:with-cleanup ((usocket:socket-close first-listener)
                         (usocket:socket-close second-listener))
        (let* ((first-url (format nil "http://127.0.0.1:~d/start" (usocket:get-local-port first-listener)))
               (second-url (format nil "http://127.0.0.1:~d/final" (usocket:get-local-port second-listener)))
               (client (bt2:make-thread
                        (lambda ()
                          (handler-case
                              (nth-value 1 (nlk:http :post first-url
                                                     :headers (list (cons "Content-Type" "application/json")) :timeout 5))
                            (error (condition) condition)))
                        :name "http redirect header capture"))
               (peer1 (usocket:socket-accept first-listener :element-type '(unsigned-byte 8))))
          (nlk:with-cleanup ((usocket:socket-close peer1))
            (let ((s1 (usocket:socket-stream peer1)))
              (multiple-value-bind (line1 headers1) (read-http-request-head s1)
                (write-sequence (sb-ext:string-to-octets
                                 (format nil "HTTP/1.1 303 See Other~C~CLocation: ~a~C~CContent-Length: 0~C~CConnection: close~C~C~C~C"
                                         #\Return #\Newline second-url #\Return #\Newline #\Return #\Newline #\Return #\Newline #\Return #\Newline)
                                 :external-format :latin-1)
                                s1)
                (finish-output s1)
                (let ((peer2 (usocket:socket-accept second-listener :element-type '(unsigned-byte 8))))
                  (nlk:with-cleanup ((usocket:socket-close peer2))
                    (let ((s2 (usocket:socket-stream peer2)))
                      (multiple-value-bind (line2 headers2) (read-http-request-head s2)
                        (write-sequence (sb-ext:string-to-octets
                                         (format nil "HTTP/1.1 200 OK~C~CContent-Length: 0~C~CConnection: close~C~C~C~C"
                                                 #\Return #\Newline #\Return #\Newline #\Return #\Newline #\Return #\Newline)
                                         :external-format :latin-1)
                                        s2)
                        (finish-output s2)
                        (is (eql 200 (bt2:join-thread client)) "POST -> 303 -> GET completes")
                        (is (uiop:string-prefix-p "POST " line1) "first hop is POST")
                        (is (equal '("application/json") (header-values headers1 "content-type")) "POST hop sends Content-Type")
                        (is (equal '("0") (header-values headers1 "content-length")) "POST hop sends Content-Length: 0")
                        (is (uiop:string-prefix-p "GET " line2) "second hop is GET")
                        (is (equal '("application/json") (header-values headers2 "content-type")) "GET hop keeps Content-Type")
                        (is (null (header-values headers2 "content-length")) "GET hop omits Content-Length")))))))))))))

(deftest http-caller-can-refuse-redirects-without-changing-the-default ()
  (let (limits)
    (with-stubbed-fdefinition (dex:request (url &rest keys)
                               (push (getf keys :max-redirects) limits)
                               (values "body" 200 nil nil nil))
      (is (= 200 (nth-value 1 (nlk:http :get "http://127.0.0.1/"))))
      (is (= 200 (nth-value 1 (nlk:http :get "http://127.0.0.1/" :max-redirects 0))))
      (is (equal '(0 5) limits) "existing callers follow five; the probe can require the original endpoint"))))

(deftest dial-a-wss-handshake-leaves-cl+ssl-s-check-flag-as-it-found-it ()
  ;; websocket-driver's client sets cl+ssl's process-wide check flag before
  ;; each wss handshake. Left set, it is every later stream's :VERIFY default
  ;; -- on Windows the release feed's, checked then against a context that
  ;; trusts no root. The peer here takes the connection and hangs up: the
  ;; handshake fails, after the flag was set.
  (let ((cl+ssl::*ssl-check-verify-p* :unspecified)
        (listener (usocket:socket-listen "127.0.0.1" 0 :reuse-address t :element-type '(unsigned-byte 8))))
    (nlk:with-cleanup ((usocket:socket-close listener))
      (let ((peer (bt2:make-thread (lambda () (ignore-errors (usocket:socket-close (usocket:socket-accept listener))))
                                   :name "a wss peer that hangs up")))
        (is (signals-error error
              (wsd:start-connection (wsd:make-client (format nil "wss://127.0.0.1:~d/" (usocket:get-local-port listener))))))
        (bt2:join-thread peer)
        (is (eq :unspecified cl+ssl::*ssl-check-verify-p*) "and cl+ssl's check flag is as it was")))))

;;; A handshake that fails after its connect -- an answer that is no upgrade,
;;; a TLS failure -- left its socket open: websocket-driver's close, for a
;;; client still :CONNECTING, closes nothing, and no collection does either.

(defun handshake-against-a-refusing-peer (scheme answer)
  "Dial a fresh loopback peer as SCHEME (\"ws\" or \"wss\"), the peer writing
ANSWER and then reading until the client lets go. => the handshake's outcome
(:CONNECTED or :FAILED); :CLOSED when the peer read the client's close or a
reset within 5 s, :STILL-OPEN when not; the client."
  (let ((listener (usocket:socket-listen "127.0.0.1" 0 :reuse-address t :element-type '(unsigned-byte 8))))
    (nlk:with-cleanup ((usocket:socket-close listener))
      (let* ((client (wsd:make-client (format nil "~a://127.0.0.1:~d/" scheme (usocket:get-local-port listener))))
             (outcome (list :waiting))
             (dialer (bt2:make-thread (lambda () (setf (car outcome) (handler-case (progn (wsd:start-connection client) :connected) (error () :failed))))
                                      :name "handshake to a refusing peer"))
             (peer (usocket:socket-accept listener :element-type '(unsigned-byte 8))))
        (nlk:with-cleanup ((usocket:socket-close peer))
          (let ((stream (usocket:socket-stream peer)))
            (write-sequence (sb-ext:string-to-octets answer) stream)
            (finish-output stream)
            (bt2:join-thread dialer)
            (values (car outcome)
                    (handler-case (sb-sys:with-deadline (:seconds 5) (loop while (read-byte stream nil nil)) :closed)
                      (sb-sys:deadline-timeout () :still-open)
                      (stream-error () :closed))
                    client)))))))

(defparameter *a-plain-200*
  (format nil "HTTP/1.1 200 OK~C~CContent-Length: 2~C~C~C~Cok" #\Return #\Newline #\Return #\Newline #\Return #\Newline)
  "An answer to an upgrade that is no upgrade, as wss://discord.com/ gives one.")

(deftest a-websocket-handshake-answered-200-closes-its-socket ()
  (multiple-value-bind (outcome peer client) (handshake-against-a-refusing-peer "ws" *a-plain-200*)
    (is (eq :failed outcome) "the handshake fails on the 200")
    (is (eq :closed peer) "the client's socket closed with its handshake")
    (nlk:sever-websocket client)
    (is (eq :closed (wsd:ready-state client)) "and a sever after it still marks the client closed")))

(deftest a-wss-handshake-whose-tls-fails-closes-its-socket ()
  ;; The TLS failure comes before websocket-driver stores the socket on the
  ;; client, so only the TLS handshake's own failure can close it.
  (multiple-value-bind (outcome peer) (handshake-against-a-refusing-peer "wss" *a-plain-200*)
    (is (eq :failed outcome) "TLS fails against a peer that speaks plain HTTP")
    (is (eq :closed peer) "the client's socket closed with its handshake")))

(defun serve-one-wss-upgrade (listener done)
  "Take one TLS connection on LISTENER, answer its WebSocket upgrade, then
hold the connection open until DONE is signalled."
  (let ((peer (usocket:socket-accept listener :element-type '(unsigned-byte 8))))
    (nlk:with-cleanup ((usocket:socket-close peer))
      (let* ((tls (cl+ssl:make-ssl-server-stream
                   (usocket:socket-stream peer)
                   :certificate (uiop:native-namestring (asdf:system-relative-pathname :nodecode "test/engine/loopback-ca.pem"))
                   :key (uiop:native-namestring (asdf:system-relative-pathname :nodecode "test/engine/loopback-ca-key.pem"))))
             (head (with-output-to-string (out)
                     (loop with tail = 0 for octet = (read-byte tls nil)
                           while octet
                           do (write-char (code-char octet) out)
                              (setf tail (logand #xFFFFFFFF (logior (ash tail 8) octet)))
                           until (= tail #x0D0A0D0A))))
             (key (nth-value 1 (ppcre:scan-to-strings "(?im)^sec-websocket-key:\\s*(\\S+)" head))))
        (write-sequence (sb-ext:string-to-octets
                         (crlf-lines "HTTP/1.1 101 Switching Protocols" "Upgrade: websocket" "Connection: Upgrade"
                                     (format nil "Sec-WebSocket-Accept: ~a" (websocket-driver.util::generate-accept (aref key 0))) "")
                         :external-format :latin-1)
                        tls)
        (finish-output tls)
        (bt2:wait-on-semaphore done :timeout 10)))))

(deftest a-severed-wss-client-closes-its-socket ()
  ;; SEVER-WEBSOCKET shuts the socket down under the parked reader, and the
  ;; reader's own close then fails its TLS close_notify. cl+ssl freed the
  ;; session and closed the socket only after that shutdown answered, so the
  ;; socket stayed open with nothing referring to it: a gateway lost one
  ;; descriptor per Discord reconnect until its 1,024 ran out (2026-12-22).
  (let* ((listener (usocket:socket-listen "127.0.0.1" 0 :reuse-address t :element-type '(unsigned-byte 8)))
         (done (bt2:make-semaphore :name "wss peer may go"))
         (peer (nlk:spawn "a wss peer that holds"
                 (nlk:with-handlers ((error () nil))
                   (serve-one-wss-upgrade listener done)))))
    (nlk:with-cleanup ((bt2:signal-semaphore done)
                       (bt2:join-thread peer)
                       (usocket:socket-close listener))
      (let ((ws (wsd:make-client (format nil "wss://127.0.0.1:~d/" (usocket:get-local-port listener)))))
        (wsd:start-connection ws :verify nil)
        (let* ((stream (wsd:socket ws))
               (socket (cl+ssl::ssl-stream-socket stream)))
          (nlk:with-cleanup ((ignore-errors (close socket :abort t)))
            (is (eq :open (wsd:ready-state ws)) "the handshake opens the connection")
            (nlk:sever-websocket ws :grace-seconds 3)
            (is (eq :closed (wsd:ready-state ws)) "the reader closed the connection on itself")
            (is (null (cl+ssl::ssl-stream-handle stream)) "its TLS session is freed")
            (is (not (open-stream-p socket)) "and the socket under it is closed, not left open")))))))

;;; A peer that holds its listening socket and answers nothing -- a frozen
;;; gateway -- still has the kernel complete the connect, so a handshake
;;; with no bound of its own read for ever (2026-12-02).

(defun silent-listener ()
  "A loopback listener that never accepts: the kernel completes each
connect into its backlog and nothing ever answers. => the listener, its port."
  (let ((listener (usocket:socket-listen "127.0.0.1" 0 :reuse-address t :backlog 8)))
    (values listener (usocket:get-local-port listener))))

(deftest a-websocket-handshake-nobody-answers-ends ()
  (multiple-value-bind (listener port) (silent-listener)
    (let ((outcome (list :waiting))
          (started (get-internal-real-time)))
      (unwind-protect
           (progn
             (nlk:spawn "silent handshake"
               (let ((nlk::*websocket-handshake-seconds* 0.5)
                     (client (wsd:make-client (format nil "ws://127.0.0.1:~d/" port))))
                 (setf (car outcome)
                       (handler-case (progn (wsd:start-connection client) :connected)
                         (error (condition) condition)))))
             (nlk:wait-until (lambda () (not (eq (car outcome) :waiting)))
                             (nlk:deadline-after 5) 0.05)
             (is (typep (car outcome) 'nlk::websocket-handshake-timeout) "a handshake nobody answers ends in its own error")
             (is (< (/ (- (get-internal-real-time) started) internal-time-units-per-second) 3) "at its bound, not the caller's patience")
             (is (search "no answer in 0.5s" (princ-to-string (car outcome))) "and says how long it waited"))
        ;; a handshake still reading takes the reset of the backlog
        (usocket:socket-close listener)))))

(deftest a-websocket-handshake-deadline-a-microsecond-early-still-becomes-an-error ()
  ;; Linux futex waits inside DIAL (%CONDITION-WAIT) can wake and signal
  ;; SB-SYS:DEADLINE-TIMEOUT a microsecond before GET-INTERNAL-REAL-TIME reaches
  ;; ENDS. Because SBCL bound a fresh *DEADLINE* for our handshake bound, that
  ;; signal must still become WEBSOCKET-HANDSHAKE-TIMEOUT rather than escaping
  ;; as a raw SERIOUS-CONDITION.
  (let ((nlk::*websocket-handshake-seconds* 10)
        (client (wsd:make-client "ws://127.0.0.1:1/")))
    (is (signals-error nlk::websocket-handshake-timeout
          (nlk::call-with-handshake-bound
           client (lambda () (error 'sb-sys:deadline-timeout :seconds 10)))))
    (is (signals-error nlk::websocket-handshake-timeout
          (sb-sys:with-deadline (:seconds 60)
            (nlk::call-with-handshake-bound
             client (lambda () (error 'sb-sys:deadline-timeout :seconds 10))))))))

(deftest a-websocket-handshake-lets-an-earlier-enclosing-deadline-pass-through ()
  ;; An enclosing deadline that falls before *WEBSOCKET-HANDSHAKE-SECONDS* is
  ;; the caller's own deadline and must pass through untouched.
  (let ((nlk::*websocket-handshake-seconds* 10)
        (client (wsd:make-client "ws://127.0.0.1:1/"))
        (sem (bt2:make-semaphore :name "enclosing-deadline-test")))
    (is (eq :enclosing
            (handler-case
                (sb-sys:with-deadline (:seconds 0.05)
                  (nlk::call-with-handshake-bound
                   client (lambda () (bt2:wait-on-semaphore sem :timeout nil))))
              (nlk::websocket-handshake-timeout () :handshake)
              (sb-sys:deadline-timeout () :enclosing))))))
