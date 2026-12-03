;;;; account-sign-in-offline-test.lisp --- the nodecode.ai sign-in when nodecode.ai is not reached.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; A customer's sign-in met one name lookup that failed for now (EAI_AGAIN) and the setup walk
;;;; said `nodecode.ai sign-in: Gateway HTTP 400 (invalid_request): Condition
;;;; USOCKET:NS-TRY-AGAIN-ERROR was signalled.', cut at the row's end. Claims:
;;;;   1. A lookup that failed for now is asked again; one that keeps failing, and any other
;;;;      failure below HTTP, is said in words that name nodecode.ai, never a condition's class.
;;;;   2. The wait for the browser asks on through polls that never left the machine, for a
;;;;      bounded outage; a poll nodecode.ai may have answered ends it.
;;;;   3. The gateway's sign-in route answers nodecode.ai not reached as 502, its words the body.
;;;;   4. The shell says the gateway's words alone, without its status and code in front.
;;;;
;;;; Loads after gateway-test: uses WITH-TEMP-GATEWAY and WITH-GATEWAY-HTTP.
;;;;
;;;; Claims 1 and 3 hold off Windows only: there dexador asks WinHTTP, which resolves names
;;;; itself and never crosses usocket's resolver, so the stub below would let the request
;;;; through to the real nodecode.ai. WinHTTP's own failure, the name lookup's code
;;;; (ERROR_WINHTTP_NAME_NOT_RESOLVED) read as NLK:NAME-NOT-RESOLVED, is claimed on every
;;;; platform through a stubbed request, and on Windows through a real one.

(in-package #:nodecode.test)

(defmacro with-nodecode-ai-lookups ((count failure &key (fails :always)) &body body)
  "Run BODY with every name lookup of nodecode.ai counted in COUNT and failing with FAILURE, a
usocket condition type -- the first FAILS of them, or all -- while every other name resolves as
it does. The lookup is the resolver's own door (USOCKET:GET-HOSTS-BY-NAME), so the request runs
the path a real one runs up to the resolver."
  `(let ((,count 0))
     (with-stubbed-fdefinition (usocket:get-hosts-by-name (name)
                                 (if (equal name "nodecode.ai")
                                     (if (<= (incf ,count) (if (eq ,fails :always) ,count ,fails))
                                         (error ,failure :host-or-ip name)
                                         (error "no nodecode.ai in this test"))
                                     (funcall original name)))
       ,@body)))

#-win32
(deftest a-sign-in-asks-again-through-a-dns-blip-and-says-a-lasting-one-in-words ()
  (with-saved-globals ((nle::*account-lookup-pauses* '(0 0)))
    ;; a blip: two lookups fail for now, the third resolves and the request goes on
    (with-nodecode-ai-lookups (count 'usocket:ns-try-again-error :fails 2)
      (is-carrying (text (refusal-text error (nle::account-login-request :post "/api/link" nil nil 5)))
        ("no nodecode.ai in this test" "the third lookup resolved and the request went on"))
      (is (= 3 count) "two lookups that failed for now were asked again"))
    ;; a lasting one: asked again, then said in words
    (with-nodecode-ai-lookups (count 'usocket:ns-try-again-error)
      (is-carrying (text (refusal-text error (nle::account-login-request :post "/api/link" nil nil 5)))
        "nodecode.ai not reached (temporary DNS failure); try again." (:absent "USOCKET" "Condition"))
      (is (= 3 count) "three lookups, then the words"))
    ;; a host not found is no blip: one lookup, said in words
    (with-nodecode-ai-lookups (count 'usocket:ns-host-not-found-error)
      (is-carrying (text (refusal-text error (nle::account-login-request :get "/api/link/x" nil nil 5)))
        "nodecode.ai not reached (host not found)." (:absent "USOCKET" "try again"))
      (is (= 1 count) "a name that is not found is not asked again"))))

(deftest a-sign-in-asks-again-through-winhttp-s-name-failure ()
  ;; WinHTTP says one code for a name not found and a resolver that failed for now, and before
  ;; it was named the sign-in asked once and said `ERROR 12007: Name not resolved'.
  (with-saved-globals ((nle::*account-lookup-pauses* '(0 0)))
    (let ((count 0))
      (with-stubbed-fdefinition (nlk:http (method url &rest args)
                                  (incf count)
                                  (error (nlk::winhttp-failure 12007 url)))
        (is-carrying (text (refusal-text error (nle::account-login-request :post "/api/link" nil nil 5)))
          "nodecode.ai not reached (name not resolved); try again." (:absent "12007" "WIN-ERROR")))
      (is (= 3 count) "three asks, then the words"))
    (let ((count 0))
      (with-stubbed-fdefinition (nlk:http (method url &rest args)
                                  (incf count)
                                  (error (nlk::winhttp-failure 12175 url)))
        (is-carrying (text (refusal-text error (nle::account-login-request :get "/api/link/x" nil nil 5)))
          "nodecode.ai not reached (tls handshake refused)." (:absent "12175" "try again")))
      (is (= 1 count) "a refused handshake is not asked again"))))

#+win32
(deftest a-sign-in-on-windows-asks-again-when-winhttp-resolves-no-name ()
  ;; The real WinHTTP request, to a name no resolver answers (RFC 6761's .invalid): the sign-in
  ;; asks it three times, then says it in words, with no WinHTTP code in them.
  (with-saved-globals ((nle::*account-lookup-pauses* '(0 0)))
    (let ((count 0))
      (with-stubbed-fdefinition (dex:request (&rest args) (incf count) (apply original args))
        (is-carrying (text (refusal-text error (nle::account-exchange :get "https://nodecode-probe.invalid/api/link/x"
                                                                    nil 5 8192 :host "nodecode-probe.invalid")))
          "nodecode-probe.invalid not reached (name not resolved); try again." (:absent "12007" "WIN-ERROR")))
      (is (= 3 count) "WinHTTP was asked three times"))))

(deftest a-sign-in-waits-out-a-lookup-blip-while-the-person-is-in-the-browser ()
  (let ((claim (list :id "00000000-0000-0000-0000-000000000001" :poll "p" :life 600 :every 2))
        (time 0) (polls 0))
    (flet ((await (answer)
             (setf time 0 polls 0)
             (nle::account-await claim :clock (lambda () time) :wait (lambda (seconds) (incf time seconds))
                                       :request (lambda (&rest args)
                                                  (declare (ignore args))
                                                  (funcall answer (incf polls)))))
           (unsent (&optional (type 'usocket:ns-try-again-error))
             (error 'nle::account-upstream-error :cause (make-condition type)
                                                 :detail "nodecode.ai not reached (temporary DNS failure); try again.")))
      (let ((reply (await (lambda (poll)
                            (if (< poll 4)
                                (unsent)
                                (values (shasht:read-json +account-linked+) 200))))))
        (is (equal "Fixture machine" (nlk:json-value reply :string "name")) "three polls that never left the machine, then the key"))
      (is (= 4 polls))
      (is-carrying (text (refusal-text error (await (lambda (poll) (declare (ignore poll)) (unsent)))))
        "temporary DNS failure")
      (is (<= 60 time 62) (format nil "a lasting outage ends the wait after a minute, not at once (~ds)" time))
      (is-carrying (text (refusal-text error
                           (await (lambda (poll)
                                    (declare (ignore poll))
                                    (error 'nle::account-upstream-error
                                           :cause (make-condition 'usocket:connection-reset-error)
                                           :detail "nodecode.ai not reached (connection reset); try again.")))))
        "connection reset")
      (is (= 1 polls) "a poll nodecode.ai may have answered ends the wait at once"))))

#-win32
(deftest the-sign-in-route-answers-nodecode-ai-not-reached-as-502-in-words ()
  (with-temp-gateway (port)
    (with-temp-file (nle::*auth-file-path* :setf t)
      (with-temp-file (nle::*shared-config-path* :setf t)
        (with-saved-globals ((nle::*account-login* nil) (nle::*account-lookup-pauses* '(0 0)))
          (with-nodecode-ai-lookups (count 'usocket:ns-try-again-error)
            (with-gateway-http (port :post "/api/gateway/account/login" :body "{\"mode\":\"api\"}")
              (is (= 502 status) (format nil "nodecode.ai not reached is no bad request (HTTP ~d)" status))
              (is (equal "upstream_unreachable" (nlk:json-value body :string "error" "code")))
              (is-carrying (text (nlk:json-value body :string "error" "message"))
                "nodecode.ai not reached (temporary DNS failure); try again." (:absent "USOCKET")))
            (is (= 3 count) "the gateway asked the lookup again before it answered"))
          (is (null nle::*account-login*) "no sign-in is left waiting"))))))

(deftest the-shell-says-the-sign-in-refusal-in-the-gateway-s-words (with-temp-store ())
  (let ((model (make-frame-model 100 30)) (answer nil) (seen-timeout nil))
    (with-stubbed-fdefinition (nle::gateway-model-http-call (model method path body &key read-timeout)
                                (setf seen-timeout read-timeout)
                                (error 'nle::gateway-http-error :status 502 :code "upstream_unreachable"
                                       :detail "nodecode.ai not reached (temporary DNS failure); try again."))
      (nle::account-login-from-shell model "api" :then (lambda (model value)
                                                         (declare (ignore model))
                                                         (setf answer value))))
    (is (and seen-timeout (> seen-timeout 30))
        (format nil "shell read-timeout outlasts account-claim's 30s budget (~s)" seen-timeout))
    (is (equal "nodecode.ai not reached (temporary DNS failure); try again." (nle::off-loop-failure answer))
        (format nil "the words alone, not the status and code in front: ~s" answer))))

(deftest a-slow-dns-outage-stays-within-the-exchange-timeout ()
  ;; Blocking getaddrinfo calls against a blackholed DNS server spend ~12s each before returning
  ;; EAI_AGAIN. Retrying without a shared wall-clock budget ran past 30s and timed out the shell
  ;; against 127.0.0.1.
  (with-saved-globals ((nle::*account-lookup-pauses* '(1 2)))
    (flet ((run-slow (lookup-seconds timeout)
             (let ((now 0) (tries 0) (waits '()))
               (with-stubbed-fdefinition (nlk:http (&rest args)
                                           (declare (ignore args))
                                           (incf tries)
                                           (incf now lookup-seconds)
                                           (error 'usocket:ns-try-again-error :host-or-ip "nodecode.ai"))
                 (let ((text (refusal-text error
                               (nle::account-exchange :post "https://nodecode.ai/api/link" nil timeout 8192
                                                      :clock (lambda () now)
                                                      :wait (lambda (s) (push s waits) (incf now s))))))
                   (values text tries now (nreverse waits)))))))
      ;; 12s per lookup inside 30s: try 1 (12s) + pause 1s + try 2 (25s), stops before a 3rd try would hit 39s
      (multiple-value-bind (text tries elapsed waits) (run-slow 12 30)
        (is-carrying (text text) "nodecode.ai not reached (temporary DNS failure); try again.")
        (is (= 2 tries) (format nil "two 12s lookups fit 30s, a third would not (~d)" tries))
        (is (= 25 elapsed) (format nil "ended at 25s inside the 30s budget (~ds)" elapsed))
        (is (equal '(1) waits)))
      ;; 20s per lookup inside 30s: one lookup alone leaves no room for another
      (multiple-value-bind (text tries elapsed waits) (run-slow 20 30)
        (is-carrying (text text) "temporary DNS failure")
        (is (= 1 tries))
        (is (= 20 elapsed))
        (is (null waits)))
      ;; short remaining claim window (2s) with fast EAI_AGAIN never sleeps past it
      (multiple-value-bind (text tries elapsed waits) (run-slow 0.05 2)
        (is-carrying (text text) "temporary DNS failure")
        (is (= 2 tries))
        (is (<= elapsed 2) (format nil "stayed within 2s budget (~,2fs)" elapsed))
        (is (equal '(1) waits))))))

(deftest setup-sign-in-dns-failure-fits-an-80-column-panel-whole (with-setup-box ((format nil "{}~%")))
  (with-frame-model (model 80 24 :session-id "setup-sign-in-80col")
    (let ((captured-then nil))
      (with-stubbed-fdefinition (nle::account-login-from-shell (model mode &key then)
                                  (declare (ignore model mode))
                                  (setf captured-then then)
                                  nil)
        (run-setup model)
        (dialog-keys model :enter)
        (funcall captured-then model
                 (list :error "nodecode.ai not reached (temporary DNS failure); try again."))
        (let* ((rows (nle::compose-frame model))
               (said (nle::status-said model)))
          (is (equal "sign-in: nodecode.ai not reached (temporary DNS failure); try again." said))
          (is (rows-carry-p "sign-in: nodecode.ai not reached (temporary DNS failure); try again." rows) "fits 80-col panel whole")
          (is (not (rows-carry-p "nodecode.ai sign-in: nodecode.ai" rows)) "no duplicate host"))))))
