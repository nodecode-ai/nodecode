;;;; cache-warming-test.lisp --- a waiting session's prompt cache, kept alive.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; What is proved here: a refresh repeats the round's own request with
;;;; max_tokens 1 and every other byte as it went, through the round's own
;;;; lane; a request with no breakpoint, or thinking on a budget, arms
;;;; nothing; a refresh comes at nine tenths of the shortest marker's
;;;; lifetime, counted from when the round went out; and the verdict -- warm,
;;;; wait or stop, and why it stops -- follows the phase, the price, the mode,
;;;; a round on the wire, the warmer's age and the session's own pick. A warmer
;;;; fired on a thread of its own refreshes while its turn runs a long tool,
;;;; and one whose refresh fails says so, never the prompt, and stands down.

(in-package #:nodecode.test)

(defun octets-of (text)
  (sb-ext:string-to-octets text :external-format :utf-8))

(defun text-of (octets)
  (sb-ext:octets-to-string octets :external-format :utf-8))

(defparameter +opus-price+ '(5 25 0.5 6.25)
  "A Claude Opus price, dollars per million tokens: input, output, cache read, cache write.")

(deftest a-refresh-sets-max-tokens-to-one-and-keeps-every-other-byte ()
  (let ((body (octets-of "{\"model\":\"m\",\"max_tokens\":64000,\"tools\":[{\"name\":\"t\",\"input_schema\":{\"max_tokens\":7}}],\"messages\":[{\"role\":\"user\",\"content\":[{\"type\":\"text\",\"text\":\"say \\\"max_tokens\\\":9\",\"cache_control\":{\"type\":\"ephemeral\"}}]}]}")))
    (is (equal "{\"model\":\"m\",\"max_tokens\":1,\"tools\":[{\"name\":\"t\",\"input_schema\":{\"max_tokens\":7}}],\"messages\":[{\"role\":\"user\",\"content\":[{\"type\":\"text\",\"text\":\"say \\\"max_tokens\\\":9\",\"cache_control\":{\"type\":\"ephemeral\"}}]}]}"
               (text-of (nle::warming-request body))) "the object's own max_tokens, never a nested one or one inside a string")))

(deftest a-request-a-refresh-cannot-repeat-arms-nothing ()
  (let ((bare (octets-of "{\"max_tokens\":10,\"messages\":[]}"))
        (budget (octets-of "{\"max_tokens\":10,\"thinking\":{\"type\":\"enabled\",\"budget_tokens\":4000},\"system\":[{\"type\":\"text\",\"text\":\"s\",\"cache_control\":{\"type\":\"ephemeral\"}}]}"))
        (adaptive (octets-of "{\"max_tokens\":10,\"thinking\":{\"type\":\"adaptive\"},\"system\":[{\"type\":\"text\",\"text\":\"s\",\"cache_control\":{\"type\":\"ephemeral\"}}]}")))
    (is (null (nle::warming-request bare)) "no breakpoint: nothing cached to keep")
    (is (null (nle::warming-request budget)) "thinking on a budget: the budget must stay under max_tokens, and the cache keys on it")
    (is (nle::warming-request adaptive) "adaptive thinking repeats")))

(deftest a-refresh-comes-at-nine-tenths-of-the-shortest-lifetime ()
  (let ((markers (octets-of "{\"system\":[{\"cache_control\":{\"type\":\"ephemeral\"}},{\"cache_control\":{\"type\":\"ephemeral\",\"ttl\":\"1h\"}}]}")))
    (is (equal '(300 3600) (nle::cache-control-ttls markers)) "five minutes unless the marker says an hour"))
  (is (eql 270 (nle::cache-warming-delay 300)))
  (is (eql 3240 (nle::cache-warming-delay 3600)))
  (is (eql 10 (nle::cache-warming-delay 20)) "ten seconds of margin at least")
  (is (null (nle::cache-warming-delay 10)) "too short to refresh"))

(deftest a-refresh-pays-for-itself-or-is-not-sent ()
  ;; 20k tokens on Opus: the write a miss costs is $0.125, the refresh $0.010
  (is (< 0.10 (nle::cache-warming-saving +opus-price+ 20000 :streaming) 0.11) "a turn still open will send its next round")
  (is (< (nle::cache-warming-saving +opus-price+ 20000 :idle) 0.05) "an idle session may never come back: a small prompt is not worth it")
  (is (< 0.05 (nle::cache-warming-saving +opus-price+ 200000 :idle)) "a large one is")
  (is (null (nle::cache-warming-saving nil 20000 :idle)) "no price, no verdict"))

(defmacro with-warmer ((warmer &key (prompt 200000) (open nil) (age 0) selection armed
                                    (model "claude-opus-4-5") (mode "idle"))
                       &body body)
  "Run BODY with WARMER, a warmer of session s-warm armed AGE seconds ago on a
PROMPT-token round of MODEL, its turn OPEN or settled, the session's selection
SELECTION ((PROVIDER MODEL) or NIL), ARMED the one it had when the round went
out, and cache_warming.mode MODE."
  `(with-stubbed-fdefinitions ((nle::model-price (model provider) +opus-price+)
                               (nle::turn-still-open-p (turn) ,open)
                               (nle::cache-warming-mode () ,mode)
                               (nlk:session-model-selection (id) (values-list ',selection)))
     (let ((,warmer (nle::make-cache-warmer :session-id "s-warm" :provider "anthropic" :model ,model
                                            :selection ',armed :ttl 300 :prompt-tokens ,prompt
                                            :armed-at (- (get-universal-time) ,age))))
       ,@body)))

(deftest the-verdict-follows-phase-price-mode-wire-age-and-model ()
  (with-warmer (w)
    (is (eq :warm (nle::cache-warming-verdict w)) "a large idle prompt"))
  (with-warmer (w :prompt 20000)
    (is (eq :stop (nle::cache-warming-verdict w)) "a small idle prompt"))
  (with-warmer (w :prompt 20000 :open t)
    (multiple-value-bind (action phase) (nle::cache-warming-verdict w)
      (is (eq :warm action) "a small prompt whose turn is still open")
      (is (eq :streaming phase))))
  (with-warmer (w :mode "off")
    (is (eq :stop (nle::cache-warming-verdict w)) "switched off"))
  (with-warmer (w :mode "streaming")
    (is (eq :stop (nle::cache-warming-verdict w)) "streaming only, and the turn settled"))
  (with-warmer (w :age 1900)
    (is (eq :stop (nle::cache-warming-verdict w)) "idle past 30 minutes"))
  (with-warmer (w :age 1900 :open t)
    (is (eq :warm (nle::cache-warming-verdict w)) "an open turn warms for an hour"))
  (with-warmer (w :selection ("anthropic" "claude-sonnet-5"))
    (is (eq :stop (nle::cache-warming-verdict w)) "the session moved to another model"))
  (with-warmer (w :selection ("anthropic" "claude-opus-4-5"))
    (is (eq :warm (nle::cache-warming-verdict w)) "its own model, picked"))
  (with-warmer (w)
    (nle::with-round-in-flight ("s-warm")
      (is (eq :wait (nle::cache-warming-verdict w)) "a round on the wire reads the prefix itself"))
    (is (eq :warm (nle::cache-warming-verdict w)) "and once it landed, the warmer goes on")))

(defmacro capturing-posts ((bodies) &body body)
  "Run BODY with every provider POST answered by the canned Messages stream,
the octets each one sent pushed onto BODIES, newest first."
  `(with-stubbed-fdefinition (dex:post (&rest args)
                               (push (getf (rest args) :content) ,bodies)
                               (values (make-anthropic-stream) 200))
     ,@body))

(deftest a-refresh-repeats-the-round-on-its-own-lane ()
  (let ((sent '())
        (context (anthropic-user-context "go")))
    (capturing-posts (sent)
      (nle::call-anthropic-streaming context)
      (let ((round (first sent)))
        (is (search "\"cache_control\"" (text-of round)) "the round placed its breakpoints")
        (unwind-protect
             (let ((warmer (nle::arm-cache-warming
                            :session-id "s-warm" :lane 'nle::call-anthropic-streaming :context context
                            :request-json round :provider "anthropic" :model "claude-opus-4-5"
                            :usage (nle::make-provider-usage :input-tokens 10 :cached-input-tokens 150000
                                                             :cache-write-tokens 4000))))
               (is-present (armed warmer) "the round armed its session"
                 (is (eq armed (gethash "s-warm" nle::*cache-warmers*)))
                 (is (eql 300 (nle::warmer-ttl armed)))
                 (is (eql 154010 (nle::warmer-prompt-tokens armed)))
                 (nle::refresh-prompt-cache armed)
                 (let ((sent-round (nlk::decode-json round))
                       (refresh (nlk::decode-json (first sent))))
                   (is (eql 2 (length sent)) "one refresh went out")
                   (is (eql 1 (gethash "max_tokens" refresh)))
                   (is (eql t (gethash "stream" refresh)) "streamed, as the lane reads it")
                   (remhash "max_tokens" refresh)
                   (remhash "max_tokens" sent-round)
                   (is (equalp sent-round refresh) "every other member as the round sent it"))))
          (nle::disarm-cache-warmer "s-warm"))
        (is (null (gethash "s-warm" nle::*cache-warmers*)) "disarmed")))))

(deftest a-round-without-breakpoints-leaves-its-session-unarmed ()
  (let ((nle::*anthropic-cache-breakpoints* nil)
        (sent '())
        (context (anthropic-user-context "go")))
    (capturing-posts (sent)
      (nle::call-anthropic-streaming context)
      (is (null (nle::arm-cache-warming
                 :session-id "s-warm" :lane 'nle::call-anthropic-streaming :context context
                 :request-json (first sent) :provider "anthropic" :model "claude-opus-4-5"
                 :usage (nle::make-provider-usage :input-tokens 10 :cached-input-tokens 150000))))
      (is (null (gethash "s-warm" nle::*cache-warmers*))))))

(deftest a-refresh-repeats-an-adaptive-thinking-round ()
  ;; Adaptive thinking spends no budget, so nothing ties max_tokens to one:
  ;; the round repeats with max_tokens 1 and its thinking and output_config
  ;; byte for byte. A budget_tokens elsewhere in the request is no budget.
  (let ((body (octets-of "{\"model\":\"claude-opus-5-5\",\"max_tokens\":64000,\"thinking\":{\"type\":\"adaptive\",\"display\":\"summarized\"},\"output_config\":{\"effort\":\"high\"},\"system\":[{\"type\":\"text\",\"text\":\"s\",\"cache_control\":{\"type\":\"ephemeral\"}}],\"tools\":[{\"name\":\"t\",\"input_schema\":{\"properties\":{\"budget_tokens\":{\"type\":\"integer\"}}}}],\"messages\":[{\"role\":\"user\",\"content\":\"go\"}],\"stream\":true}")))
    (is (equal "{\"model\":\"claude-opus-5-5\",\"max_tokens\":1,\"thinking\":{\"type\":\"adaptive\",\"display\":\"summarized\"},\"output_config\":{\"effort\":\"high\"},\"system\":[{\"type\":\"text\",\"text\":\"s\",\"cache_control\":{\"type\":\"ephemeral\"}}],\"tools\":[{\"name\":\"t\",\"input_schema\":{\"properties\":{\"budget_tokens\":{\"type\":\"integer\"}}}}],\"messages\":[{\"role\":\"user\",\"content\":\"go\"}],\"stream\":true}"
               (text-of (nle::warming-request body))))))

(deftest a-refresh-counts-from-when-its-round-went-out ()
  ;; The server reads the prefix as the request arrives: a round that streamed
  ;; for a hundred seconds left its entry two hundred to live, and a refresh
  ;; due 270 seconds after the answer would come after it expired, paying a
  ;; write for a read.
  (is (eql 170 (nle::cache-warming-delay 300 100)))
  (is (eql 1 (nle::cache-warming-delay 300 285)) "due at once, inside the margin's edge")
  (is (null (nle::cache-warming-delay 300 295)) "gone, or as good as")
  (let ((sent '())
        (context (anthropic-user-context "go"))
        (usage (nle::make-provider-usage :input-tokens 10 :cached-input-tokens 150000)))
    (capturing-posts (sent)
      (nle::call-anthropic-streaming context)
      (flet ((arm (seconds-ago)
               (nle::arm-cache-warming :session-id "s-sent" :lane 'nle::call-anthropic-streaming
                                       :context context :request-json (first sent) :usage usage
                                       :provider "anthropic" :model "claude-opus-4-5"
                                       :sent-ms (- (nle::elapsed-ms 0) (* 1000 seconds-ago)))))
        (unwind-protect
             (let ((before (gethash :unarmed-outlived nle::*cache-warming-tally* 0)))
               (is (arm 100) "a round that went out a hundred seconds ago arms")
               (is (null (arm 295)) "one whose entry is gone leaves its session unarmed")
               (is (null (gethash "s-sent" nle::*cache-warmers*)) "and takes the older warmer down")
               (is (= (1+ before) (gethash :unarmed-outlived nle::*cache-warming-tally* 0))))
          (nle::disarm-cache-warmer "s-sent"))))))

(deftest the-verdict-names-why-a-warmer-stops ()
  (flet ((reason (warmer) (nth-value 3 (nle::cache-warming-verdict warmer))))
    (with-warmer (w :mode "off") (is (eq :stop-off (reason w))))
    (with-warmer (w :mode "streaming") (is (eq :stop-settled (reason w))))
    (with-warmer (w :age 1900) (is (eq :stop-aged (reason w))))
    (with-warmer (w :selection ("anthropic" "claude-sonnet-5")) (is (eq :stop-moved (reason w))))
    (with-warmer (w :prompt 20000) (is (eq :stop-unprofitable (reason w))))
    (with-warmer (w) (is (null (reason w)) "a warmer that warms has no reason to stop"))))

(deftest a-round-sent-under-another-name-keeps-the-session-s-warmer ()
  ;; The session picked opus; a failover (or an alias) sent the round as
  ;; another model. The session has not moved: its pick is what it was when
  ;; the round went out. A pick made since is a move.
  (with-warmer (w :model "claude-sonnet-5" :armed ("anthropic" "claude-opus-4-5")
                  :selection ("anthropic" "claude-opus-4-5"))
    (is (eq :warm (nle::cache-warming-verdict w))))
  (with-warmer (w :model "claude-sonnet-5" :armed ("anthropic" "claude-opus-4-5")
                  :selection ("anthropic" "claude-haiku-4-5"))
    (is (eq :stop (nle::cache-warming-verdict w)))))

(defun fire-on-a-thread (warmer &optional (errors (make-broadcast-stream)))
  "Fire WARMER as its timer does, on a thread of its own, the tally this
thread sees and ERRORS as its error output. => T when the thread returned,
else (:ESCAPED TEXT), the error that left the warmer."
  (let ((tally nle::*cache-warming-tally*))
    (bt2:join-thread
     (bt2:make-thread (lambda ()
                        (let ((nle::*cache-warming-tally* tally)
                              (*error-output* errors))
                          (handler-case (progn (nle::fire-cache-warmer warmer) t)
                            (error (escaped) (list :escaped (princ-to-string escaped))))))
                      :name "cache-warming-test"))))

(deftest a-warmer-refreshes-while-its-turn-runs-a-long-tool ()
  ;; Streaming mode warms only while the turn is open: its round answered
  ;; with a tool call, and the tool runs past the five minutes. The timer
  ;; fires on its own thread, the refresh goes out on the round's lane with
  ;; max_tokens 1, and the warmer stands for the next lifetime.
  (let ((sent '())
        (context (anthropic-user-context "go"))
        (nle::*cache-warming-tally* (make-hash-table :test #'eq :synchronized t)))
    (with-stubbed-fdefinitions ((nle::model-price (model provider) +opus-price+)
                                (nle::turn-still-open-p (turn) t)
                                (nle::cache-warming-mode () "streaming")
                                (nlk:session-model-selection (id) (values nil nil)))
      (capturing-posts (sent)
        (nle::call-anthropic-streaming context)
        (unwind-protect
             (let ((warmer (nle::arm-cache-warming
                            :session-id "s-tool" :lane 'nle::call-anthropic-streaming :context context
                            :request-json (first sent) :provider "anthropic" :model "claude-opus-4-5"
                            :usage (nle::make-provider-usage :input-tokens 10 :cached-input-tokens 150000))))
               (is-present (armed warmer) "the round armed its session"
                 (is (eq :streaming (nth-value 1 (nle::cache-warming-verdict armed))))
                 (is (eq t (fire-on-a-thread armed)))
                 (is (eql 2 (length sent)) "one refresh went out")
                 (is (eql 1 (gethash "max_tokens" (nlk::decode-json (first sent)))))
                 (is (eql 1 (nle::warmer-refreshes armed)))
                 (is (eq armed (gethash "s-tool" nle::*cache-warmers*)) "still the session's")
                 (is (sb-ext:timer-scheduled-p (nle::warmer-timer armed)) "and due again")
                 (is (eql 1 (gethash :refreshed nle::*cache-warming-tally*)))))
          (nle::disarm-cache-warmer "s-tool"))))))

(deftest a-refresh-that-fails-says-so-and-stands-the-warmer-down ()
  ;; A warmer runs where no transcript sees it: a refresh the provider
  ;; refuses is counted, kept as the newest failure and said on the serve
  ;; log -- its type, status and the provider's words, never the request --
  ;; and the warmer stands down without the error leaving its thread. A Lisp
  ;; error says its type alone: printed whole it could carry the context.
  (with-stubbed-fdefinitions ((nle::model-price (model provider) +opus-price+)
                              (nle::turn-still-open-p (turn) t)
                              (nle::cache-warming-mode () "idle")
                              (nlk:session-model-selection (id) (values nil nil)))
    (flet ((fails-with (condition)
             (let ((errors (make-string-output-stream))
                   (warmer (nle::make-cache-warmer
                            :session-id "s-fail" :provider "anthropic" :model "claude-opus-4-5"
                            :ttl 300 :prompt-tokens 200000 :armed-at (get-universal-time)
                            :body (octets-of "{\"secret\":\"the prompt itself\"}")
                            :context (anthropic-user-context "the prompt itself")
                            :lane (lambda (context &key on-part)
                                    (declare (ignore on-part))
                                    (funcall condition context)))))
               (setf (gethash "s-fail" nle::*cache-warmers*) warmer)
               (unwind-protect
                    (progn
                      (is (eq t (fire-on-a-thread warmer errors)) "the error never left the timer's thread")
                      (is (null (gethash "s-fail" nle::*cache-warmers*)) "the warmer stood down")
                      (get-output-stream-string errors))
                 (nle::disarm-cache-warmer "s-fail")))))
      (let* ((nle::*cache-warming-tally* (make-hash-table :test #'eq :synchronized t))
             (refused (fails-with (lambda (context)
                                    (declare (ignore context))
                                    (error 'nle::provider-error :status 401 :detail "invalid x-api-key")))))
        (is (search "cache warming" refused) refused)
        (is (search "401: invalid x-api-key" refused) refused)
        (is (not (search "the prompt itself" refused)))
        (is (eql 1 (gethash :failed nle::*cache-warming-tally*)))
        (is (search "401" (getf nle::*cache-warming-last-failure* :error)))
        (is (equal "s-fail" (getf nle::*cache-warming-last-failure* :session-id)))
        (let ((broken (fails-with (lambda (context) (error "no lane for ~a" context)))))
          (is (search "simple-error" broken) broken)
          (is (not (search "the prompt itself" broken)) broken)
          (is (eql 2 (gethash :failed nle::*cache-warming-tally*)))
          (is (equal '(:counts ((:failed . 2))) (subseq (nle::cache-warming-stats) 0 2))))))))

(deftest a-refresh-posts-the-armed-bytes-through-an-advised-walk ()
  ;; A provider cell advises WALK-PROVIDER-STREAM and may hand it bytes of
  ;; its own (the claude-code cell posts the body its CLI wrote). A refresh
  ;; still posts exactly the bytes it armed with, whatever the walk is
  ;; handed: so a lane whose round posts other bytes than the request it
  ;; returns must return the bytes it posted, or its refresh repeats a round
  ;; that never went out.
  (let ((sent '())
        (context (anthropic-user-context "go"))
        (walk (fdefinition 'nle::walk-provider-stream)))
    (capturing-posts (sent)
      (nle::call-anthropic-streaming context)
      (let ((round (first sent)))
        (with-stubbed-fdefinition (nle::walk-provider-stream (fold &rest keys)
                                    (apply walk fold :request-json (octets-of "{\"authored\":true}")
                                           (alexandria:remove-from-plist keys :request-json)))
          (unwind-protect
               (let ((warmer (nle::arm-cache-warming
                              :session-id "s-advised" :lane 'nle::call-anthropic-streaming :context context
                              :request-json round :provider "anthropic" :model "claude-opus-4-5"
                              :usage (nle::make-provider-usage :input-tokens 10 :cached-input-tokens 150000))))
                 (nle::refresh-prompt-cache warmer)
                 (is (eql 2 (length sent)))
                 (is (equalp (nle::warmer-body warmer) (first sent)) "the armed bytes, byte for byte"))
            (nle::disarm-cache-warmer "s-advised")))))))
