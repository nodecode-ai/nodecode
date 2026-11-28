;;;; cache-warming.lisp --- a prompt cache kept alive while its session waits.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; A request that places cache_control breakpoints writes its prompt into
;;;; the provider's cache for that marker's lifetime: five minutes, or an
;;;; hour. Every read refreshes the entry; nothing else does. A session that
;;;; waits past the lifetime -- an operator reading the answer, a tool that
;;;; runs for ten minutes, a turn waiting on a background job -- sends its
;;;; next round into an expired entry, and the whole prompt is written again
;;;; at the write price (1.25x input on Anthropic, against 0.1x for a read).
;;;;
;;;; So each round that went out with breakpoints arms one warmer for its
;;;; session. At nine tenths of the lifetime the warmer sends the round's own
;;;; request again, byte for byte, with max_tokens 1: the provider reads the
;;;; cached prefix, which refreshes it, and answers one token. The next round
;;;; replaces the warmer, so a session never holds more than one. The
;;;; lifetime runs from when the request went out, not from when its answer
;;;; ended: the server reads the prefix as the request arrives, and a round
;;;; that streamed for two minutes left the entry three to live, not five.
;;;;
;;;; A refresh is sent only when it pays: its price is a cache read of the
;;;; prompt and one output token, against the write the next round saves,
;;;; weighed by how likely that round is to come before the entry expires --
;;;; certain while the turn that sent the request is still open (its tool is
;;;; running), 0.15 once the turn settled and the session sits idle. Warming
;;;; stops 60 minutes after the round while the turn is open, 30 after it
;;;; settled, when the session moved to another model, when a refresh fails,
;;;; and when the expected saving drops under five cents. A round in flight
;;;; reads the prefix itself, so a warmer that comes due then waits.
;;;;
;;;; What a refresh cost is a side call of its session, purpose
;;;; cache_warming: the usage rollup counts it beside the rounds. What the
;;;; warmers met -- armed, refreshed, waited, stopped and why, failed -- is
;;;; counted in the image (CACHE-WARMING-STATS), and a refresh that fails says
;;;; so on the serve log: a warmer works on a timer thread, out of every
;;;; transcript's sight, and one that stood down in silence looked exactly
;;;; like one that was never armed.

(in-package #:nodecode.evolved)

(nlk:define-section ("cache_warming")
  (:guide "Keeps the prompt cache of a waiting session alive: a request with cache breakpoints is sent again with one output token before its cache entry expires, when that is cheaper than writing the prompt again")
  ("mode" :choice :options '("idle" "streaming" "off") :default "idle"
          :doc "idle warms while a turn runs a tool and after it ends; streaming only while the turn is still open; off never"))

(defparameter *cache-warming-delay-fraction* 0.9
  "How far into the cache entry's lifetime a refresh is sent.")

(defparameter *cache-warming-margin-seconds* 10
  "The least time a refresh leaves before the entry would expire.")

(defparameter *cache-warming-max-age-seconds* '(:streaming 3600 :idle 1800)
  "How long after the round that armed it a warmer keeps refreshing, by phase:
:STREAMING while the round's turn is still open, :IDLE once it settled.")

(defparameter *cache-warming-continuation* '(:streaming 1 :idle 0.15)
  "The chance, by phase, that the next round comes before the entry expires.")

(defparameter *cache-warming-minimum-saving* 0.05
  "US dollars a refresh must be expected to save to be sent.")

(defparameter *cache-warming-wait-seconds* 30
  "How soon a warmer that came due while a round was on the wire looks again.")

(defstruct (cache-warmer (:conc-name warmer-))
  "One session's armed refresh: the round it repeats and when it went."
  session-id
  ;; the durable turn the round belonged to: open is :STREAMING, settled :IDLE
  turn
  ;; the lane function and the compiled context the round was sent with
  lane context
  ;; the round's exact request octets, max_tokens already 1
  body
  provider model
  ;; the session's own pick, (PROVIDER MODEL), as it stood when the round went
  ;; out: a round a failover or an alias sent under another name is still the
  ;; session's, and only a pick that changed since moved it
  selection
  ;; seconds the shortest cache entry the request wrote lives
  ttl
  ;; prompt tokens the round reported: fresh, read and written
  prompt-tokens
  ;; GET-UNIVERSAL-TIME of the round, and of the latest refresh
  armed-at refreshed-at
  (refreshes 0)
  timer)

(defvar *cache-warmers* (make-hash-table :test #'equal :synchronized t)
  "Session id -> its armed CACHE-WARMER.")

(defvar *rounds-in-flight* (make-hash-table :test #'equal :synchronized t)
  "Session id -> how many of its provider rounds are on the wire.")

(defvar *cache-warming-lock* (bt2:make-lock :name "nodecode-cache-warming"))

;;; --- what the warmers met ---------------------------------------------------
;;; Nothing in either is the prompt: an outcome is a keyword, a failure its
;;; condition's type and, for a provider's refusal, the status and the
;;; provider's own clipped words. In-image, like the warmers themselves.

(defvar *cache-warming-tally* (make-hash-table :test #'eq :synchronized t)
  "Outcome keyword -> how many times this image's warmers met it.")

(defvar *cache-warming-last-failure* nil
  "The newest refresh that failed, (:AT UNIVERSAL-TIME :SESSION-ID ID
:PROVIDER P :MODEL M :ERROR TEXT), or NIL.")

(defun tally-cache-warming (outcome)
  "Count one OUTCOME a warmer met. => the count now."
  (sb-ext:with-locked-hash-table (*cache-warming-tally*)
    (incf (gethash outcome *cache-warming-tally* 0))))

(defun cache-warming-stats ()
  "What this image's warmers met: (:COUNTS ((OUTCOME . COUNT) ...) :LAST-FAILURE
PLIST), the counts most frequent first. Arming reads :ARMED or :UNARMED-*,
a warmer that came due :REFRESHED, :WAITED, :FAILED or the :STOP-* that
ended it."
  (list :counts (sort (sb-ext:with-locked-hash-table (*cache-warming-tally*)
                        (alexandria:hash-table-alist *cache-warming-tally*))
                      #'> :key #'cdr)
        :last-failure *cache-warming-last-failure*))

;;; --- the request ----------------------------------------------------------

(defun cache-control-ttls (octets)
  "The lifetime in seconds of every cache_control marker in the request
OCTETS, a JSON object's UTF-8 bytes: 3600 for a marker whose ttl is 1h, 300
for any other. A scan for the key, as JSON-PATH-AT scans: no parse."
  (let ((needle (sb-ext:string-to-octets "\"cache_control\"" :external-format :utf-8))
        (one-hour (sb-ext:string-to-octets "\"1h\"" :external-format :utf-8)))
    (loop for start = (search needle octets) then (search needle octets :start2 (1+ start))
          while start
          collect (let ((close (or (position (char-code #\}) octets :start start) (length octets))))
                    (if (search one-hour octets :start2 start :end2 close) 3600 300)))))

(defun top-level-value-span (octets key &aux (depth 0) (in-string nil) (escaped nil)
                                             (string-start 0) (pending nil))
  "=> (values START END): the bytes of KEY's value in the JSON object OCTETS,
KEY a member of the object itself, never of one nested in it; NIL when it
has none. The value must be a number, a literal or a string."
  (loop for i from 0 below (length octets)
        for char = (code-char (aref octets i))
        do (if in-string
               (cond (escaped (setf escaped nil))
                     ((char= char #\\) (setf escaped t))
                     ((char= char #\")
                      (setf in-string nil)
                      (when (= depth 1)
                        (setf pending (sb-ext:octets-to-string octets :start (1+ string-start) :end i
                                                                      :external-format :utf-8)))))
               (case char
                 (#\" (setf in-string t string-start i))
                 ((#\{ #\[) (incf depth) (setf pending nil))
                 ((#\} #\]) (decf depth) (setf pending nil))
                 (#\, (setf pending nil))
                 (#\: (when (and (= depth 1) (equal pending key))
                        (let* ((start (position-if-not (lambda (byte) (member byte '(32 9 10 13)))
                                                       octets :start (1+ i)))
                               (end (and start
                                         (if (= (aref octets start) (char-code #\"))
                                             (1+ (top-level-string-end octets (1+ start)))
                                             (or (position-if (lambda (byte)
                                                                (member byte (mapcar #'char-code
                                                                                     '(#\, #\} #\Space #\Tab #\Newline #\Return))))
                                                              octets :start start)
                                                 (length octets))))))
                          (return (values start end))))
                    (setf pending nil))))))

(defun top-level-string-end (octets start &aux (escaped nil))
  "The index of the quote that closes the JSON string whose text begins at START."
  (loop for i from start below (length octets)
        for byte = (aref octets i)
        do (cond (escaped (setf escaped nil))
                 ((= byte (char-code #\\)) (setf escaped t))
                 ((= byte (char-code #\")) (return i)))
        finally (return (length octets))))

(defun budget-thinking-p (octets)
  "Whether the request OCTETS think on a token budget. Such a request cannot
be repeated with one output token: the budget must stay under max_tokens,
and the cache is keyed on it."
  (multiple-value-bind (start end) (top-level-value-span octets "thinking")
    (declare (ignore end))
    ;; thinking's value is an object, which the span does not take: look for
    ;; its budget_tokens member instead, right after the key
    (and start
         (search (sb-ext:string-to-octets "\"budget_tokens\"" :external-format :utf-8) octets
                 :start2 start :end2 (or (position (char-code #\}) octets :start start) start))
         t)))

(defun warming-request (octets)
  "The request OCTETS with max_tokens 1, everything else byte for byte, or
NIL when a refresh cannot repeat it: no cache_control marker, no top-level
max_tokens, or thinking on a token budget."
  (when (and (cache-control-ttls octets) (not (budget-thinking-p octets)))
    (multiple-value-bind (start end) (top-level-value-span octets "max_tokens")
      (when (and start end)
        (concatenate 'nlk:octets (subseq octets 0 start)
                     (sb-ext:string-to-octets "1" :external-format :utf-8)
                     (subseq octets end))))))

;;; --- the policy -----------------------------------------------------------

(defun cache-warming-mode ()
  "The shared config's cache_warming.mode: \"idle\", \"streaming\" or \"off\"."
  (or (ignore-errors
       (getf (nlk:section-settings (nlk:find-section '("cache_warming"))
                                   (json-value (read-shared-config) :object "cache_warming"))
             :mode))
      "idle"))

(defun cache-warming-delay (ttl &optional (age 0))
  "Seconds from now that a cache entry living TTL seconds, read AGE seconds
ago, is refreshed, or NIL when what it has left is too brief to."
  (when (> (- ttl age) *cache-warming-margin-seconds*)
    (max 1 (floor (- (min (* ttl *cache-warming-delay-fraction*)
                          (- ttl *cache-warming-margin-seconds*))
                     age)))))

(defun cache-warming-saving (price prompt-tokens phase)
  "The US dollars a refresh of a PROMPT-TOKENS prompt is expected to save in
PHASE, under PRICE (MODEL-PRICE): the write the next round avoids, weighed by
the chance it comes in time, less the refresh's own read and output token.
NIL without a price or a prompt."
  (when (and price (plusp (or prompt-tokens 0)))
    (let ((read (round-cost price :cached-input-tokens prompt-tokens))
          (write (round-cost price :cache-write-tokens prompt-tokens))
          (refresh (round-cost price :cached-input-tokens prompt-tokens :output-tokens 1)))
      (- (* (getf *cache-warming-continuation* phase) (max 0 (- write read))) refresh))))

;;; --- arming ---------------------------------------------------------------

(defun disarm-cache-warmer (session-id &optional warmer)
  "Take SESSION-ID's warmer down -- only WARMER, when given and still the
session's -- its timer unscheduled."
  (bt2:with-lock-held (*cache-warming-lock*)
    (let ((armed (gethash session-id *cache-warmers*)))
      (when (and armed (or (null warmer) (eq armed warmer)))
        (when (warmer-timer armed)
          (ignore-errors (sb-ext:unschedule-timer (warmer-timer armed))))
        (remhash session-id *cache-warmers*)))))

(defun schedule-cache-warmer (warmer seconds)
  "Fire WARMER SECONDS from now, on a thread of its own."
  (let ((timer (sb-ext:make-timer (lambda () (fire-cache-warmer warmer))
                                  :thread t :name "nodecode-cache-warming")))
    (setf (warmer-timer warmer) timer)
    (sb-ext:schedule-timer timer seconds)))

(defun arm-cache-warming (&key session-id turn lane context request-json usage provider model sent-ms)
  "After a round's request went out and answered: arm SESSION-ID's warmer to
repeat REQUEST-JSON on LANE with CONTEXT before its cache entry expires,
replacing the one an earlier round armed. SENT-MS, the internal real time in
milliseconds the request went out (ELAPSED-MS 0), is when the entry was read;
without it, now. A request that placed no breakpoint, that cannot be repeated
(WARMING-REQUEST), or whose round outlived its entry leaves the session
unarmed."
  (when session-id
    (let* ((body (and (typep request-json 'nlk:octets) usage lane (warming-request request-json)))
           (ttl (and body (reduce #'min (cache-control-ttls request-json))))
           (prompt (and usage (+ (or (provider-usage-input-tokens usage) 0)
                                 (or (provider-usage-cached-input-tokens usage) 0)
                                 (or (provider-usage-cache-write-tokens usage) 0))))
           (age (if (integerp sent-ms) (/ (max 0 (- (elapsed-ms 0) sent-ms)) 1000) 0))
           (delay (and ttl (cache-warming-delay ttl age))))
      (disarm-cache-warmer session-id)
      (if (and body delay (plusp prompt))
          (let ((now (get-universal-time))
                ;; read before the lock: the store answers on its own
                (selection (ignore-errors
                            (multiple-value-list (nlk:session-model-selection session-id)))))
            (tally-cache-warming :armed)
            (bt2:with-lock-held (*cache-warming-lock*)
              (let ((warmer (make-cache-warmer :session-id session-id :turn turn :lane lane :context context
                                               :body body :provider provider :model model
                                               :selection selection :ttl ttl
                                               :prompt-tokens prompt :armed-at now :refreshed-at now)))
                (setf (gethash session-id *cache-warmers*) warmer)
                (schedule-cache-warmer warmer delay)
                warmer)))
          (progn
            (tally-cache-warming (cond ((not (typep request-json 'nlk:octets)) :unarmed-no-request)
                                       ((not (and usage (plusp prompt))) :unarmed-no-usage)
                                       ((null body) :unarmed-unrepeatable)
                                       (t :unarmed-outlived)))
            nil)))))

(defmacro with-round-in-flight ((session-id) &body body)
  "Run BODY counted as one of SESSION-ID's rounds on the wire: a warmer that
comes due meanwhile waits, since the round reads the cached prefix itself."
  (let ((id (gensym "SESSION")))
    `(let ((,id ,session-id))
       (when ,id (bt2:with-lock-held (*cache-warming-lock*) (incf (gethash ,id *rounds-in-flight* 0))))
       (unwind-protect (progn ,@body)
         (when ,id
           (bt2:with-lock-held (*cache-warming-lock*)
             (when (<= (decf (gethash ,id *rounds-in-flight* 1)) 0)
               (remhash ,id *rounds-in-flight*))))))))

;;; --- firing ---------------------------------------------------------------

(defun cache-warming-phase (warmer)
  ":STREAMING while the turn that sent WARMER's round is still open, else :IDLE."
  (if (ignore-errors (turn-still-open-p (warmer-turn warmer))) :streaming :idle))

(defun cache-warming-moved-p (warmer)
  "True when WARMER's session picked a model since its round went out: its
pick names one that is neither the round's own nor the pick it had then."
  (multiple-value-bind (provider model)
      (ignore-errors (nlk:session-model-selection (warmer-session-id warmer)))
    (and model
         (not (and (equal provider (warmer-provider warmer))
                   (equal model (warmer-model warmer))))
         (not (equal (list provider model) (warmer-selection warmer))))))

(defun cache-warming-verdict (warmer &optional (now (get-universal-time)))
  "=> (values ACTION PHASE SAVING REASON): what WARMER does now -- :WARM, :WAIT
(a round is on the wire) or :STOP -- in PHASE, expecting SAVING dollars;
REASON names a :STOP's cause: :STOP-OFF, :STOP-SETTLED (streaming mode, the
turn ended), :STOP-AGED, :STOP-MOVED (the session picked another model) or
:STOP-UNPROFITABLE."
  (let* ((phase (cache-warming-phase warmer))
         (mode (cache-warming-mode))
         (saving (cache-warming-saving (ignore-errors (model-price (warmer-model warmer) (warmer-provider warmer)))
                                       (warmer-prompt-tokens warmer) phase))
         (reason (cond ((equal mode "off") :stop-off)
                       ((and (equal mode "streaming") (eq phase :idle)) :stop-settled)
                       ((> (- now (warmer-armed-at warmer)) (getf *cache-warming-max-age-seconds* phase))
                        :stop-aged)
                       ((plusp (gethash (warmer-session-id warmer) *rounds-in-flight* 0)) nil)
                       ((cache-warming-moved-p warmer) :stop-moved)
                       ((or (null saving) (< saving *cache-warming-minimum-saving*)) :stop-unprofitable))))
    (values (cond (reason :stop)
                  ((plusp (gethash (warmer-session-id warmer) *rounds-in-flight* 0)) :wait)
                  (t :warm))
            phase saving reason)))

(defun refresh-prompt-cache (warmer)
  "Send WARMER's request once, max_tokens 1, on its own lane and context, and
record what it cost as a side call of its session, purpose cache_warming.
=> (values USAGE FINISH-REASON)."
  ;; On a timer thread, whose bindings are the image's: the target rebound to
  ;; the round's, as CALL-PROVIDER bound it around the lane. Never the round's
  ;; turn: a refresh is no round of it, and records nothing in its transcript.
  (multiple-value-bind (message usage finish-reason)
      (let ((*replay-request-json* (warmer-body warmer))
            (*provider* (warmer-provider warmer))
            (*model* (warmer-model warmer)))
        (funcall (warmer-lane warmer) (warmer-context warmer) :on-part nil))
    (declare (ignore message))
    (record-side-call "cache_warming" (warmer-session-id warmer)
                      (compiled-turn-context-provider-config (warmer-context warmer))
                      usage finish-reason nil)
    (values usage finish-reason)))

(defun cache-warming-failure-text (condition)
  "CONDITION as the serve log reads a failed refresh: its type, and for a
provider's refusal its status and the provider's own words, clipped. Never
the condition printed whole: a Lisp error can print the context it was handed."
  (if (typep condition 'provider-error)
      (format nil "~(~a~)~@[ ~d~]: ~a" (type-of condition) (ignore-errors (provider-error-status condition))
              (nlk:clip (substitute #\Space #\Newline (or (ignore-errors (provider-error-detail condition)) ""))
                        200))
      (format nil "~(~a~)" (type-of condition))))

(defun cache-warming-failed (warmer condition)
  "Stand WARMER down after its refresh signalled CONDITION, and say so: the
tally, the newest failure, a line on the serve log."
  ;; Not retried: the next real round arms again. Nothing here may signal: a
  ;; timer thread has no handler above this one.
  (ignore-errors
   (let ((text (cache-warming-failure-text condition)))
     (tally-cache-warming :failed)
     (setf *cache-warming-last-failure*
           (list :at (get-universal-time) :session-id (warmer-session-id warmer)
                 :provider (warmer-provider warmer) :model (warmer-model warmer) :error text))
     (format *error-output* "~&;; cache warming: the refresh of session ~a on ~a/~a failed, ~
                             its warmer stands down until the next round (~a)~%"
             (warmer-session-id warmer) (warmer-provider warmer) (warmer-model warmer) text)
     (note-phase "cache-warming failed session=~a ~a" (warmer-session-id warmer) text)))
  (ignore-errors (disarm-cache-warmer (warmer-session-id warmer) warmer)))

(defun fire-cache-warmer (warmer &aux (session-id (warmer-session-id warmer)))
  "WARMER's timer: refresh its session's prompt cache when that pays, then
schedule the next refresh; stop when it no longer does."
  (handler-case
      (when (eq warmer (gethash session-id *cache-warmers*))
        (multiple-value-bind (action phase saving reason) (cache-warming-verdict warmer)
          (declare (ignore saving))
          (ecase action
            (:stop
             (tally-cache-warming reason)
             (note-phase "cache-warming stop session=~a ~(~a~) phase=~(~a~)" session-id reason phase)
             (disarm-cache-warmer session-id warmer))
            ;; The round on the wire reads the prefix itself; look again
            ;; soon. When it lands it arms a warmer of its own, and this one
            ;; is no longer the session's; when it fails, the entry it read
            ;; at its start is still fresh enough to refresh.
            (:wait
             (tally-cache-warming :waited)
             (schedule-cache-warmer warmer (min *cache-warming-wait-seconds*
                                                (cache-warming-delay (warmer-ttl warmer)))))
            (:warm
             (let ((started (get-internal-real-time)))
               (refresh-prompt-cache warmer)
               (tally-cache-warming :refreshed)
               (incf (warmer-refreshes warmer))
               (setf (warmer-refreshed-at warmer) (get-universal-time))
               (note-phase "cache-warming refreshed session=~a phase=~(~a~) n=~d"
                           session-id phase (warmer-refreshes warmer))
               ;; the refresh read the entry as it went out, not as it ended
               (let ((next (cache-warming-delay (warmer-ttl warmer) (/ (elapsed-ms started) 1000))))
                 (unless (bt2:with-lock-held (*cache-warming-lock*)
                           (when (and next (eq warmer (gethash session-id *cache-warmers*)))
                             (schedule-cache-warmer warmer next)
                             t))
                   (disarm-cache-warmer session-id warmer))))))))
    (error (condition) (cache-warming-failed warmer condition))))
