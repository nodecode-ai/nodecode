;;;; acp.lisp --- `nodecode acp': the organism as an agent an ACP client runs.
;;;; Evolved package.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; Zed, JetBrains and every other Agent Client Protocol client run an agent
;;;; as a process speaking JSON-RPC 2.0 on its stdio, one message a line
;;;; (agentclientprotocol.com). `nodecode acp' is that process for this home's
;;;; organism. Like `nodecode rpc' it carries no second engine: it finds the
;;;; organism serving the store, or starts one it fronts, and every session
;;;; the client opens is a gateway session that the TUI, the web page and the
;;;; channels see too.
;;;;
;;;; Each session the client opens rides a link of its own -- a gateway
;;;; WebSocket subscribed to that session alone, as the session's shell -- so
;;;; one session's replay never crosses another's. What the gateway sends
;;;; becomes session/update notifications: streamed text and thinking as
;;;; message and thought chunks, a tool call's start and result as tool_call
;;;; and tool_call_update, the title as session_info_update, another
;;;; client's prompt in the same session as a user message, and a question the
;;;; organism puts to whoever watches (the guard's ask) as a
;;;; session/request_permission. A session/prompt is a start_turn admitted by
;;;; core's durable turn queue, and session/cancel cancels the active turn and
;;;; withdraws queued prompts. Protocol wire differences live behind the
;;;; ACP-WIRE-* generic functions specialized on :V1 (and later :V2).
;;;;
;;;; The organism may go while the client stays -- the shell that started it
;;;; quits, an update restarts it, it crashes. A link the gateway let go is
;;;; attached again to whatever serves the store next, started here when
;;;; nothing does, and resumed past the newest fact it read: a running prompt
;;;; is answered once the turn, resumed on the next boot, ends. stdin's end
;;;; lets go of an organism this process started, as `nodecode rpc' does.

(in-package #:nodecode.evolved)

(defparameter +acp-protocol-version+ 1
  "The baseline Agent Client Protocol version this agent speaks.")

(defparameter *acp-reattach-seconds* 60
  "How long a link the gateway let go looks for the organism serving next --
one restarting after an update included -- before its prompts fail.")

(defparameter *acp-session-page* 100
  "How many sessions one session/list page carries.")

(defparameter *acp-tool-output-chars* 100000
  "The longest tool result a tool_call_update carries whole; past it, its
head, saying how much was left out.")

(defstruct (acp-agent (:copier nil))
  "One ACP client's agent: its stdout, the gateway it reaches, its sessions."
  (output *standard-output*)
  (output-lock (bt2:make-lock :name "acp-output") :read-only t)
  (lock (bt2:make-lock :name "acp-state") :read-only t)
  (port nil)
  (token nil)
  ;; The process the client's agent runs in, as its links' subscribe says
  ;; it: the organism holds the MCP servers this agent hands its sessions as
  ;; this process's, and drops them once its last link closes.
  (pid (sb-posix:getpid) :read-only t)
  ;; Configured protocol mode (:AUTO, :V1, or :V2) and the integer version
  ;; negotiated during initialize.
  (protocol-mode :auto)
  (protocol-version +acp-protocol-version+)
  ;; Finds the port the organism serving the store publishes, starting one
  ;; when none does, by a deadline: NIL past it (STORE-ORGANISM-PORT).
  (find-port nil)
  (sessions (make-hash-table :test #'equal) :read-only t)
  ;; Our requests to the client still waiting for its answer: id -> (SESSION QUESTION-ID CHOICES).
  (asked (make-hash-table :test #'equal) :read-only t)
  (next-id 0)
  (reattaching nil)
  ;; Whether the client said initialize, and whether any non-initialize
  ;; request was already dispatched (repeat initialize is refused once seen).
  (initialized nil)
  (other-request-seen nil)
  ;; Cached /api/gateway/models rows (invalidated on model_changed and reattach)
  ;; so ACP-USAGE-UPDATE does not re-fetch the model catalog every turn.
  (models-cache nil)
  (models-cached-p nil)
  (done (bt2:make-semaphore :name "acp-done") :read-only t)
  (outcome nil))

(nlk:access (agent acp-agent))

(defstruct (acp-prompt-entry (:copier nil))
  "One session/prompt admitted to or queued in core's durable turn queue."
  (id nil)
  (command nil)
  (turn nil)
  ;; :SUBMITTING, :RUNNING, :QUEUED, or :SLASH.
  (state :submitting)
  (cancelled nil)
  (usage nil)
  (message-id nil)
  (text "")
  (idempotency-key nil))

(nlk:access (entry acp-prompt-entry))

(defstruct (acp-session (:copier nil))
  "One session the client opened, and the link it rides."
  (id "" :type string)
  (cwd nil)
  (ws nil)
  ;; :ATTACHING, :ATTACHED, :LOST (the gateway let go; a reattach is due) or :CLOSED.
  (link :attaching)
  (cursor nil)
  ;; How the next whole replay is read: :HISTORY, sent as updates (session/load);
  ;; :QUIET, read for its cursor alone (session/new, session/resume, a resync).
  (replay :quiet)
  ;; The id of the session/load or session/resume answered once its replay ends.
  (opening nil)
  ;; Prompts in flight or parked in core's durable queue, oldest first.
  ;; Protected by AGENT.LOCK.
  (prompts '())
  ;; The turns this agent started, and their commands: their input is the
  ;; client's own prompt, never sent back to it as an external message.
  (turns '())
  (commands '())
  ;; What the round in flight streamed since the fact that seats it: the
  ;; message's text and its thinking, so the completed message sends only
  ;; what was not streamed.
  (said "")
  (thought "")
  ;; Whether a turn ever ran here: a session not yet begun takes its model
  ;; and effort on its first start_turn (PICK), one begun through its routes.
  (begun nil)
  (pick nil)
  ;; Cached provider name from /api/gateway/target (invalidated on model_changed).
  (provider nil)
  ;; Turn ids recorded out-of-band (disposition "recorded", e.g. reflection
  ;; recaps): suppressed on ACP streams and history replays so background
  ;; reflections never emit unsolicited messages outside a prompt turn.
  (recorded-turns (make-hash-table :test #'equal) :read-only t)
  ;; v2 streaming message ids (protected by AGENT.LOCK), foreground state,
  ;; replayFrom marker, and per-session idempotencyKey -> messageId cache.
  (message-id nil)
  (thought-id nil)
  (v2-state "idle")
  (opening-replay nil)
  (idempotency (make-hash-table :test #'equal) :read-only t)
  ;; Question id -> the session/request_permission id it went out as.
  (questions (make-hash-table :test #'equal) :read-only t)
  ;; The calls opened and not yet closed: call id -> (TOOL-NAME . ARGUMENTS),
  ;; what the call's result is classified by, and what a turn's end fails.
  (calls (make-hash-table :test #'equal) :read-only t)
  ;; The config options and the slash commands the client was last given,
  ;; as JSON text.
  (told-config nil)
  (told-commands nil)
  ;; The MCP servers the client handed the session, ACP McpServer objects as
  ;; it sent them: the organism holds them in memory alone, so they are sent
  ;; again after a reattach.
  (mcp-servers '()))

(nlk:access (session acp-session))

;;; --- protocol version selection ---------------------------------------------

(defun acp-resolve-protocol-mode (&optional cli-value)
  "Resolve the configured ACP protocol mode from CLI-VALUE, then
NODECODE_ACP_PROTOCOL, defaulting to :AUTO."
  (let ((raw (or cli-value (uiop:getenv "NODECODE_ACP_PROTOCOL") "auto")))
    (cond ((or (null raw) (equal raw "") (eq raw :auto) (equal raw "auto")) :auto)
          ((or (eq raw :v1) (eql raw 1) (equal raw "1")) :v1)
          ((or (eq raw :v2) (eql raw 2) (equal raw "2")) :v2)
          (t (error "unsupported ACP protocol mode ~s: expected auto, 1, or 2" raw)))))

(defun acp-supported-versions (mode)
  "The sorted list of ACP protocol versions this agent offers under MODE."
  (ecase mode
    (:auto (list 1 2))
    (:v1 (list 1))
    (:v2 (list 2))))

(defun acp-protocol-key (agent)
  "The CLOS dispatch key (:V1 or :V2) for AGENT's negotiated protocol version."
  (if (eql 2 agent.protocol-version) :v2 :v1))

(defun acp-negotiate-version (agent params)
  "Validate initialize PARAMS and return the negotiated protocolVersion integer.
Refuses repeat initialize after another request (-32600), non-integer or
out-of-range protocolVersion (-32602), or no compatible version (-32022)."
  (when agent.other-request-seen
    (acp-refuse -32600 "initialize cannot be repeated after another request"))
  (let ((requested (gethash "protocolVersion" params)))
    (unless (and (integerp requested) (<= 0 requested 65535))
      (acp-refuse -32602 "protocolVersion must be an integer between 0 and 65535"))
    (let* ((supported (acp-supported-versions agent.protocol-mode))
           (compatible (remove-if (lambda (v) (> v requested)) supported)))
      (unless compatible
        (error 'acp-refusal
               :code -32022
               :message (format nil "protocolVersion ~d is not supported" requested)
               :data (json-object "requested" requested
                                  "supported" (coerce supported 'vector))))
      (let* ((selected (apply #'max compatible))
             ;; Shape guard: a v1 peer that sends protocolVersion >= 2 with
             ;; only v1 clientCapabilities (no v2 info/capabilities) stays on v1.
             (has-v2-shape (or (hash-table-p (gethash "info" params))
                               (hash-table-p (gethash "capabilities" params))))
             (has-v1-only (and (hash-table-p (gethash "clientCapabilities" params))
                               (not has-v2-shape))))
        (if (and (eql selected 2) has-v1-only (member 1 supported))
            1
            selected)))))

;;; --- the wire ---------------------------------------------------------------

(define-error acp-refusal (error) (code message (data :initform nil))
  (:report "~a" message)
  (:documentation "A request refused with a JSON-RPC error: CODE, MESSAGE, and
DATA, the error's data object when it has one."))

(defun acp-refuse (code control &rest arguments)
  "Refuse the request being answered: CODE and the formatted message."
  (error 'acp-refusal :code code :message (apply #'format nil control arguments)))

(defun acp-refuse-unknown (session-id control &rest arguments)
  "Refuse the request: SESSION-ID names no session to act on (-32002,
resource not found), the error's data naming it as ACP asks."
  (error 'acp-refusal :code -32002 :message (apply #'format nil control arguments)
                      :data (json-object "sessionId" session-id)))

(defun acp-write (agent object)
  "One JSON-RPC message, OBJECT, to the client: one line on stdout."
  (let ((text (encode-json-object object)))
    (handler-case (bt2:with-lock-held (agent.output-lock)
                    (write-line text agent.output)
                    (finish-output agent.output))
      (error (condition) (acp-end agent (format nil "stdout: ~a" condition))))))

(defun acp-respond (agent id result)
  "Answer request ID with RESULT (an object; NIL is the empty one)."
  (acp-write agent (json-object "jsonrpc" "2.0" "id" id
                                "result" (or result (make-hash-table :test #'equal)))))

(defun acp-respond-error (agent id code message &optional data)
  "Answer request ID with the JSON-RPC error CODE, MESSAGE, and DATA when given."
  (acp-write agent (json-object "jsonrpc" "2.0" "id" (if (null id) :null id)
                                "error" (json-object "code" code "message" message
                                                     :opt "data" data))))

(defun acp-notify (agent method params)
  "Send the client the notification METHOD with PARAMS."
  (acp-write agent (json-object "jsonrpc" "2.0" "method" method "params" params)))

(defun acp-request (agent method params &optional context)
  "Send the client the request METHOD with PARAMS, its answer awaited under
CONTEXT (ACP-ANSWERED). => the request's id."
  (let ((id (bt2:with-lock-held (agent.lock)
              (let ((id (format nil "nodecode-~d" (incf agent.next-id))))
                (setf (gethash id agent.asked) context)
                id))))
    (acp-write agent (json-object "jsonrpc" "2.0" "id" id "method" method "params" params))
    id))

(defun acp-update (agent session update)
  "One session/update of SESSION carrying UPDATE."
  (acp-notify agent "session/update" (json-object "sessionId" session.id "update" update)))

(defun acp-text-block (text)
  (json-object "type" "text" "text" text))

(defun acp-chunk (agent session kind text &key message-id)
  "TEXT as a chunk of KIND (\"agent_message_chunk\" and the like), when it says anything."
  (acp-wire-chunk (acp-protocol-key agent) agent session kind text :message-id message-id))

(defun acp-end (agent why)
  "End AGENT: WHY is :EOF (stdin closed) or the reason it could not go on."
  (bt2:with-lock-held (agent.lock)
    (unless agent.outcome
      (setf agent.outcome why)
      (bt2:signal-semaphore agent.done))))

;;; --- the gateway's control routes -------------------------------------------

(defun acp-http (agent method path &optional body)
  "One control call to the gateway AGENT reaches. A refusal is an
ACP-REFUSAL carrying the route's own words."
  (handler-case (gateway-http-session-request agent.port method path body agent.token)
    (gateway-http-error (refusal)
      (acp-refuse (if (eql 404 (gateway-http-error-status refusal)) -32002 -32603)
                  "~a" (or (gateway-http-error-detail refusal) refusal)))
    (error (condition)
      (acp-refuse -32603 "the organism did not answer: ~a" condition))))

(defun acp-session-path (session-id &optional op)
  (format nil "/api/gateway/sessions/~a~@[/~a~]"
          (quri:url-encode session-id) op))

(defun acp-model-value (provider model)
  "The config value naming PROVIDER's MODEL."
  (format nil "~a/~a" provider model))

(defun acp-split-model-value (value)
  "VALUE, a model config value, as (values PROVIDER MODEL): a provider id
never holds a slash, a model id may."
  (let ((slash (position #\/ value)))
    (if (and slash (plusp slash) (< slash (1- (length value))))
        (values (subseq value 0 slash) (subseq value (1+ slash)))
        (acp-refuse -32602 "~s names no model: the value is PROVIDER/MODEL" value))))

(defun acp-invalidate-models-cache (agent)
  "Drop AGENT's cached /api/gateway/models rows so the next read refreshes."
  (bt2:with-lock-held (agent.lock)
    (setf agent.models-cached-p nil
          agent.models-cache nil)))

(defun acp-models-rows (agent &key refresh)
  "The organism's model catalog rows as a vector, cached on AGENT until
REFRESH or a model_changed / reattach invalidation."
  (or (unless refresh
        (bt2:with-lock-held (agent.lock)
          (when agent.models-cached-p agent.models-cache)))
      (let* ((catalog (ignore-errors (acp-http agent :get "/api/gateway/models")))
             (rows (or (json-value catalog :array "models") #())))
        (when catalog
          (bt2:with-lock-held (agent.lock)
            (setf agent.models-cache rows
                  agent.models-cached-p t)))
        rows)))

(defun acp-target (agent session)
  "The target SESSION's next turn binds, as GET /api/gateway/target answers,
or NIL when the organism cannot say. Caches SESSION.PROVIDER when present."
  (let ((target (ignore-errors
                 (acp-http agent :get (format nil "/api/gateway/target?session_id=~a"
                                              (quri:url-encode session.id))))))
    (when-let (provider (json-value target :string "provider"))
      (setf session.provider provider))
    target))

(defun acp-config-options-data (agent session)
  "Gather SESSION's target and grouped model catalog for wire formatting:
=> (VALUES PROVIDER MODEL GROUPS ORDER EFFORTS EFFORT)."
  (let* ((target (acp-target agent session))
         (pick session.pick)
         (provider (or (getf pick :provider) (json-value target :string "provider")))
         (model (or (getf pick :model) (json-value target :string "model")))
         (rows (acp-models-rows agent :refresh t))
         (groups (make-hash-table :test #'equal))
         (order '()))
    (loop for row across rows
          for p = (json-value row :text "provider")
          for m = (json-value row :text "model")
          when (and p m)
            do (unless (gethash p groups) (push p order))
               (push (json-object "value" (acp-model-value p m)
                                  "name" (or (json-value row :text "name") m))
                     (gethash p groups)))
    (when (and provider model
               (notany (lambda (option) (equal (gethash "value" option) (acp-model-value provider model)))
                       (gethash provider groups)))
      (unless (gethash provider groups) (push provider order))
      (push (json-object "value" (acp-model-value provider model) "name" model)
            (gethash provider groups)))
    (values provider model groups (sort order #'string-lessp)
            (coerce (or (json-value target :array "efforts") #()) 'list)
            (or (getf pick :effort) (json-value target :string "effort")))))

(defun acp-config-options (agent session)
  "SESSION's model and reasoning effort as ACP config options."
  (acp-wire-config-options (acp-protocol-key agent) agent session))

(defparameter +acp-unlisted-commands+ '("clear" "undo" "redo")
  "The slash commands left out of the list a client offers: each moves the
session's head, and a client has no way to be told its transcript no longer
stands -- an editor's own new thread is its fresh start. Typed, they still run.")

(defun acp-slash-catalog (agent)
  "The slash commands the organism runs for a client, as ACP available
commands, every one of them."
  (let ((catalog (ignore-errors (acp-http agent :get "/api/gateway/slash"))))
    (map 'list
         (lambda (entry)
           (json-object "name" (string-left-trim "/" (json-value entry :string "name"))
                        "description" (or (json-value entry :string "description") "")))
         (remove-if-not (lambda (entry) (json-value entry :text "name"))
                        (or (json-value catalog :array "commands") #())))))

(defun acp-available-commands (agent)
  "The slash commands a client offers its person, shaped for AGENT's protocol."
  (acp-wire-available-commands (acp-protocol-key agent) agent))

(defun acp-slash-command-p (agent text)
  "Whether TEXT, a prompt, runs one of the organism's slash commands."
  (let ((name (and (plusp (length text)) (char= #\/ (char text 0))
                   (subseq text 1 (position-if (lambda (c) (member c '(#\Space #\Tab #\Newline))) text)))))
    (and (plusp (length name))
         (find name (acp-slash-catalog agent)
               :key (lambda (command) (gethash "name" command)) :test #'string=))))

;;; --- the links --------------------------------------------------------------

(defun acp-subscribe (agent session ws)
  "Subscribe WS to SESSION alone, answering the organism's questions,
resumed past the newest fact read when one was, as AGENT's process."
  (send-gateway-command
   ws :set-session-subscriptions
   (json-object "subscriptions" (vector (json-object "session_id" session.id
                                                     :opt "cursor" session.cursor))
                "answers" t
                "pid" agent.pid)))

(defun acp-attach (agent session)
  "Open SESSION's link to the gateway AGENT reaches: handshake, subscribe,
and return once attached. A gateway that is not there is GATEWAY-UNREACHED."
  (let* ((ws (gateway-client agent.port agent.token))
         (ready (bt2:make-semaphore :name "acp-attached"))
         (state (list nil)))
    (wsd:on :message ws
            (lambda (message)
              (if (eq (car state) :attached)
                  (handler-case (acp-on-frame agent session message)
                    (error (condition)
                      (format *error-output* "nodecode acp: a frame of ~a: ~a~%" session.id condition)))
                  (handler-case
                      (let ((frame (nlk:decode-sync-message message)))
                        (case (nlk:sync-message-type frame)
                          (:gateway-connect-challenge
                           (answer-gateway-challenge ws frame "acp" agent.token))
                          (:gateway-connect-ack
                           (setf (car state) :attached)
                           (acp-subscribe agent session ws)
                           (bt2:signal-semaphore ready))
                          (:gateway-connect-rejected
                           (setf (car state) (or (gethash "message" (nlk:sync-message-payload frame))
                                                 "the gateway refused the connection"))
                           (bt2:signal-semaphore ready))))
                    (error (condition)
                      (setf (car state) (princ-to-string condition))
                      (bt2:signal-semaphore ready))))))
    (wsd:on :close ws
            (lambda (&key reason &allow-other-keys)
              (if (eq (car state) :attached)
                  (acp-link-lost agent session ws reason)
                  (progn (setf (car state) (format nil "the gateway closed the connection~@[: ~a~]"
                                                   (and (plusp (length reason)) reason)))
                         (bt2:signal-semaphore ready)))))
    (setf session.ws ws)
    (handler-case (wsd:start-connection ws)
      (error (condition) (setf (car state) (princ-to-string condition))))
    (when (null (car state))
      (bt2:wait-on-semaphore ready :timeout *rpc-attach-seconds*))
    (unless (eq (car state) :attached)
      (ignore-errors (nlk:sever-websocket ws))
      (error 'gateway-unreached :port agent.port
                                :why (or (car state) "the gateway never answered the handshake")))
    (bt2:with-lock-held (agent.lock)
      (if (eq session.link :closed)
          (ignore-errors (nlk:sever-websocket ws))
          (setf session.link :attached)))
    session))

(defun acp-detach (session)
  "Let go of SESSION's link for good."
  (let ((ws (shiftf session.ws nil)))
    (setf session.link :closed)
    (when ws (ignore-errors (nlk:sever-websocket ws)))))

(defun acp-link-lost (agent session ws why)
  "The gateway let go of SESSION's link WS: attach it again to whatever
serves next, unless the session was closed or the link replaced."
  (when (bt2:with-lock-held (agent.lock)
          (when (and (eq ws session.ws) (eq session.link :attached))
            (setf session.link :lost)
            t))
    (format *error-output* "nodecode acp: the organism let go of ~a~@[ (~a)~]; attaching again~%"
            session.id (and (plusp (length why)) why))
    (acp-reattach agent)))

(defun acp-reattach (agent)
  "Attach every lost link again, to the organism serving the store now --
started here when none does -- each resumed past the newest fact it read.
When none serves within *ACP-REATTACH-SECONDS*, the prompts in flight fail
and the agent ends."
  (when (bt2:with-lock-held (agent.lock)
          (unless agent.reattaching (setf agent.reattaching t)))
    (spawn "acp-reattach"
      (with-cleanup ((bt2:with-lock-held (agent.lock) (setf agent.reattaching nil)))
        (let ((deadline (deadline-after *acp-reattach-seconds*)))
          (loop
            (let ((lost (bt2:with-lock-held (agent.lock)
                          (loop for session being the hash-values of agent.sessions
                                when (eq session.link :lost) collect session))))
              (when (null lost) (return))
              (let ((port (and agent.find-port (funcall agent.find-port deadline))))
                (when (null port)
                  (acp-give-up agent lost "no organism serves this home any more")
                  (return))
                (setf agent.port port)
                (acp-invalidate-models-cache agent)
                (dolist (session lost)
                  (handler-case (progn (acp-attach agent session)
                                       (acp-resend-mcp-servers agent session))
                    (gateway-unreached ()
                      (bt2:with-lock-held (agent.lock)
                        (unless (eq session.link :closed) (setf session.link :lost))))))
                (when (>= (get-internal-real-time) deadline)
                  (acp-give-up agent (remove :attached lost :key #'acp-session-link)
                               "the organism could not be reached again")
                  (return))
                (sleep 0.05)))))))))

(defun acp-resend-mcp-servers (agent session)
  "Hand the organism SESSION's MCP servers again, when the client handed it
any: one that restarted holds none. A refusal is said on stderr, and the
session goes on without them."
  (when-let (servers session.mcp-servers)
    (handler-case (acp-send-mcp-servers agent session.id servers)
      (error (condition)
        (format *error-output* "nodecode acp: the MCP servers of ~a were not handed again: ~a~%"
                session.id condition)))))

(defun acp-give-up (agent sessions why)
  "SESSIONS lost their organism for good: their prompts fail with WHY, and
the agent ends."
  (dolist (session sessions)
    (let ((entries (bt2:with-lock-held (agent.lock)
                     (shiftf session.prompts '()))))
      (dolist (entry entries)
        (when entry.id
          (acp-respond-error agent entry.id -32603 why)))))
  (when sessions
    (acp-end agent why)))

;;; --- facts and frames -------------------------------------------------------

(defun acp-message-text (message)
  "The text of MESSAGE's content: a string, or an array of parts."
  (let ((content (json-value message :any "content")))
    (cond ((stringp content) content)
          ((vectorp content)
           (with-output-to-string (out)
             (loop for part across content
                   when (equal "text" (json-value part :string "type"))
                     do (write-string (or (json-value part :string "text") "") out))))
          (t ""))))

(defun acp-unsaid (said whole)
  "What of WHOLE was not yet sent, SAID being what was streamed of it: the
rest after it when WHOLE goes on from it, all of it when nothing streamed."
  (cond ((zerop (length said)) whole)
        ((uiop:string-prefix-p said whole) (subseq whole (length said)))
        (t "")))

;;; A call is told the way the transcript tells it (tool-summary.lisp): the
;;; same activity names its title (`Read src/x.lisp', `Ran just lint', the
;;; snippet's note when nothing known ran) and its ACP kind, as it opens from
;;; the snippet alone and again as it closes, once its receipts and its
;;; workspace diff say what it did. The diff rides the close as ACP diff
;;; content, a hunk a block, as the Claude and Codex adapters send theirs.

(defun acp-activity (name arguments &key metadata failed)
  "What the call of tool NAME with ARGUMENTS (its JSON text) did, as the
transcript reads it -- with METADATA, its result's receipts and workspace
diff -- or NIL when the transcript has no words for it. A classifier that
signals is said on stderr, and the call goes out unclassified."
  (handler-case (tool-arguments-activity name (or arguments "") :metadata metadata :error-p failed)
    (error (condition)
      (format *error-output* "nodecode acp: a ~a call went out unclassified: ~a~%" name condition)
      nil)))

(defun acp-call-kind (name activity)
  "The ACP tool kind of a call of tool NAME that did ACTIVITY."
  (if activity
      (case (activity-family activity)
        ((:read :list :image) "read")
        ((:search :recall) "search")
        (:fetch "fetch")
        ((:edit :write) "edit")
        (:command "execute")
        (t "other"))
      (cond ((search "search" name) "search")
            ((search "fetch" name) "fetch")
            (t "other"))))

(defun acp-call-title (name activity &key running)
  "The title of a call of tool NAME that did ACTIVITY: its words, RUNNING
in the present tense, else NAME."
  (let ((title (and activity (activity-title activity :running running))))
    (if (plusp (length title)) title name)))

(defun acp-absolute-path (session path)
  "PATH, as a call or the workspace diff spells a file, absolute: one
relative to SESSION's folder is joined to it."
  (let ((path (if (uiop:string-prefix-p "./" path) (subseq path 2) path)))
    (if (or (uiop:string-prefix-p "/" path) (uiop:string-prefix-p "~" path) (null session.cwd))
        path
        (uiop:native-namestring
         (merge-pathnames (uiop:parse-native-namestring path)
                          (uiop:ensure-directory-pathname (uiop:parse-native-namestring session.cwd)))))))

(defun acp-patch-hunks (patch)
  "PATCH, one file's git diff, as its hunks: (NEW-START OLD-TEXT NEW-TEXT)
each, the lines either side of the hunk reads, its context on both."
  (let ((hunks '()) (start nil) (old '()) (new '()))
    (flet ((close-hunk ()
             (when start
               (push (list start (format nil "~{~a~%~}" (reverse old)) (format nil "~{~a~%~}" (reverse new)))
                     hunks))))
      (dolist (line (uiop:split-string patch :separator '(#\Newline)))
        (cond ((uiop:string-prefix-p "@@" line)
               (close-hunk)
               (setf old '() new '()
                     start (or (ppcre:register-groups-bind ((#'parse-integer from)) ("^@@ -\\S+ \\+(\\d+)" line)
                                 from)
                               1)))
              ((null start))
              ((uiop:string-prefix-p "+" line) (push (subseq line 1) new))
              ((uiop:string-prefix-p "-" line) (push (subseq line 1) old))
              ((uiop:string-prefix-p " " line) (push (subseq line 1) old) (push (subseq line 1) new))))
      (close-hunk))
    (nreverse hunks)))

(defun acp-diff-files (session metadata)
  "The text files a call's result METADATA says it changed, from its
workspace diff, as (PATH CREATED DELETED HUNKS PATCH): PATH absolute, HUNKS
as ACP-PATCH-HUNKS reads its patch."
  (loop for file across (json-array metadata "workspace_diff" "files")
        for path = (json-value file :text "path")
        for patch = (json-value file :string "patch")
        when (and path patch)
          collect (list (acp-absolute-path session path)
                        (and (ppcre:scan "(?m)^--- /dev/null$" patch) t)
                        (and (ppcre:scan "(?m)^\\+\\+\\+ /dev/null$" patch) t)
                        (acp-patch-hunks patch)
                        patch)))

(defun acp-diff-binary-files (session metadata)
  "Binary files in METADATA's workspace_diff (no text patch) as (PATH CREATED DELETED)."
  (loop for file across (json-array metadata "workspace_diff" "files")
        for path = (json-value file :text "path")
        for patch = (json-value file :string "patch")
        when (and path (null patch) (json-value file :boolean "binary"))
          collect (list (acp-absolute-path session path)
                        (json-value file :boolean "created")
                        (json-value file :boolean "deleted"))))

(defun acp-diff-content (files)
  "FILES (ACP-DIFF-FILES) as ACP v1 diff content: a block a hunk, a new
file's old text null and a deleted one's new text empty."
  (loop for (path created deleted hunks) in files
        nconc (loop for (nil old new) in hunks
                    collect (json-object "type" "diff" "path" path
                                         "oldText" (if created :null old)
                                         "newText" (if deleted "" new)))))

(defun acp-locations (session activity files)
  "The files a call that did ACTIVITY is about, as ACP locations: those
FILES (ACP-DIFF-FILES) changed first, at their first hunk's line, then every
file its entries name. NIL when it names none."
  (let ((seen '()) (locations '()))
    (flet ((add (path line)
             (unless (member path seen :test #'string=)
               (push path seen)
               (push (json-object "path" path :opt "line" line) locations))))
      (loop for (path nil nil hunks) in files
            do (add path (first (first hunks))))
      (loop for (family source detail) in (and activity (activity-entries activity))
            when (and (stringp source) (plusp (length source))
                      (eq :path (getf (activity-family-plist family) :source)))
              do (add (acp-absolute-path session source)
                      (and (eq family :read) (stringp detail)
                           (ppcre:register-groups-bind ((#'parse-integer line)) ("^(\\d+)" detail) line)))))
    (when locations (coerce (nreverse locations) 'vector))))

(defun acp-shell-commands (name arguments metadata)
  "The shell commands a call of tool NAME with ARGUMENTS ran: what its
receipts say ran, with METADATA, else what its snippet spells."
  (let ((text (tool-argument-text arguments +tool-command-keys+)))
    (cond ((member name *shell-tool-names* :test #'equal) (and text (list text)))
          ((loop for (verb . source) in (receipt-calls metadata)
                 when (and (equal verb "sh") source) collect source))
          (t (loop for (verb . source) in (and text (ignore-errors (snippet-calls text)))
                   when (and (equal verb "sh") (stringp source)) collect source)))))

(defun acp-raw-input (name arguments &optional metadata)
  "A call's ARGUMENTS as the client is given them: the object they decode
to, with the shell commands it runs under \"command\", as ACP clients read a
command -- whatever its kind, since a `cat' the transcript reads as a read
still ran a command; the text when it is no object."
  (let ((decoded (ignore-errors (nlk:decode-json arguments))))
    (cond ((not (hash-table-p decoded)) arguments)
          (t (when-let (commands (acp-shell-commands name arguments metadata))
               (setf (gethash "command" decoded) (format nil "~{~a~^~%~}" commands)))
             decoded))))

(defun acp-tool-call (session payload &optional (version :v1))
  "The tool-start update a turn.tool_call_started PAYLOAD opens, the call
held in SESSION until its result closes it."
  (acp-wire-tool-started version session payload))

(defun acp-result-text (result)
  "RESULT, a tool's answer to the model, as a person reads it: without the
size line an eval's printed output opens with (`[text: 3 lines, 95
characters]'), which the model reads and an editor's output pane need not."
  (let ((newline (position #\Newline result)))
    (if (and newline (uiop:string-prefix-p "[text: " result) (char= #\] (char result (1- newline))))
        (subseq result (1+ newline))
        result)))

(defun acp-exit-code (result)
  "The exit status of the last shell command RESULT reports (`[exit 2]'), or NIL."
  (let ((code nil))
    (ppcre:do-register-groups ((#'parse-integer status)) ("\\[exit (-?\\d+)\\]" result)
      (setf code status))
    code))

(defun acp-tool-result (session payload &optional (version :v1))
  "The tool_call_update a turn.tool_result PAYLOAD closes its call with:
said again from what the call did -- its title, kind and files -- with the
diff of every file it changed ahead of its result."
  (let* ((id (or (json-value payload :text "call-id") ""))
         (call (gethash id session.calls))
         (name (or (car call) (json-value payload :text "tool-name") "tool"))
         (arguments (cdr call))
         (metadata (json-value payload :object "metadata"))
         (failed (or (json-value payload :boolean "failed")
                     (and (json-value metadata :any "stopped") t)))
         (activity (and arguments (acp-activity name arguments :metadata metadata :failed failed)))
         (kind (and arguments (acp-call-kind name activity)))
         ;; The shell commands it ran, whatever its kind: their text and the
         ;; last one's exit status ride the close.
         (commands (and arguments (acp-shell-commands name arguments metadata)))
         (files (acp-diff-files session metadata))
         (binary-files (acp-diff-binary-files session metadata))
         (result (acp-result-text (or (json-value payload :string "result") "")))
         (shown (if (> (length result) *acp-tool-output-chars*)
                    (format nil "~a~%... (~:d more characters)"
                            (subseq result 0 *acp-tool-output-chars*)
                            (- (length result) *acp-tool-output-chars*))
                    result)))
    (remhash id session.calls)
    (json-object "sessionUpdate" "tool_call_update"
                 "toolCallId" id
                 "status" (if failed "failed" "completed")
                 :opt "title" (and arguments (acp-call-title name activity))
                 :opt "kind" kind
                 :opt "locations" (acp-locations session activity files)
                 :opt "rawInput" (and commands (acp-raw-input name arguments metadata))
                 :opt "rawOutput" (when-let (code (and commands (acp-exit-code result)))
                                    (json-object "exitCode" code))
                 "content" (coerce (append (acp-wire-diff-blocks version files :binary binary-files)
                                           (list (json-object "type" "content" "content" (acp-text-block shown))))
                                   'vector))))

(defun acp-fail-open-calls (agent session)
  "Close every call of SESSION still open as failed: its turn ended without
its result, and a client would show it running for good."
  (dolist (id (alexandria:hash-table-keys session.calls))
    (remhash id session.calls)
    (acp-update agent session (json-object "sessionUpdate" "tool_call_update"
                                           "toolCallId" id "status" "failed"))))

(defun acp-own-turn-p (session fact)
  "Whether FACT belongs to a turn this agent started."
  (or (member (json-value fact :string "turn_id") session.turns :test #'equal)
      (member (json-value fact :string "event" "metadata" "command_id") session.commands :test #'equal)))

(defun acp-find-prompt-by-command (session command-id)
  "The prompt entry in SESSION matching COMMAND-ID. Caller holds AGENT.LOCK."
  (and command-id
       (find command-id session.prompts :key #'acp-prompt-entry-command :test #'equal)))

(defun acp-find-prompt-by-turn (session turn-id)
  "The prompt entry in SESSION matching TURN-ID. Caller holds AGENT.LOCK."
  (and turn-id
       (find turn-id session.prompts :key #'acp-prompt-entry-turn :test #'equal)))

(defun acp-on-fact (agent session fact &key history)
  "Send the client what FACT, one durable fact of SESSION, says: as history
(a load's replay) or as it lands."
  (let ((kind (json-value fact :string "event" "type"))
        (payload (json-value fact :object "event" "payload"))
        (turn (json-value fact :string "turn_id"))
        (version (acp-protocol-key agent)))
    (when (and (equal kind "turn.input_committed")
               (equal "recorded" (json-value payload :string "disposition")))
      (when turn
        (bt2:with-lock-held (agent.lock)
          (setf (gethash turn session.recorded-turns) t)))
      (return-from acp-on-fact nil))
    (when (and turn (bt2:with-lock-held (agent.lock) (gethash turn session.recorded-turns)))
      (when (member kind '("turn.completed" "turn.failed" "turn.cancelled") :test #'equal)
        (bt2:with-lock-held (agent.lock)
          (remhash turn session.recorded-turns)))
      (return-from acp-on-fact nil))
    (cond
      ((equal kind "turn.started")
       (setf session.begun t)
       (unless history
         (let* ((cmd (json-value fact :string "event" "metadata" "command_id"))
                (promoted nil)
                (was-queued nil)
                (cancelled nil))
           (bt2:with-lock-held (agent.lock)
             (when-let (entry (and turn (acp-find-prompt-by-command session cmd)))
               (when (null entry.turn)
                 (setf was-queued (eq entry.state :queued)
                       entry.turn turn
                       entry.state :running
                       promoted entry
                       cancelled entry.cancelled)
                 (pushnew turn session.turns :test #'equal))))
           (when (and promoted was-queued)
             (acp-wire-prompt-promoted version agent session promoted turn))
           (when (and promoted cancelled session.ws)
             (ignore-errors (send-cancel-turn session.ws session.id turn))))))
      ((equal kind "turn.input_committed")
       ;; Follow-up queue admission writes a follow-up INPUT_COMMITTED while
       ;; the prompt waits in the queue; only the started turn input is part
       ;; of the conversation stream.
       (unless (equal "follow-up" (json-value payload :string "disposition"))
         (unless (and (not history) (acp-own-turn-p session fact))
           (let ((text (let ((message (json-value payload :any "message")))
                         (if (stringp message) message (acp-message-text message))))
                 (mid (or (json-value fact :string "event" "metadata" "command_id")
                          (json-value fact :string "event" "event_id")
                          turn)))
             (if (and history (eq version :v2))
                 (acp-v2-whole-message agent session "user_message" mid text)
                 (acp-chunk agent session "user_message_chunk" text :message-id mid))))))
      ((equal kind "turn.assistant_message_completed")
       (let ((message (json-value payload :object "message"))
             (fact-id (or (json-value fact :string "event" "event_id") turn)))
         (let ((reasoning (acp-unsaid (if history "" session.thought)
                                      (or (json-value message :string "reasoning_content") "")))
               (text (acp-unsaid (if history "" session.said) (acp-message-text message)))
               (tid (and history fact-id (format nil "thought-~a" fact-id)))
               (mid (and history fact-id (format nil "agent-~a" fact-id))))
           (if (and history (eq version :v2))
               (progn (acp-v2-whole-message agent session "agent_thought" tid reasoning)
                      (acp-v2-whole-message agent session "agent_message" mid text))
               (progn (acp-chunk agent session "agent_thought_chunk" reasoning :message-id tid)
                      (acp-chunk agent session "agent_message_chunk" text :message-id mid))))
         (bt2:with-lock-held (agent.lock)
           (setf session.said "" session.thought ""
                 session.message-id nil session.thought-id nil))))
      ((equal kind "turn.tool_call_started")
       (acp-update agent session (acp-tool-call session payload version)))
      ((equal kind "turn.tool_result")
       (acp-update agent session (acp-tool-result session payload version)))
      ((equal kind "turn.usage")
       (unless history
         (acp-count-usage agent session turn payload)))
      ((member kind '("turn.completed" "turn.failed" "turn.cancelled") :test #'equal)
       (bt2:with-lock-held (agent.lock)
         (setf session.said "" session.thought ""
               session.message-id nil session.thought-id nil))
       (acp-fail-open-calls agent session)
       (unless history
         (acp-turn-ended agent session turn kind payload))))))

;;; --- usage ------------------------------------------------------------------
;;; A prompt's answer carries what its turn spent, and a usage_update after
;;; it what now sits in the context window, of how large a one, and what the
;;; whole session has cost: the meter an editor draws, as the Claude and Codex
;;; adapters feed theirs.

(defparameter +acp-usage-counts+
  '(("input-tokens" . "inputTokens") ("output-tokens" . "outputTokens")
    ("cached-input-tokens" . "cachedReadTokens") ("cache-write-tokens" . "cachedWriteTokens")
    ("reasoning-tokens" . "thoughtTokens") ("total-tokens" . "totalTokens"))
  "Each count a turn.usage fact carries, and the ACP usage field it adds to.")

(defun acp-count-usage (agent session turn payload)
  "Add one round's turn.usage PAYLOAD to what SESSION's prompt for TURN has spent."
  (when turn
    (bt2:with-lock-held (agent.lock)
      (when-let (entry (acp-find-prompt-by-turn session turn))
        (let ((usage (or entry.usage (setf entry.usage (make-hash-table :test #'equal)))))
          (loop for (key . field) in +acp-usage-counts+
                for count = (json-value payload :integer key)
                when count
                  do (incf (gethash field usage 0) count)))))))

(defun acp-turn-usage (entry)
  "What ENTRY spent, as ACP usage, or NIL when no round reported: its total
the providers' own when they gave one, else the sum."
  (when-let (usage (and entry entry.usage))
    (unless (gethash "totalTokens" usage)
      (setf (gethash "totalTokens" usage)
            (loop for field in '("inputTokens" "outputTokens" "cachedReadTokens" "cachedWriteTokens")
                  sum (gethash field usage 0))))
    (dolist (field '("inputTokens" "outputTokens"))
      (unless (gethash field usage) (setf (gethash field usage) 0)))
    usage))

(defun acp-context-window (agent session model)
  "The context window, in tokens, of MODEL as the organism's catalog sizes
it -- the row of SESSION's provider first -- or NIL when it does not say."
  (let* ((provider (or (getf session.pick :provider)
                       session.provider
                       (json-value (acp-target agent session) :string "provider")))
         (rows (coerce (acp-models-rows agent) 'list))
         (same (remove model rows :key (lambda (row) (json-value row :string "model"))
                                  :test-not #'equal)))
    (json-value (or (find provider same :key (lambda (row) (json-value row :string "provider"))
                                        :test #'equal)
                    (first same))
                :integer "context")))

(defun acp-usage-update (agent session)
  "Tell the client what sits in SESSION's context window, of how large a
one, and what the session has cost so far, once a round has said; nothing
while the organism cannot size the window. A route that fails is said on
stderr: the meter is the client's comfort, and the answer it rides beside
must still go."
  (handler-case
      (let* ((header (acp-http agent :get (acp-session-path session.id "header")))
             (context (json-value header :object "context_usage"))
             (spent (json-value header :object "session_usage"))
             (model (json-value context :text "model"))
             (size (and model (acp-context-window agent session model))))
        (when (and context size)
          (acp-update agent session
                      (json-object "sessionUpdate" "usage_update"
                                   "used" (loop for key in '("input" "cached" "cache_write")
                                                sum (or (json-value context :integer key) 0))
                                   "size" size
                                   :opt "cost" (when (and (json-value spent :boolean "cost_known")
                                                          (json-value spent :number "cost"))
                                                 (json-object "amount" (json-value spent :number "cost")
                                                              "currency" "USD"))))))
    (error (condition)
      (format *error-output* "nodecode acp: no usage for ~a: ~a~%" session.id condition))))

(defun acp-turn-ended (agent session turn kind payload)
  "TURN of SESSION ended as KIND says: the prompt that waits on it is answered."
  (let ((entry (bt2:with-lock-held (agent.lock)
                 (when-let (entry (acp-find-prompt-by-turn session turn))
                   (setf session.prompts (delete entry session.prompts :test #'eq :count 1))
                   entry))))
    (when entry
      (acp-usage-update agent session)
      (acp-wire-turn-ended (acp-protocol-key agent) agent session entry kind payload))))

(defun acp-on-replay (agent session frame payload)
  "One chunk of SESSION's replay: sent as history while a load waits on it,
folded onto what was read after a resume, read for its cursor otherwise."
  (unless (json-value payload :boolean "replay_tail")
    (let ((resumed (json-value payload :integer "resumed_after"))
          (final (or (null (json-value payload :integer "replay_chunk_index"))
                     (json-value payload :boolean "replay_chunk_final"))))
      (loop for fact across (or (json-value payload :array "accumulated_frames") #())
            for seq = (json-value fact :integer "seq")
            unless (and resumed seq session.cursor (<= seq session.cursor))
              do (cond (resumed (acp-on-fact agent session fact))
                       ((eq session.replay :history) (acp-on-fact agent session fact :history t))
                       ((equal "turn.started" (json-value fact :string "event" "type"))
                        (setf session.begun t)))
                 (when seq (setf session.cursor (max seq (or session.cursor 0)))))
      (when final
        (when-let (cursor (json-value frame :integer "cursor"))
          (setf session.cursor (max cursor (or session.cursor 0))))
        (setf session.replay :quiet)
        (let ((opening (shiftf session.opening nil))
              (title (json-value payload :text "title"))
              (active (equal "active" (json-value payload :string "admission_state"))))
          (bt2:with-lock-held (agent.lock)
            (setf session.v2-state
                  (cond ((plusp (hash-table-count session.questions)) "requires_action")
                        (active "running")
                        (t "idle"))))
          (acp-wire-replay-finished (acp-protocol-key agent) agent session opening resumed title))))))

(defun acp-title (agent session title)
  "Tell the client SESSION's name is TITLE, when it names one."
  (when title
    (acp-update agent session (json-object "sessionUpdate" "session_info_update" "title" title))))

(defun acp-session-config (agent session)
  "SESSION's config options (ACP-CONFIG-OPTIONS), held as the ones the
client was last told."
  (let ((options (acp-config-options agent session)))
    (setf session.told-config (encode-json-object (json-object "o" options)))
    options))

(defun acp-config-update (agent session)
  "Tell the client SESSION's config options when they are not the ones it
was last told: a move the organism announces more than once (a session's
first pin, the default moving under it) goes out once."
  (let* ((options (acp-config-options agent session))
         (text (encode-json-object (json-object "o" options))))
    (unless (equal text session.told-config)
      (setf session.told-config text)
      (acp-update agent session (json-object "sessionUpdate" "config_option_update"
                                             "configOptions" options)))))

(defun acp-commands-update (agent session)
  "Tell the client the slash commands SESSION's prompts may run, when they
are not the ones it was last told: a catalog the organism says moved more
than once goes out once."
  (let* ((commands (acp-available-commands agent))
         (text (encode-json-object (json-object "c" commands)))
         (allow-empty (eq :v2 (acp-protocol-key agent))))
    (when (and (or allow-empty (plusp (length commands)))
               (not (equal text session.told-commands)))
      (setf session.told-commands text)
      (acp-update agent session (json-object "sessionUpdate" "available_commands_update"
                                             "availableCommands" commands)))))

(defun acp-on-result (agent session result)
  "A command's RESULT: correlates start_turn and withdraw_prompt results back
to SESSION's pending prompt entries."
  (let ((command-id (json-value result :string "command_id"))
        (status (json-value result :string "status"))
        (version (acp-protocol-key agent)))
    (cond
      ((and (equal "withdraw_prompt" (json-value result :string "command"))
            (equal "accepted" status))
       (let* ((prompt-id (json-value result :text "response" "prompt_id"))
              (entry (bt2:with-lock-held (agent.lock)
                       (when-let (entry (acp-find-prompt-by-command session prompt-id))
                         (setf session.prompts (delete entry session.prompts :test #'eq :count 1))
                         entry))))
         (when entry
           (acp-wire-prompt-withdrawn version agent session entry))))
      (t
       (let ((entry (bt2:with-lock-held (agent.lock)
                      (acp-find-prompt-by-command session command-id))))
         (when entry
           (cond
             ((equal "rejected" status)
              (when (bt2:with-lock-held (agent.lock)
                      (when (member entry session.prompts :test #'eq)
                        (setf session.prompts (delete entry session.prompts :test #'eq :count 1))
                        t))
                (acp-wire-prompt-rejected version agent session entry result)))
             ((equal "queued" status)
              (let ((cancelled (bt2:with-lock-held (agent.lock)
                                 (setf entry.state :queued)
                                 entry.cancelled)))
                (when (and cancelled session.ws)
                  (ignore-errors (send-withdraw-prompt session.ws session.id entry.command)))))
             ((equal "turn already admitted" (json-value result :string "message"))
              (bt2:with-lock-held (agent.lock)
                (setf session.prompts (delete entry session.prompts :test #'eq :count 1)))
              (acp-wire-prompt-duplicate version agent session entry))
             (t
              (let ((turn (json-value result :text "response" "turn_id"))
                    (cancelled nil))
                (bt2:with-lock-held (agent.lock)
                  (setf session.begun t
                        entry.state :running
                        cancelled entry.cancelled)
                  (when turn
                    (setf entry.turn turn)
                    (pushnew turn session.turns :test #'equal)))
                (acp-wire-prompt-accepted version agent session entry turn)
                (when (and cancelled turn session.ws)
                  (ignore-errors (send-cancel-turn session.ws session.id turn))))))))))))

(defun acp-on-delta (agent session payload)
  "One item_delta: streamed text and thinking go out as they come."
  (let* ((delta (json-value payload :object "delta"))
         (type (json-value delta :string "type"))
         (text (or (json-value delta :string "text") "")))
    (cond ((equal type "text")
           (setf session.said (concatenate 'string session.said text))
           (acp-chunk agent session "agent_message_chunk" text))
          ((equal type "reasoning")
           (setf session.thought (concatenate 'string session.thought text))
           (acp-chunk agent session "agent_thought_chunk" text))
          ;; A retry voids what its attempt streamed: the next streams anew.
          ((equal type "stream_reset")
           (bt2:with-lock-held (agent.lock)
             (setf session.said "" session.thought ""
                   session.message-id nil session.thought-id nil))))))

(defparameter +acp-allow-words+ '("allow" "yes" "approve" "accept" "ok" "run" "continue" "proceed")
  "Words a question's choice begins with when it lets the thing asked about happen.")

(defun acp-choice-kind (choice)
  "The permission option kind CHOICE, one answer a question offers, reads as."
  (let ((word (string-downcase (string-trim " " choice))))
    (flet ((starts (words) (some (lambda (w) (uiop:string-prefix-p w word)) words)))
      (cond ((and (starts +acp-allow-words+) (search "always" word)) "allow_always")
            ((starts +acp-allow-words+) "allow_once")
            ((search "always" word) "reject_always")
            (t "reject_once")))))

(defun acp-cancel-open-questions (agent session)
  "Cancel every open permission request belonging to SESSION via $/cancel_request."
  (let ((ids (bt2:with-lock-held (agent.lock)
               (prog1 (loop for qid in (alexandria:hash-table-keys session.questions)
                            for id = (gethash qid session.questions)
                            do (remhash qid session.questions)
                               (remhash id agent.asked)
                            collect id)))))
    (dolist (id ids)
      (acp-notify agent "$/cancel_request" (json-object "requestId" id)))))

(defun acp-v2-state-update (agent session state &key stop-reason error usage)
  "Emit a v2 state_update notification for SESSION and record SESSION.V2-STATE."
  (bt2:with-lock-held (agent.lock)
    (setf session.v2-state state))
  (acp-update agent session
              (json-object "sessionUpdate" "state_update"
                           "state" state
                           :opt "stopReason" stop-reason
                           :opt "error" error
                           :opt "usage" usage)))

(defun acp-v2-maybe-resume-running (agent session)
  "After permission questions clear in v2, transition back from requires_action
to running when foreground work is still active."
  (when (eq :v2 (acp-protocol-key agent))
    (let ((resume-p (bt2:with-lock-held (agent.lock)
                      (and (equal session.v2-state "requires_action")
                           (zerop (hash-table-count session.questions))
                           (some (lambda (entry) (member entry.state '(:running :submitting)))
                                 session.prompts)))))
      (when resume-p
        (acp-v2-state-update agent session "running")))))

(defun acp-on-questions (agent session payload)
  "The organism's open questions: each new one of SESSION's goes to the
client as a session/request_permission; one gone before the client answered
is withdrawn."
  (let ((open (remove-if-not (lambda (question)
                               (equal session.id (json-value question :string "session_id")))
                             (or (json-value payload :array "questions") #())))
        (version (acp-protocol-key agent))
        (opened-any nil))
    (loop for question across open
          for qid = (json-value question :text "question_id")
          when (and qid (not (bt2:with-lock-held (agent.lock) (gethash qid session.questions))))
            do (unless opened-any
                 (setf opened-any t)
                 (when (eq version :v2)
                   (acp-v2-state-update agent session "requires_action")))
               (let* ((title (or (json-value question :text "title") ""))
                      (detail (json-value question :text "detail"))
                      (choices (coerce (or (json-value question :array "choices") #()) 'list))
                      (options (map 'vector
                                    (lambda (choice)
                                      (json-object "optionId" choice "name" choice
                                                   "kind" (acp-choice-kind choice)))
                                    choices))
                      (req-params (acp-wire-permission-request version session qid title detail options))
                      (req-id (acp-request agent "session/request_permission" req-params
                                           (list session qid choices))))
                 (bt2:with-lock-held (agent.lock)
                   (setf (gethash qid session.questions) req-id))))
    (let ((withdrawn (bt2:with-lock-held (agent.lock)
                       (loop for qid in (alexandria:hash-table-keys session.questions)
                             unless (find qid open :key (lambda (q) (json-value q :string "question_id"))
                                                   :test #'equal)
                               collect (let ((id (gethash qid session.questions)))
                                         (remhash qid session.questions)
                                         (remhash id agent.asked)
                                         id)))))
      (dolist (id withdrawn)
        (acp-notify agent "$/cancel_request" (json-object "requestId" id)))
      (when withdrawn
        (acp-v2-maybe-resume-running agent session)))))

(defun acp-on-frame (agent session message)
  "One frame the gateway sent SESSION's link."
  (let* ((frame (nlk:decode-json message))
         (payload (json-value frame :object "payload"))
         (type (json-value payload :string "type")))
    (cond
      ((equal type "session_stream_resumed") (acp-on-replay agent session frame payload))
      ((equal type "session_stream_event")
       (let ((fact (json-value payload :object "frame"))
             (cursor (json-value frame :integer "cursor")))
         (unless (and cursor session.cursor (<= cursor session.cursor))
           (acp-on-fact agent session fact)
           (when cursor (setf session.cursor cursor)))))
      ((equal type "item_delta") (acp-on-delta agent session payload))
      ((equal type "gateway_turn_command_result")
       (acp-on-result agent session (json-value payload :object "result")))
      ((equal type "organism.questions") (acp-on-questions agent session payload))
      ;; A name is no fact of the stream (session.title is config evidence):
      ;; the organism says it to every shell.
      ((equal type "session_titled")
       (when (equal session.id (json-value payload :string "session_id"))
         (acp-title agent session (json-value payload :text "title"))))
      ;; The model or effort a turn binds moved -- this session's, or the
      ;; default a session with no pin of its own follows -- by a pick made
      ;; anywhere: the client's selects follow it.
      ((equal type "model_changed")
       (when (member (json-value payload :string "session_id") (list nil session.id) :test #'equal)
         (acp-invalidate-models-cache agent)
         (setf session.provider nil)
         (acp-config-update agent session)))
      ;; A cell started or stopped and its commands came or went.
      ((equal type "commands_changed")
       (acp-commands-update agent session))
      ;; The session's history moved under it (a checkpoint move elsewhere):
      ;; its whole replay again, read for its cursor -- what the client
      ;; already shows stays.
      ((equal type "session_resync_required")
       (setf session.cursor nil session.replay :quiet)
       (acp-subscribe agent session session.ws)))))

;;; --- requests ---------------------------------------------------------------

(defun acp-session-of (agent params &key (open t))
  "The session PARAMS' sessionId names; with OPEN, one this client opened."
  (let ((id (json-value params :text "sessionId")))
    (unless id (acp-refuse -32602 "sessionId is required"))
    (or (bt2:with-lock-held (agent.lock) (gethash id agent.sessions))
        (and open (acp-refuse-unknown id "session ~a is not open here: session/load or session/resume it first" id)))))

(defun acp-check-session (agent session-id)
  "Refuse the request unless the organism holds a session SESSION-ID: an
unknown one is the client's not-found, naming it. => the session's detail."
  (handler-case (acp-http agent :get (acp-session-path session-id))
    (acp-refusal (refusal)
      (if (eql -32002 (acp-refusal-code refusal))
          (acp-refuse-unknown session-id "session ~a: ~a" session-id (acp-refusal-message refusal))
          (error refusal)))))

(defun acp-cwd (params)
  "The absolute folder PARAMS' cwd names."
  (let ((cwd (json-value params :text "cwd")))
    (unless (and cwd (uiop:absolute-pathname-p (uiop:parse-native-namestring cwd)))
      (acp-refuse -32602 "cwd must be an absolute path"))
    cwd))

(defun acp-open (agent session)
  "Register SESSION and attach its link, its replay read as SESSION.REPLAY says."
  (let ((old (bt2:with-lock-held (agent.lock)
               (prog1 (gethash session.id agent.sessions)
                 (setf (gethash session.id agent.sessions) session)))))
    ;; Opened again: the link before goes, open questions are cancelled, and
    ;; pending prompts are closed, since turn ends now reach the new link alone.
    (when old
      (acp-cancel-open-questions agent old)
      (let ((entries (bt2:with-lock-held (agent.lock)
                       (shiftf (acp-session-prompts old) '()))))
        (when entries
          (acp-wire-close-pending (acp-protocol-key agent) agent old entries)))
      (acp-detach old)))
  (handler-case (acp-attach agent session)
    (gateway-unreached (condition)
      (bt2:with-lock-held (agent.lock) (remhash session.id agent.sessions))
      (acp-drop-mcp-servers agent session)
      (acp-refuse -32603 "~a" condition))))

(defun acp-mcp-servers (params &optional (version :v1))
  "The MCP servers PARAMS' mcpServers hands the session, as a list, refused
as invalid params when one is no stdio or http server the organism holds
(SESSION-MCP-SERVERS-REFUSAL). In :V2, every server must explicitly name its
type and stdio commands must be absolute paths."
  (let ((servers (gethash "mcpServers" params)))
    (if (member servers '(nil :null))
        '()
        (if-let (why (session-mcp-servers-refusal servers))
          (acp-refuse -32602 "mcpServers: ~a" why)
          (let ((list (coerce servers 'list)))
            (when (eq version :v2)
              (dolist (spec list)
                (let ((type (json-value spec :string "type"))
                      (name (json-value spec :text "name")))
                  (unless type
                    (acp-refuse -32602 "mcpServers: MCP server ~s must specify type in ACP v2" name))
                  (when (equal type "stdio")
                    (let ((cmd (json-value spec :text "command")))
                      (unless (and cmd (uiop:absolute-pathname-p (uiop:parse-native-namestring cmd)))
                        (acp-refuse -32602 "mcpServers: MCP server ~s command must be an absolute path in ACP v2" name)))))))
            list)))))

(defun acp-send-mcp-servers (agent session-id servers)
  "Have the organism hold SERVERS as the client MCP servers this client holds
for SESSION-ID, in place of the ones it held; NIL drops them. They are this
process's: another client's servers on the same session stay, and the
organism drops these once this process's last link to it closes, however
it ends."
  (acp-http agent :post (acp-session-path session-id "mcp-servers")
            (json-object "servers" (coerce servers 'vector) "pid" agent.pid)))

(defun acp-drop-mcp-servers (agent session)
  "Have the organism drop SESSION's client MCP servers, when it handed any.
A refusal is said on stderr: the session is let go all the same."
  (when (shiftf session.mcp-servers '())
    (handler-case (acp-send-mcp-servers agent session.id '())
      (error (condition)
        (format *error-output* "nodecode acp: the MCP servers of ~a were not dropped: ~a~%"
                session.id condition)))))

(defun acp-initialize (agent params)
  (let ((version (acp-negotiate-version agent params)))
    (setf agent.protocol-version version
          agent.initialized t)
    (acp-wire-initialize (acp-protocol-key agent) agent params)))

(defun acp-new-session (agent params)
  "session/new: a fresh gateway session working in the client's folder."
  (let* ((cwd (acp-cwd params))
         (servers (acp-mcp-servers params (acp-protocol-key agent)))
         (session (make-acp-session :id (fresh-session-id) :cwd cwd :mcp-servers servers)))
    (acp-http agent :post "/api/gateway/sessions"
              (json-object "session_id" session.id
                           "cwd" cwd
                           :when servers "mcp_servers" (coerce servers 'vector)
                           :when servers "pid" agent.pid))
    (acp-open agent session)
    (acp-wire-session-setup-result (acp-protocol-key agent) agent session :session-id session.id)))

(defun acp-fork-session (agent params)
  "session/fork: a new gateway session forked from the one PARAMS name at
its head, as the shell's /fork makes one, working in the client's folder."
  (let* ((cwd (acp-cwd params))
         (servers (acp-mcp-servers params (acp-protocol-key agent)))
         (parent (json-value params :text "sessionId"))
         (session (make-acp-session :id (fresh-session-id) :cwd cwd :mcp-servers servers)))
    (unless parent (acp-refuse -32602 "sessionId is required"))
    ;; A fork at an earlier point names a cursor the agent issued; this one
    ;; issues none, so a fork that names one would land somewhere else.
    (unless (member (gethash "cursorId" params) '(nil :null))
      (acp-refuse -32602 "~a is no cursor this agent issued: it forks at the newest turn alone"
                  (gethash "cursorId" params)))
    (acp-check-session agent parent)
    (acp-http agent :post "/api/gateway/sessions"
              (json-object "session_id" session.id
                           "parent" parent
                           "cwd" cwd
                           :when servers "mcp_servers" (coerce servers 'vector)
                           :when servers "pid" agent.pid))
    (acp-open agent session)
    (acp-wire-session-setup-result (acp-protocol-key agent) agent session :session-id session.id)))

(defun acp-load-session (agent id params &key history opening-replay)
  "session/load (HISTORY: the conversation sent again as updates) or
session/resume: the session's link, answered once its replay is read."
  (let* ((cwd (acp-cwd params))
         (servers (acp-mcp-servers params (acp-protocol-key agent)))
         (session-id (json-value params :text "sessionId")))
    (unless session-id (acp-refuse -32602 "sessionId is required"))
    ;; The organism's own answer: an unknown id is the client's not-found.
    ;; The folder it works in is the one its files are said from.
    (let ((detail (acp-check-session agent session-id)))
      ;; The servers the client hands it now replace the ones this client
      ;; held: none handed drops those. Another client's stay.
      (acp-send-mcp-servers agent session-id servers)
      (acp-open agent (make-acp-session :id session-id
                                        :cwd (or (json-value detail :text "cwd") cwd)
                                        :replay (if history :history :quiet)
                                        :opening id
                                        :opening-replay opening-replay
                                        :mcp-servers servers)))
    ;; Answered from the link, once the replay ends (ACP-ON-REPLAY).
    :deferred))

(defun acp-resume-session-v2 (agent id params)
  "v2 session/resume: validates optional replayFrom ({type: \"start\"} or null)."
  (let* ((raw (gethash "replayFrom" params))
         (history (cond ((member raw '(nil :null)) nil)
                        ((and (hash-table-p raw) (equal "start" (json-value raw :string "type"))) t)
                        (t (acp-refuse -32602 "replayFrom must be null or {\"type\": \"start\"}")))))
    (acp-load-session agent id params :history history :opening-replay history)))

(defun acp-list-sessions (agent params)
  "session/list: this home's sessions, newest first, a page at a time,
those begun in CWD alone when it is given."
  (let* ((raw-cwd (gethash "cwd" params))
         (cwd (cond ((member raw-cwd '(nil :null)) nil)
                    ((and (stringp raw-cwd) (plusp (length raw-cwd))
                          (uiop:absolute-pathname-p (uiop:parse-native-namestring raw-cwd)))
                     raw-cwd)
                    (t (acp-refuse -32602 "cwd must be an absolute path"))))
         (cursor (gethash "cursor" params))
         (start (cond ((member cursor '(nil :null)) 0)
                      ((and (stringp cursor) (plusp (length cursor)) (every #'digit-char-p cursor))
                       (parse-integer cursor))
                      (t (acp-refuse -32602 "~a is no cursor this agent gave" cursor))))
         (rows (remove-if-not (lambda (row) (or (null cwd) (equal cwd (json-value row :string "working_directory"))))
                              (coerce (or (acp-http agent :get "/api/gateway/sessions") #()) 'list)))
         (rows (stable-sort (copy-list rows) #'string>
                            :key (lambda (row) (or (json-value row :string "updated_at") ""))))
         (page (subseq rows (min start (length rows)) (min (+ start *acp-session-page*) (length rows)))))
    (json-object "sessions" (map 'vector
                                 (lambda (row)
                                   (json-object "sessionId" (json-value row :string "id")
                                                "cwd" (or (json-value row :text "working_directory") "")
                                                :opt "title" (json-value row :text "title")
                                                :opt "updatedAt" (json-value row :text "updated_at")))
                                 page)
                 :opt "nextCursor" (when (< (+ start *acp-session-page*) (length rows))
                                     (princ-to-string (+ start *acp-session-page*))))))

(defun acp-close-local-session (agent session)
  "Tear down SESSION locally: cancel turns/prompts, withdraw open questions,
drop MCP servers, and sever the gateway link."
  (let ((cancelled-p (acp-cancel agent session))
        (v2-p (eq :v2 (acp-protocol-key agent))))
    (acp-cancel-open-questions agent session)
    (when cancelled-p
      ;; Let the :cancel-turn / :withdraw-prompt frame flush to the gateway
      ;; (and give v2 a brief window for turn.cancelled to land naturally)
      ;; before severing the socket.
      (if v2-p
          (wait-until (lambda () (equal session.v2-state "idle"))
                      (deadline-after 0.5) 0.02)
          (sleep 0.05))))
  (let ((entries (bt2:with-lock-held (agent.lock)
                   (remhash session.id agent.sessions)
                   (shiftf session.prompts '()))))
    (when (or entries (and (eq :v2 (acp-protocol-key agent))
                           (not (equal session.v2-state "idle"))))
      (acp-wire-close-pending (acp-protocol-key agent) agent session entries)))
  (acp-drop-mcp-servers agent session)
  (acp-detach session))

(defun acp-close-session (agent params)
  "session/close: its turn cancelled, its prompt answered, its open questions
withdrawn, its MCP servers dropped, its link let go."
  (let ((session (acp-session-of agent params :open nil)))
    (when session
      (acp-close-local-session agent session))
    nil))

(defun acp-delete-session (agent params)
  "session/delete: delete the session from the organism, closing any local link
this agent holds to it first. Deleting an unknown or already-deleted sessionId
succeeds silently (ACP-DELETE-002)."
  (let ((session-id (json-value params :text "sessionId")))
    (unless session-id (acp-refuse -32602 "sessionId is required"))
    (let ((local (bt2:with-lock-held (agent.lock) (gethash session-id agent.sessions))))
      (when local
        (acp-close-local-session agent local))
      ;; If we just severed our own link or cancelled its turn, give the
      ;; gateway a short window to release our peer / unwind the turn.
      (loop for attempt from 0 below (if local 60 1)
            do (handler-case
                   (progn (acp-http agent :delete (acp-session-path session-id))
                          (return nil))
                 (acp-refusal (refusal)
                   (cond ((eql -32002 (acp-refusal-code refusal))
                          (return nil))
                         ((and local (< attempt 59)
                               (or (search "close it there first" (acp-refusal-message refusal))
                                   (search "running" (acp-refusal-message refusal))))
                          (sleep 0.05))
                         (t (error refusal)))))))))

(defun acp-prompt-content (blocks &optional (version :v1))
  "The prompt's content BLOCKS as (values TEXT IMAGES): the text a turn is
asked, files the client attached named or written out in it, and its
pictures as (MEDIA-TYPE . BASE64). In :V2, unknown or unadvertised block
types and embedded resources lacking both text and blob are refused (-32602)."
  (let ((images '())
        (parts '())
        (v2-p (eq version :v2)))
    (loop for block across (or blocks #())
          for type = (and (hash-table-p block) (json-value block :string "type"))
          do (cond
               ((equal type "text")
                (let ((text (gethash "text" block)))
                  (when (and v2-p (not (stringp text)))
                    (acp-refuse -32602 "text content block requires string text"))
                  (push (or text "") parts)))
               ((equal type "image")
                (let ((data (json-value block :text "data"))
                      (media (json-value block :text "mimeType")))
                  (when (and v2-p (not (and data media)))
                    (acp-refuse -32602 "image content block requires data and mimeType"))
                  (when (and data media) (push (cons media data) images))))
               ((equal type "resource_link")
                (let ((uri (json-value block :string "uri")))
                  (when (and v2-p (not (and (stringp uri) (plusp (length uri)))))
                    (acp-refuse -32602 "resource_link block requires non-empty uri"))
                  (push (format nil "~a: ~a" (or (json-value block :text "name") "file")
                                (acp-uri-path uri))
                        parts)))
               ((equal type "resource")
                (let* ((resource (json-value block :object "resource"))
                       (text (and resource (gethash "text" resource)))
                       (blob (and resource (gethash "blob" resource)))
                       (where (acp-uri-path (and resource (json-value resource :string "uri")))))
                  (when (and v2-p (not (and (hash-table-p resource)
                                            (or (stringp text) (stringp blob)))))
                    (acp-refuse -32602 "embedded resource must include text or blob"))
                  (if (stringp text)
                      (push (format nil "~a:~%```~%~a~%```" where text) parts)
                      (push (format nil "attached: ~a" where) parts))))
               (v2-p
                (acp-refuse -32602 "unsupported prompt content block type ~s" type))))
    (values (format nil "~{~a~^~%~%~}" (reverse parts)) (reverse images))))

(defun acp-uri-path (uri)
  "URI as the path it names when it is a file: URI, else URI itself."
  (cond ((null uri) "")
        ((uiop:string-prefix-p "file://" uri)
         (or (ignore-errors (quri:url-decode (subseq uri (length "file://")))) uri))
        (t uri)))

(defun acp-prompt (agent id params)
  "session/prompt: delegate admission to the active protocol wire adapter."
  (let ((session (acp-session-of agent params))
        (version (acp-protocol-key agent)))
    (multiple-value-bind (text images) (acp-prompt-content (json-value params :array "prompt") version)
      (when (and (zerop (length (string-trim '(#\Space #\Newline #\Tab) text))) (null images))
        (acp-refuse -32602 "the prompt is empty"))
      (acp-wire-prompt version agent id session text images params))))

(declaim (ftype function acp-v2-insert-prompt acp-v2-whole-message))

(defun acp-idempotency-command-id (session-id key)
  "Deterministic durable command_id derived from SESSION-ID and KEY so core's
SQLite command_id deduplication recognizes idempotencyKey across connections."
  (format nil "acp-idem-~a"
          (subseq (nlk::sha256-text (format nil "~a:~a" session-id key)) 0 32)))

(defun acp-start-prompt (agent id session text images &key idempotency-key message-id)
  "Submit TEXT and IMAGES on SESSION through core's durable turn queue -- or
run a slash command when LINE names one. => :DEFERRED."
  (when (and (null images) (acp-slash-command-p agent text))
    (return-from acp-start-prompt
      (acp-slash agent id session text :message-id message-id :idempotency-key idempotency-key)))
  (unless (wait-until (lambda () (member session.link '(:attached :closed)))
                      (deadline-after *acp-reattach-seconds*) 0.05)
    (acp-refuse -32603 "the organism is not reachable"))
  (when (eq session.link :closed)
    (acp-refuse-unknown session.id "session ~a is closed" session.id))
  (let* ((command (if idempotency-key
                      (acp-idempotency-command-id session.id idempotency-key)
                      (nlk:make-durable-id "command")))
         (entry (make-acp-prompt-entry :id id
                                       :command command
                                       :state :submitting
                                       :text text
                                       :message-id (or message-id command)
                                       :idempotency-key idempotency-key)))
    (bt2:with-lock-held (agent.lock)
      (setf session.prompts (append session.prompts (list entry)))
      (push command session.commands))
    (handler-case (send-start-turn session.ws session.id text
                                   :command-id command :images images
                                   :target (unless session.begun session.pick))
      (error (condition)
        (bt2:with-lock-held (agent.lock)
          (setf session.prompts (delete entry session.prompts :test #'eq :count 1)))
        (acp-refuse -32603 "the prompt could not be sent: ~a" condition)))
    :deferred))

(defun acp-slash (agent id session line &key message-id idempotency-key)
  "Run LINE, a slash command, in SESSION as a channel runs it, its answer
the turn's text."
  (let ((entry (make-acp-prompt-entry :id id
                                      :turn :slash
                                      :state :slash
                                      :text line
                                      :message-id (or message-id (nlk:make-durable-id "slash"))
                                      :idempotency-key idempotency-key)))
    (bt2:with-lock-held (agent.lock)
      (setf session.prompts (append session.prompts (list entry))))
    (when (eq :v2 (acp-protocol-key agent))
      (acp-v2-insert-prompt agent session entry))
    (spawn "acp-slash"
      (handler-case
          (let* ((answer (acp-http agent :post "/api/gateway/slash"
                                   (json-object "line" line "session_id" session.id)))
                 (text (or (json-value answer :string "text") ""))
                 (kept (bt2:with-lock-held (agent.lock)
                         (when (member entry session.prompts :test #'eq)
                           (setf session.prompts (delete entry session.prompts :test #'eq :count 1))
                           entry))))
            (when kept
              (acp-wire-slash-finished (acp-protocol-key agent) agent session kept text)))
        (acp-refusal (refusal)
          (when (bt2:with-lock-held (agent.lock)
                  (when (member entry session.prompts :test #'eq)
                    (setf session.prompts (delete entry session.prompts :test #'eq :count 1))
                    t))
            (if (eq :v2 (acp-protocol-key agent))
                (acp-v2-state-update agent session "idle"
                                     :stop-reason "error"
                                     :error (json-object "code" (acp-refusal-code refusal)
                                                         "message" (acp-refusal-message refusal)))
                (acp-respond-error agent id (acp-refusal-code refusal) (acp-refusal-message refusal)))))))
    :deferred))

(defun acp-cancel (agent session)
  "Stop SESSION's active turn and withdraw any prompts parked in core's durable queue."
  (multiple-value-bind (turns queued had-any)
      (bt2:with-lock-held (agent.lock)
        (let ((turns '()) (queued '()) (had-any (and session.prompts t)))
          (dolist (entry session.prompts)
            (setf entry.cancelled t)
            (cond ((eq entry.state :queued)
                   (when entry.command (push entry.command queued)))
                  ((stringp entry.turn)
                   (push entry.turn turns))))
          (values (nreverse turns) (nreverse queued) had-any)))
    (when session.ws
      (dolist (command queued)
        (ignore-errors (send-withdraw-prompt session.ws session.id command)))
      (dolist (turn turns)
        (ignore-errors (send-cancel-turn session.ws session.id turn))))
    had-any))

(defun acp-cancel-request (agent request-id)
  "Handle an incoming $/cancel_request notification for REQUEST-ID: cancel a
matching in-flight prompt or withdraw a queued one."
  (when (acp-valid-request-id-p request-id)
    (let ((session nil) (target-turn nil) (target-command nil) (cancel-slash nil))
      (bt2:with-lock-held (agent.lock)
        (block found
          (maphash (lambda (sid candidate)
                     (declare (ignore sid))
                     (when-let (entry (find request-id (acp-session-prompts candidate)
                                            :key #'acp-prompt-entry-id :test #'equal))
                       (setf entry.cancelled t
                             session candidate)
                       (cond ((eq entry.state :queued)
                              (setf target-command entry.command))
                             ((eq entry.state :slash)
                              (setf session.prompts (delete entry session.prompts :test #'eq :count 1)
                                    cancel-slash entry.id))
                             ((stringp entry.turn)
                              (setf target-turn entry.turn)))
                       (return-from found)))
                   agent.sessions)))
      (when cancel-slash
        (acp-respond-error agent cancel-slash -32800 "request cancelled"))
      (when (and session session.ws)
        (when target-command
          (ignore-errors (send-withdraw-prompt session.ws session.id target-command)))
        (when target-turn
          (ignore-errors (send-cancel-turn session.ws session.id target-turn))))
      (and session t))))

(defun acp-set-config-option (agent params)
  "session/set_config_option: the session's model or reasoning effort -- a
session begun takes it through its routes, as a /models pick does; one not
yet begun on its first turn."
  (let* ((session (acp-session-of agent params))
         (config (json-value params :text "configId"))
         (value (json-value params :text "value")))
    (when (eq :v2 (acp-protocol-key agent))
      (unless (equal "id" (json-value params :string "type"))
        (acp-refuse -32602 "session/set_config_option requires type \"id\" in ACP v2")))
    (unless value (acp-refuse -32602 "value is required"))
    (cond
      ((equal config "model")
       (multiple-value-bind (provider model) (acp-split-model-value value)
         (if session.begun
             (acp-http agent :post (acp-session-path session.id "model")
                       (json-object "provider" provider "model" model))
             (setf session.pick (list :provider provider :model model
                                      :effort (getf session.pick :effort))))))
      ((equal config "effort")
       (let ((effort (if (equal value "default") nil value)))
         (if session.begun
             (acp-http agent :post (acp-session-path session.id "effort")
                       (json-object "effort" (or effort :null)))
             (let ((efforts (coerce (or (json-value (acp-target agent session) :array "efforts") #()) 'list)))
               (when (and effort efforts (not (member effort efforts :test #'equal)))
                 (acp-refuse -32602 "effort ~s is not supported by this model" effort))
               (setf (getf session.pick :effort) effort)))))
      (t (acp-refuse -32602 "no config option ~s: model and effort are" config)))
    (json-object "configOptions" (acp-session-config agent session))))

(defun acp-reject-choice (choices)
  "The safest denial choice among CHOICES when a client cancels or returns an
unrecognised permission outcome: prefer reject_once, then reject_always."
  (or (find "reject_once" choices :key #'acp-choice-kind :test #'equal)
      (find "reject_always" choices :key #'acp-choice-kind :test #'equal)))

(defun acp-answered (agent message)
  "The client's answer MESSAGE to a request of ours: a valid offered choice
goes to the organism; cancelled, unoffered, or unknown outcomes fall back to
the offered rejection choice so nothing is ever approved by accident."
  (let* ((id (gethash "id" message))
         (context (bt2:with-lock-held (agent.lock)
                    (prog1 (gethash id agent.asked) (remhash id agent.asked)))))
    (when (consp context)
      (destructuring-bind (session qid choices) context
        (bt2:with-lock-held (agent.lock)
          (remhash qid session.questions))
        (acp-v2-maybe-resume-running agent session)
        (let* ((selected (and (equal "selected" (json-value message :string "result" "outcome" "outcome"))
                              (json-value message :text "result" "outcome" "optionId")))
               (choice (if (and selected (member selected choices :test #'equal))
                           selected
                           (acp-reject-choice choices))))
          (when (and choice session.ws)
            (ignore-errors
             (send-gateway-command session.ws :answer-question
                                   (json-object "session_id" session.id
                                                "question_id" qid
                                                "answer" choice)))))))))

;;; --- protocol adapters ------------------------------------------------------
;;; Wire format differences between protocol versions live behind these CLOS
;;; generic functions specialized on :V1 (and :V2), keeping session, gateway,
;;; diff, usage, and MCP logic version-agnostic.

(defgeneric acp-wire-initialize (version agent params)
  (:documentation "Build the initialize response object for VERSION."))

(defgeneric acp-wire-config-options (version agent session)
  (:documentation "Build SESSION's configOptions array for VERSION."))

(defgeneric acp-wire-available-commands (version agent)
  (:documentation "Build AGENT's availableCommands array for VERSION."))

(defgeneric acp-wire-session-setup-result (version agent session &key session-id)
  (:documentation "Return (VALUES RESULT AFTER-FN) for session/new or session/fork."))

(defgeneric acp-wire-diff-blocks (version files &key binary)
  (:documentation "Format ACP-DIFF-FILES (and optional BINARY files) as content blocks for VERSION."))

(defgeneric acp-wire-tool-started (version session payload)
  (:documentation "Build the tool-start update for VERSION."))

(defgeneric acp-wire-chunk (version agent session kind text &key message-id)
  (:documentation "Emit a message or thought chunk of KIND for VERSION."))

(defgeneric acp-wire-prompt (version agent id session text images params)
  (:documentation "Admit a session/prompt request under VERSION's concurrency rules."))

(defgeneric acp-wire-prompt-accepted (version agent session entry turn)
  (:documentation "Handle an accepted start_turn command result for ENTRY."))

(defgeneric acp-wire-prompt-duplicate (version agent session entry)
  (:documentation "Handle a durable duplicate command_id admission for ENTRY."))

(defgeneric acp-wire-prompt-promoted (version agent session entry turn)
  (:documentation "Handle a queued ENTRY promoted into TURN."))

(defgeneric acp-wire-prompt-rejected (version agent session entry result)
  (:documentation "Handle a rejected start_turn command result for ENTRY."))

(defgeneric acp-wire-prompt-withdrawn (version agent session entry)
  (:documentation "Handle a queued ENTRY withdrawn after session/cancel."))

(defgeneric acp-wire-turn-ended (version agent session entry kind payload)
  (:documentation "Finish ENTRY once its turn ends with KIND and PAYLOAD."))

(defgeneric acp-wire-slash-finished (version agent session entry text)
  (:documentation "Emit slash TEXT and finish ENTRY under VERSION."))

(defgeneric acp-wire-permission-request (version session qid title detail options)
  (:documentation "Build session/request_permission params for VERSION."))

(defgeneric acp-wire-replay-finished (version agent session opening resumed title)
  (:documentation "Complete session/load or session/resume replay for VERSION."))

(defgeneric acp-wire-close-pending (version agent session entries)
  (:documentation "Answer pending prompt ENTRIES when SESSION closes locally."))

(defgeneric acp-wire-method-handler (version method)
  (:documentation "Return a handler (LAMBDA (AGENT ID PARAMS)) for METHOD under VERSION, or NIL."))

;;; --- v1 wire adapter --------------------------------------------------------

(defmethod acp-wire-initialize ((version (eql :v1)) agent params)
  (declare (ignore agent params))
  (json-object
   "protocolVersion" 1
   "agentCapabilities" (json-object
                        "loadSession" t
                        "promptCapabilities" (json-object "image" t "audio" nil "embeddedContext" t)
                        "mcpCapabilities" (json-object "http" t "sse" nil)
                        "sessionCapabilities" (json-object "list" (json-object)
                                                           "resume" (json-object)
                                                           "fork" (json-object)
                                                           "delete" (json-object)
                                                           "close" (json-object)))
   "authMethods" #()
   "agentInfo" (json-object "name" "nodecode" "title" "Nodecode"
                            "version" (or (ignore-errors (effective-version)) *user-agent-version*))))

(defmethod acp-wire-config-options ((version (eql :v1)) agent session)
  (multiple-value-bind (provider model groups order efforts effort)
      (acp-config-options-data agent session)
    (let ((options '()))
      (when (and provider model)
        (push (json-object "id" "model" "name" "Model" "category" "model" "type" "select"
                           "currentValue" (acp-model-value provider model)
                           "options" (map 'vector
                                          (lambda (id)
                                            (json-object "group" id "name" id
                                                         "options" (coerce (reverse (gethash id groups)) 'vector)))
                                          order))
              options))
      (when efforts
        (push (json-object "id" "effort" "name" "Reasoning" "category" "thought_level" "type" "select"
                           "currentValue" (or effort "default")
                           "options" (coerce (append (unless effort
                                                       (list (json-object "value" "default"
                                                                          "name" "Model default")))
                                                     (loop for rung in efforts
                                                           collect (json-object "value" rung "name" rung)))
                                             'vector))
              options))
      (coerce (reverse options) 'vector))))

(defmethod acp-wire-available-commands ((version (eql :v1)) agent)
  (coerce (remove-if (lambda (command)
                       (member (gethash "name" command) +acp-unlisted-commands+ :test #'string=))
                     (acp-slash-catalog agent))
          'vector))

(defmethod acp-wire-session-setup-result ((version (eql :v1)) agent session &key session-id)
  (values (json-object :opt "sessionId" session-id
                       "configOptions" (acp-session-config agent session))
          (lambda () (acp-commands-update agent session))))

(defmethod acp-wire-diff-blocks ((version (eql :v1)) files &key binary)
  (declare (ignore binary))
  (acp-diff-content files))

(defmethod acp-wire-tool-started ((version (eql :v1)) session payload)
  (let* ((name (or (json-value payload :text "tool-name") "tool"))
         (arguments (or (json-value payload :string "arguments") ""))
         (id (or (json-value payload :text "call-id") (nlk:make-durable-id "call")))
         (activity (acp-activity name arguments))
         (kind (acp-call-kind name activity)))
    (setf (gethash id session.calls) (cons name arguments))
    (json-object "sessionUpdate" "tool_call"
                 "toolCallId" id
                 "name" name
                 "title" (acp-call-title name activity :running t)
                 "kind" kind
                 "status" "in_progress"
                 :opt "locations" (acp-locations session activity '())
                 "rawInput" (acp-raw-input name arguments))))

(defmethod acp-wire-chunk ((version (eql :v1)) agent session kind text &key message-id)
  (declare (ignore message-id))
  (when (plusp (length text))
    (acp-update agent session (json-object "sessionUpdate" kind "content" (acp-text-block text)))))

(defmethod acp-wire-prompt ((version (eql :v1)) agent id session text images params)
  (declare (ignore params))
  ;; v1 admits one uncancelled prompt at a time. When an earlier prompt was
  ;; cancelled and is still winding down, core's #545 durable queue accepts
  ;; this follow-up directly and promotes it as soon as the cancelled turn ends.
  (when (bt2:with-lock-held (agent.lock)
          (some (lambda (entry) (not entry.cancelled)) session.prompts))
    (acp-refuse -32602 "a prompt is already running in session ~a" session.id))
  (acp-start-prompt agent id session text images))

(defmethod acp-wire-prompt-accepted ((version (eql :v1)) agent session entry turn)
  (declare (ignore agent session entry turn))
  nil)

(defmethod acp-wire-prompt-duplicate ((version (eql :v1)) agent session entry)
  (declare (ignore agent session entry))
  nil)

(defmethod acp-wire-prompt-promoted ((version (eql :v1)) agent session entry turn)
  (declare (ignore agent session entry turn))
  nil)

(defmethod acp-wire-prompt-rejected ((version (eql :v1)) agent session entry result)
  (declare (ignore session))
  (acp-respond-error agent entry.id
                     (if (member (json-value result :string "code")
                                 '("unknown_provider" "effort_unsupported" "session_pinned")
                                 :test #'equal)
                         -32602 -32603)
                     (or (json-value result :text "message") "the prompt was refused")))

(defmethod acp-wire-prompt-withdrawn ((version (eql :v1)) agent session entry)
  (declare (ignore session))
  (acp-respond agent entry.id (json-object "stopReason" "cancelled")))

(defmethod acp-wire-turn-ended ((version (eql :v1)) agent session entry kind payload)
  (declare (ignore session))
  (let ((usage (acp-turn-usage entry)))
    (flet ((stop (reason)
             (acp-respond agent entry.id
                          (json-object "stopReason" reason :opt "usage" usage))))
      (cond (entry.cancelled (stop "cancelled"))
            ((equal kind "turn.completed") (stop "end_turn"))
            ((equal kind "turn.cancelled") (stop "cancelled"))
            (t (acp-respond-error agent entry.id -32603
                                  (or (json-value payload :text "detail") "the turn failed")))))))

(defmethod acp-wire-slash-finished ((version (eql :v1)) agent session entry text)
  (acp-chunk agent session "agent_message_chunk" text)
  (acp-respond agent entry.id
               (json-object "stopReason" (if entry.cancelled "cancelled" "end_turn"))))

(defmethod acp-wire-permission-request ((version (eql :v1)) session qid title detail options)
  (json-object
   "sessionId" session.id
   "toolCall" (json-object "toolCallId" qid
                           "title" title
                           :opt "content"
                           (when detail
                             (vector (json-object "type" "content"
                                                  "content" (acp-text-block detail)))))
   "options" options))

(defmethod acp-wire-replay-finished ((version (eql :v1)) agent session opening resumed title)
  (unless resumed
    (acp-title agent session title))
  (when opening
    (acp-respond agent opening (json-object "configOptions" (acp-session-config agent session)))
    (acp-commands-update agent session)
    (when session.begun (acp-usage-update agent session))))

(defmethod acp-wire-close-pending ((version (eql :v1)) agent session entries)
  (declare (ignore session))
  (dolist (entry entries)
    (when entry.id
      (acp-respond agent entry.id (json-object "stopReason" "cancelled")))))

(defmethod acp-wire-method-handler ((version (eql :v1)) method)
  (cond
    ((equal method "authenticate") (lambda (agent id params) (declare (ignore agent id params)) nil))
    ((equal method "session/new") (lambda (agent id params) (declare (ignore id)) (acp-new-session agent params)))
    ((equal method "session/load") (lambda (agent id params) (acp-load-session agent id params :history t)))
    ((equal method "session/resume") (lambda (agent id params) (acp-load-session agent id params)))
    ((equal method "session/fork") (lambda (agent id params) (declare (ignore id)) (acp-fork-session agent params)))
    ((equal method "session/list") (lambda (agent id params) (declare (ignore id)) (acp-list-sessions agent params)))
    ((equal method "session/delete") (lambda (agent id params) (declare (ignore id)) (acp-delete-session agent params)))
    ((equal method "session/close") (lambda (agent id params) (declare (ignore id)) (acp-close-session agent params)))
    ((equal method "session/prompt") (lambda (agent id params) (acp-prompt agent id params)))
    ((equal method "session/set_config_option")
     (lambda (agent id params) (declare (ignore id)) (acp-set-config-option agent params)))))

;;; --- v2 wire adapter --------------------------------------------------------

(defun acp-v2-whole-message (agent session kind message-id text)
  "Emit a v2 whole-entity message update (user_message, agent_message, or
agent_thought) during history replay when TEXT is non-empty."
  (when (plusp (length text))
    (acp-update agent session
                (json-object "sessionUpdate" kind
                             "messageId" (or message-id (nlk:make-durable-id "msg"))
                             "content" (vector (acp-text-block text))))))

(defun acp-v2-insert-prompt (agent session entry)
  "Complete v2 prompt insertion for ENTRY: record idempotencyKey, echo
user_message with ENTRY.MESSAGE-ID, transition state_update to running, and
answer the held session/prompt RPC id with {messageId}."
  (let ((rpc-id (bt2:with-lock-held (agent.lock)
                  (when entry.idempotency-key
                    (setf (gethash entry.idempotency-key session.idempotency) entry.message-id))
                  (shiftf entry.id nil))))
    (when rpc-id
      (acp-update agent session
                  (json-object "sessionUpdate" "user_message"
                               "messageId" entry.message-id
                               "content" (if (plusp (length entry.text))
                                             (vector (acp-text-block entry.text))
                                             #())))
      (acp-v2-state-update agent session "running")
      (acp-respond agent rpc-id (json-object "messageId" entry.message-id)))))

(defun acp-v2-chunk-message-id (agent session kind message-id)
  "Return the required v2 messageId for a chunk of KIND on SESSION."
  (cond (message-id message-id)
        ((equal kind "agent_message_chunk")
         (bt2:with-lock-held (agent.lock)
           (or session.message-id
               (setf session.message-id (nlk:make-durable-id "msg")))))
        ((equal kind "agent_thought_chunk")
         (bt2:with-lock-held (agent.lock)
           (or session.thought-id
               (setf session.thought-id (nlk:make-durable-id "thought")))))
        (t (nlk:make-durable-id "user"))))

(defmethod acp-wire-initialize ((version (eql :v2)) agent params)
  (declare (ignore agent params))
  (json-object
   "protocolVersion" 2
   "info" (json-object "name" "nodecode" "title" "Nodecode"
                       "version" (or (ignore-errors (effective-version)) *user-agent-version*))
   "capabilities" (json-object
                   "session" (json-object
                              "prompt" (json-object "image" (json-object)
                                                    "embeddedContext" (json-object))
                              "mcp" (json-object "stdio" (json-object)
                                                 "http" (json-object))
                              "fork" (json-object)
                              "delete" (json-object)))
   "authMethods" #()))

(defmethod acp-wire-config-options ((version (eql :v2)) agent session)
  (multiple-value-bind (provider model groups order efforts effort)
      (acp-config-options-data agent session)
    (let ((options '()))
      (when (and provider model)
        (push (json-object "configId" "model" "name" "Model" "category" "model" "type" "select"
                           "currentValue" (acp-model-value provider model)
                           "options" (map 'vector
                                          (lambda (id)
                                            (json-object "groupId" id "name" id
                                                         "options" (coerce (reverse (gethash id groups)) 'vector)))
                                          order))
              options))
      (when efforts
        (push (json-object "configId" "effort" "name" "Reasoning" "category" "thought_level" "type" "select"
                           "currentValue" (or effort "default")
                           "options" (coerce (append (unless effort
                                                       (list (json-object "value" "default"
                                                                          "name" "Model default")))
                                                     (loop for rung in efforts
                                                           collect (json-object "value" rung "name" rung)))
                                             'vector))
              options))
      (coerce (reverse options) 'vector))))

(defmethod acp-wire-available-commands ((version (eql :v2)) agent)
  (coerce (mapcar (lambda (command)
                    (json-object "type" "command"
                                 "name" (gethash "name" command)
                                 "description" (or (gethash "description" command) "")))
                  (remove-if (lambda (command)
                               (member (gethash "name" command) +acp-unlisted-commands+ :test #'string=))
                             (acp-slash-catalog agent)))
          'vector))

(defmethod acp-wire-session-setup-result ((version (eql :v2)) agent session &key session-id)
  (let* ((config (acp-session-config agent session))
         (commands (acp-available-commands agent)))
    (setf session.told-commands (encode-json-object (json-object "c" commands)))
    (values (json-object :opt "sessionId" session-id
                         "configOptions" config
                         "availableCommands" commands)
            nil)))

(defmethod acp-wire-diff-blocks ((version (eql :v2)) files &key binary)
  (append
   (loop for (path created deleted nil patch) in files
         collect (json-object "type" "diff"
                              "changes" (vector (json-object "operation" (cond (created "add")
                                                                               (deleted "delete")
                                                                               (t "modify"))
                                                             "path" path))
                              :opt "patch" (when patch
                                             (json-object "format" "git_patch" "text" patch))))
   (loop for (path created deleted) in binary
         collect (json-object "type" "diff"
                              "changes" (vector (json-object "operation" (cond (created "add")
                                                                               (deleted "delete")
                                                                               (t "modify"))
                                                             "path" path
                                                             "fileType" "binary"))))))

(defmethod acp-wire-tool-started ((version (eql :v2)) session payload)
  (let* ((name (or (json-value payload :text "tool-name") "tool"))
         (arguments (or (json-value payload :string "arguments") ""))
         (id (or (json-value payload :text "call-id") (nlk:make-durable-id "call")))
         (activity (acp-activity name arguments))
         (kind (acp-call-kind name activity)))
    (setf (gethash id session.calls) (cons name arguments))
    (json-object "sessionUpdate" "tool_call_update"
                 "toolCallId" id
                 "name" name
                 "title" (acp-call-title name activity :running t)
                 "kind" kind
                 "status" "in_progress"
                 :opt "locations" (acp-locations session activity '())
                 "rawInput" (acp-raw-input name arguments))))

(defmethod acp-wire-chunk ((version (eql :v2)) agent session kind text &key message-id)
  (when (plusp (length text))
    (acp-update agent session
                (json-object "sessionUpdate" kind
                             "messageId" (acp-v2-chunk-message-id agent session kind message-id)
                             "content" (acp-text-block text)))))

(defmethod acp-wire-prompt ((version (eql :v2)) agent id session text images params)
  (let ((raw-key (gethash "idempotencyKey" params))
        (key nil))
    (unless (member raw-key '(nil :null))
      (unless (and (stringp raw-key) (<= 1 (length raw-key) 255))
        (acp-refuse -32602 "idempotencyKey must be a non-empty string up to 255 characters"))
      (setf key raw-key))
    (when key
      (when-let (existing (bt2:with-lock-held (agent.lock)
                            (or (gethash key session.idempotency)
                                (when-let (entry (find key session.prompts
                                                       :key #'acp-prompt-entry-idempotency-key
                                                       :test #'equal))
                                  entry.message-id))))
        (acp-respond agent id (json-object "messageId" existing))
        (return-from acp-wire-prompt :deferred)))
    ;; v2 admits concurrent/queued prompts directly into core's #545 durable
    ;; queue and keeps the RPC id pending until the prompt is actually inserted.
    (acp-start-prompt agent id session text images :idempotency-key key)))

(defmethod acp-wire-prompt-accepted ((version (eql :v2)) agent session entry turn)
  (declare (ignore turn))
  (acp-v2-insert-prompt agent session entry))

(defmethod acp-wire-prompt-duplicate ((version (eql :v2)) agent session entry)
  (let ((rpc-id (bt2:with-lock-held (agent.lock)
                  (when entry.idempotency-key
                    (setf (gethash entry.idempotency-key session.idempotency) entry.message-id))
                  (shiftf entry.id nil))))
    (when rpc-id
      (acp-respond agent rpc-id (json-object "messageId" entry.message-id)))))

(defmethod acp-wire-prompt-promoted ((version (eql :v2)) agent session entry turn)
  (declare (ignore turn))
  (acp-v2-insert-prompt agent session entry))

(defmethod acp-wire-prompt-rejected ((version (eql :v2)) agent session entry result)
  (let ((code (if (member (json-value result :string "code")
                          '("unknown_provider" "effort_unsupported" "session_pinned")
                          :test #'equal)
                  -32602 -32603))
        (message (or (json-value result :text "message") "the prompt was refused"))
        (rpc-id (bt2:with-lock-held (agent.lock) (shiftf entry.id nil))))
    (if rpc-id
        (acp-respond-error agent rpc-id code message)
        (acp-v2-state-update agent session "idle"
                             :stop-reason "error"
                             :error (json-object "code" code "message" message)))))

(defmethod acp-wire-prompt-withdrawn ((version (eql :v2)) agent session entry)
  (declare (ignore session))
  (when-let (rpc-id (bt2:with-lock-held (agent.lock) (shiftf entry.id nil)))
    (acp-respond-error agent rpc-id -32800 "prompt cancelled before insertion")))

(defmethod acp-wire-turn-ended ((version (eql :v2)) agent session entry kind payload)
  (when entry.id
    (acp-v2-insert-prompt agent session entry))
  (let ((usage (acp-turn-usage entry)))
    (cond (entry.cancelled
           (acp-v2-state-update agent session "idle" :stop-reason "cancelled" :usage usage))
          ((equal kind "turn.completed")
           (acp-v2-state-update agent session "idle" :stop-reason "end_turn" :usage usage))
          ((equal kind "turn.cancelled")
           (acp-v2-state-update agent session "idle" :stop-reason "cancelled" :usage usage))
          (t
           (acp-v2-state-update agent session "idle"
                                :stop-reason "error"
                                :error (json-object "code" -32603
                                                    "message" (or (json-value payload :text "detail")
                                                                  "the turn failed"))
                                :usage usage)))))

(defmethod acp-wire-slash-finished ((version (eql :v2)) agent session entry text)
  (acp-chunk agent session "agent_message_chunk" text)
  (bt2:with-lock-held (agent.lock)
    (setf session.message-id nil session.thought-id nil))
  (acp-v2-state-update agent session "idle"
                       :stop-reason (if entry.cancelled "cancelled" "end_turn")))

(defmethod acp-wire-permission-request ((version (eql :v2)) session qid title detail options)
  (json-object
   "sessionId" session.id
   "title" title
   :opt "description" detail
   "subject" (json-object "type" "tool_call"
                          "toolCall" (json-object "toolCallId" qid "title" title))
   "options" options))

(defmethod acp-wire-replay-finished ((version (eql :v2)) agent session opening resumed title)
  (let ((replayed (shiftf session.opening-replay nil)))
    (when (and opening replayed)
      (acp-update agent session (json-object "sessionUpdate" "replay_complete")))
    (unless resumed
      (acp-title agent session title))
    (when opening
      (acp-v2-state-update agent session session.v2-state)
      (let* ((config (acp-session-config agent session))
             (commands (acp-available-commands agent)))
        (setf session.told-commands (encode-json-object (json-object "c" commands)))
        (acp-respond agent opening (json-object "configOptions" config
                                                "availableCommands" commands)))
      (when session.begun (acp-usage-update agent session)))))

(defmethod acp-wire-close-pending ((version (eql :v2)) agent session entries)
  (dolist (entry entries)
    (when-let (rpc-id (bt2:with-lock-held (agent.lock) (shiftf entry.id nil)))
      (acp-respond-error agent rpc-id -32800 "session closed before prompt insertion")))
  (when (bt2:with-lock-held (agent.lock)
          (not (equal session.v2-state "idle")))
    (acp-v2-state-update agent session "idle" :stop-reason "cancelled")))

(defmethod acp-wire-method-handler ((version (eql :v2)) method)
  (cond
    ((equal method "session/new") (lambda (agent id params) (declare (ignore id)) (acp-new-session agent params)))
    ((equal method "session/resume") (lambda (agent id params) (acp-resume-session-v2 agent id params)))
    ((equal method "session/fork") (lambda (agent id params) (declare (ignore id)) (acp-fork-session agent params)))
    ((equal method "session/list") (lambda (agent id params) (declare (ignore id)) (acp-list-sessions agent params)))
    ((equal method "session/delete") (lambda (agent id params) (declare (ignore id)) (acp-delete-session agent params)))
    ((equal method "session/close") (lambda (agent id params) (declare (ignore id)) (acp-close-session agent params)))
    ((equal method "session/prompt") (lambda (agent id params) (acp-prompt agent id params)))
    ((equal method "session/set_config_option")
     (lambda (agent id params) (declare (ignore id)) (acp-set-config-option agent params)))))

;;; --- dispatch ---------------------------------------------------------------

(defun acp-valid-request-id-p (id)
  "Whether ID is a legal JSON-RPC 2.0 request id (a string or integer)."
  (or (stringp id) (integerp id)))

(defun acp-dispatch (agent message)
  "One message from the client: a request answered, a notification acted on,
or an answer to a request of ours."
  (let ((method (json-value message :string "method"))
        (params (or (json-value message :object "params") (make-hash-table :test #'equal))))
    (multiple-value-bind (id id-present-p) (gethash "id" message)
      (cond
        ((null method)
         (when (and id-present-p (acp-valid-request-id-p id))
           (acp-answered agent message)))
        ((not id-present-p)
         (cond ((equal method "session/cancel")
                (when-let (session (ignore-errors (acp-session-of agent params)))
                  (acp-cancel agent session)))
               ((equal method "$/cancel_request")
                (acp-cancel-request agent (gethash "requestId" params)))))
        ((not (acp-valid-request-id-p id))
         (acp-respond-error agent nil -32600 "request id must be a string or integer, never null"))
        (t
         (handler-case
             (multiple-value-bind (result after)
                 (cond
                   ((equal method "initialize") (acp-initialize agent params))
                   ((not agent.initialized)
                    (acp-refuse -32600 "~a came before initialize: initialize the connection first" method))
                   (t
                    (setf agent.other-request-seen t)
                    (if-let (handler (acp-wire-method-handler (acp-protocol-key agent) method))
                      (funcall handler agent id params)
                      (acp-refuse -32601 "~a is not a method this agent has" method))))
               (unless (eq result :deferred)
                 (acp-respond agent id result)
                 (when after (funcall after))))
           (acp-refusal (refusal)
             (acp-respond-error agent id (acp-refusal-code refusal) (acp-refusal-message refusal)
                                (acp-refusal-data refusal)))
           (error (condition)
             (acp-respond-error agent id -32603 (princ-to-string condition)))))))))

(defun acp-read-line (agent line)
  "One line from the client: a message, or the error a line that is none answers."
  (let ((message (handler-case (nlk:decode-json line)
                   (error () (acp-respond-error agent nil -32700 "not JSON") nil))))
    (cond ((hash-table-p message) (acp-dispatch agent message))
          (message (acp-respond-error agent nil -32600 "a message is one JSON object")))))

;;; --- the process ------------------------------------------------------------

(defun run-acp (&key port token find-port (input *standard-input*) (output *standard-output*)
                     (pid (sb-posix:getpid)) protocol-mode)
  "Serve one ACP client on INPUT and OUTPUT against the gateway at PORT,
TOKEN its operator token, FIND-PORT how a link the gateway let go finds the
organism serving next (a function of a deadline), PID the process it says
it is (this one's; a test names another), PROTOCOL-MODE auto|1|2. => :EOF
once INPUT ends, or why the agent could not go on."
  (let ((agent (make-acp-agent :output output :port port :token token
                               :find-port find-port :pid pid
                               :protocol-mode (acp-resolve-protocol-mode protocol-mode))))
    (spawn "acp-input"
      (loop for line = (handler-case (read-line input nil nil)
                         (error (condition) (acp-end agent (format nil "stdin: ~a" condition)) nil))
            while (and line (null agent.outcome))
            do (let ((text (string-trim '(#\Space #\Tab #\Return) line)))
                 (when (plusp (length text))
                   (handler-case (acp-read-line agent text)
                     (error (condition)
                       (format *error-output* "nodecode acp: ~a~%" condition)))))
            finally (acp-end agent :eof)))
    ;; Parked for the agent's life, each link pinged every idle beat so the
    ;; gateway's read timeout never takes a quiet client for a dead one.
    (loop until (bt2:wait-on-semaphore agent.done :timeout *sync-keepalive-seconds*)
          do (dolist (session (bt2:with-lock-held (agent.lock)
                                (alexandria:hash-table-values agent.sessions)))
               (when (and session.ws (eq session.link :attached))
                 (ignore-errors (wsd:send-ping session.ws)))))
    ;; The organism outlives this client when it serves on: what the client
    ;; handed its sessions goes with the client.
    (dolist (session (bt2:with-lock-held (agent.lock)
                       (alexandria:hash-table-values agent.sessions)))
      (acp-cancel-open-questions agent session)
      (acp-drop-mcp-servers agent session)
      (acp-detach session))
    agent.outcome))

(defun acp-main (store-path &key protocol-mode)
  "`nodecode acp': an Agent Client Protocol agent on stdio for the organism
serving STORE-PATH, started here and fronted by this process when none does.
Exits 0 when stdin ends; signals why when the organism cannot be reached."
  ;; Runs before any folder loads, as `nodecode rpc' does: stdout is the
  ;; client's, so anything else this process would print goes to stderr.
  (let* ((path (merge-pathnames (or store-path nlk::*default-store-path*)))
         (output *standard-output*)
         (*standard-output* *error-output*)
         (outcome nil))
    (flet ((find-port (deadline) (store-organism-port path deadline)))
      (with-cleanup ((stop-front :why (and (eq outcome :eof) "quit")))
        (let ((port (or (find-port (deadline-after *rpc-attach-seconds*))
                        (error "no organism serves ~a" (namestring path)))))
          (setf outcome (run-acp :port port :token (gateway-configured-operator-token)
                                 :find-port #'find-port :output output
                                 :protocol-mode protocol-mode)))))
    (unless (eq outcome :eof)
      (error "~a" outcome))
    (uiop:finish-outputs)
    (uiop:quit 0 nil)))
