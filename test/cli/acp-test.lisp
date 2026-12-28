;;;; acp-test.lisp --- an ACP client's agent (cli/acp.lisp): its JSON-RPC in,
;;;; the gateway's sessions out as session/update.
;;;;
;;;; SPDX-License-Identifier: MIT

(in-package #:nodecode.test)

(defmacro with-acp ((port send messages outcome &key pid protocol-mode) &body body)
  "Run RUN-ACP on PORT's gateway over two pipes, with SEND writing one
message (a JSON object) to its stdin, MESSAGES answering every line it wrote
to its stdout so far, parsed, and OUTCOME answering what it returned once it
has; PID, when given, the process it says it is. BODY's end closes its stdin."
  (alexandria:with-gensyms (thread result lines stdin feed stdout drain reader)
    `(multiple-value-bind (,stdin ,feed) (rpc-pipe)
       (multiple-value-bind (,drain ,stdout) (rpc-pipe)
         (let* ((,result (list :running))
                (,lines (sb-concurrency:make-queue))
                (,reader (nlk:spawn "acp-test-reader"
                           (loop for line = (read-line ,drain nil nil)
                                 while line do (sb-concurrency:enqueue line ,lines))))
                (,thread (nlk:spawn "acp-test"
                           (setf (car ,result)
                                 (nlk:with-cleanup ((ignore-errors (close ,stdout)))
                                   (nle::run-acp :port ,port :token "test-token"
                                                 :input ,stdin :output ,stdout
                                                 ,@(and pid `(:pid ,pid))
                                                 ,@(and protocol-mode `(:protocol-mode ,protocol-mode))))))))
           (flet ((,send (object)
                    (write-line (nlk:encode-json-object object) ,feed)
                    (finish-output ,feed))
                  (,messages () (mapcar #'nlk:decode-json (sb-concurrency:list-queue-contents ,lines)))
                  (,outcome () (car ,result)))
             (declare (ignorable #',send #',messages #',outcome))
             (nlk:with-cleanup ((ignore-errors (close ,feed))
                                (ignore-errors (bt2:join-thread ,thread))
                                (ignore-errors (bt2:join-thread ,reader))
                                (ignore-errors (close ,stdin))
                                (ignore-errors (close ,drain)))
               ,@body)))))))

(defun acp-call (id method params)
  "The JSON-RPC request ID calling METHOD with PARAMS."
  (nlk:json-object "jsonrpc" "2.0" "id" id "method" method "params" params))

(defun acp-answer (messages id)
  "The answer among MESSAGES to the request ID."
  (find-if (lambda (message) (and (equal id (gethash "id" message))
                                  (null (gethash "method" message))))
           messages))

(defun acp-updates (messages &optional kind)
  "The session/update payloads among MESSAGES, those of KIND when given."
  (loop for message in messages
        for update = (and (equal "session/update" (gethash "method" message))
                          (nlk:json-value message :object "params" "update"))
        when (and update (or (null kind) (equal kind (gethash "sessionUpdate" update))))
          collect update))

(defun acp-chunks-text (messages kind)
  "The text every chunk of KIND among MESSAGES carried, in order."
  (format nil "~{~a~}" (mapcar (lambda (update) (nlk:json-value update :string "content" "text"))
                               (acp-updates messages kind))))

(defun acp-open-session (send messages)
  "Initialize and open a session in the fixture folder over SEND; => its id."
  (funcall send (acp-call 1 "initialize" (nlk:json-object "protocolVersion" 1)))
  (funcall send (acp-call 2 "session/new" (nlk:json-object "cwd" (namestring (fixture-workspace))
                                                           "mcpServers" #())))
  (await (:timeout 10) (nlk:json-value (acp-answer (funcall messages) 2) :string "result" "sessionId")))

(deftest acp-initialize-says-what-the-agent-does ()
  (with-gateway-session (port "acp-init" :cwd (namestring (fixture-workspace)))
    (with-acp (port send messages outcome)
      (send (acp-call 1 "initialize" (nlk:json-object "protocolVersion" 1)))
      (let ((answer (await (:timeout 10) (acp-answer (messages) 1))))
        (is-present answer "initialize is answered"
          (is (eql 1 (nlk:json-value answer :integer "result" "protocolVersion")))
          (is (eq t (nlk:json-value answer :boolean "result" "agentCapabilities" "loadSession")))
          (is (eq t (nlk:json-value answer :boolean "result" "agentCapabilities" "promptCapabilities" "image")))
          (is (nlk:json-value answer :object "result" "agentCapabilities" "sessionCapabilities" "list"))
          (is (equal "nodecode" (nlk:json-value answer :string "result" "agentInfo" "name"))))))))

(deftest acp-a-prompt-is-a-turn-answered-with-its-stop-reason ()
  ;; A session/new is a gateway session in the client's folder, and a
  ;; session/prompt the turn that runs there: its words come back as message
  ;; chunks before the prompt is answered end_turn, and the client's own
  ;; prompt is never sent back to it.
  (with-temp-gateway (port)
    (with-stub-provider ((wire-message "assistant" :content "pong"))
      (with-acp (port send messages outcome)
        (let ((id (acp-open-session #'send #'messages)))
          (is (stringp id) "session/new names the session")
          (is (nlk:session-exists-p id) "a gateway session the shell can open too")
          (send (acp-call 3 "session/prompt"
                          (nlk:json-object "sessionId" id
                                           "prompt" (vector (nlk:json-object "type" "text" "text" "ping")))))
          (let ((answer (await (:timeout 15) (acp-answer (messages) 3))))
            (is-present answer "the prompt is answered once its turn ends"
              (is (equal "end_turn" (nlk:json-value answer :string "result" "stopReason")))))
          (let* ((all (messages))
                 (answered (position 3 all :key (lambda (m) (and (null (gethash "method" m)) (gethash "id" m)))))
                 (chunks-after (remove-if (lambda (message) (< (position message all) answered))
                                          (remove-if-not (lambda (m) (equal "session/update" (gethash "method" m))) all))))
            (is (equal "pong" (acp-chunks-text all "agent_message_chunk")))
            (is (null (acp-updates all "user_message_chunk")))
            (is (null (acp-updates chunks-after "agent_message_chunk")) "every chunk comes before the answer")))))))

(deftest acp-a-tool-call-opens-and-closes-in-the-client ()
  (with-temp-gateway (port)
    (with-stub-provider ((wire-message "assistant"
                                       :tool-calls (vector (wire-tool-call "call-1" "eval"
                                                                           "{\"form\":\";; add them\\n(+ 1 2)\"}")))
                         (wire-message "assistant" :content "three"))
      (with-acp (port send messages outcome)
        (let ((id (acp-open-session #'send #'messages)))
          (send (acp-call 3 "session/prompt"
                          (nlk:json-object "sessionId" id
                                           "prompt" (vector (nlk:json-object "type" "text" "text" "add")))))
          (is (await (:timeout 15) (acp-answer (messages) 3)))
          (let ((call (first (acp-updates (messages) "tool_call")))
                (done (first (acp-updates (messages) "tool_call_update"))))
            (is-present call "the call opens as it starts"
              (is (equal "call-1" (gethash "toolCallId" call)))
              (is (equal "add them" (gethash "title" call)) "titled by its note")
              (is (equal "in_progress" (gethash "status" call))))
            (is-present done "and closes with its result"
              (is (equal "completed" (gethash "status" done)))
              (is (search "3" (nlk:json-value (aref (gethash "content" done) 0) :string "content" "text")))))
          (is (equal "three" (acp-chunks-text (messages) "agent_message_chunk"))))))))

(deftest acp-load-sends-the-conversation-again-before-it-answers ()
  (with-temp-gateway (port)
    (let (id)
      (with-stub-provider ((wire-message "assistant" :content "pong"))
        (with-acp (port send messages outcome)
          (setf id (acp-open-session #'send #'messages))
          (send (acp-call 3 "session/prompt"
                          (nlk:json-object "sessionId" id
                                           "prompt" (vector (nlk:json-object "type" "text" "text" "ping")))))
          (await (:timeout 15) (acp-answer (messages) 3))))
      (with-acp (port send messages outcome)
        (send (acp-call 1 "initialize" (nlk:json-object "protocolVersion" 1)))
        (send (acp-call 2 "session/load" (nlk:json-object "sessionId" id
                                                          "cwd" (namestring (fixture-workspace))
                                                          "mcpServers" #())))
        (let ((answer (await (:timeout 10) (acp-answer (messages) 2))))
          (is-present answer "session/load is answered"
            (is (vectorp (nlk:json-value answer :any "result" "configOptions"))))
          (let* ((all (messages))
                 (answered (position answer all)))
            (is (equal "ping" (acp-chunks-text (subseq all 0 answered) "user_message_chunk")))
            (let ((before (subseq all 0 answered)))
              (is (equal "pong" (acp-chunks-text before "agent_message_chunk")) "the history comes before the answer"))))
        (send (acp-call 3 "session/list" (nlk:json-object "cwd" (namestring (fixture-workspace)))))
        (let ((listed (await (:timeout 10) (acp-answer (messages) 3))))
          (let ((ids (map 'list (lambda (row) (gethash "sessionId" row)) (nlk:json-value listed :array "result" "sessions"))))
            (is (member id ids :test #'equal) "session/list lists it under its folder")))
        (send (acp-call 4 "session/load" (nlk:json-object "sessionId" "s-none" "cwd" "/" "mcpServers" #())))
        (let ((code (nlk:json-value (await (:timeout 10) (acp-answer (messages) 4)) :integer "error" "code")))
          (is (eql -32002 code) "an unknown session is not found"))))))

(deftest acp-a-question-is-the-clients-permission-prompt ()
  ;; What the organism asks whoever watches (the guard's ask) reaches the
  ;; client as session/request_permission, and the option it picks is the
  ;; answer.
  (with-temp-gateway (port)
    (with-acp (port send messages outcome)
      (let* ((id (acp-open-session #'send #'messages))
             (asked (list nil))
             (asker (nlk:spawn "acp-test-ask"
                      (setf (car asked)
                            (multiple-value-list
                             (nle::ask-operator "Run rm -rf build?" :choices '("Allow" "Deny")
                                                                     :session-id id :seconds 10))))))
        (let ((request (await (:timeout 10)
                         (find "session/request_permission" (messages)
                               :key (lambda (m) (gethash "method" m)) :test #'equal))))
          (is-present request "the question is asked as a permission prompt"
            (is (equal id (nlk:json-value request :string "params" "sessionId")))
            (is (equal "Run rm -rf build?" (nlk:json-value request :string "params" "toolCall" "title")))
            (is (equal '("allow_once" "reject_once")
                       (map 'list (lambda (option) (gethash "kind" option))
                            (nlk:json-value request :array "params" "options"))))
            (send (nlk:json-object "jsonrpc" "2.0" "id" (gethash "id" request)
                                   "result" (nlk:json-object "outcome" (nlk:json-object "outcome" "selected"
                                                                                        "optionId" "Allow"))))))
        (bt2:join-thread asker)
        (is (equal '("Allow" :answered) (car asked)) "the option picked is the answer")))))

(deftest acp-a-name-given-elsewhere-reaches-the-client ()
  ;; A session's name is no fact of its stream: the organism says it to every
  ;; shell, and the client is told it as a session_info_update.
  (with-gateway-session (port "acp-named" :cwd (namestring (fixture-workspace)))
    (with-acp (port send messages outcome)
      (send (acp-call 0 "initialize" (nlk:json-object "protocolVersion" 1)))
      (send (acp-call 1 "session/resume" (nlk:json-object "sessionId" "acp-named"
                                                          "cwd" (namestring (fixture-workspace))
                                                          "mcpServers" #())))
      (is (await (:timeout 10) (acp-answer (messages) 1)))
      (nle::set-session-title "acp-named" "Renamed elsewhere")
      (let ((update (await (:timeout 10) (first (acp-updates (messages) "session_info_update")))))
        (is-present update "the name reaches the client"
          (is (equal "Renamed elsewhere" (gethash "title" update))))))))

(deftest acp-refuses-what-it-cannot-do-in-json-rpc-terms ()
  (with-temp-gateway (port)
    (with-acp (port send messages outcome)
      (send (acp-call 0 "session/new" (nlk:json-object "cwd" (namestring (fixture-workspace)) "mcpServers" #())))
      (is (await (:timeout 10) (acp-answer (messages) 0)))
      (send (acp-call 1 "initialize" (nlk:json-object "protocolVersion" 1)))
      (send (acp-call 2 "session/bogus" (nlk:json-object)))
      (send (acp-call 3 "session/prompt" (nlk:json-object "sessionId" "s-none" "prompt" #())))
      (send (acp-call 4 "session/new" (nlk:json-object "cwd" "relative/path" "mcpServers" #())))
      (send (acp-call 5 "session/list" (nlk:json-object "cursor" "not-a-cursor")))
      (send (acp-call 6 "session/fork" (nlk:json-object "sessionId" "s-none"
                                                        "cwd" (namestring (fixture-workspace)))))
      (send (acp-call 7 "session/fork" (nlk:json-object "sessionId" "s-none" "cursorId" "never-issued"
                                                        "cwd" (namestring (fixture-workspace)))))
      (is (await (:timeout 10) (acp-answer (messages) 7)))
      (flet ((code (id) (nlk:json-value (acp-answer (messages) id) :integer "error" "code")))
        (is (eql -32600 (code 0)) "a request before initialize")
        (is (eql -32601 (code 2)) "an unknown method")
        (is (eql -32002 (code 3)) "a session never opened")
        (let ((named (nlk:json-value (acp-answer (messages) 3) :string "error" "data" "sessionId")))
          (is (equal "s-none" named) "the not-found names the session"))
        (is (eql -32602 (code 4)) "a folder that is not absolute")
        (is (eql -32602 (code 5)) "a cursor this agent never gave")
        (is (eql -32002 (code 6)) "a fork of a session that is not there")
        (is (eql -32602 (code 7)) "a fork at a cursor this agent never issued"))))
  (is (equal "allow_always" (nle::acp-choice-kind "Allow always")))
  (is (equal "reject_once" (nle::acp-choice-kind "Deny"))))

(deftest acp-a-workspace-diff-is-the-clients-diff ()
  ;; A changed file's git patch reaches the client as ACP diff content, a
  ;; block a hunk with the text either side of it, the path absolute; a new
  ;; file's old side is null, a deleted one's new side empty.
  (let* ((session (nle::make-acp-session :id "s" :cwd "/work/repo"))
         (metadata (nlk:json-object
                    "workspace_diff"
                    (nlk:json-object
                     "files" (vector (nlk:json-object
                                      "path" "src/a.txt" "added" 1 "removed" 1
                                      "patch" (format nil "diff --git a/src/a.txt b/src/a.txt~%--- a/src/a.txt~%+++ b/src/a.txt~%@@ -3,3 +3,3 @@ head~% one~%-two~%+TWO~% three~%@@ -20,2 +20,3 @@~% x~%+y~% z~%"))
                                     (nlk:json-object
                                      "path" "new.txt" "added" 2 "removed" 0
                                      "patch" (format nil "diff --git a/new.txt b/new.txt~%new file mode 100644~%--- /dev/null~%+++ b/new.txt~%@@ -0,0 +1,2 @@~%+hello~%+world~%"))
                                     (nlk:json-object
                                      "path" "gone.txt" "added" 0 "removed" 1
                                      "patch" (format nil "diff --git a/gone.txt b/gone.txt~%deleted file mode 100644~%--- a/gone.txt~%+++ /dev/null~%@@ -1 +0,0 @@~%-bye~%"))
                                     (nlk:json-object "path" "pic.png" "added" 0 "removed" 0 "binary" t)))))
         (files (nle::acp-diff-files session metadata))
         (blocks (nle::acp-diff-content files)))
    (let ((paths (mapcar #'first files))
          (texts '("/work/repo/src/a.txt" "/work/repo/new.txt" "/work/repo/gone.txt")))
      (is (equal texts paths) "every text file, absolute; a binary one has no text to show"))
    (is (eql 4 (length blocks)) "a block a hunk")
    (is-shape (first blocks)
      ("type" "diff") ("path" "/work/repo/src/a.txt")
      ("oldText" (format nil "one~%two~%three~%")) ("newText" (format nil "one~%TWO~%three~%")))
    (is-shape (second blocks) ("oldText" (format nil "x~%z~%")) ("newText" (format nil "x~%y~%z~%")))
    (is (eq :null (gethash "oldText" (third blocks))) "a new file has no old side")
    (is (equal (format nil "hello~%world~%") (gethash "newText" (third blocks))))
    (is (equal "" (gethash "newText" (fourth blocks))) "a deleted file has an empty new side")
    (let ((locations (nle::acp-locations session nil files)))
      (is (equal "/work/repo/src/a.txt" (gethash "path" (aref locations 0))))
      (is (eql 3 (gethash "line" (aref locations 0))) "at its first hunk's line"))
    (is (eql 2 (nle::acp-exit-code (format nil "built~%[exit 0]~%tests~%[exit 2]"))) "the last command's exit")
    (is (null (nle::acp-exit-code "no command ran")))))

(deftest acp-a-call-reads-as-the-transcript-tells-it ()
  ;; A call opens titled and kinded by what its snippet does, and closes said
  ;; again from what it did: its receipts, its diff, its command.
  (let ((session (nle::make-acp-session :id "s" :cwd "/work/repo")))
    (flet ((open-call (id form)
             (nle::acp-tool-call session (nlk:json-object "call-id" id "tool-name" "eval"
                                                          "arguments" (nlk:encode-json-object
                                                                       (nlk:json-object "form" form)))))
           (close-call (id result &optional metadata)
             (nle::acp-tool-result session (nlk:json-object "call-id" id "tool-name" "eval"
                                                            "result" result :opt "metadata" metadata))))
      (let ((call (open-call "c1" "(sh \"just lint\")")))
        (is-shape call ("kind" "execute") ("status" "in_progress")
          ((:string "rawInput" "command") "just lint" "the command rides where a client reads one")))
      (let ((done (close-call "c1" (format nil "ok~%[exit 0]")
                              (nlk:json-object "calls" (vector (nlk:json-object "verb" "sh" "source" "just lint"))))))
        (is-shape done ("status" "completed") ("kind" "execute")
          ((:integer "rawOutput" "exitCode") = 0)))
      (let ((call (open-call "c2" "(edit \"src/a.txt\" ($ \"old\") ($ \"new\"))")))
        (is (equal "edit" (gethash "kind" call)))
        (is (equal "/work/repo/src/a.txt" (nlk:json-value (aref (gethash "locations" call) 0) :string "path"))))
      (let ((done (close-call "c2" "edited /work/repo/src/a.txt: line 4, -1 +1"
                              (nlk:json-object
                               "calls" (vector (nlk:json-object "verb" "edit" "source" "src/a.txt"))
                               "workspace_diff"
                               (nlk:json-object "files" (vector (nlk:json-object
                                                                 "path" "src/a.txt" "added" 1 "removed" 1
                                                                 "patch" (format nil "--- a/src/a.txt~%+++ b/src/a.txt~%@@ -4 +4 @@~%-old~%+new~%"))))))))
        (is-shape done ("kind" "edit") ("status" "completed"))
        (is (equal "diff" (nlk:json-value (aref (gethash "content" done) 0) :string "type")) "the diff comes first")
        (is (eql 4 (nlk:json-value (aref (gethash "locations" done) 0) :integer "line"))))
      ;; A command the transcript reads as a read still says what ran and
      ;; how it exited.
      (let ((call (open-call "c4" "(sh \"cat a.txt; exit 3\")")))
        (is-shape call ("kind" "read")
          ((:string "rawInput" "command") "cat a.txt; exit 3" "a read that ran a command says the command")))
      (let ((done (close-call "c4" (format nil "hello~%[exit 3]")
                              (nlk:json-object "calls" (vector (nlk:json-object "verb" "sh" "source" "cat a.txt; exit 3"))))))
        (is-shape done ("kind" "read")
          ((:string "rawInput" "command") "cat a.txt; exit 3")
          ((:integer "rawOutput" "exitCode") = 3)))
      (open-call "c3" "(sleep 1)")
      (let ((agent (nle::make-acp-agent :output (make-broadcast-stream))))
        (nle::acp-fail-open-calls agent session)
        (is (zerop (hash-table-count (nle::acp-session-calls session))) "a turn's end closes what it left open")))))

(deftest acp-mcp-servers-reach-the-organism-and-never-the-client ()
  ;; The MCP servers a client hands a session are the organism's to hold and
  ;; the hook's to hear, on session/new, session/fork and session/load alike;
  ;; session/close and the agent's end drop them. SSE, an unknown type and a
  ;; server with no command are invalid params. A server's env and headers
  ;; ride no update, answer or error.
  (let* ((told (list '()))
         (lock (bt2:make-lock :name "acp-test-told"))
         (secret "t3-secret-token-4242")
         (cwd (namestring (fixture-workspace)))
         (stdio (nlk:json-object "name" "t3-code" "command" "/usr/bin/t3" "args" (vector "mcp")
                                 "env" (vector (nlk:json-object "name" "T3_TOKEN" "value" secret))))
         (http (nlk:json-object "type" "http" "name" "web" "url" "https://mcp.example/x"
                                "headers" (vector (nlk:json-object "name" "Authorization" "value" secret))))
         (sse (nlk:json-object "type" "sse" "name" "old" "url" "https://mcp.example/sse"
                               "headers" (vector (nlk:json-object "name" "Authorization" "value" secret)))))
    (flet ((names (specs) (mapcar (lambda (spec) (gethash "name" spec)) specs))
           (told () (bt2:with-lock-held (lock) (reverse (car told)))))
      (with-saved-globals ((nle:*session-mcp-servers-hooks*
                            (list (lambda (id specs) (bt2:with-lock-held (lock) (push (cons id specs) (car told))))))
                           (nle::*session-mcp-servers* (make-hash-table :test #'equal :synchronized t))
                           (nle::*session-mcp-server-holders* (make-hash-table :test #'equal)))
        (with-gateway-session (port "acp-mcp" :cwd cwd)
          (let (id fork)
            (with-acp (port send messages outcome)
              (send (acp-call 1 "initialize" (nlk:json-object "protocolVersion" 1)))
              (let ((answer (await (:timeout 10) (acp-answer (messages) 1))))
                (is (eq t (nlk:json-value answer :boolean "result" "agentCapabilities" "mcpCapabilities" "http")))
                (is (null (nlk:json-value answer :boolean "result" "agentCapabilities" "mcpCapabilities" "sse"))))
              (send (acp-call 2 "session/new" (nlk:json-object "cwd" cwd "mcpServers" (vector stdio http))))
              (setf id (await (:timeout 10) (nlk:json-value (acp-answer (messages) 2) :string "result" "sessionId")))
              (is (equal '("t3-code" "web") (names (nle:session-mcp-servers id))) "session/new hands them over")
              (is (equal '("t3-code" "web") (names (cdr (assoc id (told) :test #'equal)))) "and the hook hears them")
              (send (acp-call 3 "session/fork" (nlk:json-object "sessionId" "acp-mcp" "cwd" cwd
                                                                "mcpServers" (vector stdio))))
              (setf fork (await (:timeout 10) (nlk:json-value (acp-answer (messages) 3) :string "result" "sessionId")))
              (is (equal '("t3-code") (names (nle:session-mcp-servers fork))) "session/fork hands its own")
              (send (acp-call 4 "session/load" (nlk:json-object "sessionId" "acp-mcp" "cwd" cwd
                                                                "mcpServers" (vector http))))
              (is (await (:timeout 10) (acp-answer (messages) 4)))
              (is (equal '("web") (names (nle:session-mcp-servers "acp-mcp"))) "session/load hands them over")
              (send (acp-call 5 "session/new" (nlk:json-object "cwd" cwd "mcpServers" (vector sse))))
              (send (acp-call 6 "session/new" (nlk:json-object "cwd" cwd "mcpServers"
                                                               (vector (nlk:json-object "name" "bare")))))
              (send (acp-call 7 "session/new" (nlk:json-object "cwd" cwd "mcpServers"
                                                               (vector (nlk:json-object "type" "ws" "name" "odd")))))
              (send (acp-call 8 "session/new" (nlk:json-object "cwd" cwd "mcpServers"
                                                               (vector (nlk:json-object "type" "http" "name" "ftp"
                                                                                        "url" "ftp://mcp.example")))))
              (is (await (:timeout 10) (acp-answer (messages) 8)))
              (flet ((code (n) (nlk:json-value (acp-answer (messages) n) :integer "error" "code")))
                (is (eql -32602 (code 5)) "an SSE server is refused")
                (is (eql -32602 (code 6)) "a stdio server with no command")
                (is (eql -32602 (code 7)) "a type ACP does not name")
                (is (eql -32602 (code 8)) "an http server whose url is not http"))
              (let ((heard (loop for (nil . specs) in (told) append (names specs))))
                (is (null (intersection '("old" "bare" "odd" "ftp") heard :test #'equal)) "no refused server is heard"))
              (send (acp-call 9 "session/close" (nlk:json-object "sessionId" id)))
              (is (await (:timeout 10) (acp-answer (messages) 9)))
              (is (null (nle:session-mcp-servers id)) "session/close drops them")
              (let ((dropped (find-if (lambda (entry) (and (equal id (car entry)) (null (cdr entry)))) (told))))
                (is dropped "and the hook hears NIL"))
              (let ((wire (mapcar #'nlk:encode-json-object (messages))))
                (is (notany (lambda (line) (search secret line)) wire) "no env or header value rides the wire")))
            (is (null (nle:session-mcp-servers fork)) "the agent's end drops the servers of what it held open")
            (is (null (nle:session-mcp-servers "acp-mcp")))))))))

(deftest acp-a-reattach-hands-the-organism-its-mcp-servers-again ()
  ;; The organism holds a session's MCP servers in memory alone, so one that
  ;; restarted holds none: a link attached again hands them over again.
  (let ((spec (nlk:json-object "name" "t3-code" "command" "/usr/bin/t3")))
    (with-saved-globals ((nle:*session-mcp-servers-hooks* '())
                         (nle::*session-mcp-servers* (make-hash-table :test #'equal :synchronized t))
                         (nle::*session-mcp-server-holders* (make-hash-table :test #'equal)))
      (with-gateway-session (port "acp-mcp-lost" :cwd (namestring (fixture-workspace)))
        (let* ((agent (nle::make-acp-agent :output (make-broadcast-stream) :port port :token "test-token"
                                           :find-port (constantly port)))
               (session (nle::make-acp-session :id "acp-mcp-lost" :link :lost :mcp-servers (list spec))))
          (setf (gethash "acp-mcp-lost" (nle::acp-agent-sessions agent)) session)
          (nlk:with-cleanup ((nle::acp-detach session))
            (nle::acp-reattach agent)
            (is (await (:timeout 10) (eq :attached (nle::acp-session-link session))) "the link attaches again")
            (is (await (:timeout 10) (nle:session-mcp-servers "acp-mcp-lost")) "and the servers are held again")))))))

(deftest acp-each-client-holds-its-own-mcp-servers ()
  ;; Two clients on one session each hold their own servers: the one that
  ;; quits takes its own alone, and one whose link closes without a word, as
  ;; a crash or a kill leaves it, has its servers dropped by the organism.
  (let ((cwd (namestring (fixture-workspace)))
        (one (nlk:json-object "name" "one" "command" "/usr/bin/one"))
        (two (nlk:json-object "name" "two" "command" "/usr/bin/two")))
    (flet ((names () (mapcar (lambda (spec) (gethash "name" spec)) (nle:session-mcp-servers "acp-own")))
           (resume (send messages servers)
             (funcall send (acp-call 1 "initialize" (nlk:json-object "protocolVersion" 1)))
             (funcall send (acp-call 2 "session/resume" (nlk:json-object "sessionId" "acp-own" "cwd" cwd
                                                                     "mcpServers" servers)))
             (await (:timeout 10) (acp-answer (funcall messages) 2))))
      (with-saved-globals ((nle:*session-mcp-servers-hooks* '())
                           (nle::*session-mcp-servers* (make-hash-table :test #'equal :synchronized t))
                           (nle::*session-mcp-server-holders* (make-hash-table :test #'equal))
                           (nle::*mcp-servers-departure-seconds* 0))
        (with-gateway-session (port "acp-own" :cwd cwd)
          (with-acp (port send messages outcome :pid 4000001)
            (is (resume #'send #'messages (vector one)))
            (with-acp (port send-b messages-b outcome-b :pid 4000002)
              (is (resume #'send-b #'messages-b (vector two)))
              (is (equal '("one" "two") (names)) "each client's servers are the session's"))
            (is (await (:timeout 10) (equal '("one") (names))) "the client that quit took its own alone"))
          (is (await (:timeout 10) (null (names))) "and the last one took its own")
          (let ((agent (nle::make-acp-agent :output (make-broadcast-stream) :port port :token "test-token"
                                            :find-port (constantly port) :pid 4000003))
                (session (nle::make-acp-session :id "acp-own" :link :lost)))
            (nle::acp-attach agent session)
            (nle::acp-send-mcp-servers agent "acp-own" (list two))
            (is (equal '("two") (names)))
            (nle::acp-detach session)
            (is (await (:timeout 10) (null (names))) "a client whose last link closed lost its servers")))))))

(deftest acp-initialize-enforces-protocol-version-and-null-id ()
  (with-temp-gateway (port)
    (with-acp (port send messages outcome)
      (send (acp-call 1 "initialize" (nlk:json-object)))
      (send (acp-call 2 "initialize" (nlk:json-object "protocolVersion" "1")))
      (send (acp-call 3 "initialize" (nlk:json-object "protocolVersion" 0)))
      (send (acp-call 4 "initialize" (nlk:json-object "protocolVersion" 1)))
      (send (acp-call 5 "initialize" (nlk:json-object "protocolVersion" 1)))
      (send (acp-call 6 "session/list" (nlk:json-object)))
      (send (acp-call 7 "initialize" (nlk:json-object "protocolVersion" 1)))
      (send (nlk:json-object "jsonrpc" "2.0" "id" :null "method" "session/list" "params" (nlk:json-object)))
      (is (await (:timeout 10) (acp-answer (messages) 7)))
      (flet ((code (id) (nlk:json-value (acp-answer (messages) id) :integer "error" "code")))
        (is (eql -32602 (code 1)) "missing protocolVersion is invalid params")
        (is (eql -32602 (code 2)) "non-integer protocolVersion is invalid params")
        (is (eql -32022 (code 3)) "unsupported protocolVersion is -32022")
        (is (eql 0 (nlk:json-value (acp-answer (messages) 3) :integer "error" "data" "requested")))
        (is (eql 1 (nlk:json-value (acp-answer (messages) 4) :integer "result" "protocolVersion")))
        (is (eql 1 (nlk:json-value (acp-answer (messages) 5) :integer "result" "protocolVersion")) "repeat init before other request is allowed")
        (is (eql -32600 (code 7)) "repeat initialize after another request is refused"))
      (let ((bad-id (await (:timeout 10)
                      (find-if (lambda (m) (and (eq :null (gethash "id" m))
                                                (eql -32600 (nlk:json-value m :integer "error" "code"))))
                               (messages)))))
        (is bad-id "request with null id is refused with -32600")))))

(deftest acp-delete-session-removes-open-session-and-refuses-unknown ()
  (with-temp-gateway (port)
    (with-stub-provider ((wire-message "assistant" :content "bye"))
      (with-acp (port send messages outcome)
        (let ((standby (acp-open-session #'send #'messages)))
          (send (acp-call 3 "session/delete" (nlk:json-object "sessionId" standby)))
          (let ((answer (await (:timeout 10) (acp-answer (messages) 3))))
            (is-present answer "session/delete answers for standby session")
            (is (null (gethash "error" answer)) "deleting an open standby session succeeds"))
          (is (not (nlk:session-exists-p standby)) "deleted standby session is gone")
          (send (acp-call 4 "session/new" (nlk:json-object "cwd" (namestring (fixture-workspace)) "mcpServers" #())))
          (let ((durable (await (:timeout 10) (nlk:json-value (acp-answer (messages) 4) :string "result" "sessionId"))))
            (send (acp-call 5 "session/prompt"
                            (nlk:json-object "sessionId" durable
                                             "prompt" (vector (nlk:json-object "type" "text" "text" "hi")))))
            (is (await (:timeout 15) (acp-answer (messages) 5)))
            (send (acp-call 6 "session/delete" (nlk:json-object "sessionId" durable)))
            (let ((answer (await (:timeout 10) (acp-answer (messages) 6))))
              (is-present answer "session/delete answers for durable session")
              (is (null (gethash "error" answer)) "deleting an open durable session succeeds"))
            (is (not (nlk:session-exists-p durable)) "deleted durable session is gone from the store"))
          (send (acp-call 7 "session/delete" (nlk:json-object "sessionId" "s-missing")))
          (let ((answer (await (:timeout 10) (acp-answer (messages) 7))))
            (is-present answer "deleting unknown session succeeds silently")
            (is (null (gethash "error" answer)) "no error on unknown sessionId"))
          (send (acp-call 8 "session/list" (nlk:json-object "cwd" "relative/dir")))
          (let ((err (await (:timeout 10) (acp-answer (messages) 8))))
            (is (eql -32602 (nlk:json-value err :integer "error" "code")) "relative cwd filter is invalid params")))))))

(deftest acp-close-session-cancels-open-permission-requests ()
  (with-temp-gateway (port)
    (with-acp (port send messages outcome)
      (let* ((id (acp-open-session #'send #'messages))
             (asker (nlk:spawn "acp-test-ask-close"
                      (ignore-errors
                       (nle::ask-operator "Proceed?" :choices '("Allow" "Deny")
                                                     :session-id id :seconds 10)))))
        (let ((request (await (:timeout 10)
                         (find "session/request_permission" (messages)
                               :key (lambda (m) (gethash "method" m)) :test #'equal))))
          (is-present request "permission request was sent")
          (send (acp-call 3 "session/close" (nlk:json-object "sessionId" id)))
          (is (await (:timeout 10) (acp-answer (messages) 3)))
          (let ((cancel (await (:timeout 10)
                          (find "$/cancel_request" (messages)
                                :key (lambda (m) (gethash "method" m)) :test #'equal))))
            (is-present cancel "session/close cancels open permission requests")
            (is (equal (gethash "id" request) (nlk:json-value cancel :string "params" "requestId"))))
          (nle::answer-operator-question id (nlk:json-value request :string "params" "toolCall" "toolCallId") "Deny"))
        (ignore-errors (bt2:join-thread asker))))))

(deftest acp-post-cancel-prompt-rides-durable-queue ()
  (with-temp-gateway (port)
    (let ((started (bt2:make-semaphore :name "acp-q-started"))
          (release (bt2:make-semaphore :name "acp-q-release"))
          (call-n 0))
      (with-provider-stub (nil (let ((n (incf call-n)))
                                 (if (= n 1)
                                     (progn (bt2:signal-semaphore started)
                                            (bt2:wait-on-semaphore release :timeout 5)
                                            (wire-message "assistant" :content "first"))
                                     (wire-message "assistant" :content "second"))))
        (with-acp (port send messages outcome)
          (let ((id (acp-open-session #'send #'messages)))
            (send (acp-call 3 "session/prompt"
                            (nlk:json-object "sessionId" id
                                             "prompt" (vector (nlk:json-object "type" "text" "text" "one")))))
            (is (bt2:wait-on-semaphore started :timeout 10) "first turn entered provider")
            (send (nlk:json-object "jsonrpc" "2.0" "method" "session/cancel"
                                   "params" (nlk:json-object "sessionId" id)))
            ;; Send follow-up immediately while first turn is still winding down.
            (send (acp-call 4 "session/prompt"
                            (nlk:json-object "sessionId" id
                                             "prompt" (vector (nlk:json-object "type" "text" "text" "two")))))
            (sleep 0.1)
            (bt2:signal-semaphore release)
            (let ((a1 (await (:timeout 15) (acp-answer (messages) 3)))
                  (a2 (await (:timeout 15) (acp-answer (messages) 4))))
              (is (equal "cancelled" (nlk:json-value a1 :string "result" "stopReason")) "cancelled prompt ends cancelled")
              (is (equal "end_turn" (nlk:json-value a2 :string "result" "stopReason")) "queued follow-up promotes and completes")
              (is (search "second" (acp-chunks-text (messages) "agent_message_chunk")) "follow-up answer reaches client"))))))))

(deftest acp-recorded-disposition-turns-are-suppressed ()
  (let* ((sent '())
         (agent (nle::make-acp-agent :output (make-string-output-stream)))
         (session (nle::make-acp-session :id "s-rec")))
    (flet ((fact (kind payload &optional (turn-id "t-rec"))
             (nlk:json-object "turn_id" turn-id
                              "event" (nlk:json-object "type" kind "payload" payload))))
      ;; Live recorded turn (e.g. background experience recap) produces zero updates.
      (nle::acp-on-fact agent session
                        (fact "turn.input_committed"
                              (nlk:json-object "role" "user"
                                               "message" "[experience] recap of the turn above"
                                               "disposition" "recorded")))
      (nle::acp-on-fact agent session
                        (fact "turn.assistant_message_completed"
                              (nlk:json-object "message" (nlk:json-object "content" "recap text"))))
      (nle::acp-on-fact agent session (fact "turn.completed" (nlk:json-object)))
      ;; History replay of a recorded turn also produces zero updates, while a real turn replays.
      (nle::acp-on-fact agent session
                        (fact "turn.input_committed"
                              (nlk:json-object "role" "user" "message" "recap" "disposition" "recorded")
                              "t-rec-2")
                        :history t)
      (nle::acp-on-fact agent session
                        (fact "turn.assistant_message_completed"
                              (nlk:json-object "message" (nlk:json-object "content" "hidden"))
                              "t-rec-2")
                        :history t)
      (nle::acp-on-fact agent session (fact "turn.completed" (nlk:json-object) "t-rec-2") :history t)
      (nle::acp-on-fact agent session
                        (fact "turn.input_committed"
                              (nlk:json-object "role" "user" "message" "real prompt" "disposition" "started")
                              "t-real")
                        :history t)
      (setf sent (remove-if #'uiop:emptyp
                            (uiop:split-string (get-output-stream-string (nle::acp-agent-output agent))
                                               :separator '(#\Newline))))
      (is (= 1 (length sent)) "only the non-recorded turn emitted an update")
      (is (search "real prompt" (first sent)) "the real turn replayed cleanly while recorded turns stayed silent"))))

(deftest acp-permission-unoffered-and-cancelled-outcomes-fall-back-to-reject ()
  (with-temp-gateway (port)
    (with-acp (port send messages outcome)
      (let ((id (acp-open-session #'send #'messages)))
        (dolist (response-outcome
                 (list (nlk:json-object "outcome" "selected" "optionId" "_tck_unoffered_option")
                       (nlk:json-object "outcome" "cancelled")
                       (nlk:json-object "outcome" "_tck_unknown")))
          (let* ((seen-before (length (messages)))
                 (answer nil)
                 (asker (nlk:spawn "acp-test-ask-reject"
                          (setf answer (ignore-errors
                                        (nle::ask-operator "Create probe?"
                                                           :choices '("Allow once" "Reject once")
                                                           :session-id id :seconds 10))))))
            (let ((req (await (:timeout 10)
                         (find "session/request_permission" (nthcdr seen-before (messages))
                               :key (lambda (m) (gethash "method" m)) :test #'equal))))
              (is-present req "permission request reached the ACP client")
              (send (nlk:json-object "jsonrpc" "2.0"
                                     "id" (gethash "id" req)
                                     "result" (nlk:json-object "outcome" response-outcome)))
              (bt2:join-thread asker)
              (is (equal "Reject once" answer) "unoffered, cancelled, and custom outcomes resolve to Reject once"))))))))

(deftest acp-incoming-cancel-request-stops-in-flight-prompt ()
  (with-temp-gateway (port)
    (let ((started (bt2:make-semaphore :name "acp-cancel-req-started"))
          (release (bt2:make-semaphore :name "acp-cancel-req-release")))
      (with-provider-stub (nil (progn (bt2:signal-semaphore started)
                                      (bt2:wait-on-semaphore release :timeout 5)
                                      (wire-message "assistant" :content "never")))
        (with-acp (port send messages outcome)
          (let ((id (acp-open-session #'send #'messages)))
            (send (acp-call 3 "session/prompt"
                            (nlk:json-object "sessionId" id
                                             "prompt" (vector (nlk:json-object "type" "text" "text" "slow")))))
            (is (bt2:wait-on-semaphore started :timeout 10) "prompt entered provider")
            (send (nlk:json-object "jsonrpc" "2.0"
                                   "method" "$/cancel_request"
                                   "params" (nlk:json-object "requestId" 3)))
            (sleep 0.1)
            (bt2:signal-semaphore release)
            (let ((ans (await (:timeout 15) (acp-answer (messages) 3))))
              (is (equal "cancelled" (nlk:json-value ans :string "result" "stopReason")) "$/cancel_request cancels the in-flight prompt"))))))))

(deftest acp-cli-parses-acp-version-flag ()
  (dolist (spec '(("acp")
                  ("acp" "--acp-version" "1")
                  ("acp" "--acp-version" "2")
                  ("acp" "--acp-version" "auto")))
    (multiple-value-bind (serve child) (nle::parse-launch-arguments spec)
      (is (null serve) "acp never sets serve")
      (is (equal (list :acp (third spec)) child) "acp child carries its protocol mode")))
  (multiple-value-bind (serve child session-id store-path)
      (nle::parse-launch-arguments '("acp" "--store" "/tmp/s" "--acp-version" "2"))
    (declare (ignore session-id))
    (is (null serve) "acp with --store never sets serve")
    (is (equal '(:acp "2") child) "--acp-version works after --store")
    (is (equal "/tmp/s" store-path) "--store is preserved alongside --acp-version"))
  (flet ((refused-p (args)
           (handler-case (progn (nle::parse-launch-arguments args) nil)
             (nle::launch-usage-error () t))))
    (is (refused-p '("--acp-version" "2")) "--acp-version without acp is refused")
    (is (refused-p '("acp" "--acp-version" "3")) "unknown --acp-version value is refused")))

(deftest acp-v2-negotiates-auto-hybrid-and-shape-guard ()
  (with-temp-gateway (port)
    ;; Pure v2 client negotiates v2.
    (with-acp (port send messages outcome)
      (send (acp-call 1 "initialize"
                      (nlk:json-object "protocolVersion" 2
                                       "info" (nlk:json-object "name" "zed" "version" "2.0")
                                       "capabilities" (nlk:json-object))))
      (let ((a (await (:timeout 10) (acp-answer (messages) 1))))
        (is (eql 2 (nlk:json-value a :integer "result" "protocolVersion")) "pure v2 negotiates 2")
        (is (equal "nodecode" (nlk:json-value a :string "result" "info" "name")))
        (is (nlk:json-value a :object "result" "capabilities" "session" "mcp" "stdio"))
        (is (nlk:json-value a :object "result" "capabilities" "session" "delete"))))
    ;; T3 Code hybrid client (both v1 and v2 fields) negotiates v2.
    (with-acp (port send messages outcome)
      (send (acp-call 1 "initialize"
                      (nlk:json-object "protocolVersion" 2
                                       "info" (nlk:json-object "name" "t3-code" "version" "0.1")
                                       "capabilities" (nlk:json-object)
                                       "clientInfo" (nlk:json-object "name" "t3-code")
                                       "clientCapabilities" (nlk:json-object))))
      (let ((a (await (:timeout 10) (acp-answer (messages) 1))))
        (is (eql 2 (nlk:json-value a :integer "result" "protocolVersion")) "hybrid client negotiates v2")
        (is (nlk:json-value a :object "result" "info"))))
    ;; Quirky v1-shaped client bumping protocolVersion 2 with clientCapabilities alone falls back to v1.
    (with-acp (port send messages outcome)
      (send (acp-call 1 "initialize"
                      (nlk:json-object "protocolVersion" 2
                                       "clientCapabilities" (nlk:json-object))))
      (let ((a (await (:timeout 10) (acp-answer (messages) 1))))
        (is (eql 1 (nlk:json-value a :integer "result" "protocolVersion")) "v1-only shape guard stays on v1")
        (is (nlk:json-value a :object "result" "agentInfo"))))
    ;; --acp-version 1 pins v1; --acp-version 2 rejects v1 with -32022.
    (with-acp (port send messages outcome :protocol-mode :v1)
      (send (acp-call 1 "initialize"
                      (nlk:json-object "protocolVersion" 2 "info" (nlk:json-object "name" "c" "version" "1"))))
      (let ((a (await (:timeout 10) (acp-answer (messages) 1))))
        (is (eql 1 (nlk:json-value a :integer "result" "protocolVersion")) "mode :v1 pins protocol 1")))
    (with-acp (port send messages outcome :protocol-mode :v2)
      (send (acp-call 1 "initialize" (nlk:json-object "protocolVersion" 1)))
      (let ((a (await (:timeout 10) (acp-answer (messages) 1))))
        (is (eql -32022 (nlk:json-value a :integer "error" "code")) "mode :v2 rejects protocolVersion 1")))))

(deftest acp-v2-prompt-lifecycle-echo-idempotency-and-held-cancel ()
  (with-temp-gateway (port)
    (let ((started (bt2:make-semaphore :name "acp-v2-started"))
          (release (bt2:make-semaphore :name "acp-v2-release"))
          (call-n 0))
      (with-provider-stub (nil (let ((n (incf call-n)))
                                 (if (= n 1)
                                     (wire-message "assistant" :content "hello v2")
                                     (progn (bt2:signal-semaphore started)
                                            (bt2:wait-on-semaphore release :timeout 5)
                                            (wire-message "assistant" :content "long")))))
        (with-acp (port send messages outcome)
          (send (acp-call 1 "initialize"
                          (nlk:json-object "protocolVersion" 2
                                           "info" (nlk:json-object "name" "test" "version" "2.0")
                                           "capabilities" (nlk:json-object))))
          (is (await (:timeout 10) (acp-answer (messages) 1)))
          (send (acp-call 2 "session/new" (nlk:json-object "cwd" (namestring (fixture-workspace)) "mcpServers" #())))
          (let* ((created (await (:timeout 10) (acp-answer (messages) 2)))
                 (id (nlk:json-value created :string "result" "sessionId"))
                 (config (nlk:json-value created :array "result" "configOptions"))
                 (commands (nlk:json-value created :array "result" "availableCommands")))
            (is (stringp id))
            (is (vectorp commands) "v2 session/new carries availableCommands")
            (when (plusp (length commands))
              (is (equal "command" (gethash "type" (aref commands 0))) "v2 command carries type command"))
            (when (plusp (length config))
              (is (gethash "configId" (aref config 0)) "v2 config option uses configId")
              (let ((groups (gethash "options" (aref config 0))))
                (when (and (vectorp groups) (plusp (length groups)) (gethash "options" (aref groups 0)))
                  (is (gethash "groupId" (aref groups 0)) "v2 select group uses groupId"))))
            ;; Bad idempotencyKey refused.
            (send (acp-call 3 "session/prompt"
                            (nlk:json-object "sessionId" id "idempotencyKey" ""
                                             "prompt" (vector (nlk:json-object "type" "text" "text" "x")))))
            (is (eql -32602 (nlk:json-value (await (:timeout 10) (acp-answer (messages) 3)) :integer "error" "code")))
            ;; First prompt returns {messageId}, echoes user_message, streams agent chunk with messageId, ends idle.
            (send (acp-call 4 "session/prompt"
                            (nlk:json-object "sessionId" id "idempotencyKey" "k-1"
                                             "prompt" (vector (nlk:json-object "type" "text" "text" "ping")))))
            (let* ((p1 (await (:timeout 10) (acp-answer (messages) 4)))
                   (mid (nlk:json-value p1 :string "result" "messageId")))
              (is (stringp mid) "v2 session/prompt returns messageId")
              (let ((idle (await (:timeout 15)
                            (find-if (lambda (u) (and (equal "idle" (gethash "state" u))
                                                      (equal "end_turn" (gethash "stopReason" u))))
                                     (acp-updates (messages) "state_update")))))
                (is idle "v2 turn completes with state_update idle end_turn"))
              (let ((echo (first (acp-updates (messages) "user_message")))
                    (chunk (first (acp-updates (messages) "agent_message_chunk"))))
                (is (equal mid (and echo (gethash "messageId" echo))) "user_message echoes returned messageId")
                (is (stringp (and chunk (gethash "messageId" chunk))) "agent_message_chunk carries messageId"))
              ;; Duplicate idempotencyKey returns the same messageId without starting another turn.
              (send (acp-call 5 "session/prompt"
                              (nlk:json-object "sessionId" id "idempotencyKey" "k-1"
                                               "prompt" (vector (nlk:json-object "type" "text" "text" "ping")))))
              (let ((dup-mid (nlk:json-value (await (:timeout 10) (acp-answer (messages) 5))
                                             :string "result" "messageId")))
                (is (equal mid dup-mid) "idempotencyKey deduplicates retries")))
            ;; Held queued prompt stays pending until inserted, and cancel rejects it with -32800.
            (send (acp-call 6 "session/prompt"
                            (nlk:json-object "sessionId" id
                                             "prompt" (vector (nlk:json-object "type" "text" "text" "hold")))))
            (is (bt2:wait-on-semaphore started :timeout 10))
            (send (acp-call 7 "session/prompt"
                            (nlk:json-object "sessionId" id
                                             "prompt" (vector (nlk:json-object "type" "text" "text" "queued")))))
            (sleep 0.15)
            (is (null (acp-answer (messages) 7)) "queued v2 prompt stays pending until inserted")
            (send (nlk:json-object "jsonrpc" "2.0" "method" "session/cancel"
                                   "params" (nlk:json-object "sessionId" id)))
            (let ((q-err (await (:timeout 15) (acp-answer (messages) 7))))
              (is (eql -32800 (nlk:json-value q-err :integer "error" "code")) "cancelled queued v2 prompt returns -32800"))
            (bt2:signal-semaphore release)))))))

(deftest acp-v2-resume-permissions-diffs-and-strict-methods ()
  (with-temp-gateway (port)
    (let (id)
      (with-stub-provider ((wire-message "assistant" :content "saved"))
        (with-acp (port send messages outcome)
          (send (acp-call 1 "initialize"
                          (nlk:json-object "protocolVersion" 2
                                           "info" (nlk:json-object "name" "test" "version" "2.0")
                                           "capabilities" (nlk:json-object))))
          (send (acp-call 2 "session/new" (nlk:json-object "cwd" (namestring (fixture-workspace)) "mcpServers" #())))
          (setf id (await (:timeout 10) (nlk:json-value (acp-answer (messages) 2) :string "result" "sessionId")))
          (send (acp-call 3 "session/prompt"
                          (nlk:json-object "sessionId" id
                                           "prompt" (vector (nlk:json-object "type" "text" "text" "remember")))))
          (is (await (:timeout 15)
                (find-if (lambda (u) (equal "idle" (gethash "state" u)))
                         (acp-updates (messages) "state_update"))))))
      (with-acp (port send messages outcome)
        (send (acp-call 1 "initialize"
                        (nlk:json-object "protocolVersion" 2
                                         "info" (nlk:json-object "name" "test" "version" "2.0")
                                         "capabilities" (nlk:json-object))))
        ;; Removed v1 methods return -32601 in v2.
        (send (acp-call 2 "session/load" (nlk:json-object "sessionId" id "cwd" (namestring (fixture-workspace)))))
        (send (acp-call 3 "authenticate" (nlk:json-object)))
        ;; Invalid replayFrom, missing set_config_option type, and relative v2 stdio command return -32602.
        (send (acp-call 4 "session/resume"
                        (nlk:json-object "sessionId" id "cwd" (namestring (fixture-workspace))
                                         "replayFrom" (nlk:json-object "type" "bogus"))))
        (send (acp-call 5 "session/new"
                        (nlk:json-object "cwd" (namestring (fixture-workspace))
                                         "mcpServers" (vector (nlk:json-object "type" "stdio" "name" "rel" "command" "python3")))))
        (send (acp-call 6 "session/resume"
                        (nlk:json-object "sessionId" id "cwd" (namestring (fixture-workspace))
                                         "replayFrom" (nlk:json-object "type" "start"))))
        (let ((resumed (await (:timeout 10) (acp-answer (messages) 6))))
          (is (eql -32601 (nlk:json-value (acp-answer (messages) 2) :integer "error" "code")) "session/load removed in v2")
          (is (eql -32601 (nlk:json-value (acp-answer (messages) 3) :integer "error" "code")) "authenticate removed in v2")
          (is (eql -32602 (nlk:json-value (acp-answer (messages) 4) :integer "error" "code")) "unknown replayFrom refused")
          (is (eql -32602 (nlk:json-value (acp-answer (messages) 5) :integer "error" "code")) "relative stdio command refused in v2")
          (is-present resumed "v2 session/resume answers"
            (is (vectorp (nlk:json-value resumed :any "result" "availableCommands"))))
          (let* ((all (messages))
                 (pos (position resumed all))
                 (before (subseq all 0 pos)))
            (is (acp-updates before "replay_complete") "replay_complete sent before resume response")
            (is (find-if (lambda (u) (equal "idle" (gethash "state" u))) (acp-updates before "state_update")) "state_update snapshot sent before resume response")))
        ;; Permission prompt emits requires_action -> v2 subject shape -> running on answer.
        (let ((asker (nlk:spawn "acp-v2-ask"
                       (multiple-value-list
                        (nle::ask-operator "Run deploy?" :choices '("Allow" "Deny") :session-id id :seconds 10)))))
          (let ((req (await (:timeout 10)
                       (find "session/request_permission" (messages)
                             :key (lambda (m) (gethash "method" m)) :test #'equal))))
            (is-present req "v2 permission prompt sent"
              (is (equal "Run deploy?" (nlk:json-value req :string "params" "title")))
              (is (equal "tool_call" (nlk:json-value req :string "params" "subject" "type")))
              (let ((req-act (find-if (lambda (u) (equal "requires_action" (gethash "state" u)))
                                      (acp-updates (messages) "state_update"))))
                (is req-act "requires_action emitted before permission prompt")))
            (send (nlk:json-object "jsonrpc" "2.0" "id" (gethash "id" req)
                                   "result" (nlk:json-object "outcome" (nlk:json-object "outcome" "selected"
                                                                                        "optionId" "Allow")))))
          (bt2:join-thread asker)))
      ;; v2 diff blocks carry changes + git_patch and binary entries without patch.
      (let* ((session (nle::make-acp-session :id "s" :cwd "/work/repo"))
             (metadata (nlk:json-object
                        "workspace_diff"
                        (nlk:json-object
                         "files" (vector (nlk:json-object "path" "src/a.txt"
                                                          "patch" (format nil "--- a/src/a.txt~%+++ b/src/a.txt~%@@ -1 +1 @@~%-a~%+b~%"))
                                         (nlk:json-object "path" "img.png" "binary" t)))))
             (blocks (nle::acp-wire-diff-blocks :v2 (nle::acp-diff-files session metadata)
                                                :binary (nle::acp-diff-binary-files session metadata))))
        (is (eql 2 (length blocks)) "v2 emits text and binary diff blocks")
        (is (equal "git_patch" (nlk:json-value (first blocks) :string "patch" "format")))
        (is (equal "binary" (nlk:json-value (aref (gethash "changes" (second blocks)) 0) :string "fileType")))
        (is (null (gethash "patch" (second blocks))) "binary diff omits patch")))))

(deftest acp-v2-cross-connection-idempotency-content-validation-and-close ()
  (with-temp-gateway (port)
    (let (id orig-mid)
      (with-stub-provider ((wire-message "assistant" :content "once"))
        (with-acp (port send messages outcome)
          (send (acp-call 1 "initialize"
                          (nlk:json-object "protocolVersion" 2
                                           "info" (nlk:json-object "name" "test" "version" "2.0")
                                           "capabilities" (nlk:json-object))))
          (send (acp-call 2 "session/new" (nlk:json-object "cwd" (namestring (fixture-workspace)) "mcpServers" #())))
          (setf id (await (:timeout 10) (nlk:json-value (acp-answer (messages) 2) :string "result" "sessionId")))
          ;; Unsupported block types and resource lacking text/blob rejected without insertion.
          (send (acp-call 3 "session/prompt"
                          (nlk:json-object "sessionId" id
                                           "prompt" (vector (nlk:json-object "type" "audio" "data" "AA==" "mimeType" "audio/wav")))))
          (send (acp-call 4 "session/prompt"
                          (nlk:json-object "sessionId" id
                                           "prompt" (vector (nlk:json-object "type" "resource" "resource" (nlk:json-object "uri" "file:///x"))))))
          (is (eql -32602 (nlk:json-value (await (:timeout 10) (acp-answer (messages) 3)) :integer "error" "code")) "unadvertised audio rejected")
          (is (eql -32602 (nlk:json-value (await (:timeout 10) (acp-answer (messages) 4)) :integer "error" "code")) "empty resource rejected")
          ;; Keyed prompt on connection 1.
          (send (acp-call 5 "session/prompt"
                          (nlk:json-object "sessionId" id "idempotencyKey" "cross-conn-key"
                                           "prompt" (vector (nlk:json-object "type" "text" "text" "only once")))))
          (setf orig-mid (await (:timeout 10) (nlk:json-value (acp-answer (messages) 5) :string "result" "messageId")))
          (is (await (:timeout 15)
                (find-if (lambda (u) (equal "idle" (gethash "state" u)))
                         (acp-updates (messages) "state_update"))))))
      ;; Fresh connection resumes with whole-entity updates and recognizes idempotencyKey durably.
      (with-acp (port send messages outcome)
        (send (acp-call 1 "initialize"
                        (nlk:json-object "protocolVersion" 2
                                         "info" (nlk:json-object "name" "test" "version" "2.0")
                                         "capabilities" (nlk:json-object))))
        (send (acp-call 2 "session/resume"
                        (nlk:json-object "sessionId" id "cwd" (namestring (fixture-workspace))
                                         "replayFrom" (nlk:json-object "type" "start"))))
        (let ((resumed (await (:timeout 10) (acp-answer (messages) 2))))
          (is resumed "v2 session/resume answered")
          (let* ((all (messages))
                 (before (subseq all 0 (position resumed all))))
            (is (acp-updates before "user_message") "v2 replay emits whole user_message")
            (is (acp-updates before "agent_message") "v2 replay emits whole agent_message")
            (is (null (acp-updates before "user_message_chunk")) "no unprimed user chunks in v2 replay")
            (is (null (acp-updates before "agent_message_chunk")) "no unprimed agent chunks in v2 replay")))
        (send (acp-call 3 "session/prompt"
                        (nlk:json-object "sessionId" id "idempotencyKey" "cross-conn-key"
                                         "prompt" (vector (nlk:json-object "type" "text" "text" "only once")))))
        (let ((retry-mid (await (:timeout 10) (nlk:json-value (acp-answer (messages) 3) :string "result" "messageId"))))
          (is (equal orig-mid retry-mid) "idempotencyKey returns original messageId across connections"))))))
