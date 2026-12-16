;;;; exec-test.lisp --- background-evaluation substrate gate.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; Foundation claims for the registry (exec.lisp), the gateway watcher's
;;;; durable exit fact, the live-only frame lexicon, and the client band
;;;; reducer:
;;;;
;;;;   E1. spawn -> output -> exit -> durable exit fact -> replay
;;;;       convergence (live band suppression + durable restamp).
;;;;   E2. registry cleanup (reap after both observers).
;;;;   E3. ring trim keeps a parseable boundary.
;;;;   E4. golden wire fixtures fold and the encoder round-trips.
;;;;   E5. the inline await lane honors the tool call's yield window.
;;;;   E6. sh children lead their own sessions; a job-control-stopped
;;;;       tree collapses with a named verdict instead of hanging forever.
;;;;   E7. an exited backgrounded evaluation wakes its completed turn's
;;;;       session exactly once: a turn no one typed, opening on an
;;;;       (eval-status ID) call whose result carries the exit.
;;;;   E8. one (eval-await IDS) parks for several evaluations at once and
;;;;       reads each, so an exit it returned wakes nothing later.
;;;;   E9. (eval-wait-until COMMAND) probes in the image until COMMAND exits
;;;;       0, its timeout passes, or it is stopped -- no model round between.
;;;;   E10. exits of one session that land close together wake one turn.

(in-package #:nodecode.test)

(nlk:access (band nle::bg-band-row) (final nle::exec-update) (registry nle::exec-registry))

;;; --- fixtures ---------------------------------------------------------------

(defun drain-exec-registry (&aux (registry (nle::exec-registry-instance)))
  "Kill and forget every process in the global registry so tests stay
isolated. Wait threads finish on their own after the kill."
  ;; The registry's own reclaim, the one gateway shutdown takes: every entry
  ;; leaves the list, each running one is stopped and its thread joined, so a
  ;; drained image costs no fixed tick.
  (nle::destroy-all-execs registry)
  registry)

(defmacro with-exec-registry ((registry-var) &body body)
  "Run BODY against a drained global registry and drain again afterwards."
  `(let ((,registry-var (drain-exec-registry)))
     (declare (ignorable ,registry-var))
     (nlk:with-cleanup ((drain-exec-registry)) ,@body)))

(defun spawn-test-eval (registry &key (prints "") (linger 0) (value "NIL") form
                                   (session-id "local") turn-id (tool-call-id ""))
  "Register a background evaluation of FORM, a test-eval form unless named, that
prints PRINTS, stays alive LINGER seconds and answers VALUE. Returns its id."
  (nle::spawn-background-eval
   registry (or form (format nil "(test-eval ~s ~a)" prints linger))
   (lambda (stream)
     (write-string prints stream)
     (force-output stream)
     (when (plusp linger) (sleep linger))
     ;; a function VALUE is called there, on the evaluating thread
     (values (if (functionp value) (funcall value) value) nil nil))
   :session-id session-id :turn-id turn-id :tool-call-id tool-call-id))

(defun snippet-exit-fact (session-id &optional call-id)
  "The durable snippet tool_result fact in SESSION-ID's log — the background
evaluation's exit fact — narrowed to CALL-ID when one is named."
  ;; The watcher, the terminal-turn appender and the shutdown ladder all prove
  ;; themselves by this one read, so it is a fixture, not an assertion.
  (find-if (lambda (event)
             (and (typep event 'nlk:tool-result-event)
                  (equal "snippet" (nlk:tool-result-event-tool-name event))
                  (or (null call-id)
                      (equal call-id (nlk:tool-result-event-call-id event)))))
           (nle::collect-visible-session-events session-id)))

(defun detached-turn (session-id turn-id)
  "A durable turn naming TURN-ID of SESSION-ID, admitted by no one here."
  (nlk::%make-durable-turn :session-id session-id :turn-id turn-id
                           :command-id "c" :definition-revision "test"))

(defun tool-call-round (id tool &rest arguments)
  "An assistant round calling TOOL once with ARGUMENTS, MAKE-JSON-OBJECT's keys and values."
  (let ((json (nlk:encode-json-object (apply #'nlk:make-json-object arguments))))
    (wire-message "assistant" :tool-calls (vector (wire-tool-call id tool json)))))

(defun string-octets (text)
  (sb-ext:string-to-octets text :external-format :utf-8))

;;; --- sanitizer --------------------------------------------------------------

(deftest exec-sanitizer-strips-controls-and-survives-torn-chunks ()
  (let ((sanitizer (nle::make-text-sanitizer)))
    (flet ((feed (text)
             (nle::octets-to-text (nle::sanitize-octets sanitizer (string-octets text)))))
      (is (equal "red" (feed (format nil "~c[38;2;255;0;0mred~c[0" #\Escape #\Escape))))
      (is (equal (format nil " plain~cnext" #\Newline)
                 (feed (format nil "m plain~c~cnext" #\Return #\Newline))))))
  (let ((sanitizer (nle::make-text-sanitizer)))
    ;; U+2500 torn across two chunks must arrive whole.
    (nle::sanitize-octets sanitizer (octets 226 148))
    (is (equal "─" (nle::octets-to-text
                    (nle::sanitize-octets sanitizer (octets 128)))))))

(deftest exec-sanitizer-counts-what-it-removes ()
  ;; SGR on, SGR off, an OSC title closed by ST, a bare BEL, a CSI aborted
  ;; by the next ESC, and that ESC's own SGR: six controls. CRLF is a
  ;; rewrite, not a drop.
  (let ((esc (string #\Escape)))
    (multiple-value-bind (clean dropped)
        (nle::sanitize-octets
         (nle::make-text-sanitizer)
         (string-octets (format nil "~a[38;2;231;229;228mReady~a[0m~a]0;t~a\\~c~a[3~a[1mx~c~c"
                                esc esc esc esc #\Bel esc esc #\Return #\Newline)))
      (is (equal (format nil "Readyx~c" #\Newline) (nle::octets-to-text clean)))
      (is (= 6 dropped) "every removed control sequence is counted"))
    (is (= 0 (nth-value 1 (nle::sanitize-octets (nle::make-text-sanitizer)
                                                 (string-octets "plain"))))))
  (is (equal "plain" (nle::note-removed-controls "plain" 0)))
  (is (equal (format nil "Ready~%[2 terminal control sequences removed by the output sanitizer]")
             (nle::note-removed-controls "Ready" 2))))

;;; --- the printed value is the model's lane too ------------------------------

(deftest eval-value-reaches-the-model-sanitized (with-exec-registry (registry))
  ;; A form RETURNING terminal bytes — a
  ;; (uiop:run-program ... :output :string) — would otherwise ride into the
  ;; result as its printed value while only the stream was sanitized; the
  ;; model would read raw escapes and the TUI would paint them. The value
  ;; is clean at FINISH-BACKGROUND-EVAL, once, so the in-window result and
  ;; the follow-up plists say the same thing.
  (is-carrying (result (nle::background-capable-eval
                        "(format nil \"~c[0;91mERROR: ~c[1;97mFailed to get size of terminal!~c[0m~c~%\" (code-char 27) (code-char 27) (code-char 27) (code-char 13))"
                        5000))
    (is (not (find #\Escape result)) "no ESC reaches the model")
    ("ERROR: Failed to get size of terminal!" "the printed text survives")
    ("[3 terminal control sequences removed by the output sanitizer]"
     "the removal is disclosed with its count (CRLF is a rewrite, not a drop)")))

(deftest an-eval-runs-on-its-turns-target (with-exec-registry (registry))
  ;; RUN binds the session's own target over the image's default. A form the
  ;; turn backgrounds runs on a fresh thread, so without the target in its
  ;; ambient it read the default: LOOK's models.dev gate refused a vision
  ;; model's turn when the default read text only, and a COMPLETE side call
  ;; asked the wrong model.
  (with-saved-globals ((nle::*provider* "default-lane") (nle::*model* "default-model")
                       (nle::*reasoning-effort* nil))
    (let ((nle::*provider* "turn-lane") (nle::*model* "turn-model")
          (nle::*reasoning-effort* "turn-effort") (nle::*default-target-shadowed* t))
      (is-carrying (result (nle::background-capable-eval
                            "(list nle::*provider* nle::*model* nle::*reasoning-effort* nle::*default-target-shadowed*)"
                            5000))
        ("\"turn-lane\" \"turn-model\" \"turn-effort\" T" "the form reads the turn's target")
        (is (not (search "default-" result)) "never the image's default")))))

(deftest eval-await-value-is-the-same-clean-text (with-exec-registry (registry))
  (let ((id (spawn-test-eval registry :value (format nil "\"~c[31mred~c[0m\"" #\Escape #\Escape))))
    (let ((plist (nle::eval-await id :until-exit t :yield-ms 5000)))
      (is (eq :exited (getf plist :status)) "the eval exited")
      (is (equal (nle::note-removed-controls "\"red\"" 2) (getf plist :value))))))

(deftest disclose-sanitized-text-is-the-string-contract ()
  (is (equal "plain" (nle::disclose-sanitized-text "plain")))
  (is (equal (format nil "x~%[1 terminal control sequence removed by the output sanitizer]")
             (nle::disclose-sanitized-text (format nil "x~c[2J" #\Escape))))
  (is (equal "a?b" (nle::disclose-sanitized-text
                    (format nil "a~cb" (code-char #xD800))))))

;;; --- ring trim --------------------------------------------------------------

(deftest exec-ring-trim-keeps-parseable-boundary (let ((registry (nle::make-exec-registry))
                                                       (process (nle::make-exec-process))))
  ;; 1 MiB + spill of 'a' with an ESC every 4096 bytes: the trim must snap
  ;; its drop point to an ESC so the retained stream stays sequence-aligned.
  (let ((chunk (make-array 4096 :element-type '(unsigned-byte 8)
                                :initial-element (char-code #\a))))
    (setf (aref chunk 0) #x1b)
    (loop repeat 260
          do (nle::exec-append-output registry process chunk)))
  (let ((output process.output))
    (is (<= (fill-pointer output) nle::+exec-max-output-bytes+))
    (is (plusp process.base-offset))
    (is (= (nle::exec-total-len process) (* 260 4096)))
    (is (= #x1b (aref output 0)))))

;;; --- registry cleanup -------------------------------------------------------

(deftest exec-registry-reaps-after-both-observers (with-exec-registry (registry))
  (let ((id (spawn-test-eval registry :prints "done")))
    (nle::exec-park-until registry id 5000)
    ;; The model observes the exit first; the projection has not, so the
    ;; process must survive this snapshot.
    (let ((snapshot (nle::exec-snapshot-since registry id 0)))
      (is (eq :exited (getf snapshot :status)) "the evaluation exited")
      (is (equal "done" (getf snapshot :output)) "output was captured"))
    (is (= 1 (length registry.processes)))
    ;; The watcher's collection projects the exit; both observers have now
    ;; seen it, so the registry reaps.
    (let ((updates (nle::exec-collect-updates registry)))
      (is (plusp (length updates)) "the exit projects at least one update")
      (is (notany #'nle::exec-update-final updates)))
    (is (null registry.processes))))

(deftest exec-snapshot-discloses-removed-controls (with-exec-registry (registry))
  ;; The seam the model reads through: a form that printed a styled string
  ;; answers the plain text plus the one line saying what was taken.
  (let ((id (spawn-test-eval
             registry
             :prints (format nil "~c[38;2;231;229;228mReady~c[0m"
                             #\Escape #\Escape))))
    (nle::exec-park-until registry id 5000)
    (is (equal (format nil "Ready~%[2 terminal control sequences removed by the output sanitizer]")
               (getf (nle::exec-snapshot-since registry id 0) :output)))))

(deftest exec-destroy-all-drains-the-image-lifetime-registry (with-exec-registry (registry))
  (spawn-test-eval registry :prints "alive" :linger 30)
  (is (= 1 (length registry.processes)))
  (is-shape registry (nle::destroy-all-execs is "destroy-all returns") (.processes null)))

(deftest a-running-sh-snippet-previews-what-its-child-writes (with-exec-registry (registry))
  ;; SH answers its capture only when the command ends, so a band saw nothing
  ;; of a long command. The preview carries what the child wrote as it came;
  ;; the model's output stays what the form printed -- nothing.
  (let* ((nle::*exec-preview-interval* 0)
         (id (spawn-test-eval registry :form "(sh \"echo one; sleep 1; echo two\")"
                                       :value (lambda () (nle::sh "echo one; sleep 1; echo two")))))
    ;; the updates for ID, until one carries a preview naming "one"
    (is-eventually (nlk:when-let (update (find id (nle::exec-collect-updates registry)
                                               :key #'nle::exec-update-shell-session-id))
                     (search "one" (nle::octets-to-text (nle::exec-update-preview update))))
                   "the first line shows while the command runs")
    (is (equal "" (getf (nle::exec-snapshot-since registry id 0) :output)) "and never reaches the output")
    (nle::exec-park-until registry id 5000)
    (let ((process (find id (nle::exec-registry-processes registry) :key #'nle::exec-process-id)))
      (is (equal (format nil "one~%two~%") (nle::exec-process-eval-value process)) "the value is the whole capture"))))

(deftest a-look-at-a-running-sh-snippet-reads-what-its-child-wrote (with-exec-registry (registry))
  ;; SH answers its capture only when the command ends, so a backgrounded
  ;; `nodecode add' read as silent to the model until it exited, whatever it
  ;; had printed. A look carries what the child wrote since the last one; the
  ;; output stays what the form printed -- nothing.
  (let* ((command "echo one; sleep 30")
         (id (spawn-test-eval registry :form (format nil "(sh ~s)" command)
                                       :value (lambda () (nle::sh command))))
         (process (nle::find-background-eval registry id)))
    (is (await (:rest 0.02) (plusp (nle::exec-process-shell-total process))) "the child wrote")
    (let ((look (nle::eval-status id)))
      (is (eq :running (getf look :status)) "the command still runs")
      (is (equal "" (getf look :output)) "the form printed nothing")
      (is (equal (format nil "one~%") (getf look :shell-output)) "the look reads the child's line"))
    (is (null (getf (nle::eval-status id) :shell-output)) "and the next look reads nothing new")))

(deftest eval-await-wakes-on-what-a-sh-child-writes (with-exec-registry (registry))
  ;; A park on a running command answers the child's line as it comes, not
  ;; at the window's end.
  (let* ((command "sleep 0.5; echo late; sleep 30")
         (id (spawn-test-eval registry :form (format nil "(sh ~s)" command)
                                       :value (lambda () (nle::sh command))))
         (start (get-internal-real-time))
         (look (nle::eval-await id :yield-ms 20000))
         (seconds (/ (- (get-internal-real-time) start) internal-time-units-per-second)))
    (is (eq :running (getf look :status)) "the command still runs")
    (is (equal (format nil "late~%") (getf look :shell-output)) "the await answers the child's line")
    (is (< seconds 10) (format nil "at once, not at the window's end: ~,1f s" seconds))))

(deftest a-sh-snippet-past-its-window-answers-what-its-child-wrote (with-exec-registry (registry))
  ;; The running envelope is the first look: the child's lines so far ride it
  ;; as shell_output, and the next look starts after them.
  (let* ((text (nle::background-capable-eval "(sh \"echo first; sleep 30\")" 1500))
         (json (nlk:decode-json text))
         (id (gethash "eval_id" json)))
    (is (equal "running" (gethash "status" json)) text)
    (is (equal (format nil "first~%") (gethash "shell_output" json)) text)
    (is (null (getf (nle::eval-status id) :shell-output)) "the next look reads nothing new")))

(deftest a-look-reads-a-childs-terminal-bytes-as-text (with-exec-registry (registry))
  ;; Colour leaves with its count disclosed, a progress line as a terminal
  ;; last drew it, and a burst past the preview as its tail, led by a count of
  ;; what went before it.
  (flet ((look (command total)
           (let* ((id (spawn-test-eval registry :form (format nil "(sh ~s)" command)
                                                :value (lambda () (nle::sh command))))
                  (process (nle::find-background-eval registry id)))
             (await (:rest 0.02) (= total (nle::exec-process-shell-total process)))
             (getf (nle::eval-status id) :shell-output))))
    (is (equal (format nil "ared~%30%~%[2 terminal control sequences removed by the output sanitizer]")
               (look "printf 'a\\033[31mred\\033[0m\\n10%%\\r20%%\\r30%%\\n'; sleep 30" 26)))
    (let ((skipped (- 6005 nle::*exec-preview-bytes*)))
      (is (equal (format nil "[~:d earlier bytes not kept]~%~a~%end~%" skipped
                         (make-string (- nle::*exec-preview-bytes* 5) :initial-element #\x))
                 (look "head -c 6000 /dev/zero | tr '\\0' x; echo; echo end; sleep 30" 6005))))))

(deftest a-silent-snippet-announces-its-handoff (with-exec-registry (registry))
  ;; A backgrounded snippet that writes nothing still runs in a band.
  (let ((nle::*exec-preview-interval* 0)
        (id (spawn-test-eval registry :linger 2 :session-id "handoff")))
    (nle::exec-collect-updates registry)
    (nle::mark-exec-backgrounded registry id)
    (let ((update (find id (nle::exec-collect-updates registry) :key #'nle::exec-update-shell-session-id)))
      (is-present (update update) "the handoff sends a running update"
          (is (eq :running (nle::exec-update-status update)))
          (is (equalp #() (nle::exec-update-preview update)))))
    (let ((again (find id (nle::exec-collect-updates registry) :key #'nle::exec-update-shell-session-id)))
      (is (null again) "and only once"))))

(deftest exec-collect-updates-marks-final-for-backgrounded-exits (with-exec-registry (registry))
  (let ((id (spawn-test-eval registry :prints "x" :linger 0.2
                                      :session-id "final-session"
                                      :tool-call-id "call-final")))
    (nle::mark-exec-backgrounded registry id)
    (nle::exec-park-until registry id 5000)
    (let ((updates (nle::exec-collect-updates registry)))
      (is (plusp (length updates)) "updates were collected")
      (is-present (final (find-if #'nle::exec-update-final updates))
          "the closing update of a backgrounded exit is FINAL"
          (is-shape final (.status eq :exited "it is exited") (.tool-call-id "call-final"))))
    ;; FINAL may only ever fire once.
    (is (notany #'nle::exec-update-final (nle::exec-collect-updates registry)))))

(deftest a-failed-backgrounded-exit-carries-its-error-report (with-exec-registry (registry))
  ;; Without this, the report stays only in the eval value; a card says
  ;; "failed" and no operator surface says why.
  (let ((id (nle::spawn-background-eval
             registry "(error \"boom\")"
             (nlk:lambda-ignoring (stream)
               (sleep 0.2)
               (values (format nil "[closed 1 paren]~%ERROR: SIMPLE-ERROR: boom") t nil))
             :session-id "failed-session" :tool-call-id "call-failed")))
    (nle::mark-exec-backgrounded registry id)
    (nle::exec-park-until registry id 5000)
    (let* ((final (find-if #'nle::exec-update-final (nle::exec-collect-updates registry)))
           (report (and final (nle::exec-update-error final))))
      (is (equal "SIMPLE-ERROR: boom" report) "the closing update carries the report, what led it left off")
      (is-carrying (text (nlk:encode-json-object
                          (nlk:exited-shell-document id "(error \"boom\")" 1 :error report)))
        ("\"error\":\"SIMPLE-ERROR: boom\"" "and so does the exit's document"))))
  (let ((report (nle::exec-error-report "ERROR in form 2 of 2 (form 1 evaluated and stands: 1): SIMPLE-ERROR: x")))
    (is (equal "in form 2 of 2 (form 1 evaluated and stands: 1): SIMPLE-ERROR: x" report) "a snippet failing at a later form keeps where it stopped"))
  (is (null (nle::exec-error-report "the value")) "a value with no error line has no report"))

;;; --- durable exit fact ------------------------------------------------------

(deftest bg-exit-fact-closes-the-detached-workspace-window (with-temp-store ())
  ;; A call that detaches past its yield window keeps writing after the
  ;; tool_result bracket closed. The exit fact carries the CUMULATIVE
  ;; workspace_diff (original baseline -> completion), superseding the
  ;; yield-window document at fold time, and the completion tree stamps
  ;; its own capture (pre = the yield tree). A completion with no late
  ;; writes ships no diff and stamps nothing.
  (with-temp-directory (workspace "bgdiff")
    (with-workspace-captures (t)
      (flet ((write-notes (content)
               (write-temp-file (merge-pathnames "notes.txt" workspace) content))
             (document (fact &aux (metadata (and fact (nlk::tool-result-event-metadata fact))))
               (and (hash-table-p metadata) (gethash "workspace_diff" metadata)))
             (captures (call-id)
               (remove-if-not (lambda (entry) (equal call-id (getf entry :tool-call-id)))
                              (nlk:session-workspace-captures "bgdiff"))))
        (nlk:create-session :id "bgdiff" :cwd (namestring workspace))
        (write-notes (format nil "one~%"))
        (let ((turn (nlk:admit-turn "bgdiff" "bgdiff-cmd" "go")))
          (flet ((detach (call-id &optional yield-notes tail-notes)
                   ;; CALL-ID's window: the eval's pre-yield write, the yield
                   ;; bracket, the detached tail's write after the bracket
                   ;; closed, then the exit. Answers CALL-ID's exit fact.
                   (let ((pre (nth-value 1 (nlk:open-workspace-bracket turn :label call-id))))
                     (when yield-notes (write-notes yield-notes))
                     (nlk:checkpoint-capture-boundary
                      turn :boundary-kind "tool_result"
                      :tool-call-id call-id :pre-tree-sha pre)
                     (when tail-notes (write-notes tail-notes))
                     (nle::record-background-shell-exit-from-update
                      (nle::make-exec-update
                       :shell-session-id 7
                       :session-id "bgdiff"
                       :turn-id turn.turn-id
                       :tool-call-id call-id
                       :command "(loop)"
                       :status :exited :exit-code 0
                       :backgrounded t :final t))
                     (snippet-exit-fact "bgdiff" call-id))))
            (let ((document (document (detach "call-bg" (format nil "one~%two~%")
                                              (format nil "one~%two~%three~%"))))
                  (captures (captures "call-bg")))
              (cond ((nlk:git-available-p)
                     (is (hash-table-p document))
                     (let ((patch (and document
                                       (gethash "patch" (aref (gethash "files" document) 0)))))
                       (is (search "+two" (or patch "")))
                       (is (search "+three" (or patch ""))))
                     (is (= 2 (length captures)))
                     (let ((yield (first captures))
                           (completion (second captures)))
                       (is (equal (getf completion :pre-tree-sha)
                                  (getf yield :tree-sha)))
                       (is (not (equal (getf completion :tree-sha)
                                       (getf yield :tree-sha))))))
                    (t
                     (is (null document))
                     ;; The yield boundary still records its
                     ;; unavailable fact; only the completion stamp
                     ;; must stay absent.
                     (is (<= (length captures) 1)))))
            ;; The idle twin: no writes inside its window at all.
            (let ((fact (detach "call-idle")))
              (is fact "the idle exit fact still records")
              (is (null (document fact)))
              (is (<= (length (captures "call-idle")) 1)))))))))

(deftest record-background-shell-exit-appends-after-terminal-turn (with-temp-store ())
  (let* ((sid "bg-exit-fact")
         (turn-id (nlk:durable-turn-turn-id (seed-completed-turn sid "start it" "started"))))
    ;; The owning turn is terminal — RECORD-TOOL-RESULT would refuse.
    (signals-error nlk:turn-already-terminal
      (nlk:record-tool-result (detached-turn sid turn-id) "x" "snippet" ""))
    (nlk:record-background-shell-exit sid turn-id "call-9"
                                      "sleep 100" 1042 0)
    (is-present (fact (snippet-exit-fact sid)) "the exit fact landed despite the terminal turn"
        (is-shape fact (nlk:tool-result-event-call-id "call-9") (nlk:tool-result-event-result "")
          (nlk:event-turn-id turn-id))
        (is-shape (nlk:json-value (nlk::tool-result-event-metadata fact) :object "background_shell")
          ("status" "exited") ("shell_session_id" eql 1042) ("exit_code" eql 0)
          ("command" "sleep 100")))))

(deftest bg-exit-fact-inside-a-later-tool-round-keeps-call-ids-unique (with-temp-store ())
  ;; The operator's room, 2026-10-22: a steered turn's background eval exited
  ;; between the next turn's two parallel calls, and every later round of the
  ;; session answered 400 "Duplicate 'call_id'" from deepseek.
  (let* ((sid (ensure-durable-session "bg-exit-mid-round"))
         (earlier (nlk:admit-turn sid "bg-mid-1" "start it")))
    (record-tool-use earlier "call-bg" "eval" "{\"form\":\"(sleep 99)\"}"
                     "{\"status\":\"running\",\"eval_id\":1042}"
                     :metadata (nle::running-shell-metadata 1042 "(sleep 99)"))
    (nlk:complete-turn earlier nil)
    (let ((turn (nlk:admit-turn sid "bg-mid-2" "go on")))
      (nlk:record-assistant-message
       turn (nle::message "assistant" nil
                          :tool-calls (vector (nle::chat-tool-call-object "call-1" "eval" "{}")
                                              (nle::chat-tool-call-object "call-2" "eval" "{}"))))
      (nlk:record-tool-call turn "call-1" "eval" "{}")
      ;; the earlier turn's shell ends inside this round
      (nlk:record-background-shell-exit sid (nlk:durable-turn-turn-id earlier)
                                        "call-bg" "(sleep 99)" 1042 0)
      (nlk:record-tool-result turn "call-1" "eval" "one")
      (record-tool-use turn "call-2" "eval" "{}" "two")
      (let* ((units (nle::history-turns-from-events (nle::collect-visible-session-events sid)))
             (messages (loop for unit in units append (nle::history-turn-messages unit))))
        ;; the exit fact cuts no unit: one per turn
        (is (equal (mapcar #'nlk:durable-turn-turn-id (list earlier turn))
                   (mapcar #'nle::history-turn-turn-id units)))
        ;; each call is issued once and answered once
        (dolist (call '("call-1" "call-2"))
          (is (= 1 (count call (loop for msg in messages
                                     append (map 'list (lambda (c) (gethash "id" c))
                                                 (or (gethash "tool_calls" msg) #())))
                          :test #'equal)))
          (is (= 1 (count call messages :key (lambda (msg) (gethash "tool_call_id" msg))
                                        :test #'equal))))
        ;; call-1 carries its recorded result, not the orphan stub
        (is (search "one" (gethash "content" (find "call-1" messages
                                                  :key (lambda (msg) (gethash "tool_call_id" msg))
                                                  :test #'equal))))))))

(deftest bg-exit-fact-never-reaches-provider-context (with-temp-store ())
  (let* ((sid (ensure-durable-session "bg-exit-fold"))
         (turn (nlk:admit-turn sid "bg-fold-cmd" "run it")))
    (record-tool-use turn "call-bg" "eval" "{\"form\":\"(sleep 99)\"}"
                     "{\"status\":\"running\",\"eval_id\":1042}"
                     :metadata (nle::running-shell-metadata 1042 "(sleep 99)"))
    (nlk:complete-turn turn nil)
    ;; A later completed turn puts the exit fact in its own late turn-id
    ;; group — the fold topology a per-group dedupe would miss.
    (seed-completed-turn sid "next" "ok")
    (nlk:record-background-shell-exit sid turn.turn-id "call-bg" "(sleep 99)" 1042 0)
    (let* ((messages (wire-fold sid))
           (tool-messages (remove-if-not
                           (lambda (msg)
                             (equal "tool" (gethash "role" msg)))
                           messages)))
      (is (= 1 (count "call-bg" tool-messages
                      :key (lambda (msg) (gethash "tool_call_id" msg))
                      :test #'equal)))
      (is (notany (lambda (msg)
                    (zerop (length (gethash "content" msg))))
                  tool-messages))
      ;; The anthropic lane merges consecutive tool results into one user
      ;; message; a surviving duplicate tool_use_id is a hard 400 on every
      ;; later round of the session — the fold guard is what prevents it.
      (let ((ids (loop for msg across (nle::anthropic-messages (coerce messages 'vector))
                       nconc (loop for block across (gethash "content" msg)
                                   when (equal "tool_result" (nlk:json-value block :string "type"))
                                     collect (gethash "tool_use_id" block)))))
        (is (= (length ids)
               (length (remove-duplicates ids :test #'equal))))))))

;;; --- golden wire fixtures ---------------------------------------------------

(defparameter +bg-fixture-running+
  "{\"sequence\":0,\"session_id\":\"session-a\",\"payload\":{\"type\":\"session_background_process_updated\",\"session_id\":\"session-a\",\"process\":{\"shell_session_id\":1042,\"tool_call_id\":\"call-9\",\"command\":\"sleep 100\",\"status\":\"running\",\"output_b64\":\"dGljawo=\",\"offset\":128,\"rows\":40,\"cols\":132}}}")

(defparameter +bg-fixture-exited+
  "{\"sequence\":0,\"session_id\":\"session-a\",\"payload\":{\"type\":\"session_background_process_updated\",\"session_id\":\"session-a\",\"process\":{\"shell_session_id\":1042,\"tool_call_id\":\"call-9\",\"command\":\"sleep 1\",\"status\":\"exited\",\"exit_code\":0,\"output_b64\":\"\",\"offset\":0}}}")

(deftest bg-golden-fixtures-decode-and-fold ()
  (let* ((frame (nlk:decode-sync-message +bg-fixture-running+))
         (payload frame.payload)
         (state (bg-state payload))
         (rows (nle::state-background-rows state)))
    (is (equal "session-a" frame.session-id))
    (is (= 1 (length rows)) "the running chunk seeds one band row")
    (nlk:when-let (band (first rows))
      (is-shape band (.shell-session-id eql 1042) (.tool-call-id "call-9") (.command "sleep 100")
        (.status eq :running "status is running") (.activity-events = 1))
      (is (equal "tick" (string-trim '(#\Newline) (nle::octets-to-text band.output-tail)))))
    ;; The exited fixture retires the same row by shell id.
    (feed-events state (nlk:sync-message-payload
                        (nlk:decode-sync-message +bg-fixture-exited+)))
    (is (null (nle::state-background-rows state)))))

(deftest bg-encoder-produces-the-wire-shape ()
  (let* ((update (nle::make-exec-update
                  :shell-session-id 1042
                  :session-id "session-a"
                  :tool-call-id "call-9"
                  :command "sleep 100"
                  :status :running
                  :chunk (string-octets (format nil "tick~c" #\Newline))
                  :chunk-offset 128))
         (payload (nle::background-process-update-payload update))
         (wire (nlk:encode-projection-event
                "session-a" 0 "session_background_process_updated" payload))
         (decoded (nlk:sync-message-payload (nlk:decode-sync-message wire)))
         (process (nlk:json-value decoded :object "process")))
    (is-present process "the frame round-trips through the codec"
      (is-shape process ("shell_session_id" eql 1042 "shell id rides")
        ("status" "running" "status spelling") ("output_b64" "dGljawo=")
        ("offset" eql 128 "the absolute offset rides"))
      (is (not (nth-value 1 (gethash "exit_code" process))))
      (is (not (nth-value 1 (gethash "backgrounded" process)))))))

;;; --- band reducer -----------------------------------------------------------

(defun bg-item-delta (index name arguments)
  (nlk::make-json-object
   "type" "item_delta" "turn_id" "turn-1"
   "delta" (nlk::make-json-object "type" "tool_call" "index" index
                                  "name" name "arguments" arguments)))

(defun tool-call-row (state call-id)
  "STATE's transcript row for the tool call CALL-ID, or NIL."
  (find-if (lambda (row)
             (and (eq :tool-call row.kind) (equal call-id (nle::transcript-row-tool-call-id row))))
           (nle::transcript-rows state)))

(defun replay-state (session-id &aux (state (make-hash-table :test #'equal))
                                     (nle::*folding-replay-p* t))
  "SESSION-ID's visible durable log folded exactly as the client replay folds it."
  (dolist (event (nle::collect-visible-session-events session-id) state)
    (unless (nlk:event-kind-replay-suppressed-p event.kind)
      (feed-events state (gethash "event" (nle::accumulated-event-frame session-id event))))))

(deftest bg-preparing-rows-seed-from-stream-and-promote-in-place ()
  ;; Streamed fragments open the preparing row keyed by provider index.
  (let ((state (bg-state (bg-item-delta 0 "run" "{\"command\":\"sle"))))
    (is-present (band (first (nle::state-background-rows state)))
        "the first fragment seeds a preparing row"
        (is-shape band (.status eq :preparing "UI-only phase") (.command "sle")))
    (feed-events state (bg-item-delta 0 "run" "{\"command\":\"sleep 100\"}"))
    (is (= 1 (length (nle::state-background-rows state))))
    (nlk:when-let (row (first (nle::state-background-rows state)))
      (is-shape row (nle::bg-band-row-command "sleep 100") (nle::bg-band-row-activity-events = 2)))
    ;; The durable fact adopts the row by call id.
    (feed-events state (bg-call-fact "call-9" "{\"command\":\"sleep 100\"}"))
    (is (= 1 (length (nle::state-background-rows state))))
    (is (equal "call-9" (nle::bg-band-row-tool-call-id
                         (first (nle::state-background-rows state)))))
    ;; Spawn handoff: the running frame promotes the row in place.
    (feed-events state (nlk:sync-message-payload
                        (nlk:decode-sync-message +bg-fixture-running+)))
    (let ((rows (nle::state-background-rows state)))
      (is (= 1 (length rows)) "one call never owns two rows")
      (nlk:when-let (band (first rows))
        (is-shape band (.status eq :running) (.shell-session-id eql 1042))))
    ;; The exited frame (backgrounded) retires the row and stamps the
    ;; transcript rows the tool_call fact opened.
    (feed-events state
      (let* ((frame (nlk:sync-message-payload
                     (nlk:decode-sync-message +bg-fixture-exited+)))
             (process (gethash "process" frame)))
        (setf (gethash "backgrounded" process) t
              (gethash "exit_code" process) 7)
        frame))
    (is (null (nle::state-background-rows state)) "the band row retired")
    (is-present (row (tool-call-row state "call-9")) "the call's transcript row exists"
        (is-shape row (.tool-status "exited") (.tool-exit-code eql 7)))))

(deftest bg-preparing-rows-drop-on-turn-terminal-and-never-seed-on-replay ()
  (let ((state (bg-state (bg-item-delta 0 "run" "{\"command\":\"sleep 9\"}"))))
    (is (= 1 (length (nle::state-background-rows state))) "seeded live")
    (feed-events state (nlk::make-json-object "type" "turn.completed"
                                              "turn_id" "turn-1"))
    (is (null (nle::state-background-rows state))))
  (let ((nle::*folding-replay-p* t))
    (is (null (nle::state-background-rows
               (bg-state (bg-item-delta 0 "run" "{\"command\":\"sleep 9\"}")
                         (bg-call-fact "call-9" "{\"command\":\"sleep 9\"}")))))))

(deftest bg-non-exec-tools-never-seed-the-band ()
  ;; eval is on the seeding side: it is the organism's own exec
  ;; (SEEDS-BACKGROUND-BAND-P), gated in band-test's S7 cluster.
  (is (null (nle::state-background-rows
             (bg-state (bg-item-delta 0 "read" "{\"path\":\"a.txt\"}")
                       (bg-item-delta 1 "edit" "{\"path\":\"a.txt\"}"))))))

;;; --- E1: spawn -> exit -> durable fact -> replay convergence ----------------

(defmacro with-backgrounded-eval ((sid session-id command-id &rest calls) &body body)
  "A gateway, a drained registry, and SID's one completed turn whose CALLS, each
(CALL-ID FORM), backgrounded their FORMs in order through the exact
execute-tool-call seam: each call journaled, the tool run with the
executing-call binding, its result and metadata journaled; then the turn
completed. BODY runs with SID bound."
  `(with-temp-gateway (port)
     (drain-exec-registry)
     (let* ((,sid (ensure-durable-session ,session-id))
            (turn (nlk:admit-turn ,sid ,command-id "run it")))
       (loop for (call-id form) in ',calls
             do (let ((nle::*current-durable-turn* turn)
                      (nle::*executing-tool-call-id* call-id)
                      (nle::*tool-result-metadata* nil))
                  (nlk:record-tool-call turn call-id "eval" (eval-args form))
                  (let ((result (nle::background-capable-eval form 50)))
                    (is (search "\"running\"" result) "the call backgrounded")
                    (nlk:record-tool-result turn call-id "eval" result
                                            :metadata nle::*tool-result-metadata*))))
       (nlk:complete-turn turn nil)
       ,@body)))

(deftest bg-watcher-appends-durable-exit-fact-and-replay-converges ()
  (with-backgrounded-eval (sid "bg-e2e" "bg-e2e-command"
                           ("call-bg" "(progn (princ 1) (sleep 0.4))"))
    ;; The evaluation exits ~0.4s in; the 200ms watcher then projects the
    ;; exit and appends the durable fact — after the turn is terminal.
    (is-present (fact (await () (snippet-exit-fact sid))) "the watcher appended the exit fact"
      (is-shape fact (nlk:tool-result-event-call-id "call-bg") (nlk:tool-result-event-result "")))
    ;; Replay convergence: fold the visible durable log exactly as the
    ;; client replay does — zero band rows, and the call's row restamped.
    (let ((state (replay-state sid)))
      (is (null (nle::state-background-rows state)))
      (is-present (row (tool-call-row state "call-bg"))
          "the call's row folds from the durable pair"
          (is-shape row (.tool-status "exited") (.tool-exit-code eql 0))
          (is (search "\"running\"" row.text))))))

(deftest bg-shutdown-appends-exit-facts-before-watcher-dies ()
  (with-backgrounded-eval (sid "bg-shutdown" "bg-shutdown-cmd"
                           ("call-shutdown" "(loop (sleep 0.05))"))
    ;; The evaluation is still running when the gateway stops. The
    ;; shutdown ladder aborts it, waits for the exit, lands the durable
    ;; exit fact via one final collection, and drains the registry — the
    ;; pre-fix order stopped the watcher first, the fact was lost, and
    ;; replay reported the work running forever.
    (nle:stop-gateway)
    (is-present (fact (snippet-exit-fact sid))
        "shutdown landed the durable exit fact for the aborted eval"
        (is (equal "call-shutdown" (nlk:tool-result-event-call-id fact))))
    (is (null (nle::exec-registry-processes (nle::exec-registry-instance))))))

(deftest inline-eval-await-honors-the-tool-yield-window (with-exec-registry (registry))
  ;; The tool window bounds a deliberate park as its default. Without it,
  ;; (eval-await ID :until-exit t) would park to the ten-minute poll default.
  ;; Earlier evolve tests unintern evolved-owned names
  ;; (CLEAR-EVOLVED-PACKAGE); a live image always resolves the operator,
  ;; so restore the original symbol before the form string is read.
  (shadowing-import 'nle::eval-await '#:nodecode.evolved)
  (let ((id (spawn-test-eval registry :linger 30)))
    (flet ((await (form tool-window-ms)
             (let* ((start (get-internal-real-time))
                    (result (nle::background-capable-eval (format nil form id) tool-window-ms))
                    (elapsed-ms (round (* 1000 (- (get-internal-real-time) start))
                                       internal-time-units-per-second)))
               (is (< elapsed-ms 10000))
               (is (search ":RUNNING" (string-upcase result))))))
      (await "(eval-await ~d :until-exit t)" 200)
      ;; An explicit :yield-ms in the form still outranks the tool window.
      (await "(eval-await ~d :yield-ms 100 :until-exit t)" 600000))))

;; With no yield_time_ms the call's window is the schema's 30000: a bare
;; (eval-await N) inside it waits out a form that takes twelve seconds, which
;; the old ten-second default answered "running" and left to a second round.
(deftest inline-eval-await-parks-the-default-window-when-the-call-names-none (with-exec-registry (registry))
  (shadowing-import 'nle::eval-await '#:nodecode.evolved)
  (let* ((id (spawn-test-eval registry :linger 12))
         (start (get-internal-real-time))
         (result (nle::background-capable-eval (format nil "(eval-await ~d :until-exit t)" id) nil))
         (elapsed-ms (round (* 1000 (- (get-internal-real-time) start)) internal-time-units-per-second)))
    (is (< 11000 elapsed-ms 25000) elapsed-ms)
    (is (search ":EXITED" (string-upcase result)) result)))

;; The windows every park is given, read at the park itself: thirty seconds for
;; a call that names none, inline or backgrounded; four minutes, under the
;; prompt cache's five, for an await no caller bounded; a caller's own window
;; as it asked, up to the ten-minute ceiling.
(deftest every-park-gets-its-default-window-and-a-named-one-is-honoured (with-exec-registry (registry))
  (shadowing-import 'nle::eval-await '#:nodecode.evolved)
  (is (= 30000 nle::+exec-default-yield-ms+))
  (is (= 240000 nle::+exec-default-poll-yield-ms+))
  (is (= 600000 nle::+exec-max-yield-ms+))
  (let ((id (spawn-test-eval registry :linger 30))
        (windows '()))
    (with-stubbed-fdefinition (nle::exec-park-until (registry id window &key cursor)
                                (push window windows)
                                nil)
      (flet ((window-of (thunk)
               (setf windows '())
               (funcall thunk)
               ;; the call's own park, the first it made
               (car (last windows))))
        ;; a call that names no window, an inline await in it and a form's own
        (is (= 30000 (window-of (lambda () (nle::background-capable-eval (format nil "(eval-await ~d)" id) nil)))))
        (is (= 30000 (window-of (lambda () (nle::background-capable-eval "(progn (sleep 0.05) 1)" nil)))))
        ;; the window a call names
        (is (= 45000 (window-of (lambda () (nle::background-capable-eval "(progn (sleep 0.05) 1)" 45000)))))
        ;; an await no call bounds wakes under the five-minute prompt cache
        (is (= 240000 (window-of (lambda () (nle::eval-await id)))))
        ;; a named window up to the ceiling, and no further
        (is (= 600000 (window-of (lambda () (nle::eval-await id :yield-ms 600000)))))
        (is (= 600000 (window-of (lambda () (nle::eval-await id :yield-ms 900000)))))))))

;; The model reads the windows in the eval tool's schema and in (help :eval):
;; both say what the constants are.
(deftest the-eval-schema-and-help-say-the-default-windows ()
  (let ((yield (gethash "description"
                        (gethash "yield_time_ms"
                                 (gethash "properties" (getf (second (nle::find-tool "eval")) :parameters)))))
        (help (cddr (assoc :eval nle::*help-topics*))))
    (is (search (format nil "Default ~d, max ~d" nle::+exec-default-yield-ms+ nle::+exec-max-yield-ms+) yield) yield)
    (is (search (format nil "(default ~d, at most ~d)" nle::+exec-default-yield-ms+ nle::+exec-max-yield-ms+) help))
    (is (search (format nil "(~d when unset)" nle::+exec-default-yield-ms+) help))))

;; The look from the turn that backgrounded an evaluation says to end the
;; turn; a later turn's look — a wake's opener — is no poll.
(deftest a-poll-from-the-backgrounding-turn-is-told-to-end-the-turn (with-exec-registry (registry))
  (let ((id (spawn-test-eval registry :linger 30 :turn-id "t-poll")))
    (flet ((note (turn-id &aux (nle::*current-durable-turn* (detached-turn "local" turn-id)))
             (getf (nle::eval-snapshot-plist registry id) :note)))
      (is (search "end your turn" (or (note "t-poll") "")))
      (is (null (note "t-later")) "a later turn's look carries no note"))))

;;; --- subscribe snapshots and WS control ops ---------------------------------

(deftest bg-subscribe-snapshot-reseeds-still-running-work (with-temp-gateway (port))
  (drain-exec-registry)
  (let ((sid (ensure-durable-session "bg-snap")))
    (let ((id (spawn-test-eval (nle::exec-registry-instance)
                               :prints "seed" :linger 30
                               :session-id sid
                               :tool-call-id "call-snap")))
      (nle::mark-exec-backgrounded (nle::exec-registry-instance) id)
      ;; Let the output land (and the watcher advance its cursor past it)
      ;; BEFORE subscribing: the snapshot must still carry the full
      ;; retained buffer from offset 0.
      (sleep 0.6)
      (let* ((frames (subscribed-frames port sid))
             (snapshot (find-frame frames "session_background_process_updated")))
        (is (find-frame frames "session_stream_resumed"))
        (is-present snapshot "a registry snapshot frame arrived on subscribe"
            (let ((process (gethash "process"
                                    (gethash "payload" snapshot))))
              (is-shape process ("shell_session_id" eql id) ("offset" eql 0))
              (is (search "seed"
                          (nle::octets-to-text
                           (cl-base64:base64-string-to-usb8-array
                            (gethash "output_b64" process)))))))))))

;;; --- sh: the one shell verb --------------------------------------------

(deftest sh-rejects-unified-diff-payloads-before-launch (multiple-value-bind (output status))
  (nle:sh "*** Begin Patch\n*** Update File: x")
  (is (= 2 status) "a diff sent to sh is rejected as a command")
  (is (search "(edit path old new)" output)))

;; gpt-6-astra passed whole commands as the name, 30 times, and the error
;; echoed each back as the key to send.
(deftest a-strings-read-given-its-text-says-to-send-it-as-an-entry (with-exec-registry (registry))
  (let ((strings (nlk::make-json-object "script" "echo hi")))
    (dolist (result (list (nle::background-capable-eval "(sh ($ \"echo hi && ls -la\"))" 5000 strings)
                          (nle::background-capable-eval "(sh ($ \"echo hi && ls -la\"))" 5000)))
      (is-carrying result "takes an entry's name, not its text" "($ \"script\")"))
    ;; a short name still lists what the call carries
    (is (search "no strings entry named \"absent\"" (nle::background-capable-eval "($ \"absent\")" 5000 strings)))))

;; A ($ "K") example shown without its strings entry reads as the text
;; itself: a model wraps its edit's old text in $ and the first edit fails.
(deftest eval-description-shows-each-strings-read-beside-its-entry ()
  (let* ((description (getf (second (nle::find-tool "eval")) :description))
         (marker "($ \"")
         (keys (loop for start = (search marker description)
                       then (search marker description :start2 end)
                     for end = (and start (position #\" description :start (+ start (length marker))))
                     while end
                     collect (subseq description (+ start (length marker)) end))))
    (is (member "old" keys :test #'string=) "the description shows edit's strings read")
    (dolist (key keys)
      (is (search (format nil "\"~a\": \"" key) description) (format nil "($ ~s) is shown beside its strings entry" key)))
    (is (search "never the text" description) "and says $ takes an entry's name, never the text")))

(deftests sh-answers (command expected expected-status status-why)
  (multiple-value-bind (output status) (nle:sh command)
    (is (equal expected output) output)
    (is (eql expected-status status) status-why))
  (merged-output-and-marks-a-failing-status "echo out; echo err 1>&2; exit 3"
   (format nil "out~%err~%[exit 3]") 3 "the status is the second value")
  (a-clean-run-verbatim "printf hi" "hi" 0 "zero status"))

(deftest sh-runs-bash-where-the-machine-has-it ()
  ;; Ubuntu's /bin/sh is dash, which has no `time' keyword and no [[ ]]:
  ;; three of four benchmark runs lost a call to `time: not found'.
  #-win32
  (when (probe-file "/bin/bash")
    (is (search "bash" (uiop:native-namestring nlk:*shell*)))
    (is (equal (format nil "yes~%") (nle:sh "[[ a == a ]] && echo yes")))
    (is (eql 0 (nth-value 1 (nle:sh "time true"))) "time is the shell's own")))

(deftest sh-runs-argv-without-a-shell ()
  ;; The program is the shell itself, the one program every platform's image
  ;; has (no printf on Windows' PATH): "a b" reaches it as its one $1 only
  ;; when nothing between joined the argv into a line and split it again.
  (is (equal "a b" (nle:sh (append (nlk:shell-argv "printf %s \"$1\"") (list "argv" "a b")))) "argv is not re-split"))

(deftest sh-reads-past-a-byte-that-is-not-utf-8 ()
  ;; One stray byte -- a Latin-1 file name in an ls -- was a decoding error
  ;; that unwound SH, killed the command and lost its output and status.
  #-win32
  (multiple-value-bind (output status) (nle:sh "printf 'x\\377y'; exit 3")
    (is (search "x?y" output) output)
    (is (eql 3 status) "the status survives the bad byte")))

(deftest sh-reads-a-lead-byte-past-unicode-as-?-never-a-type-error ()
  ;; SBCL's fd-stream decoder took F5-FF for a four-byte lead: F5 91 A9 AE
  ;; built a code past U+10FFFF, CODE-CHAR signalled a TYPE-ERROR before
  ;; :REPLACEMENT was asked, and the command's whole output was lost; F8 88
  ;; 80 80 80 read as U+8000. Every byte of either reads ? now, as
  ;; OCTETS-TO-STRING reads them, and a character after them reads whole.
  (multiple-value-bind (output status)
      (nle:sh "printf 'a\\365\\221\\251\\256b\\370\\210\\200\\200\\200c\\377d\\342\\202\\254'; exit 3")
    (is (eql 0 (search (format nil "a????b?????c?d~c" (code-char #x20ac)) output)) output)
    (is (eql 3 status) "the status survives the bad bytes"))
  ;; The report's case: a binary's worth of bytes reads whole, as text.
  (multiple-value-bind (output status) (nle:sh "head -c 20000 /dev/urandom")
    (is (eql 0 status) output)
    (is (< 1000 (length output)))))

(deftest sh-feeds-end-of-file-on-stdin ()
  ;; A program reading stdin finds it empty rather than a terminal nobody
  ;; holds; a heredoc in the command is the way to feed it.
  (is (equal "" (nle:sh "cat")) "cat sees EOF")
  (is (equal (format nil "fed~%") (nle:sh (format nil "cat <<'EOF'~%fed~%EOF")))))

(deftest sh-runs-in-the-named-directory (with-temp-workspace (dir))
  ;; `pwd -W' on Windows: MSYS's own `pwd' says /c/..., the folder as sh sees it.
  (is (equal (namestring (truename dir))
             (namestring (uiop:ensure-directory-pathname
                          (string-right-trim '(#\Newline #\Return)
                                             (nle:sh #-win32 "pwd" #+win32 "pwd -W" :directory dir)))))))

;; A shell child names the session that ran it -- a task claim, a log line --
;; from NODECODE_SESSION_ID, the id exactly as Nodecode prints it.
(deftests sh-tells-its-child-the-session-id (session expected why)
  ;; Given a snippet of SESSION's turn,
  (let ((nle::*current-durable-turn* (and session (detached-turn session "t-session-env"))))
    ;; when its shell child prints NODECODE_SESSION_ID,
    (destructuring-bind (scribe-id output)
        (let ((*read-eval* nil))
          (read-from-string
           (nle:eval-string
            "(list nlk:*scribe-session-id* (sh \"printenv NODECODE_SESSION_ID\"))")))
      ;; then it reads the id the snippet's session is, exactly, or nothing.
      (is (equal session scribe-id) "the snippet's session is the scribe's")
      (if expected
          (is (equal (format nil "~a~%" expected) output)
              (format nil "~a; the child read ~s" why output))
          (is (search "[exit 1]" output)
              (format nil "~a; the child read ~s" why output)))))
  (a-shell-session "s-K3F9Q2ZA" "s-K3F9Q2ZA" "a shell's session, its case kept")
  (a-durable-session "session-MHI0Q2B-K3J9" "session-MHI0Q2B-K3J9" "a durable session")
  (a-fork "fork-turn-MHI0Q2B-K3J9-1" "fork-turn-MHI0Q2B-K3J9-1" "the fork's own id")
  (a-fork-whose-name-was-taken "fork-turn-MHI0Q2B-K3J9-1-2" "fork-turn-MHI0Q2B-K3J9-1-2"
   "the numbered id, not the name it was taken from")
  (the-gateway-pseudo-session "s-GATEWAY" nil "the gateway's boot session is no session to claim")
  (outside-a-turn nil nil "no session, no id"))

;; A Nodecode started from another Nodecode's shell inherits that one's id:
;; its own sessions replace it, and where there is none to give it is gone.
;; The environment is an argument, so no test sets this process's own.
(deftests session-shell-environment-replaces-an-inherited-id (session expected why)
  ;; Given an environment that inherited s-PARENT,
  (let* ((inherited (list "PATH=/bin" "NODECODE_SESSION_ID=s-PARENT" "NODECODE_SESSION_IDX=kept"))
         ;; when a shell child of SESSION is given its environment,
         (environment (nle::session-shell-environment session inherited)))
    ;; then it holds SESSION's id once, or none, and every other entry.
    (is (equal expected (remove-if-not (lambda (entry) (uiop:string-prefix-p "NODECODE_SESSION_ID=" entry))
                                       environment))
        why)
    ;; the other entries ride along, a longer name among them
    (is (subsetp (list "PATH=/bin" "NODECODE_SESSION_IDX=kept") environment :test #'equal)))
  (a-session "s-K3F9Q2ZA" '("NODECODE_SESSION_ID=s-K3F9Q2ZA") "its own id, not the parent's")
  (a-fork "fork-turn-MHI0Q2B-K3J9-1" '("NODECODE_SESSION_ID=fork-turn-MHI0Q2B-K3J9-1")
   "the fork's own id, not the parent's")
  (the-gateway-pseudo-session "s-GATEWAY" '() "neither the gateway's id nor the parent's")
  (outside-a-turn nil '() "no id at all"))

(deftest sh-rides-the-eval-snippet ()
  (is (equal "\"hi\"" (nle:eval-string "(sh \"printf hi\")")))
  (is (search "[exit 1]" (nle:eval-string "(sh \"exit 1\")"))))

(defun sleep-running-p (marker)
  "Whether a `sleep MARKER' still runs on this machine, any process's."
  ;; On Windows the sleep is MSYS's sleep.exe, and Git for Windows has no pgrep.
  #-win32 (plusp (length (nle:sh (format nil "pgrep -x -f 'sleep ~a' || true" marker))))
  #+win32 (search marker (nlk:run-bounded
                          (list "powershell" "-NoProfile" "-Command"
                                "(Get-CimInstance Win32_Process -Filter \"Name = 'sleep.exe'\").CommandLine -join ' '")
                          :seconds 60)))

(deftest sh-bounds-a-command-by-its-timeout ()
  ;; (sh "..." :timeout 600) was the model's first reach 81 times in three
  ;; days while sh took no such key: the bound is real, the tree dies with
  ;; it, and the answer says why the output stops.
  (let ((marker "47.3")
        (start (get-internal-real-time)))
    (multiple-value-bind (output status)
        (nle:sh (format nil "echo started; sleep ~a; echo never" marker) :timeout 0.5)
      (is (search "started" output) "what ran before the bound is kept")
      (is (search "[timed out after 0.5 s: the process tree was killed]" output) output)
      (is (not (search "never" output)) "nothing past the bound ran")
      (is (not (eql 0 status)) "a killed command is no success")
      (is (< (/ (- (get-internal-real-time) start) internal-time-units-per-second) 10) "the call returned at the bound, not at the command's end"))
    (is (not (sleep-running-p marker)) "no child outlives the bound"))
  (is (equal "hi" (nle:sh "printf hi" :timeout 10)) "a command inside its bound answers as before"))

(deftest sh-kills-its-child-when-the-evaluation-unwinds ()
  ;; eval-interrupt on a stuck (sh ...) must not leave the child running.
  (let* ((marker "31.7")
         (thread (bt2:make-thread
                  (lambda ()
                    ;; Windows has no sleep on its PATH, only in sh's.
                    (handler-case (nle:sh #-win32 (list "sleep" marker) #+win32 (format nil "sleep ~a" marker))
                      (error () :unwound))))))
    (sleep 0.3)
    (nlk:interrupt-thread-safely thread (lambda () (error "eval-interrupt")))
    (is (eq :unwound (bt2:join-thread thread)) "the evaluation unwound")
    (is (not (sleep-running-p marker)) "no child outlives the unwind")))

(deftest cancel-of-a-parked-call-stops-its-evaluation-and-its-child (with-exec-registry (registry))
  ;; Cancelling a turn parked in eval takes the call's evaluation with it:
  ;; the soft abort, the child tree killed by SH's unwind, the exit named
  ;; as the user's interruption. Without this, a cancelled turn would leave
  ;; its child running with no reader and the row still `running`.
  (with-session-store ("cancel-parked")
    (let* ((marker "43.1")
           (turn (nlk:admit-turn "cancel-parked" "cp-cmd" "run it"))
           (turn-id turn.turn-id))
      (with-provider-stub (nil (tool-call-round "c1" "eval" "yield_time_ms" 60000
                                               "form" (format nil "(sh \"sleep ~a\")" marker)))
        (let ((worker (nlk:spawn "cancel-parked-worker"
                        (nlk:with-handlers ((nlk:turn-cancelled-condition () :cancelled))
                          (nle:run "run it"
                                   :session (nle:intern-session "cancel-parked")
                                   :command-id "cp-cmd" :admitted-turn turn)))))
          (flet ((spawned () (first registry.processes)))
            (await (:tries 250 :rest 0.02)
              (and (nlk::cancellation-signal-waiting-threads (nlk::turn-signal turn))
                   (spawned) (nle::exec-process-child-pid (spawned))))
            (is-present (process (spawned)) "the call parked, the child live"
              (nlk:request-cancel-turn "cancel-parked" turn-id :operator)
              (is (eq :cancelled (bt2:join-thread worker)))
              (await (:tries 300 :rest 0.01) (eq :exited (nle::exec-process-status process)))
              (is-shape process (.status eq :exited) (.exit-code eql 130)
                (.eval-value "interrupted by user"))
              (is (not (sleep-running-p marker)) "no child outlives the cancel")
              (is (equal "turn.cancelled" (nlk:turn-terminal-kind turn-id)))
              (is (= 1 (%turn-kind-count turn-id nlk::+kind-tool-result+)))
              (let ((result (first (session-events "cancel-parked" :type 'nlk:tool-result-event))))
                (is (equal "interrupted by user" (nlk:tool-result-event-result result)) "the model's words")
                ;; The operator's Stop names the call theirs, not a failure.
                (is (not (nlk:tool-result-event-failed result)))
                (is-shape (nlk:tool-result-event-metadata result)
                  ((:string "stopped" "by") "operator" "stopped by the operator's own Stop")
                  ((:integer "stopped" "after_ms") is "after how long")
                  ((:string "stopped" "reason") null "the operator's stop needs no reason"))))))))))

(deftest a-cancelled-turns-call-tells-the-model-what-its-shell-wrote (with-exec-registry (registry))
  ;; The cancel's words sit under the lines the call's shell had written by
  ;; then, as a terminal shows them above the stop, so the next turn's model
  ;; can say where the command stood.
  (with-session-store ("cancel-wrote")
    (let* ((turn (nlk:admit-turn "cancel-wrote" "cw-cmd" "run it"))
           (turn-id turn.turn-id))
      (with-provider-stub (nil (tool-call-round "c1" "eval" "yield_time_ms" 60000
                                               "form" "(sh \"echo half-way; sleep 47.2\")"))
        (let ((worker (nlk:spawn "cancel-wrote-worker"
                        (nlk:with-handlers ((nlk:turn-cancelled-condition () :cancelled))
                          (nle:run "run it"
                                   :session (nle:intern-session "cancel-wrote")
                                   :command-id "cw-cmd" :admitted-turn turn)))))
          (flet ((spawned () (first registry.processes)))
            (await (:tries 250 :rest 0.02)
              (and (nlk::cancellation-signal-waiting-threads (nlk::turn-signal turn))
                   (spawned) (nle::exec-process-preview (spawned))
                   (search "half-way" (nle::octets-to-text (nle::exec-process-preview (spawned))))))
            (nlk:request-cancel-turn "cancel-wrote" turn-id :operator)
            (is (eq :cancelled (bt2:join-thread worker)))
            (let ((result (first (session-events "cancel-wrote" :type 'nlk:tool-result-event))))
              (is (equal (format nil "half-way~%interrupted by user") (nlk:tool-result-event-result result)) "the shell's lines, then the words"))))))))

(deftest an-interrupted-sh-answers-what-its-child-wrote (with-exec-registry (registry))
  ;; An agent stopped a backgrounded `nodecode add' after four hours and read
  ;; back only "; compilation unit aborted ; caught 1 fatal ERROR condition":
  ;; what the child had written lived on its card alone (2026-11-01). The
  ;; stop's read carries those lines, and not the compiler's report of it.
  (nle::background-capable-eval
   "(sh \"sleep 0.2; echo stuck-at-step; echo why-line >&2; sleep 60\")" 50)
  (let ((process (first registry.processes)))
    (is-eventually (and process (nle::exec-process-preview process)
                        (search "why-line" (nle::octets-to-text (nle::exec-process-preview process))))
                   "the child wrote both lines" :seconds 6)
    (let ((plist (nle::eval-interrupt (nle::exec-process-id process))))
      (is (eql 130 (getf plist :exit-code)) "a stop")
      (is (equal (format nil "stuck-at-step~%why-line~%") (getf plist :shell-output)) "what the child wrote, both streams in order")
      (is (not (search "compilation unit" (getf plist :output))) "and not the compiler's report of the abort"))))

(deftest an-operators-stop-keeps-what-the-call-wrote (with-exec-registry (registry))
  ;; The stop rides the result as its own end: who stopped it, after how
  ;; long, and what it had written; the model reads what it had written too,
  ;; above the stop, and never the compiler's report of the abort.
  (with-session-store ("stop-x")
    (let ((turn (nlk:admit-turn "stop-x" "sx-cmd" "run it")))
      (with-stub-provider ((tool-call-round "c1" "eval" "yield_time_ms" 60000
                                           "form" "(sh \"for i in 1 2 3 4 5 6 7 8 9; do echo step $i; sleep 0.4; done\")")
                           (wire-message "assistant" :content "it stopped"))
        (let ((worker (nlk:spawn "stop-x-worker"
                        (nle:run "run it" :session (nle:intern-session "stop-x")
                                          :command-id "sx-cmd" :admitted-turn turn))))
          (flet ((spawned () (first registry.processes)))
            (is-eventually (and (spawned) (nle::exec-process-preview (spawned))
                                (search "step 2" (nle::octets-to-text (nle::exec-process-preview (spawned)))))
                           "the box shows step 2" :seconds 6)
            ;; what the band's x sends (interrupt_exec)
            (nle::exec-stop-process (spawned) :by :operator)
            (bt2:join-thread worker)
            (let ((result (first (session-events "stop-x" :type 'nlk:tool-result-event))))
              (is (not (nlk:tool-result-event-failed result)) "a stop is no failure")
              (let ((text (nlk:tool-result-event-result result)))
                (is (search "(eval-interrupt)" text) "the model reads the stop")
                (is (search "step 2" text) "and what the call had written before it")
                (is (not (search "compilation unit" text)) "never the compiler's report of the abort"))
              (let ((stop (nlk:json-value (nlk:tool-result-event-metadata result) :object "stopped"))
                    (tail (nlk:json-value (nlk:tool-result-event-metadata result) :string "stopped" "tail")))
                (is-shape stop ("by" "operator") ("after_ms" is "after how long"))
                (is (and tail (search "step 1" tail) (search "step 2" tail)) "what it had written")
                (is (not (search "compilation" (or tail ""))) "and nothing the abort printed")))))))))

(deftest a-read-of-a-background-job-is-carded-as-what-the-job-wrote (with-exec-registry (registry))
  ;; A snippet that is the read alone carries, for its card, how the job ended
  ;; and the lines it wrote -- or who stopped it.
  (flet ((read-card (id)
           (let ((nle::*executing-tool-call-id* "c-read")
                 (nle::*tool-result-metadata* nil)
                 (nle::*read-is-the-snippet* t))
             (nle::eval-status id)
             (nlk:json-value nle::*tool-result-metadata* :object "background_read"))))
    (let ((done (spawn-test-eval registry :value (format nil "[text: 2 lines, 13 characters]~%tick 1~%tick 2~%"))))
      (await (:tries 100 :rest 0.02) (eq :exited (nle::exec-process-status (nle::find-background-eval registry done))))
      (is-shape (read-card done) ("status" "exited") ("end" "done")
        ("text" (format nil "tick 1~%tick 2") "the lines, not the header and the plist")))
    (let* ((running (spawn-test-eval registry :prints (format nil "step 1~%") :linger 30))
           (process (nle::find-background-eval registry running)))
      (await (:tries 100 :rest 0.02) (plusp (fill-pointer (nle::exec-process-output process))))
      (nle::exec-stop-process process :by :operator)
      (await (:tries 150 :rest 0.02) (eq :exited (nle::exec-process-status process)))
      (let ((card (read-card running)))
        (is-shape card ("end" "stopped") ("text" "" "its lines are its box's"))
        (is (equal "operator" (nlk:json-value card :string "stopped" "by")) "who stopped it")))))

(deftest a-gateway-stop-names-itself-on-the-evaluations-it-cuts (with-exec-registry (registry))
  ;; A gateway stopping mid-call closed it `failed' with `; compilation unit
  ;; aborted ... ERROR: evaluation terminated'. The shutdown's kill says it
  ;; was the shutdown, and keeps what the form had printed before it.
  (let* ((id (spawn-test-eval registry :prints (format nil "half way~%") :linger 30))
         (process (nle::find-background-eval registry id)))
    (await (:tries 100 :rest 0.02) (plusp (fill-pointer (nle::exec-process-output process))))
    (nle::terminate-all-execs registry)
    (nle::exec-await-all-exits registry :timeout-seconds 3)
    (is-shape (nle::exec-stop-document process) ("by" "shutdown"))
    (is (search "half way" (gethash "tail" (nle::exec-stop-document process))) "what it had printed")
    (is (equal "stopped" (nle::exec-end (nle::exec-process-exit-code process) nil)) "a stop's end word")))

;;; --- the strings side-channel and the file verbs ------------------------

(deftest eval-runaway-recursion-is-a-tool-error-not-an-image-death (with-exec-registry (registry))
  ;; A runaway recursive evaluation that allocates an array on each call
  ;; would cross the guard page inside the allocator and kill the image.
  ;; The watcher's probe unwinds the evaluation at half its stack, long
  ;; before the page: the same form is one ERROR line naming the
  ;; recursion.
  (let* ((stop nil)
         (scanner (nlk:spawn "runaway-scanner"
                    (loop until stop
                          do (nle::scan-eval-runaways registry)
                             (sleep 0.02)))))
    (nlk:with-cleanup ((setf stop t) (bt2:join-thread scanner))
      (is-carrying (result (nle::background-capable-eval
                            "(labels ((deep (n) (let ((a (make-array 8192 :initial-element n))) (+ (aref a 0) (deep (1+ n)))))) (deep 0))"
                            60000))
        ("ERROR: EVAL-RUNAWAY: control stack runaway" result)
        ("DEEP" "the verdict names the recursion")
        ("unwound before the guard page" "and says why it was stopped")))))

(deftest a-runaway-verdict-holds-while-its-unwind-runs-cleanups ()
  ;; An unwind runs each UNWIND-PROTECT cleanup with the stack pointer still
  ;; where the verdict was signalled: the abandoned frames stay below it until
  ;; the handler is reached. A probe landing in a cleanup there (the
  ;; compilation unit's summary wraps every snippet) read the stack as past
  ;; the limit, walked a frame chain that no longer holds the recursion, and
  ;; its unnamed verdict replaced the named one. One verdict per climb: the
  ;; next waits for the stack to come back under the limit, unless it climbs
  ;; on to the hard mark.
  (destructuring-bind (first in-cleanup held-climb past-hard shallow again)
      (bt2:join-thread
       (nlk:spawn "runaway-climb"
         (let ((nle::*runaway-climb* (list nil)))
           (multiple-value-bind (used span) (nle::control-stack-usage)
             (declare (ignore used))
             (let* ((limit (min (* 16 1024 1024) (floor span 2)))
                    (hard (+ limit (floor (- span limit) 2)))
                    (in-cleanup :unset))
               (labels ((probe ()
                          (handler-case (progn (nle::eval-runaway-thread-probe) :quiet)
                            (nle::eval-runaway (e) (princ-to-string e))))
                        (climb (mark)
                          (if (> (nle::control-stack-usage) mark)
                              (progn (nle::eval-runaway-thread-probe) 0)
                              (1+ (climb mark))))
                        (verdict (mark)
                          (handler-case (progn (climb mark) :quiet)
                            (nle::eval-runaway (e) (princ-to-string e)))))
                 (list (handler-case (unwind-protect (climb limit)
                                       (setf in-cleanup (probe)))
                         (nle::eval-runaway (e) (princ-to-string e)))
                       in-cleanup
                       (verdict limit)
                       (verdict hard)
                       (probe)
                       (verdict limit))))))))
    (is (search "control stack runaway" first) "past the limit, the verdict")
    (is (search "CLIMB" first) "naming the recursion")
    (is (eq :quiet in-cleanup) "a probe inside its unwind's cleanup holds")
    (is (eq :quiet held-climb) "and so does a second climb before the stack came back down")
    (is (search "control stack runaway" past-hard) "unless it climbs on to the hard mark")
    (is (eq :quiet shallow) "a shallow probe is quiet and clears the hold")
    (is (search "control stack runaway" again) "so the next climb takes its verdict at the limit")))

(deftest a-runaway-verdict-that-names-nothing-waits-for-a-probe-that-does ()
  ;; On Windows a probe can land in POST-GC, which the allocator runs under the
  ;; recursion's own MAKE-ARRAY: the walk from there stops at the allocator's
  ;; C frames and names nothing. Below the hard mark that probe lets its pass
  ;; go and the next one, landing in the recursion, names it; at the hard mark
  ;; the stack comes first and the verdict is raised unnamed.
  (destructuring-bind ((first-pass next-pass) shallow (blind-at-limit) (blind-at-hard))
      (bt2:join-thread
       (nlk:spawn "runaway-blind"
         (let ((nle::*runaway-climb* (list nil))
               (blind 1))
           (multiple-value-bind (used span) (nle::control-stack-usage)
             (declare (ignore used))
             (let* ((limit (min (* 16 1024 1024) (floor span 2)))
                    (hard (+ limit (floor (- span limit) 2))))
               (labels ((probe ()
                          (handler-case (progn (nle::eval-runaway-thread-probe) :quiet)
                            (nle::eval-runaway (e) (princ-to-string e))))
                        (climb (mark passes)
                          (if (> (nle::control-stack-usage) mark)
                              (loop repeat passes collect (probe))
                              (copy-list (climb mark passes)))))
                 (with-stubbed-fdefinition (nle::runaway-frame-name ()
                                             (if (plusp blind)
                                                 (progn (decf blind) nil)
                                                 (funcall original)))
                   (list (climb limit 2)
                         (probe)
                         (progn (setf blind most-positive-fixnum)
                                (climb limit 1))
                         (climb hard 1)))))))))
    (is (eq :quiet first-pass) "a probe whose walk names nothing lets its pass go")
    (is (and (stringp next-pass) (search "control stack runaway" next-pass)) "the next pass takes the verdict")
    (is (and (stringp next-pass) (search "CLIMB" next-pass)) "naming the recursion")
    (is (eq :quiet shallow) "a shallow probe clears the hold")
    (is (eq :quiet blind-at-limit) "a walk that stays blind waits past the limit")
    (is (and (stringp blind-at-hard) (search "control stack runaway" blind-at-hard)) "until the hard mark, where the stack comes first")
    (is (and (stringp blind-at-hard) (not (search "deepest in" blind-at-hard))) "and the verdict goes unnamed")))

(deftest control-stack-usage-grows-with-depth (labels ((deep (n)
                                                         (if (zerop n)
                                                             (list (nle::control-stack-usage))
                                                             (cons n (deep (1- n)))))))
  ;; Whichever way the control stack grows, usage must rise with depth,
  ;; measured in a fresh thread as an evaluation's is, and a shallow thread
  ;; takes no verdict.
  (destructuring-bind (top deep-used span verdict)
      (bt2:join-thread
       (nlk:spawn "stack-usage"
         (multiple-value-bind (used span) (nle::control-stack-usage)
           (list used (car (last (deep 2000))) span
                 (handler-case (progn (nle::eval-runaway-thread-probe) :quiet)
                   (nle::eval-runaway (e) (princ-to-string e)))))))
    (is (< 0 top (* 1024 1024)) "a fresh thread has used under a megabyte")
    (is (< top deep-used (floor span 2)) "two thousand frames deeper reads as more")
    (is (eq :quiet verdict) "and a shallow thread takes no verdict")))

(deftest eval-strings-ride-to-the-evaluating-thread (with-exec-registry (registry))
  ;; Source text tunnels JSON -> Lisp string -> shell -> python heredoc.
  ;; The side-channel is the one-escaping lane, and it must hold on the
  ;; background snippet's own thread — where every non-inline form runs —
  ;; not just the caller's.
  (let* ((gnarly (format nil "a \"quoted\" \\slash~c~%last" #\Tab))
         (strings (nlk::make-json-object "text" gnarly)))
    (is (equal (format nil "~s" (sxhash gnarly))
               (nle::background-capable-eval
                "(sxhash ($ \"text\"))" 5000 strings)))
    (is-carrying (result (nle::background-capable-eval "($ \"absent\")" 5000 strings))
      ("no strings entry named \"absent\"" result)
      ("\"text\"" "the error lists what the call carries"))
    (is (search "no strings object"
                (nle::background-capable-eval "($ \"any\")" 5000)))))

(deftest eval-tool-decodes-the-strings-object (with-exec-registry (registry))
  ;; The dispatch seam: shasht decodes the nested object into a hash table
  ;; and the tool lambda must hand exactly that through, and advertise the
  ;; property so a provider can send it at all.
  (let ((entry (nle::find-tool "eval")))
    (is (hash-table-p (gethash "strings"
                               (gethash "properties"
                                        (getf (second entry) :parameters)))))
    (is (equal "3" (funcall (third entry)
                            (nlk::make-json-object
                             "form" "(length ($ \"text\"))"
                             "strings" (nlk::make-json-object "text" "abc")))))))

(deftest edit-replaces-the-one-occurrence-and-names-the-miss ()
  (with-temp-file (path :type "txt"
                        :contents (format nil "alpha~%beta gamma~%delta~%"))
    (is-carrying (receipt (nle:edit path "beta" "BETA")) "line 2")
    (is (equal (format nil "alpha~%BETA gamma~%delta~%")
               (uiop:read-file-string path)))
    ;; A miss answers the divergence — where the file stops matching OLD
    ;; and how each side continues — never a bare not-found.
    (is-carrying (report (refusal-text error (nle:edit path "BETA gamme" "x")))
      "diverges" "OLD continues")
    ;; A crowd answers the count: widen OLD until it names one place.
    (is-carrying (report (refusal-text error (nle:edit path "a" "x"))) "occurs 5 times")))

(deftest edit-matches-and-keeps-a-crlf-files-line-endings ()
  ;; git's autocrlf leaves a Windows checkout CRLF, and the model writes OLD
  ;; and NEW with bare newlines: a carriage return is invisible in what it
  ;; reads. Its multi-line OLD still names the place, and what NEW adds ends
  ;; its lines as the file does.
  (flet ((crlf (&rest lines)
           (format nil "~{~a~c~%~}" (loop for line in lines append (list line #\Return)))))
    (with-temp-file (path :type "py"
                          :contents (crlf "def greet(name):" "    print('hi', name)" "    return name"))
      (is-carrying (receipt (nle:edit path
                                      (format nil "    print('hi', name)~%    return name")
                                      (format nil "    print('hello', name)~%    return name.upper()")))
        "line 2" "-2 +2 lines" "CRLF line endings kept")
      (is (equal (crlf "def greet(name):" "    print('hello', name)" "    return name.upper()")
                 (uiop:read-file-string path)))
      ;; a one-line OLD whose NEW adds a line adds a CRLF line
      (nle:edit path "def greet(name):" (format nil "# greets~%def greet(name):"))
      (is (equal (crlf "# greets" "def greet(name):" "    print('hello', name)" "    return name.upper()")
                 (uiop:read-file-string path))))
    ;; A file of mixed endings is matched as it stands, and a miss on a
    ;; carriage return names it, since both sides print alike.
    (with-temp-file (path :type "txt"
                          :contents (format nil "one~c~%two~%three~%" #\Return))
      (is-carrying (report (refusal-text error (nle:edit path (format nil "one~%two") "x")))
        "diverges" "carriage return (CRLF)")
      (is-carrying (receipt (nle:edit path (format nil "two~%three") (format nil "2~%3")))
        "line 2" (:absent "CRLF"))
      (is (equal (format nil "one~c~%2~%3~%" #\Return) (uiop:read-file-string path))))))

(deftest write-file-writes-whole-files-with-parents (with-temp-trees ((root "write-file")))
  (let* ((path (namestring (merge-pathnames "deep/file.txt" root)))
         (receipt (nle:write-file path (format nil "one~%two~%"))))
    (is (search "2 lines" receipt) receipt)
    (is (equal (format nil "one~%two~%") (uiop:read-file-string path)))))

#-win32
(deftest edit-and-write-file-keep-the-files-own-mode (with-temp-trees ((root "file-mode")))
  ;; The rename that replaces a file carries its mode across: an edit never
  ;; drops a script's executable bit (it dropped pack-macos.sh's, again and
  ;; again, each time a commit carrying it as a mode change) nor widens an
  ;; operator's 0600. A new file takes the ordinary mode, never an executable one.
  (let ((script (namestring (merge-pathnames "run.sh" root)))
        (secret (namestring (merge-pathnames "key.env" root)))
        (fresh (namestring (merge-pathnames "new.txt" root))))
    (flet ((mode (path) (logand #o7777 (sb-posix:stat-mode (sb-posix:stat path)))))
      (nle:write-file script (format nil "echo one~%"))
      (sb-posix:chmod script #o755)
      (nle:edit script "one" "two")
      (is (= #o755 (mode script)) (format nil "edit left run.sh ~o" (mode script)))
      (nle:write-file script (format nil "echo three~%"))
      (is (= #o755 (mode script)) (format nil "write-file left run.sh ~o" (mode script)))
      (is (equal (format nil "echo three~%") (uiop:read-file-string script)))
      (nle:write-file secret (format nil "K=1~%"))
      (sb-posix:chmod secret #o600)
      (nle:edit secret "K=1" "K=2")
      (is (= #o600 (mode secret)) (format nil "edit left key.env ~o" (mode secret)))
      (nle:write-file fresh "x")
      (is (zerop (logand #o111 (mode fresh))) (format nil "a new file came out ~o" (mode fresh))))))

(deftest write-file-names-a-missing-final-newline (with-temp-trees ((root "write-file-eol")))
  ;; The receipt counts lines the way an editor does, so `one~%two` and
  ;; `one~%two~%` both read "2 lines" while wc -l counts 1 and 2: the
  ;; receipt says which one it wrote, so a read-back never looks like a lost
  ;; character.
  (flet ((receipt (name text)
           (nle:write-file (namestring (merge-pathnames name root)) text)))
    (let ((open (receipt "open.txt" (format nil "one~%two")))
          (solo (receipt "solo.txt" "one"))
          (closed (receipt "closed.txt" (format nil "one~%two~%")))
          (empty (receipt "empty.txt" "")))
      (is (search "2 lines, 7 characters (no trailing newline)" open) open)
      (is (search "1 line, 3 characters (no trailing newline)" solo) solo)
      (is (not (search "trailing newline" closed)) closed)
      (is (not (search "trailing newline" empty)) "an empty file has no last line to leave open")
      (is (equal (format nil "one~%two") (uiop:read-file-string (merge-pathnames "open.txt" root))) "the bytes stay as given"))))

;;; --- look: an image file, shown at the next round ------------------------
;;; The verb stages the file on the live turn under its own call id; the
;;; engine's placement is context-test's; here: the receipt, the staging,
;;; the refusals, and the whole loop — the image reaching the provider
;;; behind the round that looked and leaving with the turn.

(defparameter *one-pixel-png*
  (octets 137 80 78 71 13 10 26 10 0 0 0 13 73 72 68 82 0 0 0 1 0 0 0 1 8 6
          0 0 0 31 21 196 137 0 0 0 13 73 68 65 84 120 156 99 248 207 192 240
          31 0 5 0 1 255 137 153 61 29 0 0 0 0 73 69 78 68 174 66 96 130)
  "A 1x1 red PNG, 70 bytes.")

(defmacro with-look-image ((path tag &key turn-id call (octets '*one-pixel-png*)) &body body)
  "Run BODY with PATH a file of OCTETS, a one-pixel PNG unless given, named
after TAG and deleted on unwind with the images staged under TURN-ID, when
given; CALL, when given, is the executing tool call of a current durable
turn carrying that id."
  `(let ((,path (uiop:native-namestring (temp-path ,tag "png")))
         ,@(when call `((nle::*executing-tool-call-id* ,call)
                        (nle::*current-durable-turn* (detached-turn "look-session" ,turn-id)))))
     (nlk:with-cleanup (,@(when turn-id `((nle::forget-turn-images ,turn-id)))
                        (ignore-errors (delete-file ,path)))
       (alexandria:write-byte-vector-into-file ,octets ,path)
       ,@body)))

(defun image-message-p (message)
  "Whether MESSAGE carries an image part."
  (some (lambda (part) (equal "image_url" (nle::content-part-type part)))
        (nle::message-content-parts (gethash "content" message))))

(deftest file-verbs-take-a-bracket-or-a-star-as-a-character (with-temp-trees ((root "verb-wild")))
  ;; A Next.js route folder, app/(docs)/[slug]/page.tsx, read as a Lisp
  ;; namestring is a wildcard pattern with no native name: EDIT, WRITE-FILE
  ;; and LOOK refused it. They read a path as the shell does, and their
  ;; receipts name the file the same way.
  (flet ((under (name) (concatenate 'string (uiop:native-namestring root) name))
         (native (path) (uiop:native-namestring (uiop:parse-native-namestring path)))
         (text (path) (uiop:read-file-string (uiop:parse-native-namestring path))))
    (let ((page (under "app/(docs)/[slug]/page.tsx"))
          (shot (under "[...all]/shot.png")))
      (let ((receipt (nle:write-file page (format nil "old~%"))))
        (is (search (native page) receipt) receipt))
      (is-carrying (receipt (nle:edit page "old" "new")) "line 1"
        (is (search (native page) receipt) receipt))
      (is (equal (format nil "new~%") (text page)))
      (nle:write-file shot "")
      (alexandria:write-byte-vector-into-file *one-pixel-png* (uiop:parse-native-namestring shot)
                                              :if-exists :supersede)
      (is (equal (native shot) (uiop:native-namestring (nth-value 1 (nle::image-file-octets shot))))))
    ;; Windows takes no `*' or `?' in a name.
    #-win32
    (let ((star (under "a*b?.txt")))
      (let ((receipt (nle:write-file star "x")))
        (is (search star receipt) receipt))
      (is (equal "x" (text star))))
    ;; `~/' is still the home, and what follows it is read as a name too.
    (is (equal (uiop:native-namestring (merge-pathnames (uiop:parse-native-namestring "notes/[x].md")
                                                        (user-homedir-pathname)))
               (uiop:native-namestring (nle::eval-snippet-path "~/notes/[x].md"))))))

(deftest look-attaches-the-image-to-the-turn-under-its-call ()
  (with-look-image (path "look" :turn-id "look-turn" :call "call-look")
    (nle::forget-turn-images "look-turn")
    (let* ((nle::*tool-result-metadata* nil)
           (receipt (nle:look path))
           (groups (nle::turn-images "look-turn"))
           (fact (nlk:json-value nle::*tool-result-metadata* :object "image")))
      ;; The transcript's half of the verb: a durable fact naming the file,
      ;; never its bytes, and the PNG a terminal can be shown (tui/ui.lisp).
      (is-each ((lambda (key) (nlk:json-value fact :text key)))
        ("payload_kind" "file" "the fact names a file, not a payload")
        ("source" "look" "and the verb that made it")
        ("media_type" "image/png" "what the bytes are")
        ("path" path "the file the model looked at")
        ("png_path" path "a PNG is its own preview — no transcode, no copy"))
      (is-shape fact ((:integer "width") eql 1) ((:integer "height") eql 1)
        ((:integer "bytes") eql 70))
      (is (search "image/png 1x1" receipt) receipt)
      (is-table (in) (search in receipt) ("70 bytes" "the receipt names the size")
        (path "and the file") ("next round" "and says when the image arrives"))
      (is (equal `(("call-look"
                    ("image/png" . ,(cl-base64:usb8-array-to-base64-string *one-pixel-png*))))
                 groups))
      (nle:look path)
      (is (= 2 (length (cdr (first (nle::turn-images "look-turn")))))))))

(deftest look-refuses-what-is-not-an-image-and-a-missing-turn ()
  (with-temp-file (path :type "png" :contents "not a png at all")
    (is-carrying (report (refusal-text error (nle:look path)))
      ("not an image" report)
      ("PNG, JPEG, GIF or WebP" "the refusal names what would do")))
  (let ((report (refusal-text error (nle:look (namestring (temp-path "look-absent" "png"))))))
    (is (search "cannot read" report) report))
  (with-look-image (path "look-noturn")
    (let* ((nle::*current-durable-turn* nil)
           (report (refusal-text error (nle:look path))))
      (is (search "no turn is running" report) report))))

(deftest look-refuses-a-model-that-reads-text-only ()
  ;; The codex view_image gate: models.dev's modalities.input decides before
  ;; any bytes are staged; a model the catalog has no row for stays unknown
  ;; and looks, the provider's own answer deciding.
  (with-temp-file (nle::*models-catalog-path*
                   :contents "{\"zai\":{\"models\":{\"glm-5.3\":{\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]}}}},\"anthropic\":{\"models\":{\"claude-opus-5\":{\"modalities\":{\"input\":[\"text\",\"image\"],\"output\":[\"text\"]}}}}}")
    (with-look-image (path "look-modality" :turn-id "look-modality-turn" :call "call-look")
      (is (null (nle::model-reads-images-p "glm-5.3" "zai")))
      (is (eq t (nle::model-reads-images-p "claude-opus-5" "anthropic")))
      (is (eq :unknown (nle::model-reads-images-p "some-local-model" "lan")))
      (let ((nle::*model* "glm-5.3") (nle::*provider* "zai"))
        (is-carrying (report (refusal-text error (nle:look path))) "reads text only" "select-model"
          (is (null (nle::turn-images "look-modality-turn")))))
      (let ((nle::*model* "claude-opus-5") (nle::*provider* "anthropic"))
        (is (search "image/png" (nle:look path))))
      (let ((nle::*model* "some-local-model") (nle::*provider* "lan"))
        (is (search "image/png" (nle:look path)))))))

(deftest look-refuses-once-this-turn-had-an-image-refused ()
  ;; When the provider refuses a second request that carries the turn's
  ;; images, they are withheld and the staging marked. A second look in the
  ;; same turn is refused with the reason instead of sent into the same
  ;; refusal — the turn is the horizon of that evidence, as it is of the
  ;; images themselves.
  (with-look-image (path "look-withheld" :turn-id "look-withheld-turn" :call "call-second")
    (nle::forget-turn-images "look-withheld-turn")
    (nle::attach-turn-images "look-withheld-turn" '(("image/png" . "QUJD"))
                             :anchor "call-first")
    (is (= 1 (nle::withhold-turn-images
              "look-withheld-turn"
              (lambda (n) (format nil "~d withheld" n)))))
    (is (nle::turn-images-withheld-p "look-withheld-turn"))
    (is (zerop (nle::withhold-turn-images
                "look-withheld-turn"
                (lambda (n) (format nil "~d again" n)))))
    (let* ((nle::*provider* "relay")
           (nle::*model* "alias")
           (report (refusal-text error (nle:look path))))
      (is (search "relay alias did not accept" report) report)
      (is (search path report) "the refusal names the file it will not send")
      (is (search "select-model" report) "and the way out")
      (is (equal '(("call-first" (:withheld . "1 withheld")))
                 (nle::turn-images "look-withheld-turn"))))))

;;; --- look at a video ----------------------------------------------------------
;;; A film is staged as a picture is, under its call, but as its own bytes:
;;; nothing here re-encodes one, and the transcript keeps a video fact with
;;; no preview. The catalog that leaves this test's model unknown keeps the
;;; gate out of the way; the gate has its own test.

(defparameter *video-catalog*
  "{\"zai\":{\"models\":{\"glm-5.3v\":{\"modalities\":{\"input\":[\"text\",\"image\"],\"output\":[\"text\"]}}}},\"google\":{\"models\":{\"gemini-3-pro\":{\"modalities\":{\"input\":[\"text\",\"image\",\"video\",\"audio\"],\"output\":[\"text\"]}}}}}"
  "A models.dev catalog of two rows: a model that reads pictures and no video,
and one that reads both.")

(deftest look-attaches-a-video-to-the-turn-as-it-is ()
  ;; The file is named .png (WITH-LOOK-IMAGE's): the bytes say it is an MP4.
  (with-temp-file (nle::*models-catalog-path* :contents *video-catalog*)
    (with-look-image (path "look-video" :turn-id "look-video-turn" :call "call-look"
                                        :octets (iso-media-octets "isom"))
      (nle::forget-turn-images "look-video-turn")
      (let* ((nle::*model* "some-local-model")
             (nle::*provider* "lan")
             (nle::*tool-result-metadata* nil)
             (receipt (nle:look path))
             (fact (nlk:json-value nle::*tool-result-metadata* :object "video")))
        (is-shape fact ("payload_kind" "file" "the fact names a file, not a payload")
          ("source" "look") ("media_type" "video/mp4" "what the bytes are")
          ("path" path "the file the model looked at") ("bytes" 32))
        ;; No picture card: a terminal draws no film.
        (is (null (nlk:json-value nle::*tool-result-metadata* :object "image")))
        (is-carrying receipt "[video: " "video/mp4" "32 bytes" "next round" "sound not read")
        ;; Staged under its call, its bytes as they are.
        (is (equal `(("call-look" ("video/mp4" . ,(cl-base64:usb8-array-to-base64-string
                                                   (iso-media-octets "isom")))))
                   (nle::turn-images "look-video-turn")))))))

(deftest look-refuses-a-video-a-model-does-not-read-or-one-too-big ()
  ;; The image's gate asked about video: models.dev's modalities.input
  ;; decides before any bytes are staged, a model it has no row for is
  ;; tried. A film past *VIDEO-MAX-BYTES* is refused whole, never cut here.
  (with-temp-file (nle::*models-catalog-path* :contents *video-catalog*)
    (with-look-image (path "look-video-gate" :turn-id "look-video-gate-turn" :call "call-look"
                                             :octets (iso-media-octets "isom"))
      (nle::forget-turn-images "look-video-gate-turn")
      (is (null (nle::model-reads-video-p "glm-5.3v" "zai")) "a row that names image and no video")
      (is (eq t (nle::model-reads-images-p "glm-5.3v" "zai")) "though it reads pictures")
      (is (eq t (nle::model-reads-video-p "gemini-3-pro" "google")))
      (is (eq :unknown (nle::model-reads-video-p "some-local-model" "lan")))
      (let ((nle::*model* "glm-5.3v") (nle::*provider* "zai"))
        (is-carrying (report (refusal-text error (nle:look path))) "reads no video" "select-model"
          (is (null (nle::turn-images "look-video-gate-turn")) "nothing staged")))
      (let ((nle::*model* "some-local-model") (nle::*provider* "lan"))
        (let ((nle:*video-max-bytes* 31))
          (is-carrying (report (refusal-text error (nle:look path)))
            "32-byte video" "ceiling one video may take" "ffmpeg"
            (is (null (nle::turn-images "look-video-gate-turn")) "nothing staged")))
        (is (search "video/mp4" (nle:look path)) "unknown is tried"))
      (nle::forget-turn-images "look-video-gate-turn")
      (dolist (wire '("anthropic" "openai-responses"))
        (let ((nle::*model* "some-local-model") (nle::*provider* wire))
          (is-carrying (report (refusal-text error (nle:look path)))
            "carries no video" "ffmpeg"
            (is (null (nle::turn-images "look-video-gate-turn")) "nothing staged"))))
      (let ((nle::*model* "gemini-3-pro") (nle::*provider* "google"))
        (is (search "video/mp4" (nle:look path)) "a row that names video looks")))))

(deftest look-names-video-among-what-it-shows ()
  ;; A file of neither kind is refused naming both lists, so a model holding
  ;; one learns what would do; a .mp4 name buys nothing the bytes do not say.
  (with-temp-file (path :type "mp4" :contents "not a film at all")
    (is-carrying (report (refusal-text error (nle:look path)))
      "not an image or video" "PNG, JPEG, GIF or WebP" "MP4, QuickTime or WebM")))

(deftest look-reaches-the-provider-behind-the-round-that-looked (with-session-store ("look-loop"))
  ;; The whole loop: the model calls (look path) through eval, the
  ;; next round carries the receipt as the tool result and the image as a
  ;; user message behind it, and the next turn carries the receipt alone —
  ;; the image was live turn state.
  (with-look-image (path "look-loop" :turn-id "look-loop")
    (let ((rounds '())
          (session (nle:intern-session "look-loop")))
      (with-provider-stub (context
                           (push (coerce context.messages 'list) rounds)
                           (if (= 1 (length rounds))
                               (tool-call-round "call-look" "eval" "form" (format nil "(look ~s)" path))
                               (wire-message "assistant" :content "a red pixel")))
        (nle:run "what is in the file?" :session session
                 :command-id "look-loop-1")
        (nle:run "and now?" :session session :command-id "look-loop-2"))
      (is (= 3 (length rounds)) "two rounds for the looking turn, one for the next")
      (destructuring-bind (call result image) (last (second (reverse rounds)) 3)
        (is (vectorp (gethash "tool_calls" call)))
        (is (equal "call-look" (gethash "tool_call_id" result)))
        (is (search "[image:" (gethash "content" result)))
        (is (equal "user" (gethash "role" image)))
        (let ((parts (nle::message-content-parts (gethash "content" image))))
          (is (= 1 (length parts)) "carrying the image alone")
          (is (equal (format nil "data:image/png;base64,~a"
                             (cl-base64:usb8-array-to-base64-string
                              *one-pixel-png*))
                     (gethash "url" (gethash "image_url" (first parts)))))))
      (let ((next-turn (first rounds)))
        (is (notany #'image-message-p next-turn))
        (is (find-if (lambda (message)
                       (and (equal "tool" (gethash "role" message))
                            (search "[image:" (gethash "content" message))))
                     next-turn))))))

;;; --- a picture an answer names ---------------------------------------------
;;; The answer's half of the image fact: what ![alt](path) in a completed
;;; message leaves on that message's fact -- a LOOK's fact and the target as
;;; written -- and that a target which is no local image leaves nothing and
;;; fails nothing.

(deftest markdown-image-targets-are-the-images-outside-code ()
  (let ((prose (format nil "See ![a](a.png) and ![](https://x.test/b.png).~%- ![c](file:///tmp/c.png) ![again](a.png)~%![d](</tmp/d e.png>) ![d again](<a.png>)"))
        (code (format nil "`![a](a.png)`~%```md~%![b](b.png)~%```~%[link](c.png) ![spaced](d e.png)")))
    (is (equal '("a.png" "https://x.test/b.png" "file:///tmp/c.png" "/tmp/d e.png") (nle::markdown-image-targets prose)) "each target once, in order, a bracketed one without its brackets")
    (is (null (nle::markdown-image-targets code)) "a code span's, a fence's, a link and a target with a space are no image")))

(defun file-url (path)
  "PATH as a file: URL, its drive led by a slash on Windows: file:///C:/x."
  #+win32 (format nil "file:///~a" (substitute #\/ #\\ path))
  #-win32 (format nil "file://~a" path))

(deftest an-answer-s-local-picture-is-an-image-fact (with-temp-workspace (cache))
  (with-look-image (path "answer-image")
    (with-temp-file (prose :type "png" :contents "not a png at all")
      (with-stubbed-fdefinition (nlk:cache-path (relative) (merge-pathnames relative cache))
        (let* ((facts (nle::answer-images
                       (format nil "![dot](~a) ![web](https://example.invalid/x.png) ![gone](~a) ![prose](~a) ![data](data:image/png;base64,AAAA) ![url](~a)"
                               path (namestring (temp-path "answer-absent" "png")) prose (file-url path))))
               (fact (and facts (aref facts 0)))
               (copy (nlk:json-value fact :text "copy_path")))
          (is (= 2 (length facts)) "the file, and the file: URL of it: a remote, a missing, a non-image and a data: target are none")
          (is-shape fact ("payload_kind" "file" "a LOOK's shape") ("source" "answer" "said by an answer")
            ("target" path "the target as the answer wrote it") ("path" path "the file it names here")
            ("media_type" "image/png") ("bytes" 70) ("width" 1) ("height" 1)
            ("png_path" copy "a PNG's copy is its own preview"))
          (is (= 64 (length (gethash "id" fact))) "named by its bytes, for the route")
          (is (uiop:subpathp (uiop:parse-native-namestring copy) cache) "the bytes are kept in the cache")
          (is (equalp *one-pixel-png* (alexandria:read-file-into-byte-vector (uiop:parse-native-namestring copy))) "as the file held them")
          (is-shape (aref facts 1) ("target" (file-url path) "a file: URL keeps its spelling")
            ("path" path "and names the same file") ("id" (gethash "id" fact) "the same bytes"))
          (is (null (nle::answer-images "No picture here, only [a link](x.png).")) "an answer naming none has no facts")
          (let ((nle::*answer-image-limit* 1))
            (is (= 1 (length (nle::answer-images (format nil "![a](~a) ![b](~a)" path (file-url path))))) "one answer carries no more than the limit"))
          #+win32
          (is (= 1 (length (nle::answer-images (format nil "![c](file://~a)" (substitute #\/ #\\ path))))) "file://C:/x, the drive where a host would be, names the file too"))))))

(deftest an-answer-naming-a-picture-keeps-its-fact-and-sends-the-model-nothing (with-temp-store ())
  ;; The whole loop: the round's message fact carries the picture's fact
  ;; beside the wire message, a replay folds it onto the answer's row, and the
  ;; next round's request holds the text alone.
  (with-temp-workspace (folder)
    (alexandria:write-byte-vector-into-file *one-pixel-png* (merge-pathnames "dot.png" folder))
    (nlk:create-session :id "answer-loop" :cwd (namestring folder))
    (let ((rounds '())
          (session (nle:intern-session "answer-loop"))
          (answer "Here it is: ![dot](dot.png), not ![gone](absent.png) nor ![web](https://example.invalid/x.png)."))
      (with-stubbed-fdefinition (nlk:cache-path (relative) (merge-pathnames relative folder))
        (with-provider-stub (context
                             (push (coerce context.messages 'list) rounds)
                             (wire-message "assistant" :content answer))
          (is (equal answer (nle:run "draw it" :session session :command-id "answer-loop-1")) "the turn ends on its answer")
          (nle:run "and again" :session session :command-id "answer-loop-2")))
      (let* ((payload (first (nlk:events :session-id "answer-loop" :kind nlk::+kind-assistant-completed+
                                         :as :payloads)))
             (images (nlk:json-array payload "metadata" "images")))
        (is (= 1 (length images)) "the one local image; the missing file and the remote stay links")
        (is-shape (aref images 0) ("target" "dot.png")
          ("path" (uiop:native-namestring (merge-pathnames "dot.png" folder)) "resolved against the session's folder, as LOOK resolves"))
        (is (null (gethash "metadata" (gethash "message" payload))) "the wire message is as the provider wrote it"))
      (is (search "![alt](path)" (cdr (assoc "folder" (nle::read-harness-sections "answer-loop") :test #'string=))) "every session's standing text says an answer may")
      (let ((said (remove "assistant" (first rounds) :test-not #'equal :key (lambda (message) (gethash "role" message))))
            (pictured (lambda (message)
                        (or (gethash "metadata" message) (image-message-p message)))))
        (is (equal (list answer) (mapcar (lambda (message) (gethash "content" message)) said)) "the next turn's request carries the answer's text")
        (is (notany pictured (first rounds)) "and no picture: an answer's is the operator's alone"))
      (let* ((row (find-if (lambda (row) (and (eq :text (nle::transcript-row-kind row))
                                              (equal "assistant" (nle::transcript-row-role row))))
                           (nle::session-transcript "answer-loop")))
             (images (nlk:json-array (nle::transcript-row-metadata row) "images")))
        (is (equal '("dot.png") (map 'list (lambda (image) (gethash "target" image)) images)) "a replay folds the fact onto the answer's row")))))

;;; --- a picture sent with a prompt --------------------------------------------
;;; The prompt's half: the attachment reaches the model with the turn and
;;; leaves with it, and the operator's own message keeps an image fact for it,
;;; its bytes kept the way an answer's are, on the live stream and in every
;;; replay a reloaded page is sent.

(deftest a-prompt-s-pictures-are-image-facts-with-their-bytes-kept (with-temp-workspace (cache))
  (with-stubbed-fdefinition (nlk:cache-path (relative) (merge-pathnames relative cache))
    (let* ((facts (nle::prompt-images
                   (list (cons "image/png" (cl-base64:usb8-array-to-base64-string *one-pixel-png*))
                         (cons "image/png" "aGk=")
                         (cons "image/png" "not base64 at all"))))
           (fact (and facts (aref facts 0)))
           (copy (nlk:json-value fact :text "copy_path")))
      (is (= 1 (length facts)) "the picture: bytes that open no image are none")
      (is-shape fact ("payload_kind" "file") ("source" "prompt" "sent with a prompt")
        ("media_type" "image/png" "read off the bytes") ("bytes" 70) ("width" 1) ("height" 1)
        ("png_path" copy "a PNG's copy is its own preview"))
      (is (null (gethash "path" fact)) "it came as bytes: no file to name")
      (is (= 64 (length (gethash "id" fact))) "named by its bytes, for the route")
      (is (equalp *one-pixel-png* (alexandria:read-file-into-byte-vector copy)) "the bytes kept in the cache")
      (is (null (nle::prompt-images (list (cons "image/png" "aGk=")))) "a prompt with no picture has no facts"))))

(deftest a-picture-sent-with-a-prompt-stays-in-the-rows-a-reload-receives ()
  ;; The wire's whole seam: a start_turn's image item, the input fact's
  ;; picture, the row a page reloading is sent, the bytes the route serves by
  ;; that row's id, and the Markdown copy; a follow-up keeps its picture
  ;; through the queue to the turn its promotion starts.
  (with-temp-workspace (cache)
    (with-stubbed-fdefinition (nlk:cache-path (relative) (merge-pathnames relative cache))
      (with-gateway-session (port "prompt-picture")
        (let ((png (cl-base64:usb8-array-to-base64-string *one-pixel-png*)))
          (with-provider-stub (nil (wire-message "assistant" :content "a red dot"))
            (frames-while (ws port :subscribe '("prompt-picture"))
              (nle::send-start-turn ws "prompt-picture" "what is this?"
                                    :command-id "prompt-picture-1" :images `(("image/png" . ,png))))
            (is-eventually (not (nlk:active-turn-p "prompt-picture")) "the turn ran"))
          (multiple-value-bind (rows order)
              (rows-client (frames-while (ws port) (send-command ws (rows-subscribe "prompt-picture"))))
            (let* ((ask (find-if (lambda (row) (equal "user" (gethash "role" row)))
                                 (mapcar (lambda (id) (gethash id rows)) order)))
                   (images (nlk:json-array ask "metadata" "images"))
                   (id (and (plusp (length images)) (gethash "id" (aref images 0)))))
              (is (equal "what is this?" (gethash "text" ask)) "the operator's row")
              (is (= 1 (length images)) "carries the picture sent with it")
              (is-shape (aref images 0) ("source" "prompt") ("media_type" "image/png") ("width" 1) ("height" 1))
              (multiple-value-bind (body status)
                  (nlk:http :get (format nil "http://127.0.0.1:~d/api/gateway/sessions/prompt-picture/images/~a" port id)
                            :headers '(("authorization" . "Bearer test-token")) :binary t)
                (is (and (= 200 status) (equalp *one-pixel-png* (coerce body '(vector (unsigned-byte 8))))) "the route serves its bytes by the row's id"))))
          (is (search "_Sent with 1 picture_" (nle::session-markdown "prompt-picture")) "the Markdown copy says so")
          (let ((busy (nlk::active-input-admission-turn
                       (nlk:admit-active-turn-input "prompt-picture" "pp-busy" "busy"))))
            (nlk:admit-active-turn-input "prompt-picture" "pp-follow" "and this one?"
                                         :images `(("image/png" . ,png))
                                         :metadata (nlk:json-object "images" (nle::prompt-images `(("image/png" . ,png)))))
            (nlk:complete-turn busy nil)
            (let* ((next (nlk::dequeue-next-turn "prompt-picture"))
                   (started (nlk:events :turn-id (nlk:durable-turn-turn-id (first next))
                                        :kind nlk::+kind-input-committed+ :as :payload)))
              (is (= 1 (length (nlk:json-array started "metadata" "images"))) "a follow-up's picture rides the turn it promotes to")
              (nlk:complete-turn (first next) nil))))))))

;;; --- child liveness and the exit wake ------------------------------------

(deftest sh-children-lead-their-own-sessions ()
  ;; setsid gives every sh child a session of its own, so there is no
  ;; controlling terminal to be stopped over: /dev/tty simply fails.
  ;; Without setsid, a sh child would inherit the serving TUI's controlling
  ;; terminal; a background write would stop the tree with SIGTTOU, and the
  ;; timeout cannot kill it.
  #+win32 (is nil "cannot exist on Windows: no POSIX sessions or setsid there, and no SIGTTOU to stop a child over a terminal (*SESSION-WRAPPER* is NIL)")
  #-win32
  (let ((answer (nle:sh "echo $$ $(ps -o sid= -p $$)")))
    (destructuring-bind (pid sid) (nlk:split-words answer)
      (is (equal pid sid)
          (format nil "the child is its own session leader: ~a" answer)))))

(deftest stopped-child-tree-collapses-with-a-verdict (with-exec-registry (registry))
  ;; A job-control-stopped process can never finish here: nothing holds
  ;; job control to resume it, and SIGTERM pends undelivered on a stopped
  ;; process. The liveness scan names the verdict on the output stream and
  ;; SIGKILLs the tree, so the evaluation exits instead of parking its
  ;; readers forever.
  #+win32 (progn registry (is nil "cannot exist on Windows: no job-control stop there (no SIGSTOP), and the stall scan reads /proc's state T, which only Linux has"))
  #-win32
  (let ((id (spawn-test-eval
             registry :form "(sh \"kill -STOP $$\")"
             :value (lambda ()
                      (format nil "~s" (nth-value 1 (nle:sh "kill -STOP $$; echo resumed")))))))
    (await (:rest 0.02) (nle::exec-process-child-pid (nle::find-background-eval registry id)))
    (is (await (:tries (* 4 nle::+exec-stall-ticks+) :rest 0.02)
          (nle::scan-exec-child-stalls registry)))
    (nle::exec-park-until registry id 5000)
    (let ((snapshot (nle::eval-status id)))
      (is (eq :exited (getf snapshot :status)) "the evaluation exited")
      (is (search "stopped by job control" (getf snapshot :output))))))

(deftest an-exit-wake-is-claimed-once-and-reads-nothing (with-exec-registry (registry))
  ;; The wake fires at most once per evaluation: the claim decides between
  ;; the watcher edge and the turn-end edge, and an observed or already
  ;; claimed exit never wakes again. The claim reads nothing -- the wake
  ;; turn's (eval-status ID) call is the read, so the output waits for it.
  (let ((id (spawn-test-eval registry :form "(wake-fixture)" :prints "out-line" :value "42"
                                      :session-id "wake-sid" :turn-id "wake-turn"
                                      :tool-call-id "call-w")))
    (nle::mark-exec-backgrounded registry id)
    (nle::exec-park-until registry id 5000)
    (let ((pending (nle::unobserved-exited-evals registry "wake-sid")))
      (is (equal (list (list :id id :turn-id "wake-turn")) pending)))
    (is (null (nle::unobserved-exited-evals registry "other-sid")))
    (is (nle::claim-exit-wake registry id) "the first claim wins")
    (is (null (nle::claim-exit-wake registry id)) "and there is no second")
    (is (null (nle::unobserved-exited-evals registry "wake-sid")))
    ;; A turn admitted since the idle check keeps the wake turn from
    ;; starting: the claim is given back, and that turn's end claims it.
    (nle::release-exit-wakes registry (list id))
    (is (nle::claim-exit-wake registry id) "a released wake is claimed again")
    (let ((status (nle::eval-status id)))
      (is (equal "out-line" (getf status :output)) "the output waits for the wake turn's read")
      (is (equal "42" (getf status :value))))))

(defun wake-turns (session-id)
  "SESSION-ID's turns no one typed: an exit wake's."
  (remove-if-not (lambda (event) (equal "" (nlk:turn-started-input event)))
                 (session-events session-id :type 'nlk:turn-started)))

(defun wake-reads (session-id turn-id)
  "The tool results TURN-ID of SESSION-ID recorded: an exit wake's reads first."
  (loop for event in (session-events session-id :type 'nlk:tool-result-event)
        when (equal turn-id (nlk:event-turn-id event))
          collect (nlk:tool-result-event-result event)))

(deftest bg-exit-wakes-the-completed-turns-session (let ((asked '())))
  ;; The watcher edge end to end: the model ends its turn with the
  ;; evaluation still running; the exit's final update finds the spawning
  ;; turn completed and wakes the session -- a turn no one typed, with no
  ;; user message, opening on an (eval-status ID) call whose result carries
  ;; the exit: the output reaches the model as a tool result, never as a
  ;; prompt the operator did not write.

  (with-provider-stub (context (push (nle::compiled-turn-context-messages context) asked)
                               (wire-message "assistant" :content "noted"))
    (with-backgrounded-eval (sid "bg-wake" "bg-wake-command"
                             ("call-wake" "(progn (sleep 0.4) 7)"))
      (is-present (wake (await () (first (wake-turns sid))))
        "the exit woke the session with a durable turn"
        (is (notany (lambda (event) (equal (nlk:event-turn-id wake) (nlk:event-turn-id event)))
                    (session-events sid :kind nlk::+kind-input-committed+)) "and no user message")
        (is-present (read (await () (first (wake-reads sid (nlk:event-turn-id wake)))))
          "the wake opened on the read"
          (is-carrying (text read) ":EXITED" ":VALUE \"7\"")))
      ;; What the provider is asked: the run turn's one prompt, then the
      ;; read as an assistant call and its tool result -- no second user.
      (let ((messages (await () (first asked))))
        (let ((users (count "user" messages :key (lambda (m) (gethash "role" m)) :test #'equal)))
          (is (= 1 users) "the only user message is the one the operator typed"))
        (is (equal "tool" (gethash "role" (elt messages (1- (length messages))))) "the provider reads the wake as a tool result")))))

(deftest bg-exits-on-a-busy-session-wake-one-turn-once-it-idles ()
  ;; A busy session leaves its exits unclaimed, and the idle session wakes
  ;; once.
  (with-backgrounded-eval (sid "bg-merge" "bg-merge-command" ("call-m1" "(progn (sleep 0.2) 11)")
                           ("call-m2" "(progn (sleep 0.3) 22)"))
    (with-durable-turn (busy sid :command-id "bg-merge-busy" :input "keep busy" :complete t)
      (is-eventually (and (snippet-exit-fact sid "call-m1") (snippet-exit-fact sid "call-m2"))
                     "the watcher saw both exits while the turn ran")
      ;; One more watcher tick past the exit facts: the wake edge runs after them.
      (sleep 0.4)
      (is (zerop (length (nlk::queue-prompts sid)))))
    (with-provider-stub (nil (wire-message "assistant" :content "noted"))
      (nle::wake-idle-session sid)
      (let ((wakes (wake-turns sid)))
        (is (= 1 (length wakes)) "one wake turn")
        (is-present (wake (first wakes)) "the idle session woke"
          (let ((both (await () (= 2 (length (wake-reads sid (nlk:event-turn-id wake)))))))
            (is both "one read per exit, in the one turn"))
          (is-carrying (text (format nil "~{~a~^ ~}" (wake-reads sid (nlk:event-turn-id wake))))
            ":VALUE \"11\"" ":VALUE \"22\""))))))

(deftest edit-names-the-paren-verdict-on-a-lisp-file ()
  ;; The receipt says.
  (with-temp-file (path :type "lisp"
                        :contents (format nil "(defun a (x)~%  (list x))~%~%(defun b (y)~%  y)~%"))
    (is (search "parens balance" (nle:edit path "  y)" "  y) ")) "a balanced edit says so")
    (is-carrying (receipt (nle:edit path "(list x))" "(list x)"))
      ("the form opened at line 1 ((defun a (x)) never closes: 1 paren short" receipt))
    (is (search "parens balance" (nle:edit path "(list x)" "(list x))")))
    (is-carrying (receipt (nle:edit path "  y) " "  y))")) "a \")\" at line 5 closes nothing")
    (is-carrying (receipt (nle:edit path "  y))" "  \"y)")) "string opened at char")
    (is (search "parens balance" (nle:write-file path (format nil "(defun c () 1)~%")))))
  (with-temp-file (path :type "txt" :contents "(unbalanced")
    (is (null (search "paren" (nle:edit path "unbalanced" "still"))))))

(deftest edit-makes-the-change-live-in-this-image (with-source-tree (root))
  ;; A write to a file of this image's own tree has its changed definitions
  ;; evaluated back into it, and the receipt names what runs here.
  (let ((path (merge-pathnames "verb.lisp" root)))
    (write-temp-file path (evolved-source "(defun exec-probe-verb () :first)"))
    (nlk:load-source path)
    (is (eq :first (evolved-fn "EXEC-PROBE-VERB")) "the file starts live")
    (let ((receipt (nle:edit path ":first" ":second")))
      (is-carrying receipt "parens balance" "live here: exec-probe-verb"))
    (is (eq :second (evolved-fn "EXEC-PROBE-VERB")))
    (let ((receipt (nle:write-file path (evolved-source "(defun exec-probe-verb () :third)"))))
      (is (search "live here: exec-probe-verb" receipt) receipt))
    (is (eq :third (evolved-fn "EXEC-PROBE-VERB")) "write-file lands the same way")
    ;; A tree that does not close is not loaded a piece at a time.
    (is-carrying (receipt (nle:edit path ":third)" ":fourth"))
      ("never closes" receipt)
      (:absent "live:" "a broken file makes nothing live"))
    (is (eq :third (evolved-fn "EXEC-PROBE-VERB")))))

(deftest edit-receipt-counts-the-shells-told (with-source-tree (root))
  ;; A live image should already have the change; the receipt says where the
  ;; change went beyond this process: the seam the serving gateway advises
  ;; answers how many shells were sent the file and the definitions, and the
  ;; clause carries it.
  (with-told-shells (seen 2)
    (let ((path (merge-pathnames "told.lisp" root)))
      (write-temp-file path (evolved-source "(defun exec-told-verb () :first)"))
      (let ((receipt (nle:edit path ":first" ":second")))
        (is (search "live here: exec-told-verb; sent to 2 shells" receipt) receipt))
      (is (equal '(("told.lisp" ("DEFUN" . "exec-told-verb"))) seen)))))

;;; --- the settle contract ----------------------------------------------------

(defmacro with-local-snippet-tables (&body body &aux (history (gensym "HISTORY")))
  "Run BODY with the \"local\" session's history saved on entry and put back
on unwind, so a settle test leaves the image as it found it."
  `(let ((,history (gethash "local" nle::*snippet-histories*)))
     (nlk:with-cleanup ((setf (gethash "local" nle::*snippet-histories*) ,history)) ,@body)))

(deftest snippets-settle-star-in-the-order-they-are-settled (with-exec-registry (registry))
  ;; Two snippets' bodies run, then their settle thunks are called in order:
  ;; nothing reaches the session's tables until a settle, and after
  ;; both * is the second snippet's value, / its values, ** the first's.
  (with-local-snippet-tables
    (nlk:bind ((before (gethash "local" nle::*snippet-histories*))
               ((text-a settle-a) (nle::background-capable-eval "(sh \"printf first\")" 5000))
               ((text-b settle-b) (nle::background-capable-eval "(sh \"printf second\")" 5000)))
      (is (search "first" text-a) text-a)
      (is (search "second" text-b) text-b)
      (is (functionp settle-a) "the first snippet answers a settle thunk")
      (is (functionp settle-b) "the second snippet answers a settle thunk")
      (is (eq before (gethash "local" nle::*snippet-histories*)))
      (funcall settle-a)
      (funcall settle-b)
      (let ((history (nle::snippet-history "local")))
        (is (equal "second" (first (first history))) "* is the second snippet's value")
        (is (equal "first" (first (second history))) "** is the first snippet's value"))
      (is (search "\"second\"" (nle::background-capable-eval "*" 5000))))))

(deftest settle-thunk-rides-the-eval-tool-and-the-inline-lane (with-exec-registry (registry))
  ;; The tool function hands the settle thunk through as its second value,
  ;; and the inline lane — an operator that never backgrounds — files its
  ;; snippet the same way.
  (with-local-snippet-tables
    (multiple-value-bind (text settle)
        (funcall (third (nle::find-tool "eval"))
                 (nlk::make-json-object "form" "(+ 1 2)"))
      (is (search "3" text) text)
      (is (functionp settle) "the tool answers the settle thunk"))
    (nlk:bind ((before (nle::snippet-history "local"))
               ((text settle) (nle::background-capable-eval "(list-evals)" 5000)))
      (is (stringp text))
      (is (functionp settle) "an inline operator's snippet settles too")
      (is (eq before (nle::snippet-history "local")) "nothing filed before the settle")
      (funcall settle)
      (is-let* ((history (nle::snippet-history "local")))
        ((eq before history) not "the settle files the snippet") ((length (first history)) = 1)))))

(deftest a-snippet-past-its-window-settles-at-its-wake (with-exec-registry (registry))
  ;; A snippet still running at the yield window answers the running envelope
  ;; and no settle thunk; its values enter the session's history when its
  ;; wake is claimed, since the wake turn is where the model reads them.
  (with-local-snippet-tables
    (multiple-value-bind (text settle)
        (nle::background-capable-eval "(progn (sleep 0.4) :slow)" 50)
      (is (null settle) "a running snippet has nothing to settle yet")
      (let ((id (gethash "eval_id" (nlk:decode-json text))))
        (is (integerp id) text)
        ;; Wait for the exit without observing it: a snapshot read marks
        ;; the exit observed, and the wake claims only an unobserved one.
        (nle::exec-await-all-exits registry :timeout-seconds 5)
        (is (not (equal '(:slow) (first (nle::snippet-history "local")))))
        (is (nle::claim-exit-wake registry id) "the wake is claimed")
        (is (equal '(:slow) (first (nle::snippet-history "local"))))))))
;;; --- the preparing row's literal preview ------------------------------------
;;; The band row streams the call's arguments; an eval snippet's ($ "name")
;;; grows into its strings entry as that entry streams.

(deftest the-preparing-rows-preview-resolves-eval-snippet-literals ()
  (is-table (preview arguments) (equal preview (nle::shell-command-preview-from-args arguments))
    ("(sh sleep 12)" "{\"form\": \"(sh ($ \\\"cmd\\\"))\", \"strings\": {\"cmd\": \"sleep 12")
    ("(sh sleep 12; echo done)"
     "{\"form\": \"(sh ($ \\\"cmd\\\"))\", \"strings\": {\"cmd\": \"sleep 12; echo done\"}}")
    ("(sh ($ \"cmd\"))" "{\"form\": \"(sh ($ \\\"cmd\\\"))\"}"))
  ;; The band shows a command's lines, so the streamed one keeps its newlines.
  (let ((preview (nle::shell-command-preview-from-args "{\"form\": \"(progn\\n  (sh \\\"make\\\"))")))
    (is (equal (format nil "(progn~%  (sh \"make\"))") preview) "a newline escape is a newline")))

;;; --- how a background shell ended ---------------------------------------------
;;; A backgrounded snippet whose (sh ...) exited 2 said so only as the `[exit 2]'
;;; line of its value, its evaluation exiting 0: eval-status answered
;;; :EXIT-CODE 0 and the page drew nothing wrong. The shell's status is a
;;; field of its own from SH to the closed card a surface draws.

(deftest a-snippets-last-sh-exit-rides-beside-its-exit-code (with-exec-registry (registry))
  (let* ((form "(sh \"echo one; echo two; exit 2\")")
         (id (spawn-test-eval registry :form form
                                       :value (lambda () (nle:sh "echo one; echo two; exit 2"))
                                       :session-id "shell-exit-sid" :turn-id "shell-exit-turn"
                                       :tool-call-id "call-se")))
    (nle::mark-exec-backgrounded registry id)
    (nle::exec-park-until registry id 5000)
    (let* ((update (find :exited (nle::exec-collect-updates registry) :key #'nle::exec-update-status))
           (payload (and update (nle::background-process-update-payload update)))
           (frame (and payload (nlk:sync-message-payload
                                (nlk:decode-sync-message
                                 (nlk:encode-projection-event "shell-exit-sid" 0
                                                              "session_background_process_updated"
                                                              payload))))))
      (is-present (process (nlk:json-value frame :object "process")) "the exit's frame"
        (is-shape process ("exit_code" eql 0 "the evaluation returned a value")
          ("shell_exit" eql 2 "the shell's own status rides beside it")
          ("tail" (format nil "one~%two~%") "and the last lines it wrote")))
      ;; Folded onto the call's row, the frame is the closed card: how it
      ;; ended and what it wrote, what it ran for its title.
      (let ((state (bg-state (bg-call-fact "call-se" (eval-args form) :tool-name "eval")
                             (bg-backgrounding-result "call-se" id form "eval"))))
        (feed-events state frame)
        (is-present (exec (nle::row-exec-json (tool-call-row state "call-se"))) "the closed card"
          (is-shape exec ("end" "exited") ("shell_exit" eql 2) ("exec_id" eql id) ("call_id" "call-se")
            ("command" "echo one; echo two; exit 2" "titled by the command, not the form")
            ("tail" (format nil "one~%two"))))))
    ;; One read: the look that observes an exit reaps it.
    (let ((status (nle::eval-status id)))
      (is-shape status (:exit-code eql 0) (:shell-exit eql 2 "eval-status says it too")))))

(deftest bg-shell-exit-is-durable-and-names-the-wake ()
  ;; The same exit on the durable path: the watcher's exit fact carries the
  ;; status and the lines, the wake turn's start fact names the exit that
  ;; woke it, and a replay folds both -- the closed card, and the line the
  ;; wake opens on -- with no frame of the live stream.
  (with-provider-stub (nil (wire-message "assistant" :content "noted"))
    (with-backgrounded-eval (sid "bg-shell-exit" "bg-shell-exit-command"
                             ("call-sx" "(sh \"sleep 0.4; echo built; exit 2\")"))
      (is-present (fact (await () (snippet-exit-fact sid))) "the watcher appended the exit fact"
        (is-shape (nlk:json-value (nlk::tool-result-event-metadata fact) :object "background_shell")
          ("exit_code" eql 0) ("shell_exit" eql 2) ("tail" (format nil "built~%"))))
      (is-present (wake (await () (first (wake-turns sid)))) "the exit woke the session"
        (is-shape (aref (nlk:turn-started-wake wake) 0) ("exit_code" eql 0) ("shell_exit" eql 2)
          ("eval_id" is "naming the evaluation")))
      (let ((state (replay-state sid)))
        (is-present (exec (nle::row-exec-json (tool-call-row state "call-sx"))) "replay closes the card"
          (is-shape exec ("end" "exited") ("shell_exit" eql 2) ("tail" (format nil "built"))))
        (let ((notice (find :system-notice (nle::transcript-rows state) :key #'nle::transcript-row-kind)))
          (is-present (row notice) "the wake turn opens on its line"
            (is-carrying row.text "woke: eval " " exited 2")
            (is-shape (aref (nlk:json-value row.metadata :array "wake") 0) ("end" "exited"))))))))

(deftest a-failed-backgrounded-forms-report-is-durable-and-reaches-the-card ()
  ;; The report of what a background form failed on lived in its eval value
  ;; alone: the exit fact, the TUI card and the web card said `failed' and
  ;; nothing of why. The exit fact carries it, and a replay's
  ;; card sends it on.
  (with-provider-stub (nil (wire-message "assistant" :content "noted"))
    (with-backgrounded-eval (sid "bg-failed-form" "bg-failed-form-command"
                             ("call-ff" "(progn (sleep 0.4) (error \"fixture refused\"))"))
      (is-present (fact (await () (snippet-exit-fact sid))) "the watcher appended the exit fact"
        (is-shape (nlk:json-value (nlk::tool-result-event-metadata fact) :object "background_shell")
          ("exit_code" eql 1) ("error" "SIMPLE-ERROR: fixture refused")))
      (let ((state (replay-state sid)))
        (is-present (exec (nle::row-exec-json (tool-call-row state "call-ff"))) "replay closes the card"
          (is-shape exec ("end" "failed") ("error" "SIMPLE-ERROR: fixture refused")))))))

;;; --- a failed eval says so -------------------------------------------------

(deftest a-failed-eval-marks-its-call (with-exec-registry (registry))
  ;; An eval whose form signals, inline or in its window, or whose last (sh ...)
  ;; exits non-zero -- grep's 1 as much as any, EXEC-END's rule -- marks its call
  ;; failed. Without this, a failed eval would draw as a success.
  ;; EVAL-VERDICT: whether FORM, run as a tool body runs under the dispatch seam, recorded
  ;; its call failed (NLE:FAILURE), the flag the result fact carries.
  (flet ((eval-verdict (form)
           (let ((nle::*executing-tool-call-id* "call-verdict")
                 (nle::*tool-call-failed* nil))
             (nle::background-capable-eval form 5000)
             nle::*tool-call-failed*)))
    (is (eval-verdict "(car (list* 5))") "a form that signals")
    (is (eval-verdict "(eval-status)") "an inline form that signals")
    (is (eval-verdict "(sh \"echo out; exit 3\")") "a last sh that exits 3")
    (is (eval-verdict "(sh \"grep -q absent /dev/null\")") "grep's 1")
    (is (not (eval-verdict "(sh \"true\")")) "a clean sh")
    (is (not (eval-verdict "(+ 1 2)")) "a value")))

;;; --- one park for several evaluations ----------------------------------------

(defun ms-since (start)
  "Milliseconds of internal real time since START."
  (nlk:elapsed-ms start))

(defun plist-ids (plists) (mapcar (lambda (plist) (getf plist :id)) plists))

(defun plist-statuses (plists) (mapcar (lambda (plist) (getf plist :status)) plists))

(deftest eval-await-of-a-list-parks-once-until-every-exit (with-exec-registry (registry))
  ;; One call waits on several evaluations: it answers when the last of them
  ;; exits, one plist per id in the order asked, and each read marks its exit
  ;; observed, so none of them owes the session a wake. Without this, a model
  ;; waiting on three builds spent a call, and a round, on each.
  (let ((slow (spawn-test-eval registry :linger 0.6 :value "2" :session-id "await-all" :turn-id "t-all"))
        (fast (spawn-test-eval registry :linger 0.1 :value "1" :session-id "await-all" :turn-id "t-all"))
        (start (get-internal-real-time)))
    (nle::mark-exec-backgrounded registry slow)
    (nle::mark-exec-backgrounded registry fast)
    (let ((plists (nle::eval-await (list slow fast slow) :yield-ms 10000)))
      (is (<= 450 (ms-since start) 8000) "it parked until the slow one exited")
      (is (equal (list slow fast) (plist-ids plists)) "one plist per distinct id, in the order asked")
      (is (equal '(:exited :exited) (plist-statuses plists)))
      (is (equal '("2" "1") (mapcar (lambda (plist) (getf plist :value)) plists)))
      (is (null (nle::unobserved-exited-evals registry "await-all")) "the reads owe no exit wake"))))

(deftest eval-await-all-and-any-name-the-two-list-waits (with-exec-registry (registry))
  ;; :ANY answers at the first one ready; EVAL-AWAIT-ANY and EVAL-AWAIT-ALL
  ;; are the two list waits by name.
  (let ((long (spawn-test-eval registry :linger 30 :session-id "await-any"))
        (short (spawn-test-eval registry :linger 0.2 :value "7" :session-id "await-any")))
    (let* ((start (get-internal-real-time))
           (plists (nle::eval-await-any (list long short) :until-exit t :yield-ms 10000)))
      (is (< (ms-since start) 5000) "the first exit answers the park")
      (is (equal (list long short) (plist-ids plists)))
      (is (equal '(:running :exited) (plist-statuses plists))))
    (let* ((start (get-internal-real-time))
           (plists (nle::eval-await-all (list long) :yield-ms 300)))
      (is (<= 250 (ms-since start) 5000) "a list wait still ends at its window")
      (is (equal '(:running) (plist-statuses plists))))
    (let ((done (spawn-test-eval registry :prints "line" :value "8" :session-id "await-any")))
      (nle::exec-park-until registry done 5000)
      (is-carrying (plists (nle::eval-await (list done long) :any t :yield-ms 10000))
        (is (equal '(:exited :running) (plist-statuses plists)))
        (is (equal "line" (getf (first plists) :output)) "the exit's output and value ride its plist")
        (is (equal "8" (getf (first plists) :value)))))))

(deftest eval-await-of-a-list-answers-an-unknown-id-without-parking (with-exec-registry (registry))
  ;; An id no evaluation holds parks nothing and answers the plist that names
  ;; the ids that do exist, beside the known ones.
  (let ((id (spawn-test-eval registry :linger 0.1 :value "3")))
    (let ((plists (nle::eval-await (list 999999 id) :yield-ms 10000)))
      (is (equal '(:unknown :exited) (plist-statuses plists)))
      (is (member id (getf (first plists) :live-evals)) "the unknown id's plist names the live ones")))
  (let* ((start (get-internal-real-time))
         (plists (nle::eval-await (list 999998) :yield-ms 10000)))
    (is (< (ms-since start) 1000) "nothing known, nothing parks")
    (is (equal '(:unknown) (plist-statuses plists))))
  (is (null (nle::eval-await '() :yield-ms 10000)) "an empty list answers no plists"))

(deftest eval-await-of-a-list-wakes-on-the-cancel (with-exec-registry (registry))
  ;; A list park wakes on the gateway's cancel broadcast (WAKE-EXEC-SESSION),
  ;; and on its turn's cancel even when none of the ids is the turn's session.
  (let* ((a (spawn-test-eval registry :linger 30 :session-id "await-cut"))
         (b (spawn-test-eval registry :linger 30 :session-id "await-cut"))
         (start (get-internal-real-time))
         (waiter (nlk:spawn "await-list-waiter" (nle::eval-await (list a b) :yield-ms 30000))))
    (sleep 0.2)
    (nle::wake-exec-session registry "await-cut")
    (is-carrying (plists (bt2:join-thread waiter))
      (is (< (ms-since start) 3000) "the broadcast woke the park")
      (is (equal '(:running :running) (plist-statuses plists)))))
  (with-session-store ("await-cut-turn")
    (let* ((turn (nlk:admit-turn "await-cut-turn" "await-cut-cmd" "wait"))
           (other (spawn-test-eval registry :linger 30 :session-id "elsewhere"))
           (start (get-internal-real-time))
           (waiter (nlk:spawn "await-list-turn-waiter"
                     (let ((nle::*current-durable-turn* turn))
                       (nle::eval-await (list other) :yield-ms 30000)))))
      (sleep 0.2)
      (nlk:request-cancel-turn "await-cut-turn" (nlk:durable-turn-turn-id turn) "cut")
      (is-carrying (plists (bt2:join-thread waiter))
        (is (< (ms-since start) 3000) "the turn's cancel woke the park")
        (is (equal '(:running) (plist-statuses plists)))))))

(deftest list-waits-run-inline-and-condition-waits-do-not ()
  ;; A deliberate park stays on the call's thread, the list waits as much as
  ;; (eval-await N); a condition wait is an ordinary form, handed to the
  ;; background past its window like any other.
  (dolist (form '("(eval-await '(1 2))" "(eval-await (list 1 2) :any t)"
                  "(eval-await-all (list 1 2))" "(eval-await-any '(1 2) :until-exit t)"))
    (is (nle::inline-eval-form-p form) form))
  (is (not (nle::inline-eval-form-p "(eval-wait-until \"true\")"))))

(deftest inline-list-await-parks-in-the-call (with-exec-registry (registry))
  ;; Through the eval tool: one call, parked for both, answering both
  ;; plists, and never an eval id of its own.
  (shadowing-import 'nle::eval-await-all '#:nodecode.evolved)
  (let ((a (spawn-test-eval registry :linger 0.2 :value "21"))
        (b (spawn-test-eval registry :linger 0.4 :value "22")))
    (is-carrying (result (nle::background-capable-eval (format nil "(eval-await-all (list ~d ~d))" a b) 10000))
      ":EXITED" ":VALUE \"21\"" ":VALUE \"22\""
      (:absent "eval_id" "the park never went to the background"))))

;;; --- a wait on a condition --------------------------------------------------

(defun temp-folder ()
  "The temporary directory, as a native folder name with its separator."
  (uiop:native-namestring (uiop:temporary-directory)))

(defun absent-temp-path ()
  "A path in the temporary directory that nothing holds yet."
  (format nil "~anodecode-wait-until-~36r" (temp-folder) (random (expt 36 10))))

(deftest eval-wait-until-answers-at-the-first-probe-that-exits-zero ()
  (is-carrying (plist (nle::eval-wait-until "printf ready" :interval-ms 100 :timeout-ms 5000))
    (is (eq :matched (getf plist :status)))
    (is (= 1 (getf plist :attempts)) "one probe")
    (is (eql 0 (getf plist :exit-code)))
    (is (equal "ready" (getf plist :output)) "the probe's own output")))

(deftest eval-wait-until-probes-until-the-condition-holds ()
  ;; The file appears after the third probe or so: the wait goes on probing in
  ;; the image, with no round of the model's between, and answers the probe
  ;; that found it.
  (let ((path (absent-temp-path)))
    (nlk:with-cleanup ((ignore-errors (delete-file path)))
      (nlk:spawn "wait-until-writer"
        (sleep 0.4)
        (with-open-file (out path :direction :output :if-does-not-exist :create)
          (write-string "here" out)))
      (let ((start (get-internal-real-time)))
        (is-carrying (plist (nle::eval-wait-until (format nil "cat '~a'" path)
                                                  :interval-ms 100 :timeout-ms 10000))
          (is (eq :matched (getf plist :status)))
          (is (<= 2 (getf plist :attempts)) "it probed again until the file was there")
          (is (<= 300 (ms-since start) 8000))
          (is (equal "here" (getf plist :output))))))))

(deftest eval-wait-until-gives-up-at-its-timeout ()
  ;; The timeout ends it, answering the last probe's status and output; the
  ;; interval is held to 100 ms at the least.
  (let ((start (get-internal-real-time)))
    (is-carrying (plist (nle::eval-wait-until "echo not yet; exit 3" :interval-ms 1 :timeout-ms 500))
      (is (eq :timeout (getf plist :status)))
      (is (eql 3 (getf plist :exit-code)))
      (is (<= 2 (getf plist :attempts) 7) "probes 100 ms apart at the most often")
      (is (<= 450 (ms-since start) 4000) "it ended at its timeout")
      (is (search "not yet" (getf plist :output)))
      (is (search "[exit 3]" (getf plist :output))))))

(deftest eval-wait-until-stops-on-its-turns-cancel ()
  ;; Run on a turn's own thread, it answers :INTERRUPTED at the cancel, its
  ;; pause a condition wait rather than a sleep.
  (with-session-store ("wait-until-cut")
    (let* ((turn (nlk:admit-turn "wait-until-cut" "wait-until-cut-cmd" "wait"))
           (start (get-internal-real-time))
           (waiter (nlk:spawn "wait-until-turn"
                     (let ((nle::*current-durable-turn* turn))
                       (nle::eval-wait-until "false" :interval-ms 60000 :timeout-ms 600000
                                                           :directory (temp-folder))))))
      (sleep 0.3)
      (nlk:request-cancel-turn "wait-until-cut" (nlk:durable-turn-turn-id turn) "cut")
      (is-carrying (plist (bt2:join-thread waiter))
        (is (eq :interrupted (getf plist :status)))
        (is (= 1 (getf plist :attempts)))
        (is (< (ms-since start) 3000) "the cancel ended the pause")))))

(deftest eval-interrupt-stops-a-condition-wait-at-once (with-exec-registry (registry))
  ;; In the background, an (eval-interrupt) ends the wait in its pause and in
  ;; a probe alike, the probe's child killed with it.
  (flet ((stopped-within (command)
           (let* ((id (spawn-test-eval registry :value (lambda ()
                                                         (prin1-to-string
                                                          (nle::eval-wait-until command :interval-ms 60000
                                                                                        :timeout-ms 600000)))))
                  (process (nle::find-background-eval registry id)))
             (sleep 0.4)
             (let ((start (get-internal-real-time)))
               (nle::eval-interrupt id)
               (is (eq :exited (nle::exec-process-status process)))
               (is (eql 130 (nle::exec-process-exit-code process)) "it exited as stopped")
               (ms-since start)))))
    (is (< (stopped-within "false") 2500) "a pause ends at the interrupt")
    (let ((marker "47.3"))
      (is (< (stopped-within (format nil "sleep ~a" marker)) 2500) "a probe ends at the interrupt")
      (is (not (sleep-running-p marker)) "and its child with it"))))

(deftest a-condition-wait-past-its-window-is-read-by-the-exit-wake ()
  ;; Past its call's window the wait goes on in the background, and once the
  ;; condition holds its answer reaches the model through the exit wake: one
  ;; turn, no polls.
  (shadowing-import 'nle::eval-wait-until '#:nodecode.evolved)
  (let ((flag (concatenate 'string (temp-folder) "nodecode-test-wait-until-wake-flag")))
    (ignore-errors (delete-file flag))
    (nlk:with-cleanup ((ignore-errors (delete-file flag)))
      (with-provider-stub (nil (wire-message "assistant" :content "noted"))
        (with-backgrounded-eval (sid "bg-wait-until" "bg-wait-until-command"
                                 ("call-wu" "(let ((folder (uiop:native-namestring (uiop:temporary-directory))))
                                              (eval-wait-until \"test -e nodecode-test-wait-until-wake-flag\"
                                                               :directory folder :interval-ms 100 :timeout-ms 20000))"))
          (sleep 0.3)
          (is (null (wake-turns sid)) "no wake while the condition does not hold")
          (with-open-file (out flag :direction :output :if-does-not-exist :create)
            (write-string "up" out))
          (is-present (wake (await () (first (wake-turns sid)))) "the met condition woke the session"
            (is-present (read (await () (first (wake-reads sid (nlk:event-turn-id wake)))))
              "the wake read the wait's answer"
              (is-carrying (text read) ":EXITED" ":MATCHED"))))))))

;;; --- one wake for exits landing together ------------------------------------

(deftest bg-exits-landing-together-wake-one-turn ()
  ;; Three evaluations of one completed turn exit half a second apart on an
  ;; idle session, the watcher's wake edge firing on each: the wake waits for
  ;; those still running, so one turn reads all three. Without the window the
  ;; first exit woke a turn, and each later one a turn more.
  (with-provider-stub (nil (wire-message "assistant" :content "noted"))
    (with-backgrounded-eval (sid "bg-coalesce" "bg-coalesce-command"
                             ("call-c1" "(progn (sleep 0.3) 31)")
                             ("call-c2" "(progn (sleep 0.8) 32)")
                             ("call-c3" "(progn (sleep 1.3) 33)"))
      (is-present (wake (await () (first (wake-turns sid)))) "the exits woke the session"
        (is (await () (= 3 (length (wake-reads sid (nlk:event-turn-id wake))))) "one read per exit")
        (is-carrying (text (format nil "~{~a~^ ~}" (wake-reads sid (nlk:event-turn-id wake))))
          ":VALUE \"31\"" ":VALUE \"32\"" ":VALUE \"33\""))
      ;; past every watcher tick that could still wake
      (sleep 0.6)
      (is (= 1 (length (wake-turns sid))) "one wake turn for the three exits"))))

(deftest a-held-exit-wake-wakes-when-its-window-closes ()
  ;; A sibling that runs on holds the wake no longer than the window: its
  ;; timer wakes the session with what exited by then, and the one still
  ;; running is left for its own exit.
  (with-saved-globals ((nle::*exit-wake-coalesce-ms* 700))
    (with-provider-stub (nil (wire-message "assistant" :content "noted"))
      (with-backgrounded-eval (sid "bg-hold" "bg-hold-command"
                               ("call-h1" "(progn (sleep 0.2) 41)")
                               ("call-h2" "(progn (sleep 30) 42)"))
        (let ((start (get-internal-real-time)))
          (is-present (wake (await () (first (wake-turns sid)))) "the window's close woke the session"
            (is (<= 500 (ms-since start)) "after the window, not at the exit")
            (is-present (read (await () (first (wake-reads sid (nlk:event-turn-id wake)))))
              "the wake read the exit"
              (is-carrying (text read) ":VALUE \"41\""))
            (is (= 1 (length (wake-reads sid (nlk:event-turn-id wake)))) "the running one is not read")))))))

(deftest a-held-exit-wake-s-timer-finds-its-window-closed (with-exec-registry (registry))
  ;; The window's timer is what wakes a held exit, so the window has closed
  ;; by the time it fires, however long the claiming thread is kept between
  ;; arming the timer and stamping the window's deadline. Stamped after the
  ;; timer, a stall longer than the timer's trip back to the claim left the
  ;; window open when the timer asked: it claimed nothing, no timer was left,
  ;; and the exit waited for its sibling's (a loaded CI box, 2026-12-02).
  (with-session-store ("wake-late-stamp")
    (let* ((turn (nlk:admit-turn "wake-late-stamp" "wake-late-stamp-cmd" "run"))
           (turn-id (nlk:durable-turn-turn-id turn))
           (exited (spawn-test-eval registry :session-id "wake-late-stamp" :turn-id turn-id))
           (sibling (spawn-test-eval registry :linger 30 :session-id "wake-late-stamp" :turn-id turn-id))
           (claimed :none))
      (nle::mark-exec-backgrounded registry exited)
      (nle::mark-exec-backgrounded registry sibling)
      (nle::exec-park-until registry exited 5000)
      (nlk:complete-turn turn nil)
      (with-saved-globals ((nle::*exit-wake-coalesce-ms* 300)
                           (nle::*exit-wake-retry*
                            (lambda (session-id)
                              (setf claimed (nle::claim-exit-wakes registry session-id)))))
        (with-stubbed-fdefinition (nlk:thread-timer (function name seconds &rest options)
                                    ;; the claiming thread stalls once the hold's timer is armed
                                    (prog1 (apply original function name seconds options)
                                      (when (equal name "exit-wake-hold") (sleep 0.2))))
          (is (null (nle::claim-exit-wakes registry "wake-late-stamp")) "the running sibling holds the wake")
          (is (await () (not (eq claimed :none))) "the window's timer claimed again")
          (is (equal (list exited) claimed) "and found the window closed: the exit is claimed"))))))

(deftest an-exit-with-no-sibling-running-wakes-at-once (with-exec-registry (registry))
  ;; The window is for exits with company: an exit whose session runs
  ;; nothing else is claimed on the first try, and a running turn's claim
  ;; never waits.
  (with-session-store ("wake-alone")
    (let* ((turn (nlk:admit-turn "wake-alone" "wake-alone-cmd" "run"))
           (turn-id (nlk:durable-turn-turn-id turn))
           (alone (spawn-test-eval registry :session-id "wake-alone" :turn-id turn-id)))
      (nle::mark-exec-backgrounded registry alone)
      (nle::exec-park-until registry alone 5000)
      (nlk:complete-turn turn nil)
      (is (equal (list alone) (nle::claim-exit-wakes registry "wake-alone")) "claimed at once")
      (let ((sibling (spawn-test-eval registry :linger 30 :session-id "wake-alone" :turn-id turn-id))
            (later (spawn-test-eval registry :session-id "wake-alone" :turn-id turn-id)))
        (nle::mark-exec-backgrounded registry sibling)
        (nle::mark-exec-backgrounded registry later)
        (nle::exec-park-until registry later 5000)
        (is (null (nle::claim-exit-wakes registry "wake-alone")) "the idle claim waits for the sibling")
        ;; a running turn's claim does not wait
        (is (equal (list later) (nle::claim-exit-wakes registry "wake-alone" turn-id)))
        (is (null (gethash "wake-alone" nle::*exit-wake-holds*)) "and drops the hold")))))


#+linux
(deftest eval-runaway-cpu-loop-is-unwound-cleanly (with-exec-registry (registry))
  (let* ((nle:*eval-cpu-runaway-seconds* 0.15)
         (stop nil)
         (scanner (nlk:spawn "cpu-runaway-scanner"
                    (loop until stop
                          do (nle::scan-eval-runaways registry)
                             (sleep 0.02))))
         (caught nil))
    (unwind-protect
         (handler-case
             (nle::call-with-evaluation-guarded
              (lambda ()
                (let ((x 0))
                  (declare (notinline +))
                  (loop (setf x (logand (+ x 1) #xfffffff))))))
           (nle::eval-runaway (e) (setf caught e)))
      (setf stop t)
      (ignore-errors (bt2:join-thread scanner)))
    (is caught "CPU spin loop unwound with eval-runaway")
    (is (search "CPU runaway" (princ-to-string caught)) (princ-to-string caught))))

(deftest sh-default-timeout-bounds-runaway-command ()
  (let ((nle:*sh-default-timeout-seconds* 0.4)
        (marker "49.1")
        (start (get-internal-real-time)))
    (multiple-value-bind (output status)
        (nle:sh (format nil "echo started; sleep ~a; echo never" marker))
      (is (search "started" output) "keeps output before default timeout")
      (is (search "[timed out after 0.4 s: the process tree was killed]" output) output)
      (is (not (search "never" output)) "nothing past default bound ran")
      (is (not (eql 0 status)) "timed-out command exits non-zero")
      (is (< (/ (- (get-internal-real-time) start) internal-time-units-per-second) 10) "returned promptly at default timeout"))
    (is (not (sleep-running-p marker)) "child process tree killed at default timeout")
    (is (equal "ok" (nle:sh "printf ok" :timeout nil)) "explicit :timeout nil still works")))

(deftest ui-cli-args-and-headless-launch ()
  (let ((parsed (nle::parse-ui-args
                 '("--lisptron" "/tmp/lt" "--port" "18888" "--token" "tok"
                   "--channel" "nightly" "--startup-id" "act-1"))))
    (is (equal "/tmp/lt" (getf parsed :lisptron)))
    (is (eql 18888 (getf parsed :port)))
    (is (equal "tok" (getf parsed :token)))
    (is (equal "nightly" (getf parsed :channel)))
    (is (equal "act-1" (getf parsed :startup-id))))
  (is (signals-error nle::launch-usage-error (nle::parse-ui-args '("--bogus"))))
  (is (signals-error nle::launch-usage-error (nle::parse-ui-args '("--port" "0"))))
  (is (null (nle::terminal-refusal '(:ui nil) nil '("ui"))) "nodecode ui requires no controlling terminal"))
