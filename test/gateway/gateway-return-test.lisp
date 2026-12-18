;;;; gateway-return-test.lisp --- A shell leaves the store to its gateway's return.
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; a test box, 2026-10-21: an update's restart left the store without an owner
;;;; for eleven seconds (the unit stopping, then its restart delay). Every
;;;; open shell started an organism of its own in that gap, from its own older
;;;; binary; one took the store, and the unit's new gateway waited behind it
;;;; for fifteen minutes while the shells could send nothing.

(in-package #:nodecode.test)

(defun unit-state (active sub &optional result)
  "A gateway state as GATEWAY-STATE folds the service manager's answer."
  (nlk::make-gateway-state :active active :sub sub :result result))

(deftest a-gateway-on-its-way-back-is-returning ()
  (flet ((returning (active sub &optional result)
           (nle::gateway-returning-p (unit-state active sub result))))
    (is (eq t (returning "active" "running")) "a serving gateway")
    (is (eq t (returning "deactivating" "stop-sigterm")) "an update's exit: the unit stopping")
    (is (eq t (returning "activating" "auto-restart")) "the unit's restart delay after a clean exit")
    (is (eq t (returning "inactive" "auto-restart")) "launchd's respawn after exit 0, in systemd's words")
    (is (null (returning "activating" "auto-restart" "exit-code")) "a crash loop's restart is not one")
    (is (null (returning "failed" "failed" "exit-code")) "a failed unit")
    (is (null (returning "inactive" "dead")) "a stopped unit")))

(deftest a-shell-leaves-the-store-to-a-gateway-in-its-restart-gap ()
  (let ((store nlk::*default-store-path*))
    (with-stubbed-fdefinition (nle::gateway-supervises-p (path) (declare (ignore path)) t)
      ;; Between the clean exit and the unit's start: the gateway takes the
      ;; store on the fifth look, and the shell starts nothing of its own.
      (let ((looks 0) (asked 0))
        (is (eq t (nle::await-gateway-store
                   store
                   :state (lambda () (incf asked) (unit-state "activating" "auto-restart"))
                   :held-p (lambda (path) (declare (ignore path)) (> (incf looks) 4))
                   :seconds 5 :pause 0.01)) "it waits out the restart, then the gateway holds the store")
        (is (= 5 looks) "the lock was watched until the gateway took it")
        (is (= 1 asked) "the unit was asked once a second, not every look"))
      ;; A crash loop is not waited on: the shell starts its organism at once.
      (let ((looks 0))
        (is (null (nle::await-gateway-store
                   store
                   :state (lambda () (unit-state "activating" "auto-restart" "exit-code"))
                   :held-p (lambda (path) (declare (ignore path)) (incf looks) nil)
                   :seconds 5 :pause 0.01)) "a crash loop's restart is not waited on")
        (is (= 1 looks) "it answers on its first look"))
      ;; A gateway that never comes for the store is waited on only so long.
      (let ((start (get-internal-real-time)))
        (is (null (nle::await-gateway-store
                   store
                   :state (lambda () (unit-state "deactivating" "stop-sigterm"))
                   :held-p (lambda (path) (declare (ignore path)) nil)
                   :seconds 0.3 :pause 0.01)) "past SECONDS the shell goes on")
        (is (< (nle::since-ms start) 2000) "bounded by SECONDS")))
    (with-stubbed-fdefinition (nle::gateway-supervises-p (path) (declare (ignore path)) nil)
      (let ((asked 0))
        (is (null (nle::await-gateway-store
                   store
                   :state (lambda () (incf asked) (unit-state "active" "running"))
                   :held-p (lambda (path) (declare (ignore path)) nil)
                   :seconds 5 :pause 0.01)) "no gateway supervises the store: nothing to wait for")
        (is (zerop asked) "and no service manager is asked")))))

(deftest managed-store-shells-are-strictly-attach-only ()
  (let ((store nlk::*default-store-path*))
    (with-stubbed-fdefinition (nle::gateway-supervises-p (path) (declare (ignore path)) t)
      (is (null (nle::shell-may-own-store-p
                 store :state (lambda () (nlk::make-gateway-state :supported t :enabled t :active "active" :sub "running")))) "active supervised unit stays attach-only")
      (is (null (nle::shell-may-own-store-p
                 store :state (lambda () (nlk::make-gateway-state :supported t :enabled t :active "activating" :sub "auto-restart" :result "watchdog")))) "watchdog auto-restart unit stays attach-only")
      (is (eq t (nle::shell-may-own-store-p
                 store :state (lambda () (nlk::make-gateway-state :supported t :enabled t :active "failed" :sub "failed" :result "start-limit-hit")))) "failed StartLimitBurst unit allows shell fallback")
      (is (eq t (nle::shell-may-own-store-p
                 store :state (lambda () (nlk::make-gateway-state :supported t :enabled nil :active "inactive" :sub "dead")))) "stopped or unloaded unit allows shell fallback")
      (is (eq t (nle::shell-may-own-store-p
                 store :state (lambda () (nlk::make-gateway-state :supported t :enabled t :off t :active "active" :sub "running")))) "gateway-off marker allows shell fallback")
      (is (eq t (nle::shell-may-own-store-p
                 store :state (lambda () (nlk::make-gateway-state :supported nil :active nil :sub nil)))) "unsupported manager allows shell fallback")
      (is (null (nle::gateway-returning-p (unit-state "activating" "auto-restart" "watchdog"))) "watchdog result is non-clean"))
    (with-stubbed-fdefinition (nle::gateway-supervises-p (path) (declare (ignore path)) nil)
      (is (eq t (nle::shell-may-own-store-p store)) "unsupervised store still allows shell-launched serve"))
    (is (equal "systemd" (nle::gateway-manager-label :systemd)) "systemd manager label is accurate")
    (is (equal "launchd" (nle::gateway-manager-label :launchd)) "launchd manager label is accurate")
    (is (equal "the service manager" (nle::gateway-manager-label nil)) "fallback manager label is generic")
    (let ((samples (loop repeat 20 collect (nle::reconnect-jitter-seconds 1.0 0.35))))
      (is (every (lambda (x) (and (<= 0.0 x) (<= x 0.35))) samples) "reconnect jitter stays bounded")
      (is (zerop (nle::reconnect-jitter-seconds 0.0 0.35)) "zero base produces zero jitter"))))

;;; 2026-12-10: a gateway restarted under 57 open shells. Each shell watched
;;; the store's sidecar every 5 ms and dialed the moment the new port stood
;;; there -- a session ensure, a socket and a facts read apiece, all in one
;;; beat. The 512 connection workers filled (1825 `too many request threads'
;;; lines), the gateway's own health probe found no worker, and its watchdog
;;; ended it; the next start met the same shells the same way, six times.

(deftest shells-that-lost-a-gateway-take-turns-attaching-to-its-return ()
  ;; Given sixty shells that were attached to one gateway,
  ;; when it publishes its endpoint again,
  ;; then their dials are spread over a window of five to fifteen seconds.
  (let* ((siblings 59)
         (window (nle::reattach-window-seconds siblings))
         (waits (loop repeat 60
                      collect (nle::reattach-stagger-seconds siblings (make-random-state t)))))
    (is (<= 5.0 window 15.0) "sixty shells share a window of 5 to 15 seconds")
    (is (every (lambda (wait) (<= 0.0 wait window)) waits) "every turn falls inside the window")
    (is (> (- (reduce #'max waits) (reduce #'min waits)) (/ window 2)) "the shells do not arrive together")
    (is (<= (loop for second below 15
                  maximize (count second waits :key #'floor))
            20) "no one second takes more than a third of them"))
  ;; Given a shell alone on its gateway, then it attaches at once.
  (is (zerop (nle::reattach-window-seconds 0)) "a lone shell has no window")
  (is (zerop (nle::reattach-stagger-seconds 0)) "a lone shell does not wait")
  ;; Given more shells than anyone opens, then the wait stays bounded.
  (is (= nle::*reattach-stagger-cap-seconds* (nle::reattach-window-seconds 5000)) "the window never passes its cap")
  (is (<= (nle::reattach-window-seconds 3) 1.0) "a handful of shells waits under a second"))

(deftest a-shell-counts-the-siblings-on-its-own-home (with-temp-directory (dir "siblings"))
  ;; Given presence records beside this shell's own: a live shell on this
  ;; home, a live shell on another home, a dead shell's leftover and a file
  ;; that is no record,
  ;; when the shell counts who returns to its gateway with it,
  ;; then it counts the one live shell on its home.
  (let* ((runtime (string-right-trim "/" (uiop:native-namestring dir)))
         (home (uiop:native-namestring (nlk:home)))
         (live (sb-posix:getppid)))
    (flet ((record (name pid record-home)
             (let ((path (format nil "~a/nodecode/shells/~a.json" runtime name)))
               (ensure-directories-exist path)
               (with-open-file (out path :direction :output :if-exists :supersede)
                 (if pid
                     (format out "{\"version\":1,\"kind\":\"nodecode-shell\",\"pid\":~d,\"home\":~s}"
                             pid record-home)
                     (write-string "{" out))))))
      (with-env-var ("XDG_RUNTIME_DIR" runtime)
        (with-saved-globals ((nle::*shell-presence-path* (nle::shell-presence-path)))
          (is (zerop (nle::sibling-shell-count)) "no record, no sibling")
          (record (sb-posix:getpid) (sb-posix:getpid) home)
          (is (zerop (nle::sibling-shell-count)) "a shell is not its own sibling")
          (record live live home)
          (is (= 1 (nle::sibling-shell-count)) "a live shell on this home is one")
          (record "another-home" live "/somewhere/else/")
          (record 2147483646 2147483646 home)
          (record "torn" nil nil)
          (is (= 1 (nle::sibling-shell-count)) "another home's shell, a dead shell and a torn record are none"))
        (with-saved-globals ((nle::*shell-presence-path* nil))
          (is (zerop (nle::sibling-shell-count)) "a process that keeps no record counts none"))))))

(deftest a-shells-turn-ends-early-when-the-shell-does ()
  ;; Given a shell waiting out its turn, when the shell is closed, then the
  ;; wait ends with it; otherwise it lasts the turn it drew.
  (let ((start (get-internal-real-time)))
    (nle::await-reattach-turn 0.2 :stop-p (lambda () nil))
    (is (>= (nle::since-ms start) 190) "the turn is waited out"))
  (let ((start (get-internal-real-time)) (asked 0))
    (nle::await-reattach-turn 30 :stop-p (lambda () (> (incf asked) 2)))
    (is (< (nle::since-ms start) 2000) "a closing shell does not sit out its turn")))

(deftest a-shell-waits-its-turn-before-it-dials-a-returned-gateway (with-temp-gateway (port))
  ;; Given a shell attached to a gateway, with 59 siblings on its home,
  ;; when the endpoint goes away and is published again,
  ;; then the shell dials it only after the turn it drew -- and its first
  ;; attach, with no gateway lost before it, drew no turn at all.
  (let ((store (nlk:store-path nlk::*store*))
        (published t) (attaches '()) (turns '()) (returned nil))
    (with-stubbed-fdefinitions
        ((nle::live-published-endpoint (path) (declare (ignore path)) (and published port))
         (nle::gateway-configured-operator-token () "test-token")
         (nle::refresh-gateway-model-facts (model) (declare (ignore model)) nil)
         (nle::sibling-shell-count (&optional path) (declare (ignore path)) 59)
         (nle::reattach-stagger-seconds (siblings &optional state)
           (declare (ignore state))
           (push siblings turns)
           0.8)
         (nle::note-shell-attached (program model link &key build-payload)
           (declare (ignore program build-payload))
           (setf (nle::gateway-model-ws model) link)
           (push (cons (get-internal-real-time) link) attaches))
         (nlt:run (program)
           (setf (nlt:program-running program) t)
           (when (await (:tries 100) attaches)
             (setf published nil)
             (nle::gateway-link-close (cdr (first attaches)))
             (sleep 0.5)
             (setf returned (get-internal-real-time) published t)
             (await (:tries 100) (cdr attaches)))
           (setf (nlt:program-running program) nil)))
      (nle:run-chat-gateway :session-id "s-turn" :store-path store))
    (is (= 2 (length attaches)) "the shell attached, lost its gateway and attached again")
    (is (equal '(59) turns) "one turn an outage, drawn among its siblings; none for the first attach")
    (when (and returned (cdr attaches))
      (is (>= (- (car (first attaches)) returned)
              (* 0.75 internal-time-units-per-second)) "the returned gateway is dialed after the shell's turn, not the moment it is seen"))))
