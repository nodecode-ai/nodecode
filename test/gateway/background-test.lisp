;;;; background-test.lisp --- the gateway: this home's organism, kept
;;;; running by the operating system.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; The hermetic posture leaves no unit folder, so no gate writes a unit
;;;; where the operator's systemd reads or asks the operator's systemd
;;;; anything. WITH-SCRIPTED-SYSTEMD points the unit folder under the test's
;;;; scratch home and hands *UNIT-RUNNER* a FAKE-SYSTEMD: systemctl --user,
;;;; loginctl and journalctl answered from a little state of units and
;;;; linger, every argv recorded. Both variables are SETF, never LET — a
;;;; cell's KEEP-RUNNING asks the operating system on a thread of its own
;;;; — and the posture restores them.

(in-package #:nodecode.test)

(nlk:access (state nlk::gateway-state))

(defstruct fake-unit
  (enabled nil)
  (active "inactive")
  (sub "dead")
  (pid nil))

(defstruct fake-systemd
  (units (make-hash-table :test #'equal))
  (linger nil)
  (linger-allowed t)
  (bus t)
  (calls '())
  (cgroup nil)
  (stop-saw-file :unasked)
  (stop-saw-off :unasked))

(nlk:access (fake fake-systemd) (service fake-unit))

(defun fake-systemctl (fake arguments)
  "systemctl --user ARGUMENTS against FAKE: the unit's file is the real one
under *UNIT-DIRECTORY*, its enablement and its process FAKE's."
  (if (not fake.bus)
      (values "" "Failed to connect to bus: No medium found" 1)
      (let* ((verb (first arguments))
             (unit (find-if (lambda (word) (search ".service" word)) (rest arguments)))
             (service (and unit (alexandria:ensure-gethash unit fake.units (make-fake-unit)))))
        (flet ((file-p ()
                 (and (probe-file (merge-pathnames unit nlk:*unit-directory*)) t))
               (run ()
                 (setf service.active "active" service.sub "running" service.pid 4242))
               (halt ()
                 (setf service.active "inactive" service.sub "dead" service.pid nil)))
          (cond
            ((string= verb "show")
             (values (format nil "LoadState=~:[not-found~;loaded~]~%ActiveState=~a~%SubState=~a~%~
                             UnitFileState=~:[disabled~;enabled~]~%Result=success~%MainPID=~d~%~
                             ControlGroup=~a~%"
                             (file-p) service.active service.sub service.enabled (or service.pid 0)
                             ;; a running unit's group: FAKE's own, or one no test process sits in
                             (cond ((not service.pid) "")
                                   (fake.cgroup)
                                   (t (format nil "/user.slice/fake/~a" unit))))
                     "" 0))
            ((member verb '("daemon-reload" "reset-failed") :test #'string=)
             (values "" "" 0))
            ((string= verb "enable")
             (cond ((file-p)
                    (setf service.enabled t)
                    (when (member "--now" arguments :test #'string=) (run))
                    (values "" "Created symlink." 0))
                   (t (values "" (format nil "Failed to enable unit: Unit file ~a does not exist." unit)
                              1))))
            ((string= verb "disable")
             (setf service.enabled nil)
             (values "" "Removed." 0))
            ((string= verb "stop")
             (setf fake.stop-saw-file (file-p) fake.stop-saw-off (nlk:gateway-off-p))
             (halt)
             (values "" "" 0))
            ((member verb '("start" "restart") :test #'string=)
             (run)
             (values "" "" 0))
            (t (values "" (format nil "Unknown command verb ~a." verb) 1)))))))

(defun fake-systemd-run (fake argv &aux (program (first argv)) (verb (second argv)))
  "ARGV as FAKE answers it, recorded: systemctl --user, loginctl and journalctl."
  (setf fake.calls (append fake.calls (list argv)))
  (cond ((string= program "systemctl") (fake-systemctl fake (cddr argv)))
        ((and (string= program "loginctl") (string= verb "show-user"))
         (values (format nil "Linger=~:[no~;yes~]~%" fake.linger) "" 0))
        ((and (string= program "loginctl") (string= verb "enable-linger"))
         (if fake.linger-allowed
             (progn (setf fake.linger t)
                    (values "" "" 0))
             (values "" "Could not enable linger: Access denied" 1)))
        ((string= program "loginctl") (values "" "Unknown command verb." 1))
        ((string= program "journalctl")
         (values (format nil "2026-09-11T21:00:00+0000 box nodecode[4242]: serving store~%") "" 0))
        ;; StartTransientUnit taken, its job queued; nothing moves, no manager runs here
        ((string= program "busctl") (values "o \"/org/freedesktop/systemd1/job/7\"" "" 0))
        (t (values "" (format nil "Couldn't find executable ~s" program) :missing))))

(defmacro with-scripted-systemd ((fake &rest options) &body body)
  "BODY with the unit folder under this test's scratch home and
*UNIT-RUNNER* answering from FAKE, a FAKE-SYSTEMD made from OPTIONS."
  `(let ((,fake (make-fake-systemd ,@options)))
     (declare (ignorable ,fake))
     (setf nlk:*service-manager* :systemd
           nlk:*unit-directory* (nlk:home "systemd/user/")
           nlk:*unit-runner* (lambda (argv) (fake-systemd-run ,fake argv)))
     ,@body))

(defun unit-verbs (fake)
  "The systemctl verbs FAKE was handed, in order."
  (loop for argv in (fake-systemd-calls fake)
        when (equal (first argv) "systemctl") collect (third argv)))

(defparameter +test-binary+ "/opt/nodecode/current/nodecode")

;;; --- the unit ---------------------------------------------------------------

(deftest gateway-unit-name-follows-the-home ()
  (is (equal "nodecode-gateway.service" (nlk:gateway-unit-name (nlk:default-home) :systemd)))
  (is (equal "nodecode-gateway-coder.service" (nlk:gateway-unit-name (nlk:profile-home "coder") :systemd)))
  (let ((one (nlk:gateway-unit-name #p"/srv/a/agent/" :systemd))
        (two (nlk:gateway-unit-name #p"/srv/b/agent/" :systemd)))
    (is (uiop:string-prefix-p "nodecode-gateway-" one))
    (is (= (length "nodecode-gateway-12345678.service") (length one)))
    (is (not (equal one two)) "two folders called the same are two organisms")))

(deftest a-borrowed-home-never-takes-the-accounts-gateway ()
  ;; Sai's Mac, 2026-10-21: a proof ran under a scratch $HOME whose
  ;; ~/.nodecode/ was its default home; its first launch bootstrapped
  ;; nodecode-gateway into the account's one launchd domain and the account's
  ;; own gateway exited 143. The service manager is the account's, whatever
  ;; $HOME a process was handed: only the account's own homes are named
  ;; plainly or come on by themselves.
  (let ((real-home (sb-posix:getenv "HOME"))
        (scratch (namestring (temp-path "home"))))
    (is (nlk::own-account-home-p) "the suite's $HOME stands for the account's own")
    (is (equal "nodecode-gateway" (nlk:gateway-label (nlk:default-home))) "which keeps its name")
    (nlk:with-cleanup ((sb-posix:setenv "HOME" real-home 1)
                       (ignore-errors (uiop:delete-directory-tree (pathname scratch) :validate t)))
      (ensure-directories-exist scratch)
      (sb-posix:setenv "HOME" (string-right-trim "/" scratch) 1)
      (is (not (nlk::own-account-home-p)) "a scratch $HOME is not the account's")
      (let ((label (nlk:gateway-label (nlk:default-home))))
        (is (search scratch (namestring (nlk:default-home))) "the default home follows $HOME")
        (is (not (equal "nodecode-gateway" label)) "its gateway is not the account's")
        (is (= (length "nodecode-gateway-12345678") (length label)) "it is named by its path"))
      (is (not (equal "nodecode-gateway-coder" (nlk:gateway-label (nlk:profile-home "coder")))) "nor is a profile under it the account's profile")
      (is (not (nlk:gateway-by-default-p (nlk:default-home))) "and it is the operator's to turn on"))
    (is (equal "nodecode-gateway" (nlk:gateway-label (nlk:default-home))) "the account's name is back with its $HOME")))

(deftest gateway-unit-text-pins-the-home-and-quotes-for-systemd ()
  (let ((text (nlk:gateway-unit-text :manager :systemd :home #p"/tmp/h/"
                                     :program "/opt/node code/100%/nodecode$x"
                                     :path "/usr/bin:/bin"
                                     :user-home (namestring (nlk::account-home))
                                     :working-directory "/workspace/node code/100%/")))
    (is (uiop:string-prefix-p "# nodecode gateway: /tmp/h/" text))
    (is-carrying text "ExecStart=\"/opt/node code/100%%/nodecode$$x\" gateway run"
      ("Environment=\"NODECODE_HOME=/tmp/h\"" "the home pinned")
      ("Environment=\"PATH=/usr/bin:/bin\"" "the PATH of whoever turned it on")
      ("WorkingDirectory=/workspace/node code/100%%" "the enabling shell's folder is preserved, bare: systemd never unquotes it")
      (:absent "Environment=\"HOME=" "the account's own home is not carried") "Type=notify"
      "NotifyAccess=main" "WatchdogSec=30s" "Restart=always" "WantedBy=default.target")
    ;; A user manager has no network-online.target: the line ordered nothing.
    (is (not (search "network-online" text))))
  (is-carrying (text (nlk:gateway-unit-text :manager :systemd :home #p"/tmp/h/" :program "/n/nodecode" :path ""
                                            :user-home "/scratch/h"
                                            :carried '(("XDG_CONFIG_HOME" . "/scratch/h/.config"))))
    ("Environment=\"HOME=/scratch/h\"" "a HOME that is not the account's rides along")
    ("Environment=\"XDG_CONFIG_HOME=/scratch/h/.config\""
     "and so does the XDG folder the shell that turned it on had: a gateway that ~
         resolved another would read another machine — its own unit folder somewhere ~
         else — and write a second unit there")))

#+linux
(deftest systemd-notify-sends-a-datagram-to-the-unit-socket ()
  (let* ((path (format nil "/tmp/nodecode-notify-~d.sock" (sb-posix:getpid)))
         (saved (sb-posix:getenv "NOTIFY_SOCKET"))
         (socket (make-instance 'sb-bsd-sockets:local-socket :type :datagram)))
    (nlk:with-cleanup ((sb-bsd-sockets:socket-close socket) (ignore-errors (delete-file path))
                       (if saved
                           (sb-posix:setenv "NOTIFY_SOCKET" saved 1)
                           (sb-posix:unsetenv "NOTIFY_SOCKET")))
      (ignore-errors (delete-file path))
      (sb-bsd-sockets:socket-bind socket path)
      (sb-posix:setenv "NOTIFY_SOCKET" path 1)
      (is (nlk:systemd-notify "READY=1") "notify accepts the socket")
      (multiple-value-bind (bytes length)
          (sb-bsd-sockets:socket-receive socket nil 128)
        (is (= 7 length) "the complete payload arrives")
        (is (equal "READY=1" (subseq bytes 0 length)))))))

;;; --- on, off, restart -----------------------------------------------------

(deftest gateway-on-writes-its-unit-enables-it-and-asks-for-linger (with-scripted-systemd (fake))
  (let* ((unit (nlk:gateway-unit-name))
         (state (nlk:gateway-on :program +test-binary+)))
    (is-present (state state) "the state after"
      (is-shape state (.installed eq :ours "the unit is nodecode's") (.active "active" "it runs")
        (.enabled is "it starts at login") (.linger eq t "and outlives a logout")))
    (let ((text (uiop:read-file-string (nlk:gateway-unit-path))))
      (is (uiop:string-prefix-p "# nodecode gateway: " text))
      (is (search (format nil "ExecStart=\"~a\" gateway run" +test-binary+) text)))
    (flet ((called (&rest argv) (member argv (fake-systemd-calls fake) :test #'equal)))
      (is (called "systemctl" "--user" "daemon-reload"))
      (is (called "systemctl" "--user" "enable" "--now" unit))
      (is (called "loginctl" "enable-linger" (nlk::account-name))))
    (setf (fake-systemd-calls fake) '())
    (nlk:gateway-on :program +test-binary+)
    (is (not (member "daemon-reload" (unit-verbs fake) :test #'equal)))))

(deftest gateway-on-leaves-a-unit-it-did-not-write-alone (with-scripted-systemd (fake))
  ;; An older build left a hand-made nodecode-gateway.service on the
  ;; operator's machine: the name is taken, and the file is theirs.
  (let ((path (nlk:gateway-unit-path)))
    (write-temp-file path (format nil "[Unit]~%Description=Nodecode Gateway~%"))
    (is (search "did not write" (refusal-text nlk:gateway-error (nlk:gateway-on :program +test-binary+))))
    (is (search "Description=Nodecode Gateway" (uiop:read-file-string path)))
    (is (not (nlk:gateway-installed-p)) "and it does not read as the gateway")
    (is (eq :foreign (nlk:gateway-state-installed (nlk:gateway-state))))
    (is (search "did not write" (nlk:gateway-report (nlk:gateway-state))))
    (nlk:gateway-off)
    (is (probe-file path) "off leaves it too")
    (is (not (member "disable" (unit-verbs fake) :test #'equal)))))

(defun write-gateway-unit (label home)
  "A unit nodecode wrote, called LABEL, serving HOME (a native namestring), in
the unit folder: what another naming of the same home left there."
  (write-temp-file
   (merge-pathnames (format nil "~a.~a" label (if (eq nlk:*service-manager* :launchd) "plist" "service"))
                    nlk:*unit-directory*)
   (if (eq nlk:*service-manager* :launchd)
       (format nil "<?xml version=\"1.0\" encoding=\"UTF-8\"?>~%<!-- nodecode gateway: ~a -->~%~
                    <plist version=\"1.0\">~%<dict>~%  <key>Label</key><string>~a</string>~%~
                    <key>EnvironmentVariables</key>~%  <dict>~%    ~
                    <key>NODECODE_HOME</key><string>~a</string>~%  </dict>~%</dict>~%</plist>~%"
               home label home)
       (format nil "# nodecode gateway: ~a (moved here by hand)~%[Unit]~%Description=nodecode gateway~%~%~
                    [Service]~%ExecStart=\"/opt/nodecode/current/nodecode\" gateway run~%~
                    Environment=\"NODECODE_HOME=~a\"~%"
               home home))))

(defun unit-files ()
  "The names of the unit files in the unit folder."
  (sort (mapcar #'file-namestring (directory (merge-pathnames "*.*" nlk:*unit-directory*)))
        #'string<))

(deftest gateway-on-reuses-the-unit-that-already-serves-the-home (with-scripted-systemd (fake))
  ;; One home, two unit names: a gateway run under a borrowed $HOME names its
  ;; home by its path's digest where the account's own $HOME names it by its
  ;; profile, and `gateway on' from there wrote a second unit beside the
  ;; first. Both ran -- one serving, one waiting on the store -- and an
  ;; update's handoff raced between them. A home's unit is the one that names
  ;; the home, by true name, whatever the unit is called.
  (let* ((home (string-right-trim "/" (uiop:native-namestring nlk:*home*)))
         (link (string-right-trim "/" (namestring (temp-path "home-link"))))
         (own (nlk:gateway-unit-name)))
    (sb-posix:symlink home link)
    (write-gateway-unit "nodecode-gateway-elsewhere" link)
    (is (equal "nodecode-gateway-elsewhere.service" (nlk:gateway-unit-name)) "the home's gateway is the unit that serves it, named through a link")
    (is (nlk:gateway-installed-p) "so the gateway reads as on")
    (is (eq :ours (nlk:gateway-state-installed (nlk:gateway-on :auto t :program +test-binary+))) "a cell's keep-running finds it")
    (nlk:gateway-on :program +test-binary+)
    (is (equal '("nodecode-gateway-elsewhere.service") (unit-files)) "and the operator's `gateway on' writes no second unit beside it")
    (is (search (format nil "ExecStart=\"~a\" gateway run" +test-binary+) (uiop:read-file-string (nlk:gateway-unit-path))) "it rewrites that one")
    (is (member (list "systemctl" "--user" "enable" "--now" "nodecode-gateway-elsewhere.service") (fake-systemd-calls fake) :test #'equal) "and enables it")
    (nlk:gateway-off)
    (is (null (unit-files)) "off takes it away")
    (is (equal own (nlk:gateway-unit-name)) "and the home's own name is back")))

(deftest doctor-names-two-units-serving-one-home (with-scripted-systemd (fake))
  (is (null (nle::gateway-units-facts)) "no unit: nothing to say")
  (nlk:gateway-on :program +test-binary+)
  (is (null (nle::gateway-units-facts)) "one unit: nothing to say")
  (let ((own (nlk:gateway-unit-name)))
    (write-gateway-unit "nodecode-gateway-elsewhere" (uiop:native-namestring nlk:*home*))
    (is (equal own (nlk:gateway-unit-name)) "the home's own unit stays its gateway")
    (is (= 1 (length (nle::gateway-units-facts))) "one fact for the one home served twice")
    (is-present (fact (first (nle::gateway-units-facts))) "the doctor's fact"
      (is (eq :danger (nle::health-fact-tone fact)) "two gateways race for one store")
      (is (search own (nle::health-fact-detail fact)) "it names the unit kept")
      (is (search "nodecode-gateway-elsewhere.service" (nle::health-fact-detail fact)) "and the extra")
      (is (search "systemctl --user disable --now nodecode-gateway-elsewhere.service" (nle::health-fact-remedy fact)) "and how the extra goes"))
    (is (find :gateway-units (nle::doctor-facts) :key #'nle::health-fact-key) "the doctor says it")
    ;; The one to keep is the one serving: taking the other away costs nothing.
    (let ((store (nlk::home-store-path nlk:*home*)))
      (write-temp-file (nlk::lease-path-for-store store) "{\"pid\":31337,\"port\":42999}")
      (with-lock-holder ((nlk::lock-path-for-store store))
        (is (eql 31337 (nth-value 1 (nlk::store-death-verdict store))) "a process owns this home's store")
        (setf (fake-unit-pid (alexandria:ensure-gethash "nodecode-gateway-elsewhere.service" (fake-systemd-units fake) (make-fake-unit))) 31337)
        (is-present (fact (first (nle::gateway-units-facts))) "with the other unit running it"
          (is (search "keep nodecode-gateway-elsewhere.service" (nle::health-fact-remedy fact)) "that one is kept")
          (is (search (format nil "disable --now ~a" own) (nle::health-fact-remedy fact)) "and the home's own name is the extra"))))))

(deftest gateway-off-goes-before-its-process-and-an-cell-never-undoes-it ()
  (with-scripted-systemd (fake)
    (nlk:gateway-on :program +test-binary+)
    (setf (fake-systemd-calls fake) '())
    (let ((state (nlk:gateway-off)))
      (is (null state.installed) "the unit is gone")
      (is (nlk:gateway-state-off state) "and the home remembers the operator said off"))
    (is (null (probe-file (nlk:gateway-unit-path))))
    (is (eq nil fake.stop-saw-file))
    (let ((verbs (unit-verbs fake)))
      (is (< (position "disable" verbs :test #'equal) (position "stop" verbs :test #'equal))))
    (setf (fake-systemd-calls fake) '())
    (is (eq :off (nlk:gateway-on :auto t :program +test-binary+)))
    (is (not (member "enable" (unit-verbs fake) :test #'equal)))
    (is (nlk:gateway-state-p (nlk:gateway-on :program +test-binary+)) "the operator's on does")
    (is (not (nlk:gateway-off-p)) "and clears the note")
    (setf (fake-systemd-calls fake) '())
    (is (nlk:gateway-state-p (nlk:gateway-on :auto t :program +test-binary+)))
    (is (not (member "enable" (unit-verbs fake) :test #'equal)))))

(deftest gateway-restart-moves-a-changed-unit-first (with-scripted-systemd (fake))
  (is (search "is off" (refusal-text nlk:gateway-error (nlk:gateway-restart :program "/a/nodecode"))))
  (nlk:gateway-on :program "/a/nodecode")
  (setf (fake-systemd-calls fake) '())
  (nlk:gateway-restart :program "/b/nodecode")
  (is (search "ExecStart=\"/b/nodecode\" gateway run" (uiop:read-file-string (nlk:gateway-unit-path))))
  (let ((verbs (unit-verbs fake)))
    (is (member "daemon-reload" verbs :test #'equal))
    (is (member "restart" verbs :test #'equal))))

(deftest systemd-watches-only-an-orphan-and-keeps-unit-command-order (with-scripted-systemd (fake))
  (nlk:gateway-on :program +test-binary+)
  (let ((orphan nil) (seen nil))
    (with-stubbed-fdefinitions
        ((nlk::stopped-organism (state) (values 12345 orphan))
         (nlk::call-ending-a-stuck-organism (pid home thunk &key signal-first)
           (push (list pid (and signal-first t)) seen) (funcall thunk)))
      (setf (fake-systemd-calls fake) nil)
      (nlk:gateway-restart :program "/opt/nodecode/next/nodecode")
      (is (equal '("daemon-reload" "restart") (remove "show" (unit-verbs fake) :test #'equal)))
      (setf orphan t (fake-systemd-calls fake) nil)
      (nlk:gateway-off)
      (is (equal '("disable" "stop" "daemon-reload" "reset-failed")
                 (remove "show" (unit-verbs fake) :test #'equal)))
      (is (equal '((nil t) (12345 t)) (reverse seen))))))

(deftest gateway-off-does-everything-before-its-stop ()
  ;; A stop asked from inside the gateway (its own page's off, a forced off
  ;; from its tool shell) ends the asking process with it: whatever came after
  ;; the stop never ran, the operator's off was never written down, and the
  ;; next shell's cell turned the gateway straight back on.
  (with-scripted-systemd (fake)
    (nlk:gateway-on :program +test-binary+)
    (setf (fake-systemd-calls fake) '())
    (nlk:gateway-off)
    (is (eq t fake.stop-saw-off) "the off is written before the stop")
    (is (nlk:gateway-off-p) "and stays")))

#-win32
(deftest a-gateway-this-process-descends-from-is-one-it-runs-inside ()
  (is (member (sb-posix:getppid) (nlk::process-lineage)) "the lineage climbs past this process")
  (is (nlk::inside-gateway-p (nlk::make-gateway-state :main-pid (sb-posix:getppid))) "an ancestor's gateway holds it")
  (is (not (nlk::inside-gateway-p (nlk::make-gateway-state :main-pid nil))) "no process, nothing to sit inside")
  #+linux
  (let ((own (nlk::process-cgroup)))
    (is own "Linux names this process's cgroup")
    (is (nlk::inside-gateway-p (nlk::make-gateway-state :cgroup own)) "under systemd the unit's group decides")
    (is (not (nlk::inside-gateway-p (nlk::make-gateway-state :cgroup "/user.slice/elsewhere/x.service" :main-pid (sb-posix:getppid)))) "the group, not the lineage")))

(deftest a-restart-keeps-the-trees-a-shell-left-in-the-group-and-ends-the-images-own ()
  ;; 2026-11-06: an update's restart exited the gateway, and the stop of its
  ;; unit SIGKILLed the keeper an agent had started with `setsid nohup ... &'.
  ;; A tree whose root's parent is outside the group is one a shell left: it
  ;; moves to a scope. MAIN's own children stay, and end with it.
  (let ((table '((100 . 1) (101 . 100) (102 . 101)
                 (200 . 2066) (201 . 200) (202 . 201)
                 (300 . 1))))
    (is (equal '((200 201 202) (300)) (nlk::detached-trees table 100)) "each detached root with what descends from it; the image's tree is not one")
    (is (null (nlk::detached-trees '((100 . 1) (101 . 100)) 100)) "the image and its children alone: nothing to keep"))
  (is (equal "kept 1 job a shell left running out of the stop: python3 (pid 200, 3 processes) in g-job-200.scope; the stop ends sleep (pid 300): no bus"
             (nlk::kept-jobs-text (list (list :scope "g-job-200.scope" :pids '(200 201 202) :command "python3" :kept t)
                                       (list :scope "g-job-300.scope" :pids '(300) :command "sleep" :kept nil :why "no bus")))) "the restart's line names what it kept and what it could not")
  (is (null (nlk::kept-jobs-text '())) "no line when a shell left nothing"))

(deftest gateway-unit-text-sets-oom-policy-continue ()
  (let ((text (nlk::gateway-unit-text :manager :systemd :program "/usr/local/bin/nodecode"
                                      :home #P"/tmp/nodecode-home/" :working-directory #P"/tmp/")))
    (is (search "KillMode=mixed" text) "systemd unit keeps KillMode=mixed")
    (is (search "OOMPolicy=continue" text) "a child's OOM kill does not stop the gateway")))

(deftest an-update-adds-to-an-older-unit-what-it-lacks-and-keeps-the-rest (with-scripted-systemd (fake))
  (let ((path (nlk:gateway-unit-path)) (older nil))
    (flet ((text () (uiop:read-file-string path))
           (without (text) (ppcre:regex-replace "OOMPolicy=continue\\n" text ""))
           (put (text) (nlk::write-file-atomically path text) (setf (fake-systemd-calls fake) '()))
           (look ()
             (with-stubbed-fdefinitions ((nle::start-release-feed () nil)
                                         (nle::refresh-hub-installs (&key apply idle) nil)
                                         (nle::latest-release (&key channel) nil))
               (let ((*error-output* (make-broadcast-stream))) (nle::check-for-update)))))
      (look)
      (is (not (probe-file path)) "a gateway that is off gets no unit")
      (nlk:gateway-on :program +test-binary+)
      (dolist (line nlk::+unit-additions+)
        (is (search (format nil "~%~a~%" line) (text)) "a new unit holds every addition"))
      ;; The unit of a build before the line, its watchdog edited by hand.
      (setf older (ppcre:regex-replace "WatchdogSec=\\d+" (without (text)) "WatchdogSec=90"))
      (put older)
      (look)
      (is (search (format nil "[Service]~%OOMPolicy=continue~%") (text)) "the look adds the line to its section")
      (is (equal older (without (text))) "and every other line stays as it was")
      (is (equal '("daemon-reload") (unit-verbs fake)) "systemd reads it, and the gateway is not restarted")
      (setf (fake-systemd-calls fake) '())
      (look)
      (is (null (unit-verbs fake)) "the next look has nothing to do")
      (dolist (unit (list (format nil "~aOOMPolicy = stop~%" (subseq older 0 (search "[Install]" older)))
                          (subseq older (1+ (position #\Newline older)))))
        (put unit)
        (look)
        (is (equal unit (text)) "an OOMPolicy of the operator's and a unit nodecode did not write stay")
        (is (null (unit-verbs fake)))))))

#+linux
(deftest a-self-update-scans-the-unit-the-manager-names ()
  (let* ((manager "/user.slice/user-1000.slice/user@1000.service")
         (root (concatenate 'string manager "/app.slice/nodecode-gateway-main.service"))
         (leaf (concatenate 'string root "/gateway"))
         (scoped (concatenate 'string manager "/foo.scope/gateway"))
         (self (sb-posix:getpid))
         (nlk::*service-manager* :systemd)
         (own leaf) (answer nil) (asked nil) (scanned nil) (scope nil)
         (nlk::*unit-runner* (lambda (argv)
                               (setf asked argv)
                               (if (eq answer :missing)
                                   (values "" "no systemctl" :missing)
                                   (values answer "" (if (plusp (length answer)) 0 1))))))
    (flet ((names (pid group) (format nil "MainPID=~d~%ControlGroup=~a~%" pid group)))
      (with-stubbed-fdefinitions
          ((nlk::process-cgroup (&optional (each "self"))
             (if (equal each "self") own "/user.slice/kept.scope"))
           (nlk::group-processes (group)
             (setf scanned group)
             (list (cons self 1) (cons 4000001 self) (cons 4000002 1) (cons 4000003 4000002)))
           (nlk::process-command (pid) "sleep")
           (nlk::start-scope (name pids &key slice description)
             (setf scope (list name pids slice))
             (values "" "" 0)))
        (setf answer (names self root))
        (let ((jobs (nlk::keep-shell-jobs)))
          (is (member (nlk::gateway-unit-name) asked :test #'equal) "it asks for this home's own unit")
          (is (equal root scanned) "a gateway in a delegated subgroup scans its whole unit")
          ;; The detached tree alone moves, to a scope beside the unit.
          (is (equal '("nodecode-gateway-main-job-4000002.scope" (4000002 4000003) "app.slice") scope))
          (is (getf (first jobs) :kept) "and is kept"))
        (loop for (group said expected why)
                in (list (list root (names self root) root "without a subgroup it scans the group it always did")
                         (list leaf (names (1+ self) root) leaf "a unit with another main process is not this one's")
                         ;; The slice nearest this group is followed by
                         ;; user@1000.service: read out of the path, the unit
                         ;; would be the whole user manager.
                         (list scoped (names self root) scoped "a unit that does not hold this process is not taken")
                         (list leaf (names self "") leaf "no group named, its own")
                         (list leaf "" leaf "a manager that answers an error, its own")
                         (list leaf :missing leaf "a manager that cannot be asked, its own"))
              do (setf own group answer said scanned nil)
                 (nlk::keep-shell-jobs)
                 (is (equal expected scanned) why))))))

#+linux
(deftest a-restart-asks-the-user-manager-for-a-scope-for-a-detached-job (with-scripted-systemd (fake))
  ;; A real job detached the way an agent does, in this process's own group:
  ;; KEEP-SHELL-JOBS asks for a scope holding it, beside the unit, and never
  ;; for this process. The fake manager moves nothing, so the job is named as
  ;; one the stop would end.
  (let* ((group (nlk::process-cgroup))
         (file (temp-path "job-pid" "txt"))
         (pid nil))
    (when group
      (nlk:with-cleanup ((when pid (ignore-errors (sb-posix:kill pid sb-posix:sigkill)))
                         (ignore-errors (delete-file file)))
        (sb-ext:run-program "/bin/sh" (list "-c" (format nil "setsid sh -c 'echo $$ > ~a; exec sleep 307' </dev/null >/dev/null 2>&1 &"
                                                         (uiop:native-namestring file)))
                            :wait t)
        (loop repeat 200 until (ignore-errors (setf pid (parse-integer (uiop:read-file-string file)))) do (sleep 0.01))
        (is pid "the detached job is running")
        ;; this process's own tree in the group: from the topmost ancestor still in it down
        (let* ((table (nlk::group-processes group))
               (main (loop for each = (sb-posix:getpid) then (cdr (assoc each table))
                           for parent = (cdr (assoc each table))
                           until (or (null parent) (not (assoc parent table)))
                           finally (return each)))
               (jobs (let ((nlk::*keep-wait-seconds* 0.2)) (nlk::keep-shell-jobs :group group :main main)))
               (calls (remove "busctl" (fake-systemd-calls fake) :key #'first :test-not #'string=))
               (job (find pid jobs :key (lambda (job) (first (getf job :pids))))))
          (is job "the detached job is one KEEP-SHELL-JOBS takes")
          (is (notany (lambda (argv) (member (princ-to-string (sb-posix:getpid)) (member "au" argv :test #'string=)
                                             :test #'string=))
                      calls) "never this process, the image's own tree")
          (let ((argv (find-if (lambda (argv) (search (format nil "-job-~d.scope" pid) (format nil "~{~a ~}" argv))) calls)))
            (is argv "a scope named for the job's root is asked for")
            (is (search (list "StartTransientUnit") argv :test #'equal) "by systemd's StartTransientUnit")
            (is (search (list "PIDs" "au" "1" (princ-to-string pid)) argv :test #'equal) "holding the job")
            (is (search (list "--user") argv :test #'equal) "on the user manager the unit runs under"))
          (is (search "still in" (getf job :why)) "a job the manager did not move is said, not claimed kept"))))))

#+linux
(deftest gateway-off-and-restart-refuse-from-inside-the-gateway ()
  ;; 2026-11-03: a scratch script an agent ran from its gateway's tool shell
  ;; inherited that gateway's home, and its cleanup's `gateway off' stopped the
  ;; gateway it ran inside; the stop killed it part way, and the bot stayed down.
  (with-scripted-systemd (fake :cgroup (nlk::process-cgroup))
    (nlk:gateway-on :program +test-binary+)
    (setf (fake-systemd-calls fake) '())
    (let ((text (refusal-text nlk:gateway-error (nlk:gateway-text "off" :command "nodecode gateway"))))
      (is (search "runs inside nodecode-gateway" text) "the refusal names the gateway")
      (is (search "--force stops" text) "and the way past it"))
    (is (equal '("show") (remove-duplicates (unit-verbs fake) :test #'equal)) "systemd was only asked")
    (is (probe-file (nlk:gateway-unit-path)) "the unit stays")
    (is (not (nlk:gateway-off-p)) "and no off is written")
    (is (search "--force restarts" (refusal-text nlk:gateway-error (nlk:gateway-restart :program +test-binary+))) "a restart is refused too")
    (is (not (member "restart" (unit-verbs fake) :test #'equal)))
    (is (search "the gateway restarted" (nlk:gateway-text "restart --force" :command "nodecode gateway")) "forced, it restarts")
    (is (member "restart" (unit-verbs fake) :test #'equal))
    (is (search "the gateway is off" (nlk:gateway-text "off --force" :command "nodecode gateway")) "forced, it stops")
    (is (null (probe-file (nlk:gateway-unit-path))))
    (is (nlk:gateway-off-p))))

(deftest gateway-force-belongs-to-off-and-restart (with-scripted-systemd (fake))
  (nlk:gateway-on :program +test-binary+)
  (is (search "does not take \"--force\"" (refusal-text nlk:gateway-usage-error (nlk:gateway-text "status --force" :command "/gateway"))))
  (is (search "the gateway restarted" (nlk:gateway-text "restart --force" :command "/gateway")))
  (is (search "the gateway is off" (nlk:gateway-text "off --force" :command "/gateway"))))

(deftest gateway-linger-refused-names-the-sudo-that-grants-it ()
  (with-scripted-systemd (fake :linger-allowed nil)
    (let ((state (nlk:gateway-on :program +test-binary+)))
      (is (null state.linger) "logind said no")
      (is (search (format nil "sudo loginctl enable-linger ~a" (nlk::account-name))
                  (nlk:gateway-report state))))))

(deftest gateway-installed-p-reads-one-file-and-asks-nobody (with-scripted-systemd (fake))
  (is (not (nlk:gateway-installed-p)))
  (write-temp-file (nlk:gateway-unit-path) "[Unit]")
  (is (not (nlk:gateway-installed-p)) "a unit nodecode did not write is not the gateway")
  (write-temp-file (nlk:gateway-unit-path) (format nil "# nodecode gateway: /x/~%[Unit]~%"))
  (is (nlk:gateway-installed-p))
  (is (null (fake-systemd-calls fake)) "no process was asked"))

;;; --- the state and its text -----------------------------------------------

(deftest gateway-state-says-why-a-machine-has-none ()
  (let ((state (nlk:gateway-state)))
    (is (not state.supported) "the posture's machine has no unit folder")
    (is (search "no background gateway" state.reason))
    (is (search "unavailable" (nlk:gateway-report state))))
  (with-scripted-systemd (fake :bus nil)
    (let ((state (nlk:gateway-state)))
      (is (not state.supported))
      (is-carrying state.reason "no user manager" "enable-linger")
      (is (search "no user manager"
                  (refusal-text nlk:gateway-error (nlk:gateway-on :program +test-binary+)))))))

(deftest gateway-state-says-why-when-systemctl-answers-nothing (with-scripted-systemd (fake))
  ;; A systemctl that exits 0 and prints nothing -- a stub, a broken install --
  ;; left the state unsupported with no reason, and a cell's keep-running
  ;; refusal ended `... after this shell closes — NIL' (xa-204).
  (setf nlk:*unit-runner* (lambda (argv) (declare (ignore argv)) (values "" "" 0)))
  (let ((state (nlk:gateway-state)))
    (is (not state.supported))
    (is-carrying (text state.reason) "`systemctl --user show " "printed nothing readable"
      ;; and what to do instead, last
      "`nodecode serve'"))
  (is-carrying (text (refusal-text nlk:gateway-error (nlk:gateway-on :program +test-binary+)))
    "printed nothing readable" "`nodecode serve'" (:absent "NIL")))

(deftest gateway-report-says-where-it-stands ()
  (labels ((state (&rest fields)
             (apply #'nlk::make-gateway-state :unit "nodecode-gateway.service" :supported t fields))
           (says (text needle) (and (search needle text) t))
           (reports (needle &rest fields)
             (says (nlk:gateway-report (apply #'state fields)) needle)))
    (let ((serving (nlk:gateway-report
                    (state :installed :ours :enabled t :active "active" :sub "running"
                           :main-pid 42 :owner-pid 42 :owner-port 9100 :linger t)
                    :live (list :version "0.0.1+abc" :started-at (- (nlk::unix-now) 7260)
                                :notices '("discord: running, connected")))))
      (is (says serving "on — serving: pid 42, port 9100, up 2h 1m, build 0.0.1+abc"))
      (is (says serving "starts at every login, and keeps running after you log out"))
      (is (says serving "standing  discord: running, connected") "the board, while it serves"))
    (is (reports "waiting: pid 7 runs the organism now"
                 :installed :ours :enabled t :active "active" :main-pid 42 :owner-pid 7))
    (is (reports "on — starting (pid 42)" :installed :ours :enabled t :active "active" :main-pid 42))
    ;; A slash command's verbs are its rows, never words to type; the command
    ;; line's are its words.
    (let ((failed (state :installed :ours :enabled t :active "failed" :result "exit-code")))
      (is (says (nlk:gateway-report failed :command "/gateway")
                "on, but it failed (exit-code) — its log in /gateway says why"))
      (is (says (nlk:gateway-report failed :command "nodecode gateway")
                "on, but it failed (exit-code) — `nodecode gateway logs` says why")))
    (is (reports "restarting after it exited"
                 :installed :ours :enabled t :active "activating" :sub "auto-restart"))
    (is (reports "does not start at login" :installed :ours :enabled nil :active "active"))
    (is (reports "off — nothing keeps this organism running"))
    (is (reports "(you turned it off)" :off t))))

(deftest gateway-text-reads-its-verbs-and-refuses-the-rest ()
  (let ((help (nlk:gateway-text "help" :command "nodecode gateway")))
    (is (search "usage: nodecode gateway [VERB]" help))
    (dolist (verb '("status" "on" "off" "restart" "logs" "run"))
      (is (search (format nil "  ~a" verb) help) (format nil "help lists ~a" verb))))
  (is (search "usage: /gateway on" (nlk:gateway-text "help on" :command "/gateway")))
  (is (search "usage: /gateway logs [--follow]" (nlk:gateway-text '("logs" "--help") :command "/gateway")))
  (flet ((refusal (words)
           (refusal-text nlk:gateway-usage-error (nlk:gateway-text words :command "/gateway"))))
    (is (search "Did you mean \"on\"" (refusal "onn")) "a typo names the nearest verb")
    (is (search "does not take" (refusal "on now")))
    (is (search "--follow is the command line's" (refusal "logs --follow")))
    (is (search "run is the command line's own" (refusal "run"))))
  (is (search "unavailable" (nlk:gateway-text "" :command "/gateway")) "with no verb, the state")
  (with-scripted-systemd (fake)
    (let ((text (with-stubbed-fdefinition (nlk:organism-binary () +test-binary+)
                  (nlk:gateway-text "on" :command "/gateway"
                                    :live (lambda (state) (declare (ignore state))
                                            (list :version "v9" :notices '("telegram: running")))))))
      (is (uiop:string-prefix-p "the gateway is on" text))
      (is (search "on — starting (pid 4242)" text)))
    (is (search "serving store" (nlk:gateway-text "logs" :command "/gateway")) "the journal's lines")
    (is (uiop:string-prefix-p "the gateway is off" (nlk:gateway-text "off" :command "/gateway")))))

;;; --- beside the gateway: the binary it runs, the profile it serves ----------

#-win32
(deftest organism-binary-prefers-the-installers-current-link ()
  ;; install.sh lays a release out as <root>/<version>/nodecode beside a
  ;; <root>/current link: a unit or a wrapper that names the link runs the
  ;; next update's build on its next start.
  (let* ((root (nlk:home "install/"))
         (binary (merge-pathnames "v1/nodecode" root))
         (current (uiop:native-namestring (merge-pathnames "current/nodecode" root)))
         (loose (merge-pathnames "elsewhere/nodecode" (nlk:home "loose/"))))
    (flet ((from (origin) (let ((nlk::*image-origin* origin)) (nlk:organism-binary))))
      (write-temp-file binary "#!/bin/sh")
      (write-temp-file (merge-pathnames "v2/nodecode" root) "#!/bin/sh")
      (nlk:make-symlink (merge-pathnames "v1/" root) (merge-pathnames "current" root))
      (is (equal current (from binary)))
      ;; The link has moved on to v1 while this process still runs v2 -- an
      ;; update's restart rewrites the unit from inside the build it is
      ;; leaving -- and the answer is still the link: the unit must not pin
      ;; the folder being left.
      (is (equal current (from (merge-pathnames "v2/nodecode" root))))
      ;; No `current' beside the folder: not the installer's layout, the binary itself.
      (write-temp-file loose "#!/bin/sh")
      (is (equal (uiop:native-namestring loose) (from loose)))
      (is (null (from (merge-pathnames "v1/sbcl" root))) "not a nodecode executable, no binary"))))

#+linux
(deftest gateway-process-p-reads-the-command-line ()
  (is (not (nlk:gateway-process-p (sb-posix:getpid))) "this image is not a gateway")
  (let ((process (sb-ext:run-program "/bin/sh" '("-c" "sleep 30; true" "gateway" "run")
                                     :wait nil)))
    (nlk:with-cleanup ((ignore-errors (sb-ext:process-kill process 9))
                       (ignore-errors (sb-ext:process-wait process)))
      ;; RUN-PROGRAM answers once it has forked, before the child's exec lands:
      ;; until then /proc/PID/cmdline is the parent's argv or empty. Ask until
      ;; the exec is in, as a gateway's own pid is only ever read long after.
      (is (nlk:wait-until (lambda () (nlk:gateway-process-p (sb-ext:process-pid process)))
                          (nlk:deadline-after 5))))))

(deftest profile-delete-takes-its-gateway-with-it (with-scripted-systemd (fake))
  (nlk:profile-create "coder")
  (let* ((home (nlk:profile-home "coder"))
         (path (nlk:gateway-unit-path home)))
    (nlk:gateway-on :home home :program +test-binary+)
    (is (probe-file path) "the profile's own unit")
    (is (equal "nodecode-gateway-coder.service" (file-namestring path)))
    (nlk:profile-delete "coder")
    (is (null (probe-file path)) "the unit went with the home")
    (is (member "disable" (unit-verbs fake) :test #'equal))
    (is (not (uiop:directory-exists-p home)))))

;;; --- launchd: the same verbs on macOS -----------------------------------------
;;; WITH-SCRIPTED-LAUNCHD is the macOS twin of WITH-SCRIPTED-SYSTEMD: the
;;; LaunchAgents folder under the scratch home, the manager set to :LAUNCHD,
;;; and a FAKE-LAUNCHD answering launchctl — print, enable, bootstrap,
;;; bootout, kickstart in the account's gui domain — and tail for the log.

(defstruct fake-agent
  (loaded nil)
  (running nil)
  (pid nil))

(defstruct fake-launchd
  (agents (make-hash-table :test #'equal))
  (calls '())
  (bootstrap-saw-file :unasked))

(nlk:access (agent fake-agent))

(defun fake-agent-record (fake label)
  (alexandria:ensure-gethash label (fake-launchd-agents fake) (make-fake-agent)))

(defun fake-launchctl (fake arguments)
  "launchctl ARGUMENTS against FAKE, in this account's gui domain."
  (let* ((verb (first arguments))
         (domain (nlk::launchd-domain))
         (target (find-if (lambda (word) (uiop:string-prefix-p (concatenate 'string domain "/") word))
                          (rest arguments)))
         (label (and target (subseq target (1+ (length domain)))))
         (agent (and label (fake-agent-record fake label))))
    (flet ((not-found ()
             (values "" (format nil "Could not find service ~s in domain for uid: 501" label) 113)))
      (nlk:dispatch verb string=
        ("print" (if (and agent agent.loaded)
                     (values (format nil "~a = {~%	active count = 1~%	state = ~:[not running~;running~]~%~@[	pid = ~d~%~]	last exit code = 0~%}~%"
                                     target agent.running (and agent.running agent.pid))
                             "" 0)
                     (not-found)))
        ("enable" (values "" "" 0))
        ("bootstrap" (let* ((path (third arguments))
                            (agent (fake-agent-record fake (pathname-name (pathname path)))))
                       (setf (fake-launchd-bootstrap-saw-file fake) (and (probe-file path) t))
                       (cond ((not (probe-file path))
                              (values "" "Bootstrap failed: 2: No such file or directory" 5))
                             (agent.loaded
                              (values "" "Bootstrap failed: 5: Input/output error" 5))
                             (t (setf agent.loaded t agent.running t agent.pid 4242)
                                (values "" "" 0)))))
        ("bootout" (cond ((and agent agent.loaded)
                          (setf agent.loaded nil agent.running nil agent.pid nil)
                          (values "" "" 0))
                         (t (values "" "Boot-out failed: 3: No such process" 3))))
        ("kickstart" (cond ((and agent agent.loaded)
                            (setf agent.running t
                                  agent.pid (if (member "-k" arguments :test #'string=)
                                                4243
                                                (or agent.pid 4242)))
                            (values "" "" 0))
                           (t (not-found))))
        (t (values "" (format nil "Unrecognized subcommand: ~a" verb) 64))))))

(defparameter +test-launcher-bytes+ "the launcher this build carries"
  "What the scripted launchd's shipped launcher holds.")

(defmacro with-scripted-launchd ((fake &rest options) &body body)
  "BODY with the LaunchAgents folder under this test's scratch home, the
manager set to launchd and *UNIT-RUNNER* answering from FAKE, a
FAKE-LAUNCHD made from OPTIONS."
  `(let ((,fake (make-fake-launchd ,@options)))
     (declare (ignorable ,fake))
     (write-temp-file (nlk:home "shipped/nodecode-launcher") +test-launcher-bytes+)
     (setf nlk:*service-manager* :launchd
           nlk:*unit-directory* (nlk:home "Library/LaunchAgents/")
           nlk::*shipped-launcher* (nlk:home "shipped/nodecode-launcher")
           nlk:*unit-runner*
           (lambda (argv)
             (setf (fake-launchd-calls ,fake) (append (fake-launchd-calls ,fake) (list argv)))
             (let ((program (first argv)))
               (cond ((string= program "launchctl") (fake-launchctl ,fake (rest argv)))
                     ;; the launcher's one child: the organism, a thousand pids on.
                     ;; Asked without -a it answers nothing, as macOS's pgrep
                     ;; answers the child that asks after itself.
                     ((string= program "pgrep")
                      (let ((pid (parse-integer (second (member "-P" argv :test #'string=)))))
                        (if (and (member "-a" argv :test #'string=)
                                 (find pid (alexandria:hash-table-values (fake-launchd-agents ,fake))
                                       :key #'fake-agent-pid))
                            (values (format nil "~d~%" (+ pid 1000)) "" 0)
                            (values "" "" 1))))
                     ((string= program "tail")
                      (let ((path (car (last argv))))
                        (if (probe-file path)
                            (values (uiop:read-file-string path) "" 0)
                            (values "" (format nil "tail: ~a: No such file or directory" path) 1))))
                     (t (values "" (format nil "Couldn't find executable ~s" program) :missing))))))
     ,@body))

(defun agent-verbs (fake)
  "The launchctl verbs FAKE was handed, in order."
  (loop for argv in (fake-launchd-calls fake)
        when (equal (first argv) "launchctl") collect (second argv)))

(deftest launchd-names-the-agent-plainly (with-scripted-launchd (fake))
  (let ((coder (nlk:profile-home "coder")))
    (is (equal "nodecode-gateway" (nlk:gateway-unit-name (nlk:default-home))))
    (is (equal "nodecode-gateway-coder" (nlk:gateway-unit-name coder)))
    (is (equal "nodecode-gateway-coder.plist" (file-namestring (nlk:gateway-unit-path coder))))
    (is (equal "nodecode-gateway-coder.log" (file-namestring (nlk:gateway-log-path coder))))
    (is (search "Library/Logs/nodecode/" (namestring (nlk:gateway-log-path))))))

(deftest launchd-finds-the-agent-that-already-serves-the-home (with-scripted-launchd (fake))
  (write-gateway-unit "nodecode-gateway-elsewhere" (uiop:native-namestring nlk:*home*))
  (is (equal "nodecode-gateway-elsewhere" (nlk:gateway-unit-name)) "the agent that names the home is its gateway")
  (is (equal "nodecode-gateway-elsewhere.plist" (file-namestring (nlk:gateway-unit-path))) "its file")
  (is (nlk:gateway-installed-p) "so the gateway reads as on")
  (write-gateway-unit "nodecode-gateway-other" (uiop:native-namestring nlk:*home*))
  (is (equal "nodecode-gateway-elsewhere" (nlk:gateway-unit-name)) "a second agent beside it changes nothing")
  (is-present (fact (first (nle::gateway-units-facts))) "but the doctor names it"
    (is (search "nodecode-gateway-other" (nle::health-fact-detail fact)) "as the extra")
    (is (search "launchctl bootout" (nle::health-fact-remedy fact)) "with launchctl's remedy")))

(deftest launchd-agent-text-is-a-plist-naming-the-home (with-scripted-launchd (fake))
  (is-carrying (text (nlk:gateway-unit-text :manager :launchd :home #p"/tmp/h--x/"
                                            :program "/opt/node <code>/nodecode&x"
                                            :path "/usr/bin:/bin"
                                            :user-home (namestring (nlk::account-home))))
    (is (uiop:string-prefix-p "<?xml version=\"1.0\" encoding=\"UTF-8\"?>" text))
    (is (search (format nil "~%<!-- nodecode gateway: /tmp/h- -x/ -->~%") text))
    (let ((path (nlk:home "agent.plist")))
      (write-temp-file path text)
      (is (eq :ours (nlk::unit-file-owner path)) "which is what makes the file ours"))
    ("<key>Label</key><string>nodecode-gateway-" "the label")
    (is (search (format nil "<array>~%    <string>~a</string>~%    <string>/opt/node &lt;code&gt;/nodecode&amp;x</string>~%    <string>gateway</string>~%    <string>run</string>"
                        (uiop:native-namestring (nlk::gateway-launcher-path)))
                text) "launchd runs the launcher, and the launcher the program, XML-escaped")
    (is (search "/Library/Application Support/nodecode/launcher/1/nodecode"
                (uiop:native-namestring (nlk::gateway-launcher-path))) "one launcher for the account")
    ("<key>NODECODE_HOME</key><string>/tmp/h--x</string>" "the home pinned")
    ("<key>PATH</key><string>/usr/bin:/bin</string>" "the PATH of whoever turned it on")
    (:absent "<key>HOME</key>" "the account's own home is not carried")
    ("<key>RunAtLoad</key><true/>" "starts at login")
    ("<key>KeepAlive</key><true/>" "and comes back from any exit")
    ("<key>StandardOutPath</key><string>" "its log file, since launchd keeps no journal")
    "Library/Logs/nodecode/nodecode-gateway-")
  (is-carrying (text (nlk:gateway-unit-text :manager :launchd :home #p"/tmp/h/" :program "/n/nodecode"
                                            :path "" :user-home "/scratch/h"
                                            :carried '(("XDG_CONFIG_HOME" . "/scratch/h/.config"))))
    ("<key>HOME</key><string>/scratch/h</string>" "a HOME that is not the account's rides along")
    ("<key>XDG_CONFIG_HOME</key><string>/scratch/h/.config</string>"
     "and so does the folder the shell that turned it on had")
    ("<key>WorkingDirectory</key><string>/scratch/h</string>" "and it runs there")))

(deftest launchd-gateway-on-writes-the-agent-and-bootstraps-it (with-scripted-launchd (fake))
  (let ((state (nlk:gateway-on :program +test-binary+)))
    (is (equal (concatenate 'string (nlk:gateway-label) ".plist") (file-namestring state.file)))
    (is (uiop:string-prefix-p (namestring (nlk:home "Library/LaunchAgents/"))
                              (namestring state.file)))
    ;; The scratch home is neither the default home nor a profile, so its
    ;; label carries the digest suffix; the point is the shape.
    (is-shape state (.supported is "macOS has a background gateway") (.active "active")
      (.installed eq :ours "the agent is ours") (.sub "running")
      (.unit (nlk:gateway-label) "named plainly, as launchd names it")
      (.main-pid eql 5242 "the organism: the launcher's child, not the agent's own pid")
      (.enabled is "starts at login") (.linger null "and there is no linger to ask for"))
    (is (equal +test-launcher-bytes+ (uiop:read-file-string (nlk::gateway-launcher-path))) "installed")
    (is (search '("enable" "bootstrap" "kickstart") (agent-verbs fake) :test #'equal))
    (is (not (member "loginctl" (fake-launchd-calls fake) :key #'first :test #'equal)))
    (is (eq t (fake-launchd-bootstrap-saw-file fake)) "the file was there when launchd read it")
    (is (uiop:directory-exists-p (nlk:home "Library/Logs/nodecode/")))
    (let ((report (nlk:gateway-report state :command "/gateway")))
      (is (search "on — starting (pid 5242)" report))
      (is (search "stops when you log out" report) "an agent lives in the login session")
      (is (not (search "loginctl" report)) "and no sudo is offered")
      (is (search (format nil "agent    ~a" (nlk:gateway-label)) report) "the row names the agent")))
  (is (equal 1 (count "bootstrap" (agent-verbs fake) :test #'equal)))
  (nlk:gateway-on :program +test-binary+)
  (is (equal 1 (count "bootstrap" (agent-verbs fake) :test #'equal)))
  (write-temp-file nlk::*shipped-launcher* "the next build's launcher")
  (nlk:gateway-on :program "/opt/nodecode/v2/nodecode")
  ;; never rewritten after: the operator's folder grants are held against its bytes
  (is (equal +test-launcher-bytes+ (uiop:read-file-string (nlk::gateway-launcher-path))))
  (is (search '("bootout" "enable" "bootstrap")
              (remove "print" (agent-verbs fake) :test #'equal) :test #'equal))
  (is (search "/opt/nodecode/v2/nodecode" (uiop:read-file-string (nlk:gateway-unit-path)))))

(deftest launchd-gateway-on-refuses-a-build-with-no-launcher (with-scripted-launchd (fake))
  (setf nlk::*shipped-launcher* nil)
  (is-carrying (refusal (refusal-text nlk:gateway-error (nlk:gateway-on :program +test-binary+)))
    ("carries no gateway launcher" "saying what is missing"))
  (is (null (probe-file (nlk:gateway-unit-path))) "and no agent names a launcher that is not there")
  (is (not (member "bootstrap" (agent-verbs fake) :test #'equal))))

(deftest launchd-gateway-off-boots-the-agent-out-file-first (with-scripted-launchd (fake))
  (nlk:gateway-on :program +test-binary+)
  (let* ((file (nlk:gateway-unit-path))
         (state (nlk:gateway-off)))
    (is (null (probe-file file)) "the agent file is gone")
    (is (member "bootout" (agent-verbs fake) :test #'equal) "and launchd was told")
    (is-shape state (.installed null) (.active "inactive"))
    (is (nlk:gateway-off-p) "the operator's off is remembered")
    (is (uiop:string-prefix-p "off (you turned it off)" (nlk::gateway-summary state)))))

;; WorkingDirectory= is a systemd unit's, and systemd is Linux's.
#-win32
(deftest a-gateway-keeps-its-units-folder-and-never-starts-in-a-home (with-scripted-systemd (fake))
  ;; A `gateway restart' run from inside one profile's home rewrote six other
  ;; profiles' units to run there: their lanes' tools then wrote into that
  ;; home and every checkpoint staged it.
  (flet ((folder () (ppcre:register-groups-bind (path)
                            ("(?m)^WorkingDirectory=(.*)$" (uiop:read-file-string (nlk:gateway-unit-path)))
                          path))
         (bare (path) (string-right-trim "/" (uiop:native-namestring path))))
    (with-temp-directory (own "own-folder")
      (with-temp-directory (other "other-home")
        (write-temp-file (merge-pathnames "history.db" other))
        (uiop:with-current-directory (own)
          (nlk:gateway-on :program +test-binary+))
        (is (equal (bare own) (folder)) "a new unit runs where it was turned on")
        (uiop:with-current-directory (other)
          (nlk:gateway-restart :program "/b/nodecode"))
        (is (search "/b/nodecode" (uiop:read-file-string (nlk:gateway-unit-path))) "the restart rewrote the unit")
        (is (equal (bare own) (folder)) "and kept its folder, wherever it was run from")
        (nlk:gateway-off)
        (uiop:with-current-directory (other)
          (nlk:gateway-on :program +test-binary+))
        (is (equal (bare (or (nlk::account-home) (user-homedir-pathname))) (folder)) "a unit turned on from inside a nodecode home runs in the account's home folder")))))

(deftest launchd-gateway-restart-kickstarts-or-reloads (with-scripted-launchd (fake))
  (nlk:gateway-on :program +test-binary+)
  (setf (fake-launchd-calls fake) '())
  (nlk:gateway-restart :program +test-binary+)
  (is (equal '("kickstart") (remove "print" (agent-verbs fake) :test #'equal)))
  (is (member "-k" (find "kickstart" (fake-launchd-calls fake) :key #'second :test #'equal)
              :test #'equal))
  (setf (fake-launchd-calls fake) '())
  (let ((state (nlk:gateway-restart :program "/opt/nodecode/v2/nodecode")))
    (is (equal '("bootout" "bootstrap") (remove "print" (agent-verbs fake) :test #'equal)))
    (is (search "/opt/nodecode/v2/nodecode"
                (uiop:read-file-string state.file))))
  (nlk:gateway-off)
  (is (signals-error nlk:gateway-error (nlk:gateway-restart :program +test-binary+))))

(deftest launchd-reloads-and-watches-the-organism-without-replacing-its-launcher (with-scripted-launchd (fake))
  (nlk:gateway-on :program +test-binary+)
  (let ((orphan nil) (seen nil) (deadlines nil))
    (with-stubbed-fdefinitions
        ((nlk::stopped-organism (state) (values 12345 orphan))
         (nlk::call-ending-a-stuck-organism (pid home thunk &key signal-first)
           (push (list pid (and signal-first t)) seen) (funcall thunk))
         (nlk::boot-out-agent (label &key (seconds 10))
           (push seconds deadlines) (funcall original label :seconds seconds)))
      (setf (fake-launchd-calls fake) nil)
      (nlk:gateway-on :program "/opt/nodecode/next/nodecode")
      (is (equal '("bootout" "enable" "bootstrap" "kickstart")
                 (remove "print" (agent-verbs fake) :test #'equal)))
      (setf orphan t (fake-launchd-calls fake) nil)
      (nlk:gateway-restart :program nil)
      (is (equal '("kickstart") (remove "print" (agent-verbs fake) :test #'equal)))
      (is (equal (list "launchctl" "kickstart" "-k" (nlk::launchd-target (nlk:gateway-unit-name)))
                 (find "kickstart" (fake-launchd-calls fake) :key #'second :test #'equal)))
      (is (equal '((12345 nil) (12345 t)) (reverse seen)))
      (is (equal (list (max 10 (+ nlk::*gateway-stop-seconds* 5))) deadlines)))))

(deftest launchd-gateway-logs-read-the-agents-log-file (with-scripted-launchd (fake))
  (nlk:gateway-on :program +test-binary+)
  (is (search "has written no log yet" (nlk:gateway-log-text)) "no file, no log")
  (write-temp-file (nlk:gateway-log-path) (format nil "serving store /x on port 4~%"))
  (is (search "serving store" (nlk:gateway-log-text)) "the file's lines")
  (is (equal (list "tail" "-n" "60" "-f" (uiop:native-namestring (nlk:gateway-log-path)))
             (nlk:gateway-log-argv :follow t))))

(deftest launchd-gateway-start-kickstarts-for-the-reconnect-rung (with-scripted-launchd (fake))
  (nlk:gateway-on :program +test-binary+)
  (setf (fake-launchd-calls fake) '())
  (is (nlk:gateway-start) "launchd took the job")
  (is (equal (list "launchctl" "kickstart" (format nil "~a/~a" (nlk::launchd-domain) (nlk:gateway-label)))
             (nlk:gateway-start-argv))))

(deftest launchd-gateway-refuses-with-launchds-answer (with-scripted-launchd (fake))
  (setf nlk:*unit-runner*
        (lambda (argv)
          (if (equal (second argv) "print")
              (values "" "Could not find service" 113)
              (values "" "Bootstrap failed: 125: Domain does not support specified action" 125))))
  ;; A domain that will not take the agent is a refusal:
  (is-carrying (refusal (refusal-text nlk:gateway-error (nlk:gateway-on :program +test-binary+)))
    ("launchctl bootstrap" "naming the call")
    ("Domain does not support" "and quoting launchd")))

(deftest launchd-unit-text-of-a-manager-with-no-arm-is-refused (let ((nlk:*service-manager* nil)))
  (is (signals-error error (nlk:gateway-unit-text :home #p"/tmp/h/" :program "/n/nodecode"))))

(deftest gateway-by-default-is-a-named-homes-own ()
  (is (nlk:gateway-by-default-p (nlk:default-home)) "the default home's gateway comes on by itself")
  (is (nlk:gateway-by-default-p (nlk:profile-home "coder")) "and a named profile's")
  (is (not (nlk:gateway-by-default-p #p"/srv/a/agent/")) "a folder $NODECODE_HOME names is the operator's to turn on"))

(deftest watchdog-window-requires-systemds-arming-not-just-a-notify-socket ()
  #+linux
  (let ((socket "fixture-notify") (usec "30000000") (pid nil))
    (with-stubbed-fdefinition (uiop:getenv (name)
                               (cond ((equal name "NOTIFY_SOCKET") socket)
                                     ((equal name "WATCHDOG_USEC") usec)
                                     ((equal name "WATCHDOG_PID") pid)))
      (is (= 30 (nlk::systemd-watchdog-window)) "a systemd watchdog with no pid restriction is armed")
      (setf pid (princ-to-string (sb-posix:getpid)) usec "1500000")
      (is (= 1.5 (nlk::systemd-watchdog-window)) "its actual window drives the cadence")
      (setf pid (princ-to-string (1+ (sb-posix:getpid))))
      (is (null (nlk::systemd-watchdog-window)) "another process is not this watchdog owner")
      (setf pid nil usec nil)
      (is (null (nlk::systemd-watchdog-window)) "a notification socket alone is not supervision")
      (dolist (bad '("0" "-1" "30000000junk" ""))
        (setf usec bad)
        (is (null (nlk::systemd-watchdog-window)) "invalid arming is refused"))
      (setf usec "30000000" socket nil)
      (is (null (nlk::systemd-watchdog-window)) "without a socket there is no watchdog to notify"))))

;;; A gateway that holds its store and its port and answers nothing --
;;; frozen, wedged, stopped -- read `on - serving' (2026-12-02, macOS).

(deftest gateway-report-says-a-silent-gateway-is-not-answering ()
  (let ((state (nlk::make-gateway-state :unit "nodecode-gateway.service" :supported t
                                        :installed :ours :enabled t :active "active"
                                        :sub "running" :main-pid 42 :owner-pid 42
                                        :owner-port 9100 :linger t)))
    (is-carrying (text (nlk:gateway-report state :live '(:unanswered 3)
                                                 :command "nodecode gateway"))
      "on, not responding: pid 42, port 9100 - run nodecode gateway restart"
      (:absent "serving") (:absent "not answering") (:absent "holds") (:absent "ends it"))
    (is-carrying (text (nlk:gateway-report state :live '(:unanswered 3)
                                                 :command "nodecode -p work gateway"))
      "on, not responding: pid 42, port 9100 - run nodecode -p work gateway restart")
    (is-carrying (text (nlk:gateway-report state :live '(:unanswered 3)
                                                 :command "/gateway"))
      "on, not responding: pid 42, port 9100 - restart in /gateway"))
  (is (equal "nodecode gateway" (nlk:gateway-command-name (nlk::default-home))) "default home omits -p")
  (let ((profile-dir (merge-pathnames "work/" nlk::*profiles-directory*)))
    (is (equal "nodecode -p work gateway" (nlk:gateway-command-name profile-dir)) "named profile includes -p NAME")))

(deftest gateway-live-facts-of-a-silent-gateway-say-so ()
  (multiple-value-bind (listener port) (silent-listener)
    (unwind-protect
         (let ((started (get-internal-real-time))
               (facts (nle::gateway-live-facts
                       (nlk::make-gateway-state :owner-pid 42 :owner-port port))))
           (is (equal '(:unanswered 3) facts) "a port that takes the connect and answers nothing")
           (is (< (/ (- (get-internal-real-time) started) internal-time-units-per-second) 8) "in a moment, not half a minute"))
      (usocket:socket-close listener))))

#-win32
(deftest launchd-restart-and-off-end-an-organism-that-does-not-stop
    (with-scripted-launchd (fake))
  ;; launchd's stop reaches the launcher, which hands it on; an organism that
  ;; cannot take it outlived the launcher's kill holding the store, and
  ;; `gateway restart' said the gateway restarted. A sleeping child stands in
  ;; for it: it ignores nothing, it is simply never told.
  (flet ((stuck-organism ()
           (sb-ext:run-program "/bin/sleep" '("600") :wait nil)))
    (nlk:gateway-on :program +test-binary+)
    (dolist (stop (list (lambda () (nlk:gateway-restart :program +test-binary+))
                        (lambda () (nlk:gateway-off))))
      (let ((organism (stuck-organism))
            (nlk::*gateway-stop-seconds* 1))
        (unwind-protect
             (let ((pid (sb-ext:process-pid organism)))
               ;; the scripted launcher's child, its organism, is a thousand pids on
               (loop for agent being the hash-values of (fake-launchd-agents fake)
                     do (setf (fake-agent-pid agent) (- pid 1000)))
               (with-stubbed-fdefinition (nlk::store-death-verdict (path)
                                          (if (sb-ext:process-alive-p organism)
                                              (values :live pid 9100)
                                              (values :clean-shutdown nil nil)))
                 (let ((said (with-output-to-string (*error-output*)
                               (funcall stop))))
                   (nlk:wait-until (lambda () (not (sb-ext:process-alive-p organism)))
                                   (nlk:deadline-after 3) 0.05)
                   (is (not (sb-ext:process-alive-p organism)) "the organism that held the store past the stop is ended")
                   (is (search (format nil "pid ~d did not stop after 1s (killed)" pid) said) "and the stop says so"))))
          (when (sb-ext:process-alive-p organism)
            (sb-ext:process-kill organism 9))
          (sb-ext:process-wait organism))))))

(deftest timer-callbacks-reuse-bounded-worker-pool ()
  (let ((count 0)
        (lock (bt2:make-lock :name "timer-pool-test"))
        (seen-threads (make-hash-table :test #'eq)))
    (unwind-protect
         (progn
           (dotimes (i 12)
             (nlk::thread-timer
              (lambda ()
                (bt2:with-lock-held (lock)
                  (setf (gethash sb-thread:*current-thread* seen-threads) t)
                  (incf count)))
              "pool-test" 0.01))
           (is (nlk:wait-until (lambda () (bt2:with-lock-held (lock) (= count 12))) (nlk:deadline-after 5) 0.01) "all 12 timer callbacks ran")
           (is (<= (hash-table-count seen-threads) nlk::*timer-worker-count*) "12 callbacks reused bounded timer worker pool"))
      (nlk::stop-timer-scheduler))))

(deftest timer-worker-pool-grows-past-blocked-callbacks ()
  (let ((gate-lock (bt2:make-lock :name "timer-starve-gate"))
        (gate-cv (bt2:make-condition-variable :name "timer-starve-gate"))
        (release nil)
        (blocked 0)
        (urgent-ran nil))
    (unwind-protect
         (progn
           (dotimes (i nlk::*timer-worker-count*)
             (nlk::thread-timer
              (lambda ()
                (bt2:with-lock-held (gate-lock)
                  (incf blocked)
                  (loop until release
                        do (bt2:condition-wait gate-cv gate-lock :timeout 0.05))))
              "blocking-warmer" 0.001))
           (is (nlk:wait-until (lambda () (bt2:with-lock-held (gate-lock) (= blocked nlk::*timer-worker-count*)))
                               (nlk:deadline-after 5) 0.01) "all base workers entered the blocked callbacks")
           (nlk::thread-timer
            (lambda ()
              (bt2:with-lock-held (gate-lock) (setf urgent-ran t)))
            "urgent-timeout" 0.001)
           (is (nlk:wait-until (lambda () (bt2:with-lock-held (gate-lock) urgent-ran))
                               (nlk:deadline-after 2) 0.01) "overflow worker runs urgent timer while all base workers are blocked"))
      (bt2:with-lock-held (gate-lock)
        (setf release t)
        (bt2:condition-broadcast gate-cv))
      (nlk::stop-timer-scheduler 5))))

(deftest stop-timer-scheduler-wakes-idle-workers-and-clears-queue ()
  (let ((done nil))
    (unwind-protect
         (progn
           (nlk::thread-timer (lambda () (setf done t)) "warm-worker" 0.001)
           (is (nlk:wait-until (lambda () done) (nlk:deadline-after 5) 0.01) "callback warmed the pool")
           (let ((t0 (get-internal-real-time)))
             (nlk::stop-timer-scheduler 5)
             (let ((elapsed (/ (- (get-internal-real-time) t0)
                               (float internal-time-units-per-second 1d0))))
               (is (< elapsed 1.5d0) "stop-timer-scheduler wakes idle workers promptly without waiting out join timeout")
               (is (null nlk::*timer-due-queue*) "pending timer queue is cleared on stop")
               (is (null (remove-if-not (lambda (th)
                                          (uiop:string-prefix-p "Timer " (or (sb-thread:thread-name th) "")))
                                        (sb-thread:list-all-threads))) "no idle Timer worker threads remain after stop"))))
      (nlk::stop-timer-scheduler 5))))

;;; --- lazy-grow gateway-only pooled taskmaster (PR #652) ----------------------

(deftest gateway-pooled-taskmaster-grows-on-demand-and-reuses-workers ()
  ;; Given a standalone acceptor using gateway-pooled-taskmaster (max-thread=4, max-accept=8)
  ;; When 5 sequential non-keep-alive HTTP requests arrive
  ;; Then at most 1-2 worker threads are created and reused across the 5 requests
  (let* ((port (nle::local-port 0))
         (taskmaster (make-instance 'nle::gateway-pooled-taskmaster
                                    :max-thread-count 4
                                    :max-accept-count 8
                                    :idle-timeout 5))
         (seen-threads (make-hash-table :test #'eq))
         (seen-lock (bt2:make-lock :name "seen-threads"))
         (app (lambda (env)
                (declare (ignore env))
                (bt2:with-lock-held (seen-lock)
                  (setf (gethash (bt2:current-thread) seen-threads) t))
                '(200 (:content-type "text/plain") ("ok"))))
         (acceptor (make-instance 'clack.handler.hunchentoot::clack-acceptor
                                  :app app :address "127.0.0.1" :port port
                                  :access-log-destination nil
                                  :error-template-directory nil
                                  :persistent-connections-p nil
                                  :taskmaster taskmaster)))
    (unwind-protect
         (progn
           (hunchentoot:start acceptor)
           (is (= 0 (nle::gateway-pooled-taskmaster-worker-count taskmaster)) "zero worker threads exist before the first connection")
           (dotimes (i 5)
             (multiple-value-bind (body status)
                 (dex:get (format nil "http://127.0.0.1:~d/" port) :keep-alive nil)
               (is (and (= 200 status) (string= "ok" body)) "sequential request succeeds through pooled taskmaster")))
           (is (<= (hash-table-count seen-threads) 2) "5 sequential connections reused existing pool workers instead of spawning 5 threads")
           (is (>= (nle::gateway-pooled-taskmaster-dispatched taskmaster) 5) "taskmaster recorded all 5 dispatched connections"))
      (ignore-errors (hunchentoot:stop acceptor :soft t)))))

(deftest gateway-pooled-taskmaster-scales-down-idle-workers ()
  ;; Given a gateway-pooled-taskmaster with a short 0.15s idle-timeout
  ;; When a request spawns a worker and the pool then sits idle
  ;; Then the idle worker exits cleanly and worker-count returns to 0
  (let* ((port (nle::local-port 0))
         (taskmaster (make-instance 'nle::gateway-pooled-taskmaster
                                    :max-thread-count 4
                                    :max-accept-count 8
                                    :idle-timeout 0.15))
         (app (lambda (env)
                (declare (ignore env))
                '(200 (:content-type "text/plain") ("ok"))))
         (acceptor (make-instance 'clack.handler.hunchentoot::clack-acceptor
                                  :app app :address "127.0.0.1" :port port
                                  :access-log-destination nil
                                  :error-template-directory nil
                                  :persistent-connections-p nil
                                  :taskmaster taskmaster)))
    (unwind-protect
         (progn
           (hunchentoot:start acceptor)
           (dex:get (format nil "http://127.0.0.1:~d/" port) :keep-alive nil)
           (is (>= (nle::gateway-pooled-taskmaster-worker-count taskmaster) 1) "request grew the pool to at least one worker")
           (is (nlk:wait-until
                (lambda () (= 0 (nle::gateway-pooled-taskmaster-worker-count taskmaster)))
                (nlk:deadline-after 3) 0.02) "idle worker scaled back down to zero after idle-timeout"))
      (ignore-errors (hunchentoot:stop acceptor :soft t)))))

(deftest gateway-pooled-taskmaster-returns-503-on-overflow ()
  ;; Given a gateway-pooled-taskmaster with max-thread-count=1, max-accept-count=2
  ;; When 1 request holds the sole worker and 1 fills the queue
  ;; Then a 3rd concurrent request receives HTTP 503 Service Unavailable (not a silent close)
  (let* ((port (nle::local-port 0))
         (taskmaster (make-instance 'nle::gateway-pooled-taskmaster
                                    :max-thread-count 1
                                    :max-accept-count 2
                                    :idle-timeout 5))
         (entered (sb-thread:make-semaphore))
         (release (sb-thread:make-semaphore))
         (app (lambda (env)
                (let ((path (getf env :path-info)))
                  (when (string= path "/hold")
                    (sb-thread:signal-semaphore entered)
                    (sb-thread:wait-on-semaphore release :timeout 5))
                  '(200 (:content-type "text/plain") ("ok")))))
         (acceptor (make-instance 'clack.handler.hunchentoot::clack-acceptor
                                  :app app :address "127.0.0.1" :port port
                                  :access-log-destination nil
                                  :error-template-directory nil
                                  :persistent-connections-p nil
                                  :taskmaster taskmaster))
         (t1 nil)
         (t2 nil)
         (t3-status nil))
    (unwind-protect
         (progn
           (hunchentoot:start acceptor)
           (setf t1 (nlk:spawn "pool-hold-1"
                      (ignore-errors
                       (dex:get (format nil "http://127.0.0.1:~d/hold" port) :keep-alive nil))))
           (is (sb-thread:wait-on-semaphore entered :timeout 5) "first request holds the single worker")
           (setf t2 (nlk:spawn "pool-queue-2"
                      (ignore-errors
                       (dex:get (format nil "http://127.0.0.1:~d/q" port) :keep-alive nil))))
           (is (nlk:wait-until
                (lambda () (= 1 (nle::gateway-pooled-taskmaster-queued taskmaster)))
                (nlk:deadline-after 5) 0.01) "second request occupies the single queue slot")
           (handler-case
               (multiple-value-bind (body status)
                   (dex:get (format nil "http://127.0.0.1:~d/overflow" port) :keep-alive nil)
                 (declare (ignore body))
                 (setf t3-status status))
             (dex:http-request-failed (e)
               (setf t3-status (dex:response-status e))))
           (is (= 503 t3-status) "overflow connection receives HTTP 503 instead of silent close")
           (is (>= (nle::gateway-pooled-taskmaster-rejected taskmaster) 1) "taskmaster increments rejected counter on overflow"))
      (sb-thread:signal-semaphore release)
      (when t1 (ignore-errors (bt2:join-thread t1)))
      (when t2 (ignore-errors (bt2:join-thread t2)))
      (ignore-errors (hunchentoot:stop acceptor :soft t)))))

(deftest gateway-pooled-taskmaster-leaves-other-acceptors-untouched ()
  ;; Given a plain hunchentoot:acceptor started outside start-gateway (like a cell)
  ;; When it starts and stops
  ;; Then its taskmaster is stock Hunchentoot, not gateway-pooled-taskmaster
  (let* ((port (nle::local-port 0))
         (acceptor (make-instance 'hunchentoot:acceptor :address "127.0.0.1" :port port)))
    (unwind-protect
         (progn
           (hunchentoot:start acceptor)
           (is (not (typep (hunchentoot::acceptor-taskmaster acceptor)
                           'nle::gateway-pooled-taskmaster)) "non-gateway acceptors keep stock Hunchentoot taskmasters"))
      (ignore-errors (hunchentoot:stop acceptor :soft t)))))

(deftest gateway-pooled-taskmaster-joins-workers-and-drains-on-shutdown ()
  ;; Given a gateway-pooled-taskmaster with a live idle worker thread
  ;; When hunchentoot:stop completes
  ;; Then every worker thread created by the pool has exited and been joined
  (let* ((port (nle::local-port 0))
         (taskmaster (make-instance 'nle::gateway-pooled-taskmaster
                                    :max-thread-count 4
                                    :max-accept-count 8
                                    :idle-timeout 30))
         (app (lambda (env)
                (declare (ignore env))
                '(200 (:content-type "text/plain") ("ok"))))
         (acceptor (make-instance 'clack.handler.hunchentoot::clack-acceptor
                                  :app app :address "127.0.0.1" :port port
                                  :access-log-destination nil
                                  :error-template-directory nil
                                  :persistent-connections-p nil
                                  :taskmaster taskmaster))
         (workers nil)
         (stopped nil))
    (unwind-protect
         (progn
           (hunchentoot:start acceptor)
           (dex:get (format nil "http://127.0.0.1:~d/" port) :keep-alive nil)
           (setf workers (copy-list (nle::gateway-pooled-taskmaster-workers taskmaster)))
           (is (plusp (length workers)) "at least one pool worker was created")
           (hunchentoot:stop acceptor :soft t)
           (setf stopped t)
           (is (every (lambda (th) (not (sb-thread:thread-alive-p th))) workers) "shutdown joined every pool worker thread before returning")
           (is (= 0 (nle::gateway-pooled-taskmaster-worker-count taskmaster)) "worker-count is zero after shutdown"))
      (unless stopped (ignore-errors (hunchentoot:stop acceptor :soft t))))))
(deftest gateway-report-names-an-orphaned-gateway ()
  (let ((silent-orphan (nlk::make-gateway-state :unit "nodecode-gateway" :supported t
                                                :installed :ours :enabled t :active "active"
                                                :sub "running" :main-pid 99 :owner-pid 42
                                                :owner-port 9100 :owner-gateway t))
        (stopped-orphan (nlk::make-gateway-state :unit "nodecode-gateway" :supported t
                                                 :installed :ours :enabled t :active "inactive"
                                                 :sub "dead" :main-pid nil :owner-pid 42
                                                 :owner-port 9100 :owner-gateway t))
        (shell-owner (nlk::make-gateway-state :unit "nodecode-gateway" :supported t
                                              :installed :ours :enabled t :active "active"
                                              :sub "running" :main-pid 99 :owner-pid 42
                                              :owner-port 9100 :owner-gateway nil)))
    (is-carrying (text (nlk:gateway-report silent-orphan :live '(:unanswered 3)
                                                         :command "nodecode gateway"))
      "on, not responding: orphaned gateway (pid 42, port 9100) - run nodecode gateway restart"
      (:absent "waiting:")
      (:absent "runs the organism now"))
    (is-carrying (text (nlk:gateway-report stopped-orphan :live '(:unanswered 3)
                                                          :command "nodecode gateway"))
      "on, not responding: orphaned gateway (pid 42, port 9100) - run nodecode gateway restart"
      (:absent "on, but stopped"))
    (is-carrying (text (nlk:gateway-report silent-orphan :live '(:version "0.1.20")
                                                         :command "nodecode gateway"))
      "on, waiting on an older gateway (pid 42, port 9100) - run nodecode gateway restart"
      (:absent "when that closes"))
    (is-carrying (text (nlk:gateway-report shell-owner :command "nodecode gateway"))
      "waiting: pid 42 runs the organism now"
      (:absent "older gateway"))))

#-win32
(deftest inside-gateway-p-recognizes-an-orphaned-gateway ()
  (let ((ppid (sb-posix:getppid)))
    (is (nlk::inside-gateway-p (nlk::make-gateway-state :main-pid 999999 :owner-pid ppid :owner-gateway t)) "an orphaned gateway ancestor is inside")
    (is (not (nlk::inside-gateway-p (nlk::make-gateway-state :main-pid 999999 :owner-pid ppid :owner-gateway nil))) "a foreground shell ancestor is not")))

#-win32
(deftest launchd-unit-rewrite-waits-past-the-kill-watch-before-bootstrapping
    (with-scripted-launchd (fake))
  ;; When a release upgrade rewrites the plist on a frozen gateway, launchd
  ;; keeps the agent loaded until the launcher's child dies. boot-out-agent
  ;; must wait past *gateway-stop-seconds* so the kill watch ends the frozen
  ;; child before bootstrap runs (otherwise bootout times out at 10 s,
  ;; bootstrap fails against the still-loaded agent, and the 15 s kill watch is
  ;; abandoned before firing).
  (let ((seen-seconds nil))
    (nlk:gateway-on :program +test-binary+)
    (let ((organism (sb-ext:run-program "/bin/sleep" '("600") :wait nil))
          (nlk::*gateway-stop-seconds* 1)
          (base-runner nlk:*unit-runner*)
          (real-bootout (symbol-function 'nlk::boot-out-agent)))
      (unwind-protect
           (let ((pid (sb-ext:process-pid organism)))
             (loop for agent being the hash-values of (fake-launchd-agents fake)
                   do (setf (fake-agent-pid agent) (- pid 1000)))
             ;; Keep agent.loaded true until organism actually exits, as launchd does.
             (setf nlk:*unit-runner*
                   (lambda (argv)
                     (if (and (equal (first argv) "launchctl")
                              (equal (second argv) "bootout"))
                         (values "" "" 0)
                         (progn
                           (unless (sb-ext:process-alive-p organism)
                             (loop for agent being the hash-values of (fake-launchd-agents fake)
                                   do (setf (fake-agent-loaded agent) nil
                                            (fake-agent-running agent) nil
                                            (fake-agent-pid agent) nil)))
                           (funcall base-runner argv)))))
             (with-stubbed-fdefinition (nlk::store-death-verdict (path)
                                        (if (sb-ext:process-alive-p organism)
                                            (values :live pid 9100)
                                            (values :clean-shutdown nil nil)))
               (with-stubbed-fdefinition (nlk::boot-out-agent (label &key (seconds 10))
                                          (setf seen-seconds seconds)
                                          (funcall real-bootout label :seconds seconds))
                 (let ((said (with-output-to-string (*error-output*)
                               (nlk:gateway-restart :program "/opt/nodecode/v2/nodecode"))))
                   (is (not (sb-ext:process-alive-p organism)) "frozen organism killed before bootstrap")
                   (is (>= seen-seconds (+ nlk::*gateway-stop-seconds* 5)) "boot-out-agent waited past the kill watch")
                   (is (search (format nil "pid ~d did not stop after 1s (killed)" pid) said) "kill reported")
                   (is (search "/opt/nodecode/v2/nodecode" (uiop:read-file-string (nlk:gateway-unit-path))) "new plist bootstrapped")))))
        (when (sb-ext:process-alive-p organism)
          (sb-ext:process-kill organism 9))
        (sb-ext:process-wait organism)))
    ;; Verify the default 15s stop watch also gives boot-out-agent > 15s.
    (let ((seen-default nil))
      (with-stubbed-fdefinition (nlk::boot-out-agent (label &key (seconds 10))
                                 (setf seen-default seconds)
                                 (loop for agent being the hash-values of (fake-launchd-agents fake)
                                       do (setf (fake-agent-loaded agent) nil))
                                 t)
        (nlk:gateway-restart :program "/opt/nodecode/v3/nodecode")
        (is (> seen-default nlk::*gateway-stop-seconds*) "default 15s stop watch gives boot-out-agent headroom past 15s")))))

#+(or linux darwin)
(deftest launchd-status-restart-and-off-handle-an-orphaned-frozen-gateway
    (with-scripted-launchd (fake))
  ;; An earlier launchd stop left a frozen `nodecode gateway run' orphaned
  ;; holding the store while launchd spawned a replacement launcher/child
  ;; (owner-pid != main-pid). Status must name it as an unanswered orphaned
  ;; gateway, and restart/off must kill it instead of leaving it behind.
  (let ((counter 0))
    (flet ((term-ignoring-orphan ()
             (let* ((ready (nlk:home (format nil "orphan-ready-~d" (incf counter))))
                    (path (uiop:native-namestring ready))
                    (proc (sb-ext:run-program
                           "/bin/sh"
                           (list "-c" "trap '' TERM; : > \"$2\"; while :; do sleep 1; done" "gateway" "run" path)
                           :wait nil)))
               (nlk:wait-until (lambda () (and (probe-file ready)
                                               (nlk:gateway-process-p (sb-ext:process-pid proc))))
                               (nlk:deadline-after 5) 0.05)
               proc)))
      (nlk:gateway-on :program +test-binary+)
      (multiple-value-bind (listener port) (silent-listener)
        (unwind-protect
             (dolist (stop (list (lambda () (nlk:gateway-restart :program +test-binary+))
                                 (lambda () (nlk:gateway-off))))
               (let ((orphan (term-ignoring-orphan))
                     (nlk::*gateway-stop-seconds* 1))
                 (unwind-protect
                      (let ((pid (sb-ext:process-pid orphan)))
                        (with-stubbed-fdefinition (nlk::store-death-verdict (path)
                                                   (if (sb-ext:process-alive-p orphan)
                                                       (values :live pid port)
                                                       (values :clean-shutdown nil nil)))
                          (let ((status (nlk:gateway-text '("status")
                                                          :command "nodecode gateway"
                                                          :live #'nle::gateway-live-facts)))
                            (is (search (format nil "on, not responding: orphaned gateway (pid ~d, port ~d)" pid port) status) "status names the silent orphaned gateway")
                            (is (not (search "runs the organism now" status)) "never calls an orphaned gateway a foreground shell"))
                          (let ((said (with-output-to-string (*error-output*)
                                        (funcall stop))))
                            (nlk:wait-until (lambda () (not (sb-ext:process-alive-p orphan)))
                                            (nlk:deadline-after 3) 0.05)
                            (is (not (sb-ext:process-alive-p orphan)) "the orphaned frozen gateway was ended")
                            (is (search (format nil "pid ~d did not stop after 1s (killed)" pid) said) "and the stop said so"))))
                   (when (sb-ext:process-alive-p orphan)
                     (sb-ext:process-kill orphan 9))
                   (sb-ext:process-wait orphan))))
          (ignore-errors (usocket:socket-close listener)))))))

#+linux
(deftest systemd-restart-and-off-end-an-orphaned-gateway-and-spare-a-shell
    (with-scripted-systemd (fake))
  (nlk:gateway-on :program +test-binary+)
  ;; 1. A responsive orphaned gateway outside the unit exits cleanly on SIGTERM.
  (let ((orphan (sb-ext:run-program "/bin/sh" '("-c" "trap 'kill $! 2>/dev/null; exit 0' TERM; sleep 30 & wait" "gateway" "run") :wait nil))
        (nlk::*gateway-stop-seconds* 2))
    (unwind-protect
         (let ((pid (sb-ext:process-pid orphan)))
           (nlk:wait-until (lambda () (nlk:gateway-process-p pid)) (nlk:deadline-after 5) 0.05)
           (with-stubbed-fdefinition (nlk::store-death-verdict (path)
                                      (if (sb-ext:process-alive-p orphan)
                                          (values :live pid 9100)
                                          (values :clean-shutdown nil nil)))
             (let ((said (with-output-to-string (*error-output*)
                           (nlk:gateway-restart :program +test-binary+))))
               (nlk:wait-until (lambda () (not (sb-ext:process-alive-p orphan)))
                               (nlk:deadline-after 3) 0.05)
               (is (not (sb-ext:process-alive-p orphan)) "responsive orphan stopped on SIGTERM")
               (is (not (search "so it was killed" said)) "no SIGKILL needed when SIGTERM stops it"))))
      (when (sb-ext:process-alive-p orphan)
        (sb-ext:process-kill orphan 9))
      (sb-ext:process-wait orphan)))
  ;; 2. A foreground shell holding the store is never signaled by gateway restart.
  (let ((shell (sb-ext:run-program "/bin/sleep" '("600") :wait nil))
        (nlk::*gateway-stop-seconds* 1))
    (unwind-protect
         (let ((pid (sb-ext:process-pid shell)))
           (with-stubbed-fdefinition (nlk::store-death-verdict (path)
                                      (if (sb-ext:process-alive-p shell)
                                          (values :live pid 9100)
                                          (values :clean-shutdown nil nil)))
             (nlk:gateway-restart :program +test-binary+)
             (is (sb-ext:process-alive-p shell) "a non-gateway shell holding the store is left alone")))
      (when (sb-ext:process-alive-p shell)
        (sb-ext:process-kill shell 9))
      (sb-ext:process-wait shell)))
  ;; 3. A SIGTERM-ignoring orphaned gateway is SIGKILLed on gateway off.
  (let* ((ready (nlk:home "systemd-orphan-ready"))
         (path (uiop:native-namestring ready))
         (stuck (sb-ext:run-program
                 "/bin/sh"
                 (list "-c" "trap '' TERM; : > \"$2\"; while :; do sleep 1; done" "gateway" "run" path)
                 :wait nil))
         (nlk::*gateway-stop-seconds* 1))
    (unwind-protect
         (let ((pid (sb-ext:process-pid stuck)))
           (nlk:wait-until (lambda () (and (probe-file ready) (nlk:gateway-process-p pid)))
                           (nlk:deadline-after 5) 0.05)
           (with-stubbed-fdefinition (nlk::store-death-verdict (path)
                                      (if (sb-ext:process-alive-p stuck)
                                          (values :live pid 9100)
                                          (values :clean-shutdown nil nil)))
             (let ((said (with-output-to-string (*error-output*)
                           (nlk:gateway-off))))
               (nlk:wait-until (lambda () (not (sb-ext:process-alive-p stuck)))
                               (nlk:deadline-after 3) 0.05)
               (is (not (sb-ext:process-alive-p stuck)) "stuck orphan killed on systemd gateway off")
               (is (search (format nil "pid ~d did not stop after 1s (killed)" pid) said) "kill reported"))))
      (when (sb-ext:process-alive-p stuck)
        (sb-ext:process-kill stuck 9))
      (sb-ext:process-wait stuck))))

(deftest gateway-pooled-taskmaster-shuts-down-promptly-with-open-keep-alive ()
  ;; Given a gateway-pooled-taskmaster holding an idle HTTP/1.1 keep-alive connection
  ;; When hunchentoot:stop runs
  ;; Then shutdown unblocks the keep-alive reader promptly instead of stalling for the join timeout
  (let* ((port (nle::local-port 0))
         (taskmaster (make-instance 'nle::gateway-pooled-taskmaster
                                    :max-thread-count 4
                                    :max-accept-count 8
                                    :idle-timeout 30))
         (app (lambda (env)
                (declare (ignore env))
                '(200 (:content-type "text/plain" :content-length 2) ("ok"))))
         (acceptor (make-instance 'clack.handler.hunchentoot::clack-acceptor
                                  :app app :address "127.0.0.1" :port port
                                  :access-log-destination nil
                                  :error-template-directory nil
                                  :persistent-connections-p t
                                  :taskmaster taskmaster))
         (sock nil)
         (stopped nil))
    (unwind-protect
         (progn
           (hunchentoot:start acceptor)
           (setf sock (usocket:socket-connect "127.0.0.1" port :element-type '(unsigned-byte 8)))
           (let ((st (usocket:socket-stream sock)))
             (write-sequence
              (sb-ext:string-to-octets
               (format nil "GET / HTTP/1.1~C~CHost: 127.0.0.1~C~CConnection: keep-alive~C~C~C~C"
                       #\Return #\Newline #\Return #\Newline #\Return #\Newline #\Return #\Newline))
              st)
             (finish-output st)
             (read-byte st)
             (sleep 0.05))
           (let ((t0 (get-internal-real-time)))
             (hunchentoot:stop acceptor :soft nil)
             (setf stopped t)
             (let ((elapsed (/ (- (get-internal-real-time) t0)
                               (float internal-time-units-per-second 1d0))))
               (is (< elapsed 2.0d0) "keep-alive worker unwound promptly on shutdown")
               (is (= 0 (nle::gateway-pooled-taskmaster-worker-count taskmaster)) "zero workers remain after keep-alive shutdown"))))
      (when sock (ignore-errors (usocket:socket-close sock)))
      (unless stopped (ignore-errors (hunchentoot:stop acceptor :soft nil))))))

(deftest gateway-pooled-taskmaster-spawns-past-idle-worker-under-burst ()
  ;; Given one idle warmed worker and a concurrent burst of two connections where the first blocks
  ;; When both arrive together
  ;; Then the taskmaster spawns a second worker immediately instead of starving the second connection
  (let* ((port (nle::local-port 0))
         (taskmaster (make-instance 'nle::gateway-pooled-taskmaster
                                    :max-thread-count 4
                                    :max-accept-count 8
                                    :idle-timeout 30))
         (hold-in (sb-thread:make-semaphore))
         (hold-out (sb-thread:make-semaphore))
         (app (lambda (env)
                (when (string= (getf env :path-info) "/hold")
                  (sb-thread:signal-semaphore hold-in)
                  (sb-thread:wait-on-semaphore hold-out :timeout 5))
                '(200 (:content-type "text/plain") ("ok"))))
         (acceptor (make-instance 'clack.handler.hunchentoot::clack-acceptor
                                  :app app :address "127.0.0.1" :port port
                                  :access-log-destination nil
                                  :error-template-directory nil
                                  :persistent-connections-p nil
                                  :taskmaster taskmaster))
         (t1 nil))
    (unwind-protect
         (progn
           (hunchentoot:start acceptor)
           (dex:get (format nil "http://127.0.0.1:~d/warm" port) :keep-alive nil)
           (is (nlk:wait-until
                (lambda () (= 1 (nle::gateway-pooled-taskmaster-idle taskmaster)))
                (nlk:deadline-after 2) 0.01) "one warmed worker is idle")
           (setf t1 (nlk:spawn "pool-burst-hold"
                      (ignore-errors
                       (dex:get (format nil "http://127.0.0.1:~d/hold" port) :keep-alive nil))))
           (is (sb-thread:wait-on-semaphore hold-in :timeout 3) "first request occupied the warmed worker")
           (let ((t0 (get-internal-real-time)))
             (multiple-value-bind (body status)
                 (dex:get (format nil "http://127.0.0.1:~d/fast" port) :keep-alive nil)
               (is (and (= 200 status) (string= "ok" body)) "second request completed while first held a worker")
               (is (< (/ (- (get-internal-real-time) t0)
                         (float internal-time-units-per-second 1d0)) 2.0d0) "second request did not wait for the held worker"))))
      (sb-thread:signal-semaphore hold-out)
      (when t1 (ignore-errors (bt2:join-thread t1)))
      (ignore-errors (hunchentoot:stop acceptor :soft t)))))

(defclass custom-gateway-test-taskmaster (hunchentoot:one-thread-per-connection-taskmaster)
  ())

(deftest gateway-pooled-taskmaster-merges-stock-limits-with-queue-floor ()
  ;; Given registered gateway ports and exact stock one-thread-per-connection taskmasters
  ;; When clack-acceptor is constructed across lower, higher, mixed, and nil-accept stock limits
  ;; Then each is replaced by gateway-pooled-taskmaster keeping the higher limits with >= 1 queue slot
  (let ((app (lambda (env)
               (declare (ignore env))
               '(200 (:content-type "text/plain") ("ok"))))
        (prev-tm nle::*gateway-taskmaster*))
    (unwind-protect
         (dolist (case '(((4 6) (2 3) (4 6))
                         ((4 6) (8 12) (8 12))
                         ((4 6) (2 10) (4 10))
                         ((4 10) (8 9) (8 10))
                         ((4 6) (10 nil) (10 11))
                         ((4 6) (nil nil) (4 6))))
           (destructuring-bind ((gw-t gw-a) (sup-t sup-a) (exp-t exp-a)) case
             (let ((port (nle::local-port 0))
                   (stock (make-instance 'hunchentoot:one-thread-per-connection-taskmaster
                                         :max-thread-count sup-t
                                         :max-accept-count sup-a)))
               (setf nle::*gateway-taskmaster* nil)
               (nle::register-gateway-pooled-port port gw-t gw-a)
               (unwind-protect
                    (let* ((acceptor (make-instance 'clack.handler.hunchentoot::clack-acceptor
                                                    :app app :address "127.0.0.1" :port port
                                                    :access-log-destination nil
                                                    :error-template-directory nil
                                                    :taskmaster stock))
                           (installed (hunchentoot::acceptor-taskmaster acceptor)))
                      (is (typep installed 'nle::gateway-pooled-taskmaster) "exact stock taskmaster on registered port replaced by pool")
                      (is (eq installed nle::*gateway-taskmaster*) "installed pool recorded in *gateway-taskmaster*")
                      (is (eq acceptor (hunchentoot:taskmaster-acceptor installed)) "pool acceptor points back to clack-acceptor")
                      (is (= exp-t (hunchentoot:taskmaster-max-thread-count installed)) "merged max-thread-count keeps the higher limit")
                      (is (= exp-a (hunchentoot:taskmaster-max-accept-count installed)) "merged max-accept-count keeps higher limit with queue slot"))
                 (nle::unregister-gateway-pooled-port port)))))
      (setf nle::*gateway-taskmaster* prev-tm))))

(deftest gateway-pooled-taskmaster-preserves-custom-subclass-and-unrelated-clack ()
  ;; Given a custom taskmaster subclass on a registered port and unrelated Clack listeners on unregistered ports
  ;; When acceptors are constructed directly and via clackup-listening with both limits
  ;; Then custom subclasses and unrelated Clack listeners keep their own taskmasters untouched
  (let ((app (lambda (env)
               (declare (ignore env))
               '(200 (:content-type "text/plain") ("ok"))))
        (prev-tm nle::*gateway-taskmaster*))
    (unwind-protect
         (progn
           (let ((port (nle::local-port 0))
                 (custom (make-instance 'custom-gateway-test-taskmaster
                                        :max-thread-count 2
                                        :max-accept-count 3)))
             (setf nle::*gateway-taskmaster* nil)
             (nle::register-gateway-pooled-port port 4 6)
             (unwind-protect
                  (let* ((acceptor (make-instance 'clack.handler.hunchentoot::clack-acceptor
                                                  :app app :address "127.0.0.1" :port port
                                                  :access-log-destination nil
                                                  :error-template-directory nil
                                                  :taskmaster custom))
                         (installed (hunchentoot::acceptor-taskmaster acceptor)))
                    (is (eq installed custom) "custom taskmaster subclass on registered port is left untouched")
                    (is (null nle::*gateway-taskmaster*) "custom subclass does not populate *gateway-taskmaster*"))
               (nle::unregister-gateway-pooled-port port)))
           (let* ((port (nle::local-port 0))
                  (stock (make-instance 'hunchentoot:one-thread-per-connection-taskmaster
                                        :max-thread-count 2
                                        :max-accept-count 3))
                  (acceptor (make-instance 'clack.handler.hunchentoot::clack-acceptor
                                           :app app :address "127.0.0.1" :port port
                                           :access-log-destination nil
                                           :error-template-directory nil
                                           :taskmaster stock))
                  (installed (hunchentoot::acceptor-taskmaster acceptor)))
             (is (eq installed stock) "unrelated clack-acceptor keeps its stock taskmaster")
             (is (= 2 (hunchentoot:taskmaster-max-thread-count installed)) "unrelated clack-acceptor keeps max-thread-count")
             (is (= 3 (hunchentoot:taskmaster-max-accept-count installed)) "unrelated clack-acceptor keeps max-accept-count")
             (is (null nle::*gateway-taskmaster*) "unrelated clack-acceptor leaves *gateway-taskmaster* untouched"))
           (let* ((port (nle::local-port 0))
                  (handler (nle::clackup-listening app port
                                                   :address "127.0.0.1"
                                                   :max-thread-count 2
                                                   :max-accept-count 3)))
             (unwind-protect
                  (progn
                    (is (and (nle::await-listening port)
                             (nle::await-port port :attempts 200)) "unrelated clackup-listening accepts connections")
                    (multiple-value-bind (body status)
                        (dex:get (format nil "http://127.0.0.1:~d/" port) :keep-alive nil)
                      (is (and (= 200 status) (string= "ok" body)) "unrelated clackup-listening serves requests"))
                    (is (null nle::*gateway-taskmaster*) "unrelated clackup-listening with both limits leaves *gateway-taskmaster* nil"))
               (ignore-errors (nle::stop-clack-handler handler)))))
      (setf nle::*gateway-taskmaster* prev-tm))))
