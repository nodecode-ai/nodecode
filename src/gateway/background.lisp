;;;; background.lisp --- the gateway: this home's organism, kept running by
;;;; the operating system.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; An organism lives as long as the process that owns its store: the first
;;;; shell a launch opens, or `nodecode serve'. A bot, a cron job, the bots
;;;; an import took over from Hermes — each wants the organism up while no
;;;; shell is open: at boot, after a logout, after a crash. That is the
;;;; gateway: the organism served headless by the operating system's own
;;;; service manager, which starts it at login, restarts it when it dies and
;;;; stops it when asked. One unit per home — on Linux a systemd user unit,
;;;; nodecode-gateway.service for ~/.nodecode/, nodecode-gateway-NAME.service
;;;; for a profile; on macOS a LaunchAgent of the same name, plainly, under
;;;; ~/Library/LaunchAgents, through a launcher that never moves (below) —
;;;; whose process is `nodecode gateway run': the organism,
;;;; waiting while a shell owns the store and taking it over the moment that
;;;; shell lets go. A shell and the gateway never contend: a shell opened
;;;; while the gateway serves attaches to it, and a shell attached when the
;;;; gateway is turned off takes the organism back (client/client-update.lisp).
;;;;
;;;; This file is the mechanism, and the one text every shell speaks
;;;; (GATEWAY-TEXT): on, off, restart, the log, the state. Kernel, and
;;;; locked: what the operating system runs at every login is not material
;;;; the organism rewrites in itself. Every question to the operating system
;;;; goes through one runner (*UNIT-RUNNER*), and which manager is spoken to
;;;; is a value (*SERVICE-MANAGER*), so the gates script systemd and launchd
;;;; instead of driving them, each on whatever box runs the suite. A logon
;;;; task on Windows is the arm still to come; there the state says so.

(in-package #:nodecode.kernel)

(define-refusal gateway-error gateway-fail "~a"
  "A gateway verb refused; DETAIL is the whole report." :export t)

(define-error gateway-usage-error (gateway-error)
    ()
  ;; DETAIL ends by pointing at the help; a command line exits 2 on it, the
  ;; code for a bad invocation.
  (:documentation "A gateway request its verbs cannot read: an unknown verb,
a word left over.")
  (:export))

;;; --- where the unit lives, and who is asked ----------------------------------

;;; The gates SETF it beside a scripted *UNIT-RUNNER*, so the launchd arm is
;;; proved on a Linux box and the systemd arm on a Mac.
(define-startup-parameter *service-manager*
    ;; a user unit on Linux, a LaunchAgent on macOS, no arm yet on Windows
    #+linux :systemd #+darwin :launchd #-(or linux darwin) nil
  "Which service manager the gateway verbs speak to, resolved when the
process starts.")

;;; NIL where the background gateway has no arm yet, and under the hermetic
;;; test posture, whose gates bind a scratch folder and script *UNIT-RUNNER*.
(define-startup-parameter *unit-directory*
    (case *service-manager*
      (:systemd (merge-pathnames "systemd/user/"
                                 (or (environment-directory "XDG_CONFIG_HOME")
                                     (home-path ".config/"))))
      (:launchd (home-path "Library/LaunchAgents/")))
  "Where the gateway's unit file is written: systemd's or launchd's folder.")

;;; NIL off macOS, in a developer image and under the hermetic test posture;
;;; the launchd gates bind a scratch file.
(define-startup-parameter *shipped-launcher*
    (let ((directory (runtime-directory)))
      (and directory (probe-file (merge-pathnames "nodecode-launcher" directory))))
  "The gateway launcher this build carries beside its executable
(tools/build/launcher.c, compiled by a macOS release), or NIL.")

;;; The gates bind a script of systemd's or launchd's answers.
(defvar *unit-runner* 'run-unit-program
  "What every question to the operating system goes through: a function of
one argv answering (values OUTPUT ERROR-OUTPUT STATUS) as RUN-BOUNDED does,
STATUS :MISSING for a program that is not installed.")

(defun run-unit-program (argv)
  "ARGV run to completion, two minutes at most — a stop that waits on the
gateway's own orderly unwind included — under the user manager's XDG_RUNTIME_DIR; a
program that cannot be run answers STATUS :MISSING."
  (with-handlers ((error (condition)
                    (values "" (princ-to-string condition) :missing)))
    (run-bounded argv :seconds 120 :environment
                 ;; su and cron leave it unset; systemctl --user finds the user manager through it
                 #-win32 (unless (environment-directory "XDG_RUNTIME_DIR")
                           (let ((directory (format nil "/run/user/~d" (sb-posix:getuid))))
                             (when (uiop:directory-exists-p (concatenate 'string directory "/"))
                               (list (concatenate 'string "XDG_RUNTIME_DIR=" directory)))))
                 #+win32 nil)))

(defun unit-run (&rest argv)
  "ARGV through *UNIT-RUNNER*: (values OUTPUT ERROR-OUTPUT STATUS)."
  (funcall *unit-runner* argv))

;;; --- systemd supervision -------------------------------------------------

;;; The serve owner sends its heartbeat, not an independent keepalive thread.
;;; While serving, GATEWAY-WATCHDOG-PULSE requires HTTP, the shared store and a
;;; completed work-loop pass. Store-lease waiting retains its own heartbeat.
(defparameter *gateway-watchdog-seconds* 30
  "The watchdog window in the generated unit, in seconds.")

(defvar *systemd-notify-failed* nil
  "Whether the last systemd notify send failed, so one broken socket does not
fill the journal once per heartbeat.")

(defun systemd-notify (message)
  "Send MESSAGE to systemd's NOTIFY_SOCKET, or NIL outside systemd."
  ;; The socket is a Unix datagram. Systemd uses a leading `@' to name an
  ;; abstract socket; SBCL exposes that namespace through
  ;; LOCAL-ABSTRACT-SOCKET. Notify is best effort so `nodecode gateway run'
  ;; remains usable in a foreground shell.
  #+linux
  (let ((address (uiop:getenv "NOTIFY_SOCKET")))
    (when (and (stringp address) (plusp (length address)))
      (handler-case
          (let* ((abstract (char= (char address 0) #\@))
                 (socket (make-instance
                          (if abstract
                              'sb-bsd-sockets:local-abstract-socket
                              'sb-bsd-sockets:local-socket)
                          :type :datagram))
                 (name (if abstract (subseq address 1) address)))
            (with-cleanup ((sb-bsd-sockets:socket-close socket))
              (sb-bsd-sockets:socket-connect socket name)
              (when (= (sb-bsd-sockets:socket-send socket message (length message))
                       (length message))
                (setf *systemd-notify-failed* nil)
                t)))
        (error ()
          (unless *systemd-notify-failed*
            (setf *systemd-notify-failed* t)
            (format *error-output* "~&[CP-ISSUE-20260912-003] systemd notify failed~%"))
          nil))))
  #-linux
  (declare (ignore message)))

(defvar *systemd-told-ready* nil
  "Whether this process's unit was told it is ready: from then on it runs
under its watchdog, no longer under its start timeout.")

(defun systemd-ready ()
  "Tell a systemd notify unit that the gateway owner is initialized."
  (setf *systemd-told-ready* t)
  (systemd-notify "READY=1"))

(defun systemd-watchdog-window ()
  "The watchdog's seconds when systemd arms this process, otherwise NIL.
A notification socket alone is not an armed watchdog (Type=notify can have none)."
  #+linux
  (let* ((socket (uiop:getenv "NOTIFY_SOCKET"))
         (usec (ignore-errors (parse-integer (uiop:getenv "WATCHDOG_USEC"))))
         (pid (uiop:getenv "WATCHDOG_PID")))
    (and (stringp socket) (plusp (length socket)) (integerp usec) (plusp usec)
         (or (null pid) (eql (ignore-errors (parse-integer pid)) (sb-posix:getpid)))
         (/ usec 1000000)))
  #-linux nil)

(defun systemd-watchdog ()
  "Refresh a systemd watchdog from the gateway owner thread."
  (systemd-notify "WATCHDOG=1"))

(defun answer-line (&rest texts)
  "The first non-blank line of the first of TEXTS that has one, or NIL:
what a refusal quotes of a program's answer."
  (loop for text in texts thereis
        (loop for line in (lines text) for answer = (trimmed line)
              when (plusp (length answer)) return answer)))

(defun manager-argv (arguments)
  (append (ecase *service-manager* (:systemd '("systemctl" "--user")) (:launchd '("launchctl")))
          arguments))

(defun manager-run (&rest arguments)
  "Run ARGUMENTS under the service manager. => OUTPUT, ERRORS, STATUS, ARGV."
  (bind ((argv (manager-argv arguments)) ((out err status) (funcall *unit-runner* argv)))
    (values out err status argv)))

(defun manager-refusal (argv err out)
  (gateway-fail "~{~a~^ ~} failed~@[: ~a~]" argv (answer-line err out)))

(defun manager-or-fail (&rest arguments)
  "The manager's output, or a GATEWAY-ERROR quoting its answer."
  (multiple-value-bind (out err status argv) (apply #'manager-run arguments)
    (unless (eql status 0) (manager-refusal argv err out))
    out))

(defun platform-reason ()
  (format nil "no background gateway on ~a yet: it runs under systemd on Linux and ~
               launchd on macOS — `nodecode serve' in a terminal you keep open runs ~
               the organism headless"
          (software-type)))

;;; --- launchd supervision -------------------------------------------------
;;; macOS keeps an account's programs running through launchd: a LaunchAgent,
;;; a property list under ~/Library/LaunchAgents that launchd loads into the
;;; account's gui/<uid> domain at login and, bootstrapped by hand, at once.
;;; RunAtLoad starts it, KeepAlive brings it back from any exit, and there is
;;; no notify socket, no watchdog and no journal: stdout and stderr go to a
;;; file of the agent's own. An agent lives in the login session and ends
;;; with it — launchd has no linger; a program kept up with nobody logged in
;;; is a LaunchDaemon, root's, and not offered here.

(defun launchd-domain ()
  "This account's launchd domain, gui/<uid>: where a LaunchAgent lives."
  (format nil "gui/~d" #-win32 (sb-posix:getuid) #+win32 0))

(defun launchd-target (label)
  "The service LABEL names in this account's domain, as launchctl spells it."
  (format nil "~a/~a" (launchd-domain) label))

(defun agent-loaded-p (label)
  "Whether launchd holds the agent LABEL in this account's domain now."
  (eql 0 (nth-value 2 (manager-run "print" (launchd-target label)))))

(defparameter *gateway-stop-seconds* 15
  "How long a restart or an off gives an organism it stops to let the store go
before killing it.")

(defun boot-out-agent (label &key (seconds 10))
  "Boot the agent LABEL out, then wait, SECONDS at most, for launchd to
let go of it: the unload is not instant, and a bootstrap that lands during it
is refused."
  (manager-run "bootout" (launchd-target label))
  (wait-until (lambda () (not (agent-loaded-p label))) (deadline-after seconds) 0.2))

;;; macOS remembers a protected folder (Desktop, Documents, Downloads) granted
;;; to an agent against the file launchd started, its path and its code hash.
;;; The organism's file moves with every release and every warm launch image,
;;; so launchd starts a launcher that never moves instead, and the launcher
;;; runs the organism as its child: a child's access is asked on its parent's
;;; behalf (tools/build/launcher.c). Installed once and never rewritten after,
;;; since a grant is held against its bytes; a launcher that must change is a
;;; new generation, a new folder, and one new question to the operator.
(defparameter +launcher-generation+ 1
  "The launcher's generation: the folder GATEWAY-LAUNCHER-PATH installs it in.")

(defun gateway-launcher-path ()
  "Where launchd's launcher lives: Application Support/nodecode/launcher/
<generation>/nodecode beside the LaunchAgents folder, named as System
Settings shows it. NIL with no unit folder."
  (and *unit-directory*
       (merge-pathnames (format nil "Application Support/nodecode/launcher/~d/nodecode"
                                +launcher-generation+)
                        (uiop:pathname-parent-directory-pathname *unit-directory*))))

(defun install-gateway-launcher (&aux (path (gateway-launcher-path)))
  "The launcher at GATEWAY-LAUNCHER-PATH, copied from *SHIPPED-LAUNCHER* when
it is not there yet. => its native namestring."
  (unless (probe-file path)
    (unless *shipped-launcher*
      (gateway-fail "this build carries no gateway launcher (nodecode-launcher beside ~
                     the executable), and launchd runs the gateway through one"))
    (let ((temp (make-pathname :name ".nodecode" :type "tmp" :defaults path)))
      (ensure-directories-exist path)
      (uiop:copy-file *shipped-launcher* temp)
      #-win32 (sb-posix:chmod (uiop:native-namestring temp) #o755)
      (replace-file temp path)))
  (uiop:native-namestring path))

(defun launcher-child (pid)
  "The pid of the organism the launcher at PID runs, its one child, as
text; NIL before it has one."
  ;; -a: macOS's pgrep leaves its own ancestors out of what it matches, and the
  ;; organism that asks is the child asked after.
  (and pid
       (bind (((out _ status) (unit-run "pgrep" "-a" "-P" pid)))
         (and (eql status 0) (first (lines out))))))

(defun account-name ()
  "This process's login name: the password database's, else $USER."
  #-win32 (or (ignore-errors (sb-posix:passwd-name (sb-posix:getpwuid (sb-posix:getuid))))
              (uiop:getenv "USER"))
  #+win32 (uiop:getenv "USERNAME"))

;;; --- the unit ------------------------------------------------------------------

(defun own-account-home-p ()
  "Whether this process's $HOME is the account's own home, the folder the
password database names (ACCOUNT-HOME), compared by true name so a link to
it counts. True where there is no password entry to ask."
  ;; The service manager is the account's, one per user: systemd --user and
  ;; launchd's gui/<uid> domain hold ONE nodecode-gateway whatever $HOME a
  ;; process was handed. A borrowed $HOME -- a proof's scratch HOME -- has a
  ;; ~/.nodecode/ of its own that is not the account's default home, and
  ;; naming its gateway plainly took the account's (Sai's Mac, 2026-10-21:
  ;; a scratch HOME's first launch bootstrapped nodecode-gateway and the
  ;; account's own gateway exited 143).
  (let ((account (account-home)))
    (or (null account)
        (flet ((true (path) (namestring (or (ignore-errors (truename path))
                                            (uiop:ensure-directory-pathname path)))))
          (equal (true (user-homedir-pathname)) (true account))))))

(defun account-named-home-p (home)
  "Whether HOME is a home nodecode names for this account: the default one
or a named profile's, under the account's own $HOME (OWN-ACCOUNT-HOME-P)."
  (and (own-account-home-p)
       (or (equal (namestring home) (namestring (uiop:ensure-directory-pathname (default-home))))
           (profile-named-p home))))

(defun gateway-own-label (&optional (home *home*))
  "What HOME's gateway is called when no unit serves it yet, before any
suffix of the manager's own: nodecode-gateway for the account's default
home, nodecode-gateway-NAME for its named profile (a profile name is
already a unit name), and for any other home — a $NODECODE_HOME of the
operator's own, or the default home of a $HOME that is not the account's —
eight hex digits of its path's digest: two folders called the same are
still two organisms, and no borrowed $HOME takes the account's own name."
  (let ((home (uiop:ensure-directory-pathname home)))
    (cond ((not (account-named-home-p home))
           (format nil "nodecode-gateway-~a"
                   (subseq (sha256-text (namestring home)) 7 15)))
          ((profile-named-p home)
           (format nil "nodecode-gateway-~a" (profile-name home)))
          (t "nodecode-gateway"))))

(defun gateway-by-default-p (&optional (home *home*))
  "Whether HOME's gateway comes on by itself, at a boot or when a cell asks
to keep running (KEEP-RUNNING): the homes nodecode names for this account,
the default one and a named profile's. Any other folder $NODECODE_HOME names
-- a proof's scratch home among them, wherever it sits -- and any home under
a $HOME that is not the account's own is the operator's to turn on: a unit
written for it would come up at every boot, outliving the proof and the
folder."
  (account-named-home-p (uiop:ensure-directory-pathname home)))

(defun gateway-unit-name (&optional (home *home*) (manager *service-manager*))
  "HOME's gateway label, with .service under systemd."
  (unit-name (gateway-label home) manager))

(defun unit-name (label manager)
  (concatenate 'string label (if (eq manager :systemd) ".service" "")))

(defun gateway-unit-path (&optional (home *home*))
  "HOME's .service or .plist, or NIL where there is no unit folder."
  (and *unit-directory* (unit-file-path (gateway-label home))))

(defun gateway-unit-location (home &aux (label (gateway-label home)))
  "The manager name and file for one lookup of HOME's label."
  (values (unit-name label *service-manager*) (and *unit-directory* (unit-file-path label))))

(defun gateway-log-path (&optional (home *home*))
  "Where HOME's gateway writes under launchd, which keeps no journal:
Library/Logs/nodecode/<label>.log beside the LaunchAgents folder, stdout
and stderr both. NIL with no unit folder."
  (and *unit-directory*
       (merge-pathnames (format nil "Logs/nodecode/~a.log" (gateway-label home))
                        (uiop:pathname-parent-directory-pathname *unit-directory*))))

;;; OFF removes only a unit that carries it, and ON never writes over one that
;;; does not: a unit of that name someone else wrote — an older build's
;;; hand-made nodecode-gateway.service — is theirs.
(defparameter +unit-marker+ "nodecode gateway: "
  "How every unit this file writes names the home it serves, in its first
two lines: `# nodecode gateway: <home>' opens a systemd unit, and `<!--
nodecode gateway: <home> -->' follows a plist's XML declaration.")

(defun unit-file-text (path)
  (and path (ignore-errors (uiop:read-file-string path))))

(defun unit-marker (rows)
  "The marker's text, including an empty marker, in the first two lines."
  (loop for line in rows repeat 2 for at = (search +unit-marker+ line)
        when at return (subseq line (+ at (length +unit-marker+)))))

(defun unit-file-owner (path)
  "Whether PATH is one of our files, someone else's, or absent."
  (when (and path (probe-file path))
    (if (unit-marker (lines (unit-file-text path))) :ours :foreign)))

(defparameter +unit-xml-entities+ '((#\& . "&amp;") (#\< . "&lt;") (#\> . "&gt;") (#\" . "&quot;")))

(defun xml-escaped (text)
  "TEXT as XML character data."
  (ppcre:regex-replace-all "[&<>\"]" text
                          (lambda (match) (cdr (assoc (char match 0) +unit-xml-entities+)))
                          :simple-calls t))

(defun unit-quoted (text &key exec)
  "TEXT as one double-quoted word of a unit file: backslashes and quotes
escaped, `%' doubled — systemd's specifier sign — and, under EXEC, `$'
doubled too: ExecStart= expands variables, Environment= does not."
  (format nil "\"~a\"" (ppcre:regex-replace-all (if exec "[\\\\\"%$]" "[\\\\\"%]") text
                                                  (lambda (match)
                                                    (if (find match '("%" "$") :test #'string=)
                                                        (concatenate 'string match match)
                                                        (concatenate 'string "\\" match)))
                                                  :simple-calls t)))

;;; A home's own name hangs on the $HOME of the process asking: the same
;;; profile is nodecode-gateway-NAME from the account's own $HOME and a
;;; digest from a borrowed one. A `gateway on' asked from the other side
;;; therefore found no unit and wrote a second one for the same home; both
;;; ran, one serving and one waiting on the store, and an update's handoff
;;; raced between them. So the unit that already names a home -- by true
;;; name, through any link -- is that home's gateway, whatever it is called,
;;; and only a home no unit serves gets its own name.

(defun unit-file-path (label)
  "Where a unit called LABEL lives in the unit folder."
  (merge-pathnames (if (eq *service-manager* :launchd)
                       (concatenate 'string label ".plist")
                       (unit-name label *service-manager*))
                   *unit-directory*))

(defun true-home-name (folder)
  "FOLDER, a pathname or a native namestring, as a directory's true name
when it exists, else as written."
  (let ((path (uiop:ensure-directory-pathname
               (if (pathnamep folder) folder (uiop:parse-native-namestring folder)))))
    (namestring (or (ignore-errors (truename path)) path))))

(defun unit-unquoted (word)
  "WORD as UNIT-QUOTED wrote it, read back: its quotes off, `\\X' as X and
`%%' as `%'."
  (let ((bare (if (and (>= (length word) 2)
                       (char= #\" (char word 0) (char word (1- (length word)))))
                  (subseq word 1 (1- (length word)))
                  word)))
    (ppcre:regex-replace-all "\\\\(.)|%%" bare
                             (lambda (match escaped)
                               (declare (ignore match))
                               (or escaped "%"))
                             :simple-calls t)))

(defun xml-unescaped (text)
  "TEXT with the references XML-ESCAPED writes read back."
  (ppcre:regex-replace-all "&(?:amp|lt|gt|quot);" text
                          (lambda (match) (string (car (rassoc match +unit-xml-entities+ :test #'string=))))
                          :simple-calls t))

(defun unit-file-home (path &aux (text (unit-file-text path)) (rows (lines text)))
  "The home the gateway unit file serves, by true name: NODECODE_HOME in the
unit or agent's environment, else its marker."
  (let ((named (or (loop for line in rows
                         for word = (and (uiop:string-prefix-p "Environment=" line)
                                         (unit-unquoted (string-trim " " (subseq line 12))))
                         when (and word (uiop:string-prefix-p "NODECODE_HOME=" word)) return (subseq word 14))
                   (and text (ppcre:register-groups-bind (value)
                                 ("<key>NODECODE_HOME</key>\\s*<string>([^<]*)</string>" text)
                               (xml-unescaped value)))
                   (when-let (marker (unit-marker rows))
                     (string-trim " " (ppcre:regex-replace "\\s*-->\\s*$" marker ""))))))
    (and (plusp (length named)) (true-home-name named))))

(defun gateway-unit-files ()
  "Every gateway unit file nodecode wrote in the unit folder, by name."
  (and *unit-directory* (member *service-manager* '(:systemd :launchd))
       (sort (remove-if-not (lambda (path) (eq :ours (unit-file-owner path)))
                            (directory (unit-file-path "nodecode-gateway*") :resolve-symlinks nil))
             #'string< :key #'file-namestring)))

(defun gateway-units-serving (&optional (home *home*) &aux (true (true-home-name home)))
  "The gateway unit files nodecode wrote that serve HOME, by name."
  (remove-if-not (lambda (path) (equal true (unit-file-home path))) (gateway-unit-files)))

(defun gateway-label (&optional (home *home*) &aux (own (gateway-own-label home)))
  "What HOME's gateway is called to the service manager, before any suffix
of the manager's own: its own name (GATEWAY-OWN-LABEL) when a unit has it or
none serves HOME, else the name of the unit nodecode wrote that does."
  ;; One look at the own name's file; the unit folder is read only when that
  ;; is not there.
  (or (and *unit-directory*
           (not (probe-file (unit-file-path own)))
           (when-let (serving (first (gateway-units-serving home)))
             (pathname-name serving)))
      own))

(defun gateway-store-owner (home)
  "The live store owner's pid and port, when there is one."
  (bind (((verdict pid port) (store-death-verdict (home-store-path home))))
    (when (eq verdict :live) (values pid port))))

(defun unit-serves-store-p (path home)
  "Whether the systemd unit at PATH owns HOME's store now."
  (when (eq *service-manager* :systemd)
    (when-let (owner (ignore-errors (gateway-store-owner home)))
      (bind (((out _ status) (ignore-errors (manager-run "show" (file-namestring path) "--property=MainPID")))
             (at (and (eql status 0) (stringp out) (search "MainPID=" out))))
        (and at (eql owner (parse-integer out :start (+ at 8) :junk-allowed t)))))))

(defun gateway-unit-duplicates ()
  "Every home two or more gateway units nodecode wrote serve: a list (HOME
KEPT . EXTRA) each, HOME its true name, KEPT the unit to keep -- the one
whose process serves the store now, else the one this process names the
home by (GATEWAY-OWN-LABEL), else the first -- and EXTRA the rest."
  ;; Asks the service manager, once a unit, only when a home has two.
  (let ((by-home (make-hash-table :test #'equal)))
    (dolist (path (gateway-unit-files))
      (when-let (home (unit-file-home path))
        (push path (gethash home by-home))))
    (sort (loop for home being the hash-keys of by-home using (hash-value paths)
                when (rest paths)
                  collect (let* ((paths (nreverse paths))
                                 (name (file-namestring (unit-file-path (gateway-own-label (pathname home)))))
                                 (kept (or (find-if (lambda (path) (unit-serves-store-p path home)) paths)
                                           (find name paths :key #'file-namestring :test #'string=)
                                           (first paths))))
                            (list* home kept (remove kept paths))))
          #'string< :key #'first)))

(defun unit-removal-command (path &aux (label (pathname-name path)))
  "The command that stops the gateway unit at PATH and takes it away."
  (format nil "~a && rm ~a"
          (if (eq *service-manager* :launchd)
              (format nil "launchctl bootout ~a" (launchd-target label))
              (format nil "systemctl --user disable --now ~a.service" label))
          (uiop:escape-sh-token (uiop:native-namestring path))))

(defun unit-working-directory (path)
  "The folder the systemd gateway unit file at PATH runs in, its
WorkingDirectory= line as GATEWAY-UNIT-TEXT wrote it, or NIL when it names
none."
  ;; A LaunchAgent always runs in the account's home folder.
  (let ((named (loop for line in (lines (unit-file-text path))
                     when (uiop:string-prefix-p "WorkingDirectory=" line)
                       return (ppcre:regex-replace-all
                               "%%" (string-left-trim "-" (string-trim " " (subseq line 17))) "%"))))
    (and (plusp (length named)) named)))

(defun gateway-working-directory (state &aux (kept (and (eq (gateway-state-installed state) :ours)
                                                         (unit-working-directory (gateway-state-file state)))))
  "The folder STATE's gateway runs in: the one its unit already names, so a
`gateway on' or `restart' run from elsewhere -- another profile's shell, an
agent's tool in another home -- never moves it; for a new unit, the folder
this command runs in, unless that is a nodecode home (NODECODE-HOME-FOLDER-P),
where the account's home folder stands in."
  ;; A restart from inside one profile's home rewrote six other profiles'
  ;; units to run there, and their lanes' tools then wrote and checkpointed
  ;; that home.
  (cond ((and kept (uiop:directory-exists-p kept) (not (nodecode-home-folder-p kept))) kept)
        ((nodecode-home-folder-p (uiop:getcwd)) (or (account-home) (user-homedir-pathname)))
        (t (uiop:getcwd))))

(defun gateway-unit-text (&key (manager *service-manager*) (home *home*) (program (organism-binary))
                            (launcher (and (eq manager :launchd) (gateway-launcher-path)))
                            (path (uiop:getenv "PATH")) (user-home (uiop:getenv "HOME"))
                            (working-directory (uiop:getcwd))
                            ;; the XDG folders set here: a gateway resolving others reads another machine
                            (carried (loop for name in '("XDG_CONFIG_HOME" "XDG_CACHE_HOME" "XDG_DATA_HOME")
                                           for value = (uiop:getenv name)
                                           when (and (stringp value) (plusp (length value)))
                                             collect (cons name value))))
  "The unit that serves a home's gateway under MANAGER: a systemd user unit
or a LaunchAgent -- whose LAUNCHER runs PROGRAM -- handed the rest of these
keys, HOME as a folder."
  (let* ((home (uiop:ensure-directory-pathname home))
         (account (account-home))
         ;; USER-HOME is the gateway's HOME only when it is not the account's own
         (own-home (and user-home (plusp (length user-home))
                        (or (null account)
                            (not (equal (namestring (uiop:ensure-directory-pathname user-home))
                                        (namestring account))))))
         (variables (append (list (cons "NODECODE_HOME"
                                        (string-right-trim "/\\" (uiop:native-namestring home))))
                            (when own-home (list (cons "HOME" user-home)))
                            carried
                            (when (and path (plusp (length path))) (list (cons "PATH" path))))))
    (ecase manager
      ;; restarts 5 s after any exit, stops on SIGTERM; notify + watchdog show a stopped image
      (:systemd
       (with-output-to-string (out)
         (format out "# ~a~a~%" +unit-marker+ (uiop:native-namestring home))
         ;; No After=network-online.target: a user manager has no such unit, and
         ;; the line would order nothing. What talks out tries again.
         (format out "[Unit]~%Description=nodecode gateway (~a)~%" (profile-name home))
         (format out "StartLimitIntervalSec=0~%~%")
         (format out "[Service]~%Type=notify~%NotifyAccess=main~%WatchdogSec=~ds~%"
                 *gateway-watchdog-seconds*)
         (format out "ExecStart=~a gateway run~%" (unit-quoted program :exec t))
         ;; The gateway is a process, not a session: preserve the folder from
         ;; which its unit was written so image-level relative paths agree with
         ;; the shell that enabled it. Session tools still use their durable cwd.
         ;; Bare, `%' doubled: systemd takes the line as the path and never
         ;; unquotes it, so a quoted one is not absolute and the unit would not
         ;; load (bad-setting).
         (format out "WorkingDirectory=~a~%"
                 (ppcre:regex-replace-all "%" (string-right-trim "/\\"
                                                                 (uiop:native-namestring
                                                                  (uiop:ensure-directory-pathname working-directory)))
                                          "%%"))
         (loop for (name . value) in variables
               do (format out "Environment=~a~%"
                          (unit-quoted (format nil "~a=~a" name value))))
         (format out "Restart=always~%RestartSec=5~%KillMode=mixed~%OOMPolicy=continue~%")
         (format out "TimeoutStopSec=60~%~%")
         (format out "[Install]~%WantedBy=default.target~%")))
      ;; no journal under launchd: stdout and stderr go to GATEWAY-LOG-PATH; the marker is line two
      (:launchd
       (let ((log (uiop:native-namestring (gateway-log-path home)))
             (working (string-right-trim
                       "/" (uiop:native-namestring
                            (or (and own-home (uiop:ensure-directory-pathname user-home))
                                account
                                home)))))
         (with-output-to-string (out)
           (format out "<?xml version=\"1.0\" encoding=\"UTF-8\"?>~%")
           ;; an XML comment may not hold two dashes in a row
           (format out "<!-- ~a~a -->~%" +unit-marker+
                   (ppcre:regex-replace-all "-(?=-)" (uiop:native-namestring home) "- "))
           (format out "<!DOCTYPE plist PUBLIC \"-//Apple//DTD PLIST 1.0//EN\" ~
                        \"http://www.apple.com/DTDs/PropertyList-1.0.dtd\">~%")
           (format out "<plist version=\"1.0\">~%<dict>~%")
           (format out "  <key>Label</key><string>~a</string>~%" (xml-escaped (gateway-label home)))
           (format out "  <key>ProgramArguments</key>~%  <array>~%")
           (dolist (word (list (uiop:native-namestring launcher) program "gateway" "run"))
             (format out "    <string>~a</string>~%" (xml-escaped word)))
           (format out "  </array>~%")
           (format out "  <key>EnvironmentVariables</key>~%  <dict>~%")
           (loop for (name . value) in variables
                 do (format out "    <key>~a</key><string>~a</string>~%"
                            (xml-escaped name) (xml-escaped value)))
           (format out "  </dict>~%")
           (format out "  <key>WorkingDirectory</key><string>~a</string>~%" (xml-escaped working))
           (format out "  <key>RunAtLoad</key><true/>~%")
           (format out "  <key>KeepAlive</key><true/>~%")
           (format out "  <key>ThrottleInterval</key><integer>5</integer>~%")
           (format out "  <key>ExitTimeOut</key><integer>60</integer>~%")
           (format out "  <key>StandardOutPath</key><string>~a</string>~%" (xml-escaped log))
           (format out "  <key>StandardErrorPath</key><string>~a</string>~%" (xml-escaped log))
           (format out "</dict>~%</plist>~%")))))))

;;; --- the state -----------------------------------------------------------------

(define-record (gateway-state (:copier nil) (:export :predicate :readers))
  "One home's gateway as the operating system and the store report it,
read in one pass by GATEWAY-STATE."
  ;; SUPPORTED is NIL where there is no background gateway, REASON saying why.
  ;; UNIT is its name and FILE its unit file; INSTALLED :OURS, :FOREIGN (a
  ;; unit of that name nodecode did not write) or NIL. ENABLED: it starts at
  ;; login. ACTIVE and SUB are systemd's ActiveState and SubState ("active"
  ;; "running", "activating" "auto-restart", "failed" ...), RESULT its last
  ;; Result unless that was success, MAIN-PID the unit's process. OWNER-PID
  ;; and OWNER-PORT name the store's live owner: the gateway itself, an older
  ;; orphaned gateway, or the shell it waits on; OWNER-GATEWAY is true when an
  ;; owner other than MAIN-PID is a gateway process (`nodecode gateway run').
  ;; LINGER: T when systemd keeps this account's units
  ;; running with no session open, NIL when it does not, :UNKNOWN. OFF: the
  ;; operator turned it off, and no cell turns it back on. CGROUP: the
  ;; running unit's control group under systemd, every process its stop ends.
  (unit "" :type string)
  (file nil)
  (supported nil)
  (reason nil)
  (installed nil)
  (enabled nil)
  (active nil)
  (sub nil)
  (result nil)
  (main-pid nil)
  (owner-pid nil)
  (owner-port nil)
  (owner-gateway nil)
  (linger :unknown)
  (off nil)
  (cgroup nil))

(access (state gateway-state))

(defun linger-state (&optional (user (account-name)))
  "T when logind keeps USER's systemd instance running with no session
open — its units start at boot and outlive a logout — NIL when it does not,
:UNKNOWN when loginctl cannot say."
  ;; NIL under launchd, which has no linger: an agent lives in the login
  ;; session.
  (cond ((not (eq *service-manager* :systemd)) nil)
        ((null user) :unknown)
        (t (multiple-value-bind (out err status)
               (unit-run "loginctl" "show-user" user "--property=Linger")
             (cond ((eql status 0) (and (search "Linger=yes" out) t))
                   ;; No session and no linger: logind holds no record of USER.
                   ((search "not logged in or lingering" (or err "")) nil)
                   (t :unknown))))))

(defun gateway-off-path (&optional (home *home*))
  (merge-pathnames "gateway-off" (uiop:ensure-directory-pathname home)))

(defun gateway-off-p (&optional (home *home*))
  "Whether the operator turned HOME's gateway off: then nothing but the
operator's own `gateway on' turns it back on."
  (and (probe-file (gateway-off-path home)) t))

(defun unit-status (unit)
  (ecase *service-manager*
    (:systemd (manager-run "show" unit
                          "--property=LoadState,ActiveState,SubState,UnitFileState,Result,MainPID,ControlGroup"))
    (:launchd (manager-run "print" (launchd-target unit)))))

(defun unit-status-refusal (out err status argv)
  (cond ((eq status :missing)
         (format nil "~a is not installed, and the background gateway runs under ~(~a~)"
                 (first argv) *service-manager*))
        ((eq *service-manager* :systemd)
         (cond ((not (eql status 0))
                (format nil "systemd has no user manager to talk to here~@[ (~a)~] — ~
                             `sudo loginctl enable-linger ~a' starts one" (answer-line err out) (account-name)))
               ((not (find #\= out))
                (format nil "`~{~a~^ ~}' printed nothing readable — `nodecode serve' in a ~
                             terminal you keep open runs the organism headless"
                        (subseq argv 0 (min 4 (length argv)))))))))

(defun unit-status-values (out status &aux (lines (lines (and (eql status 0) out))))
  "ENABLED, ACTIVE, SUB, RESULT, PID and CGROUP from the native answer.
Launchd's PID is the launcher; its child is the organism."
  (flet ((field (name)
           (loop for line in lines for equals = (position #\= line)
                 when (and equals (string= name (string-trim '(#\Space #\Tab) (subseq line 0 equals))))
                   return (string-trim '(#\Space #\Tab #\Return) (subseq line (1+ equals))))))
    (if (eq *service-manager* :systemd)
        (let ((result (field "Result")) (group (field "ControlGroup")))
          (values (equal (field "UnitFileState") "enabled") (field "ActiveState") (field "SubState")
                  (unless (member result '("" "success") :test #'equal) result)
                  (field "MainPID") (and (plusp (length group)) group)))
        (let* ((word (field "state")) (exit (field "last exit code")) (running (equal word "running")))
          (values (eql status 0) (if running "active" "inactive")
                  (cond (running "running")
                        ((member word '("waiting" "spawn scheduled") :test #'equal) "auto-restart")
                        (t "dead"))
                  (when (and exit (not (member exit '("0" "(never exited)") :test #'equal)))
                    (format nil "exit ~a" exit))
                  (launcher-child (field "pid")))))))

(defun gateway-state (&key (home *home*))
  "The fresh state of HOME's gateway from its unit and the store's ownership lock."
  (bind ((home (uiop:ensure-directory-pathname home))
         ((unit file) (gateway-unit-location home))
         (state (make-gateway-state :unit unit :file file :installed (unit-file-owner file)
                                    :off (gateway-off-p home))))
    (setf (values state.owner-pid state.owner-port) (gateway-store-owner home))
    (unless file (setf state.reason (platform-reason)) (return-from gateway-state state))
    (bind (((out err status argv) (unit-status unit)))
      (setf state.reason (unit-status-refusal out err status argv))
      (unless state.reason
        (bind (((enabled active sub result pid cgroup) (unit-status-values out status))
               (pid (ignore-errors (parse-integer (or pid "")))))
          (setf state.supported t state.enabled enabled state.active active state.sub sub state.result result
                state.main-pid (and pid (plusp pid) pid) state.cgroup cgroup state.linger (linger-state)))))
    (when (and state.owner-pid (not (eql state.owner-pid state.main-pid)))
      (setf state.owner-gateway (gateway-process-p state.owner-pid)))
    state))

(defun gateway-installed-p (&optional (home *home*))
  "Whether HOME's gateway is on: its unit file is there, and nodecode wrote
it."
  ;; One file read -- the unit folder's too when the home's own name has no
  ;; file (GATEWAY-LABEL) -- and no process spawned: what a reconnect lap, a
  ;; launch and a cell's start ask.
  (eq :ours (unit-file-owner (gateway-unit-path home))))

(defun gateway-process-p (pid)
  "Whether PID is a gateway — a nodecode serving `gateway run' — as far as
its command line says."
  ;; A warm launch image keeps the argv it was exec'd with, so a gateway reads
  ;; as one from its first instant.
  (and pid
       (search '("gateway" "run")
               ;; the command line off /proc on Linux, off ps on macOS (split on spaces)
               #+linux
               (let ((text (ignore-errors (uiop:read-file-string (format nil "/proc/~d/cmdline" pid)
                                                                 :external-format :latin-1))))
                 (and text (remove "" (split-nul text) :test #'string=)))
               #+darwin
               (multiple-value-bind (out err status)
                   (ignore-errors (run-bounded (list "ps" "-o" "command=" "-p" (princ-to-string pid))
                                               :seconds 5))
                 (declare (ignore err))
                 (and (eql status 0) (split-words out)))
               #-(or linux darwin) nil
               :test #'equal)
       t))

(defun process-cgroup (&optional (pid "self"))
  "The control group PID sits in, spelled as systemd spells a unit's
ControlGroup, or NIL where there is none to read."
  ;; cgroup v2 writes one line, `0::/PATH'; under v1 the systemd hierarchy's
  ;; line, `N:name=systemd:/PATH', names the same group.
  #+linux
  (loop for line in (lines (ignore-errors (uiop:read-file-string (format nil "/proc/~a/cgroup" pid))))
        for first = (position #\: line)
        for second = (and first (position #\: line :start (1+ first)))
        when (and second (or (uiop:string-prefix-p "0::" line) (search ":name=systemd:" line)))
          return (subseq line (1+ second)))
  #-linux (progn pid nil))

(defun process-lineage (&optional (pid (sb-posix:getpid)))
  "PID and every process it descends from, nearest first, off one process
table from ps; PID alone where ps cannot say."
  #-win32
  (multiple-value-bind (out err status)
      (ignore-errors (run-bounded (list "ps" "-axo" "pid=,ppid=") :seconds 10))
    (declare (ignore err))
    (let ((parents (make-hash-table)))
      ;; two integers a line, the pid and its parent
      (when (eql status 0)
        (loop for (id parent) on (mapcar (lambda (word) (ignore-errors (parse-integer word)))
                                         (split-words out))
              by #'cddr
              when (and id parent) do (setf (gethash id parents) parent)))
      (loop for each = pid then (gethash each parents)
            repeat 256
            while each
            collect each
            until (<= each 1))))
  #+win32 (list pid))

;;; --- what a restart leaves running -------------------------------------------
;;;
;;; Under systemd every process a gateway's tool shell starts sits in the
;;; unit's control group, a job it detached with setsid, nohup and `&' as much
;;; as the shell itself: none of them leaves the group. KillMode=mixed ends the
;;; whole group with the gateway, which is what an off means and what a restart
;;; must not: 2026-11-06, an update's restart SIGKILLed the keeper and watcher
;;; an agent had started for a rented GPU box, and the box was deleted for want
;;; of its keep-alive. So before a restart lets the unit stop, each process tree
;;; a shell left behind -- one whose parent is not in the group: the shell that
;;; started it is gone and the user manager took it in -- moves to a scope of
;;; its own beside the unit, which the stop does not touch. The image's own
;;; children stay in the group and end with it, as before.

(defun process-parent (pid)
  "PID's parent off /proc, or NIL when PID is gone or there is no /proc."
  #+linux
  (let* ((stat (ignore-errors (uiop:read-file-string (format nil "/proc/~d/stat" pid))))
         ;; `PID (COMM) STATE PPID ...': COMM may hold spaces and parentheses
         (close (and stat (position #\) stat :from-end t))))
    (and close (ignore-errors (parse-integer (second (split-words (subseq stat (1+ close))))))))
  #-linux (progn pid nil))

(defun group-holds-p (group own)
  "Whether the control group OWN is GROUP or one below it."
  (and group own (or (string= own group) (uiop:string-prefix-p (concatenate 'string group "/") own))))

(defun group-processes (group)
  "Every process in the control group GROUP, as PROCESS-CGROUP spells it, and
in the groups below it, off cgroupfs: a list of (PID . PARENT), a process
that ended while it was read left out."
  #+linux
  (let* ((hierarchy (if (probe-file "/sys/fs/cgroup/cgroup.controllers") "/sys/fs/cgroup" "/sys/fs/cgroup/systemd"))
         (folder (and group (uiop:string-prefix-p "/" group)
                      (uiop:directory-exists-p
                       (uiop:ensure-directory-pathname
                        (uiop:parse-native-namestring
                         (concatenate 'string hierarchy (string-right-trim "/" group)))))))
         (folders (and folder (list folder))))
    (when folder
      (uiop:collect-sub*directories folder t t (lambda (each) (pushnew each folders :test #'equal))))
    (loop for each in folders
          append (loop for word in (split-words (ignore-errors (uiop:read-file-string
                                                                 (merge-pathnames "cgroup.procs" each))))
                       for pid = (ignore-errors (parse-integer word))
                       for parent = (and pid (process-parent pid))
                       when parent collect (cons pid parent))))
  #-linux (progn group nil))

(defun detached-trees (table main)
  "The process trees in TABLE, one control group's (PID . PARENT) pairs, that
neither are MAIN nor descend from it inside the group: each a list of pids,
its root -- a process whose parent is outside the group -- first."
  (let ((children (make-hash-table))
        (inside (make-hash-table)))
    (loop for (pid . parent) in table
          do (setf (gethash pid inside) t)
             (push pid (gethash parent children)))
    (labels ((tree (pid)
               (cons pid (loop for child in (reverse (gethash pid children)) append (tree child)))))
      (loop for (pid . parent) in table
            unless (or (eql pid main) (gethash parent inside))
              collect (tree pid)))))

(defun process-command (pid)
  "PID's command name off /proc, or NIL."
  #+linux (let ((text (ignore-errors (uiop:read-file-string (format nil "/proc/~d/comm" pid)))))
            (and text (plusp (length text)) (string-right-trim '(#\Newline) text)))
  #-linux (progn pid nil))

(defun start-scope (name pids &key slice description)
  "Ask the user manager for the scope NAME holding the running PIDS: systemd's
StartTransientUnit, the call logind and a terminal make for a session's
processes. => (values OUTPUT ERROR-OUTPUT STATUS)."
  (let ((properties (append (list "PIDs" "au" (princ-to-string (length pids)))
                            (mapcar #'princ-to-string pids)
                            (list "CollectMode" "s" "inactive-or-failed")
                            (and description (list "Description" "s" description))
                            (and slice (list "Slice" "s" slice)))))
    (apply #'unit-run "busctl" "--user" "call" "org.freedesktop.systemd1" "/org/freedesktop/systemd1"
           "org.freedesktop.systemd1.Manager" "StartTransientUnit" "ssa(sv)a(sa(sv))" name "fail"
           (princ-to-string (+ 2 (if description 1 0) (if slice 1 0)))
           (append properties (list "0")))))

(defparameter *keep-wait-seconds* 3
  "How long KEEP-SHELL-JOBS waits for the user manager to move what it asked for.")

;; A drop-in with DelegateSubgroup= puts the gateway in a group below its
;; unit's, and that group holds none of the jobs beside it. The manager names
;; the unit's own group; it is taken only when it says this process is the
;; unit's main one and the group holds it, never read out of the path.
(defun serving-unit-cgroup (&aux (own (process-cgroup)))
  "The control group of the unit this process is the gateway of, as systemd
names it, or this process's own when systemd does not say so."
  (or (when (and own (eq *service-manager* :systemd))
        (bind (((out err status) (unit-status (gateway-unit-name)))
               ((enabled active sub result pid group) (unit-status-values out status)))
          (declare (ignore err enabled active sub result))
          (and group (equal pid (princ-to-string (sb-posix:getpid))) (group-holds-p group own) group)))
      own))

(defun keep-shell-jobs (&key (group (serving-unit-cgroup)) (main (sb-posix:getpid)))
  "Move each process tree a shell left running in the systemd control group
GROUP -- every one beside MAIN's, the gateway's own -- to a scope of its own,
so that the stop of GROUP's unit which a restart takes does not end it. => one
plist a tree: :SCOPE, :PIDS, :COMMAND its root's, :KEPT once the tree left
GROUP, :WHY when it did not."
  (when (and (eq *service-manager* :systemd) group (plusp (length group)))
    (let* ((parts (remove "" (uiop:split-string group :separator "/") :test #'string=))
           (unit (car (last parts)))
           (slice (let ((above (car (last parts 2))))
                    (and above (uiop:string-suffix-p above ".slice") (not (equal above unit)) above)))
           (base (if (uiop:string-suffix-p unit ".service") (subseq unit 0 (- (length unit) 8)) unit))
           (jobs (loop for tree in (detached-trees (group-processes group) main)
                       for root = (first tree)
                       for name = (format nil "~a-job-~d.scope" base root)
                       for command = (process-command root)
                       collect (multiple-value-bind (out err status)
                                   (handler-case
                                       (start-scope name tree :slice slice
                                                    :description (format nil "~@[~a, ~]kept from ~a's restart"
                                                                         command unit))
                                     (error (condition) (values "" (princ-to-string condition) nil)))
                                 (list :scope name :pids tree :command command :kept nil
                                       :why (and (not (eql status 0))
                                                 (or (answer-line err out) "the user manager did not answer")))))))
      ;; The scope starts as a job of the manager's: wait for it to take the
      ;; processes, or the stop that follows ends them all the same.
      (loop with deadline = (+ (get-internal-real-time)
                               (* *keep-wait-seconds* internal-time-units-per-second))
            do (dolist (job jobs)
                 (unless (or (getf job :why) (getf job :kept))
                   (setf (getf job :kept)
                         (notany (lambda (pid) (group-holds-p group (process-cgroup pid)))
                                 (getf job :pids)))))
            until (or (every (lambda (job) (or (getf job :why) (getf job :kept))) jobs)
                      (> (get-internal-real-time) deadline))
            do (sleep 0.05))
      (dolist (job jobs jobs)
        (unless (or (getf job :kept) (getf job :why))
          (setf (getf job :why) (format nil "still in ~a after ~ds" unit *keep-wait-seconds*)))))))

(defun kept-jobs-text (jobs)
  "What KEEP-SHELL-JOBS did, JOBS, in one line, or NIL when it found none."
  (flet ((name (job &aux (pids (getf job :pids)))
           (format nil "~@[~a ~](pid ~d~@[, ~d processes~])" (getf job :command) (first pids)
                   (and (rest pids) (length pids)))))
    (let ((kept (remove-if-not (lambda (job) (getf job :kept)) jobs))
          (lost (remove-if (lambda (job) (getf job :kept)) jobs)))
      (when jobs
        (format nil "~{~a~^; ~}"
                (append (when kept
                          (list (format nil "kept ~d job~:p a shell left running out of the stop: ~{~a~^, ~}"
                                        (length kept)
                                        (loop for job in kept
                                              collect (format nil "~a in ~a" (name job) (getf job :scope))))))
                        (loop for job in lost
                              collect (format nil "the stop ends ~a: ~a" (name job) (getf job :why)))))))))

(defun inside-gateway-p (state)
  "Whether this process runs inside STATE's gateway, so that the stop which
ends the gateway ends it too."
  ;; Under systemd, a process in the unit's control group: an agent's tool
  ;; shell, what that shell started, a tmux server it left detached. KillMode
  ;; is mixed, so the stop kills whatever the group still holds once the
  ;; gateway exits. Elsewhere, the gateway's own process or one descended
  ;; from it.
  (let ((group state.cgroup)
        (own (process-cgroup))
        (orphan (and (orphaned-gateway-p state) state.owner-pid)))
    (cond ((and group own (group-holds-p group own)) t)
          ((and group own (null orphan)) nil)
          (t (let ((lineage (process-lineage)))
               (and (or (and (not (and group own)) state.main-pid (member state.main-pid lineage))
                        (and orphan (member orphan lineage)))
                    t))))))

(defun inside-own-gateway-p (&key (home *home*))
  "Whether this process runs inside HOME's gateway (INSIDE-GATEWAY-P), where a
plain stop or restart refuses: what /gateway's forced rows are for."
  (inside-gateway-p (gateway-state :home home)))

(defun refuse-from-inside (state home verb)
  "Refuse VERB (\"stop\" or \"restart\") of HOME's gateway, STATE, when this
process runs inside it (INSIDE-GATEWAY-P)."
  ;; 2026-11-03: a scratch script an agent ran from its gateway's tool shell
  ;; inherited that gateway's home, and its cleanup's `gateway off' stopped the
  ;; gateway it ran inside. The stop killed it part way, and the bot stayed
  ;; down for hours. A restart from inside would end the asking turn the same
  ;; way, and point the unit at whatever build asked.
  (when (inside-gateway-p state)
    (gateway-fail "this process runs inside ~a, the gateway it would ~a (home ~a), and the ~a ~
                   would end this process part way: nothing was done. A script meant for ~
                   another home sets NODECODE_HOME for it first; --force ~as this gateway anyway"
                  state.unit verb (uiop:native-namestring home) verb verb)))

;;; --- on, off, restart ------------------------------------------------------------

(defun write-unit (file text)
  "FILE holding TEXT, written through a hidden sibling and a rename, and
only when it holds anything else. => T when it was written."
  (unless (equal text (and (probe-file file) (unit-file-text file)))
    (write-file-atomically file text)
    t))

(defparameter +unit-additions+ '("OOMPolicy=continue")
  "The service lines an update adds to a systemd unit an older build wrote.")
;; Only what systemd takes on a running service at a daemon-reload. A
;; WatchdogSec= added under a process that started without one would have
;; systemd kill it for a heartbeat it was never told to send.

(defun renew-gateway-unit (&aux (file (gateway-unit-path)))
  "Add the lines of +UNIT-ADDITIONS+ this home's systemd unit lacks and have
systemd read them, the gateway running on. => T when the unit changed."
  ;; An update lands code: neither a release gone live nor the exit systemd
  ;; starts again from writes the unit, and `gateway on' and `restart', which
  ;; do, may never be run again. Those write it whole, on the operator's
  ;; word; this runs unasked, so every line already there stays, an
  ;; OOMPolicy= of the operator's own included.
  (when (and (eq *service-manager* :systemd) (gateway-installed-p))
    (let* ((text (unit-file-text file))
           (added (remove-if (lambda (line)
                               (ppcre:scan (format nil "(?m)^\\s*~a\\s*=" (subseq line 0 (position #\= line)))
                                           text))
                             +unit-additions+)))
      (when (and added
                 (write-unit file (ppcre:regex-replace "(?m)^\\[Service\\]\\n" text
                                                       (list :match (format nil "~{~a~%~}" added)))))
        (manager-or-fail "daemon-reload")
        (format *error-output* "~&gateway: ~{~a~^, ~} added to ~a~%" added (file-namestring file))
        t))))

(defun require-supported (state) (unless state.supported (gateway-fail "~a" state.reason)) state)

(defun stop-gateway-unit (unit home pid orphan operation)
  "Stop or restart UNIT under its own manager. Watch the organism itself
when launchd stops its launcher, or when the manager doesn't own PID."
  (let ((systemd (ecase *service-manager* (:systemd t) (:launchd nil))))
    (call-ending-a-stuck-organism
     (if systemd (and orphan pid) pid) home
     (lambda ()
       (if systemd
           (manager-or-fail (ecase operation (:off "stop") (:restart "restart")) unit)
           (ecase operation
             (:reload-agent (boot-out-agent unit :seconds (max 10 (+ *gateway-stop-seconds* 5))))
             (:restart (manager-or-fail "kickstart" "-k" (launchd-target unit)))
             (:off
              (multiple-value-bind (out err status argv) (manager-run "bootout" (launchd-target unit))
                (unless (or (eql status 0) (not (agent-loaded-p unit)))
                  (manager-refusal argv err out)))))))
     :signal-first (or systemd orphan))))

(defun arm-gateway (state home program &key restart)
  "Write the unit when changed, then enable it or restart it. Keep each
manager's ordering: launchd only reads the plist at bootstrap; systemd
reloads the changed unit and protects detached jobs before its restart."
  (bind ((unit state.unit)
         (text (and program (gateway-unit-text :home home :program program
                                               :working-directory (gateway-working-directory state))))
         ((pid orphan) (when restart (stopped-organism state))))
    (ecase *service-manager*
      (:systemd
       (when (and text (write-unit state.file text)) (manager-or-fail "daemon-reload"))
       (if restart
           (progn
             (when-let (line (and state.main-pid
                                  (kept-jobs-text (keep-shell-jobs :group state.cgroup :main state.main-pid))))
               (format *error-output* "~&restart: ~a~%" line))
             (stop-gateway-unit unit home pid orphan :restart))
           (manager-or-fail "enable" "--now" unit)))
      (:launchd
       ;; launchd opens the log file but does not create its directory.
       (unless restart (ensure-directories-exist (gateway-log-path home)))
       (when text (install-gateway-launcher))
       (let ((loaded (and (not restart) (agent-loaded-p unit)))
             (written (and text (write-unit state.file text)))
             (target (launchd-target unit)))
         (when (and written (or restart loaded))
           (unless restart (setf (values pid orphan) (stopped-organism state)))
           (stop-gateway-unit unit home pid orphan :reload-agent))
         (unless restart (manager-run "enable" target))
         (cond ((or written (and (not restart) (not loaded)))
                (manager-or-fail "bootstrap" (launchd-domain) (uiop:native-namestring state.file)))
               (restart (stop-gateway-unit unit home pid orphan :restart)))
         (unless restart (manager-run "kickstart" target)))))))

(defun gateway-on (&key (home *home*) auto (program (organism-binary)))
  "Run HOME's gateway in the background from now on and at every login:
write its unit — again whenever what it would run has changed — have the
service manager run it, and on Linux ask logind to keep it
running after a logout."
  ;; It starts at once; while a shell owns the store it waits, and takes the
  ;; organism over when that shell closes. AUTO is a cell asking
  ;; (KEEP-RUNNING), not the operator: it answers :OFF, touching nothing, once
  ;; the operator turned the gateway off, and leaves a gateway that is already
  ;; on as it is. PROGRAM is what the unit runs, ORGANISM-BINARY's answer by
  ;; default. => the GATEWAY-STATE after, or :OFF. A machine with no
  ;; background gateway, a unit of that name nodecode did not write, no binary
  ;; to run and a refusal from the service manager are each a GATEWAY-ERROR
  ;; saying so.
  (let ((state (require-supported (gateway-state :home home))))
    (when (eq state.installed :foreign)
      (gateway-fail "~a is a unit nodecode did not write, so it stays as it is; ~
                     move it aside, then turn the gateway on again"
                    (uiop:native-namestring state.file)))
    (cond
      ((and auto (gateway-state-off state)) :off)
      ((and auto (eq (gateway-state-installed state) :ours)) state)
      (t
       (unless program
         (gateway-fail "this image is not the nodecode executable, so there is no binary ~
                        for the unit to run"))
       (arm-gateway state home program)
       (ignore-errors (delete-file (gateway-off-path home)))
       ;; logind keeps the account's systemd up with no session: polkit grants most accounts that
       (let ((user (account-name)))
         (when (and (eq *service-manager* :systemd) user (not (eq t (linger-state user))))
           (unit-run "loginctl" "enable-linger" user)))
       (gateway-state :home home)))))

(defun gateway-off (&key (home *home*) (mark t) force)
  "Stop HOME's gateway and take it out of every login: its unit disabled,
its file removed, then its process stopped — the file first, because a
shell attached to this gateway reads the file to tell a stop from a
restart, and must find it gone by the time the gateway lets the store go
and the shell takes the organism over. Refused from inside that gateway
unless FORCE (REFUSE-FROM-INSIDE)."
  ;; Under MARK — the operator's off —
  ;; the home keeps a note of it, and no cell turns the gateway back on
  ;; (GATEWAY-ON :AUTO); PROFILE-DELETE passes NIL, the home about to go. A unit
  ;; nodecode did not write is left alone. The note is written before the
  ;; stop: a stop asked from inside the gateway (its own page's off, a forced
  ;; off from its shell) ends the asking process with it, and what came after
  ;; never ran; the reload and reset after it only tidy systemd's view, and
  ;; the next `gateway on' reloads anyway. => the GATEWAY-STATE after.
  (bind (((unit file) (gateway-unit-location home))
         (ours (eq :ours (unit-file-owner file)))
         (state (and ours (gateway-state :home home))))
    (when (and ours (not force)) (refuse-from-inside state home "stop"))
    (when mark
      (with-output-file (out (gateway-off-path home)) (format out "turned off at ~a~%" (iso-now))))
    (when ours
      (bind (((pid orphan) (stopped-organism state))
             (systemd (ecase *service-manager* (:systemd t) (:launchd nil))))
        (when systemd (manager-run "disable" unit))
        (delete-file file)
        ;; Stop the loaded unit before reloading: it still has KillMode=mixed.
        (stop-gateway-unit unit home pid orphan :off)
        (when systemd (manager-run "daemon-reload") (manager-run "reset-failed" unit)))))
  (gateway-state :home home))

;;; --- a stop that reaches a frozen organism -----------------------------------
;;; launchd stops an agent by signalling the process it started -- the
;;; launcher -- and past ExitTimeOut kills that process alone. The launcher
;;; hands the stop on to the organism; an organism that cannot take it --
;;; frozen, its runtime wedged -- outlived the launcher's kill holding the
;;; store and its port, the organism launchd started next waited behind it
;;; for good, and `gateway restart' said the gateway restarted (2026-12-02,
;;; macOS). An already-orphaned gateway holding the store is outside the unit
;;; on systemd too, so a stop signals it first and kills it past the bound.


(defun store-held-by-p (pid home)
  "Whether PID holds HOME's store now."
  (and pid (eql (gateway-store-owner home) pid)))

(defun stopped-organism (state)
  "The organism a stop of STATE's gateway is meant to end: the pid serving
its store -- whether STATE's unit runs it or an earlier gateway left it
behind -- unless that is this process, or NIL. Second value: T when that
pid is an orphan the service manager will not signal."
  (let* ((orphan (orphaned-gateway-p state))
         (pid (and (or (gateway-serving-p state) orphan) state.owner-pid)))
    (if (and pid (not (eql pid (sb-posix:getpid))))
        (values pid (and orphan t))
        (values nil nil))))

(defun call-ending-a-stuck-organism (pid home thunk &key signal-first)
  "THUNK, a stop of HOME's gateway, with PID -- the organism that held
HOME's store -- killed when it still holds the store *GATEWAY-STOP-SECONDS*
after THUNK began. With SIGNAL-FIRST, PID is an orphan the service manager
will not signal, so it receives SIGTERM before the watch begins. => THUNK's
values. A PID that holds the store past its kill is a GATEWAY-ERROR."
  (unless pid
    (return-from call-ending-a-stuck-organism (funcall thunk)))
  (when signal-first
    #-win32 (ignore-errors (sb-posix:kill pid sb-posix:sigterm)))
  ;; Watched beside THUNK, not after it: launchctl may wait out the
  ;; launcher's ExitTimeOut before it returns, and the kill is what ends that
  ;; wait. An organism that takes its stop lets the store go in seconds and
  ;; the watch ends there; one THUNK failed for is left alone.
  (let* ((ends (deadline-after *gateway-stop-seconds*))
         (state (list :watching))
         (watcher (bt2:make-thread
                   (lambda ()
                     (wait-until (lambda () (or (not (eq (car state) :watching))
                                                (not (store-held-by-p pid home))))
                                 ends 0.1)
                     (when (and (eq (car state) :watching) (store-held-by-p pid home))
                       #-win32 (ignore-errors (sb-posix:kill pid sb-posix:sigkill))
                       (setf (car state) :killed)))
                   :name "gateway stop watch")))
    (multiple-value-prog1
        (let ((returned nil))
          (unwind-protect (multiple-value-prog1 (funcall thunk) (setf returned t))
            (unless returned (setf (car state) :abandoned))
            (bt2:join-thread watcher)))
      (when (eq (car state) :killed)
        (wait-until (lambda () (not (store-held-by-p pid home))) (deadline-after 5) 0.1)
        (when (store-held-by-p pid home)
          (gateway-fail "pid ~d is still running after SIGKILL" pid))
        (format *error-output* "~&gateway: pid ~d did not stop after ~ds (killed)~%"
                pid *gateway-stop-seconds*)))))

(defun gateway-restart (&key (home *home*) (program (organism-binary)) force)
  "Restart HOME's gateway on what its unit would run now: the unit
rewritten first when that changed - an update moved the binary, the PATH
moved - so it comes back on this build, with the config as it is now."
  ;; Refused while the gateway is off, and from inside it unless FORCE
  ;; (REFUSE-FROM-INSIDE). => the GATEWAY-STATE after.
  (let ((state (require-supported (gateway-state :home home))))
    (unless (eq state.installed :ours)
      (gateway-fail "the gateway is off; `gateway on' starts it"))
    (unless force
      (refuse-from-inside state home "restart"))
    (arm-gateway state home program :restart t)
    (gateway-state :home home)))

(defun gateway-start-argv (&optional (home *home*))
  "The command that asks the service manager to start HOME's gateway —
what GATEWAY-START runs, for a shell's log line."
  (manager-argv (ecase *service-manager*
                  (:systemd (list "start" (gateway-unit-name home)))
                  (:launchd (list "kickstart" (launchd-target (gateway-unit-name home)))))))

(defun gateway-start (&optional (home *home*))
  "Ask the service manager to start HOME's gateway — nothing, while it
runs."
  ;; The reconnect ladder's rung for a store the gateway serves: the operating
  ;; system brings the organism back, never a process detached beside it that
  ;; `gateway off' could not stop. => T when the manager took the job.
  (eql 0 (nth-value 2 (apply #'unit-run (gateway-start-argv home)))))

(defun gateway-log-argv (&key (home *home*) (lines 60) follow)
  "The command that reads HOME's gateway log — journalctl for a systemd
unit, tail for a launchd agent's file: the last LINES, and under FOLLOW
everything after them as it comes."
  (ecase *service-manager*
    (:systemd
     (append (list "journalctl" "--user" "--unit" (gateway-unit-name home)
                   "--lines" (princ-to-string lines) "--output" "short-iso")
             (if follow (list "--follow") (list "--no-pager"))))
    (:launchd
     (append (list "tail" "-n" (princ-to-string lines))
             (when follow (list "-f"))
             (list (uiop:native-namestring (gateway-log-path home)))))))

(defun gateway-log-text (&key (home *home*) (lines 60))
  "The last LINES of HOME's gateway log, as journalctl prints them — or as
its file holds them under launchd."
  (unless (gateway-unit-path home)
    (gateway-fail "~a" (platform-reason)))
  (flet ((empty-log () (format nil "~a has written no log yet" (gateway-unit-name home))))
    (let ((argv (gateway-log-argv :home home :lines lines)))
      (when (and (eq *service-manager* :launchd) (not (probe-file (gateway-log-path home))))
        (return-from gateway-log-text (empty-log)))
      (bind (((out err status) (funcall *unit-runner* argv))
             (text (and (eql status 0) (string-right-trim '(#\Newline #\Space) out))))
        (unless (eql status 0)
          (gateway-fail "~a could not read the gateway's log~@[: ~a~]" (first argv) (answer-line err out)))
        (if (plusp (length text)) text (empty-log))))))

;;; --- the shells' text --------------------------------------------------------------

(defun gateway-serving-p (state &aux (owner state.owner-pid))
  "Whether STATE's gateway is the store's owner: systemd's main process and
the pid the store's lock names are one."
  (and owner (eql owner state.main-pid)))

(defun orphaned-gateway-p (state &aux (owner state.owner-pid))
  "Whether HOME's store is held by another gateway (`nodecode gateway run')
that STATE's unit no longer runs."
  (and owner (not (eql owner state.main-pid)) (gateway-state-owner-gateway state)))

(defun gateway-command-name (&optional (home *home*))
  "The CLI command prefix for HOME's gateway: `nodecode gateway` for the
default home, `nodecode -p NAME gateway` for a named profile."
  (if (profile-named-p home)
      (format nil "nodecode -p ~a gateway" (profile-name home))
      "nodecode gateway"))

(defun gateway-verb-hint (command verb)
  "VERB as a hint in COMMAND's report names it: the words to type after a
command line's COMMAND, or for a slash command, whose verbs are rows of the
dialog it answers typed alone, what the row does and where it is."
  (if (uiop:string-prefix-p "/" command)
      (format nil "~a in ~a"
              (cond ((string= verb "logs") "its log")
                    ((string= verb "restart") "a restart")
                    ((string= verb "on") "turning it on")
                    (t verb))
              command)
      (format nil "`~a ~a`" command verb)))

(defun gateway-summary (state &key live (command "gateway")
                              &aux (orphan (orphaned-gateway-p state)) (serving (gateway-serving-p state))
                              (stopped (member state.active '("inactive" "deactivating") :test #'equal)))
  "The report's first line, after its label: where STATE's gateway stands,
and the one thing to do about it when there is one."
  (flet ((restart-hint () (if (uiop:string-prefix-p "/" command)
                            (format nil "restart in ~a" command) (format nil "run ~a restart" command)))
         (owner () (format nil "pid ~d~@[, port ~d~]" state.owner-pid state.owner-port)))
    (cond
     ((not (gateway-state-supported state)) (format nil "unavailable — ~a" state.reason))
     ((eq (gateway-state-installed state) :foreign)
      (format nil "off — ~a is a unit nodecode did not write, and it is left alone"
              (uiop:native-namestring state.file)))
     ((not (eq (gateway-state-installed state) :ours))
      (format nil "off~:[~; (you turned it off)~] — nothing keeps this organism running once ~
                   its last shell closes; ~a runs it in the background, and at every login"
              state.off (gateway-verb-hint command "on")))
     ((equal state.active "failed")
      (format nil "on, but it failed~@[ (~a)~] — ~a says why, ~a tries again"
              state.result (gateway-verb-hint command "logs") (gateway-verb-hint command "restart")))
     ((equal (gateway-state-sub state) "auto-restart")
      (format nil "on, restarting after it exited~@[ (~a)~] — ~a says why"
              state.result (gateway-verb-hint command "logs")))
     ;; A silent orphan matters even if the replacement unit is stopped.
     ((and (getf live :unanswered) (or orphan (and serving (not stopped))))
      (format nil "on, not responding: ~:[~;orphaned gateway (~]~a~:[~;)~] - ~a"
              orphan (owner) orphan (restart-hint)))
     (stopped (format nil "on, but stopped — ~a starts it" (gateway-verb-hint command "restart")))
     (serving
      (let ((started (getf live :started-at)))
        (format nil "on — serving: ~a~@[, up ~a~]~@[, build ~a~]~@[ (binary ~a)~]"
                (owner)
                (and (integerp started) (duration-text (- (unix-now) started)))
                (getf live :version)
                ;; a hot upgrade moved the definitions past the binary: say both
                (let ((binary (getf live :binary)))
                  (and binary (not (equal binary (getf live :version))) binary)))))
     (orphan (format nil "on, waiting on an older gateway (~a) - ~a" (owner) (restart-hint)))
     (state.owner-pid
      (format nil "on — waiting: pid ~d runs the organism now, and the gateway takes it over ~
                   when that closes"
              state.owner-pid))
     (t (format nil "on — starting~@[ (pid ~d)~]" state.main-pid)))))

(defun gateway-report (&optional (state (gateway-state)) &key live (command "gateway"))
  "STATE as the text a shell prints: where the gateway stands — serving,
waiting on a shell, starting, stopped, failed, off — whether it starts at
login and outlives a logout, its unit, and, while it serves, the lines the
organism keeps standing (a bot's state among them)."
  ;; LIVE is what the serving organism says of itself, a plist of :VERSION,
  ;; :STARTED-AT (unix seconds) and :NOTICES, (:UNANSWERED SECONDS) when it
  ;; answered nothing, or NIL; COMMAND how the calling
  ;; shell spells the command, which every hint quotes.
  (let ((rows (list (list "gateway" (gateway-summary state :live live :command command)))))
    (when (eq state.installed :ours)
      (push (list "login"
                  (cond ((not (gateway-state-enabled state))
                         (format nil "does not start at login — ~a makes it"
                                 (gateway-verb-hint command "on")))
                        ((eq *service-manager* :launchd)
                         (format nil "starts when you log in, and stops when you log out — ~
                                      an agent lives in your login session"))
                        ((eq t (gateway-state-linger state))
                         "starts at every login, and keeps running after you log out")
                        ((null (gateway-state-linger state))
                         (format nil "starts at every login, and stops when you log out — ~
                                      `sudo loginctl enable-linger ~a` keeps it running"
                                 (account-name)))
                        (t "starts at every login")))
            rows)
      (push (list (if (eq *service-manager* :launchd) "agent" "unit")
                  (if (uiop:string-prefix-p "/" command)
                      (format nil "~a — its log is in ~a" state.unit command)
                      (format nil "~a — `~a logs` reads its log" state.unit command)))
            rows))
    (loop for notice in (getf live :notices)
          for label = "standing" then ""
          do (push (list label notice) rows))
    (let ((width (reduce #'max rows :key (lambda (row) (length (first row))))))
      (format nil "~:{~va  ~a~%~}" (mapcar (lambda (row) (cons width row)) (nreverse rows))))))

(defparameter *gateway-verbs*
  (list
   (make-verb "status" "whether it runs, what it serves, whether it starts at login"
              :detail "What the command prints with no verb: serving, waiting for a shell to close, starting, stopped or failed; its pid, port, uptime and build; whether it starts at login and keeps running after a logout; and the lines the organism keeps standing, a bot's state among them.")
   (make-verb "setup" "connect a bot to it: Discord, Telegram, Slack" :arguments "[CHANNEL]"
              :detail "Opens the shell straight on a sheet that sets one channel up step by step (in a shell already open, /gateway's Set up rows), over the organism serving this home. It switches the channel's cell on, keeps the pasted bot token in a 0600 file in this home's secrets folder (or names the environment variable that holds it) and checks it against the platform, waits while the bot is in no server yet, has the rooms and people it answers picked from a checklist of what the token sees, and starts the channel. CHANNEL skips the choice: `setup discord'. Open it again to change one; /settings > Channels and the web page's Control > Channels edit the same section.")
   (make-verb "on" "run it in the background from now on, and at every login"
              :detail "Writes the unit the operating system runs — a systemd user unit on Linux, a LaunchAgent on macOS; nodecode-gateway, nodecode-gateway-NAME for a profile — enables and starts it, and on Linux asks logind to keep it running after you log out. While a shell runs the organism the gateway waits, and takes over when that shell closes; every shell opened after attaches to it. A bot or a cron job turns it on by itself, once, unless you turned it off.")
   (make-verb "off" "stop it, and stop starting it at login" :arguments "[--force]"
              :detail "Disables and stops the unit and removes it; nothing turns it back on by itself after that. A shell attached to it takes the organism over, and bots and cron jobs run while a shell is open. Run from inside the gateway it would stop (an agent's tool shell, a script that shell started) it refuses, since the stop would end it part way; --force stops it anyway.")
   (make-verb "restart" "restart it on this build, with the config as it is now" :arguments "[--force]"
              :detail "Rewrites the unit first when the binary or PATH it runs has changed, then restarts it. Run from inside that gateway it refuses, since the restart would end it part way; --force restarts it anyway.")
   (make-verb "logs" "its recent log" :arguments "[--follow]"
              :detail "The last 60 lines of its journal on Linux, of its log file on macOS; --follow, on the command line, keeps printing.")
   (make-verb "run" "the gateway in the foreground: what the unit runs"
              :detail "Serves this home's organism headless until stopped. While another process owns the store it waits, and takes the organism over when that one lets go.")
   (make-verb "help" "this text, or one verb's" :arguments "[VERB]"))
  "The gateway verbs, in help's order: what GATEWAY-TEXT reads, what
its help prints, what a mistyped verb is matched against.")

(defun gateway-text (args &key (command "gateway") live)
  "One gateway request as text: the shells' one entry — `nodecode gateway
...', /gateway — over *GATEWAY-VERBS*; with none, the state."
  ;; ARGS is the words after the command, one string or a list; COMMAND is how
  ;; the calling shell spells the command, which the help, the refusals and
  ;; every hint quote back. LIVE, a function of a GATEWAY-STATE answering what
  ;; the serving organism says of itself (GATEWAY-REPORT's LIVE), is the
  ;; shell's to give: asking the organism is a client's call, made only while
  ;; the gateway serves. `help [VERB]', or --help or -h anywhere, answers help
  ;; instead of acting. => the answer. A refusal is GATEWAY-ERROR;
  ;; GATEWAY-USAGE-ERROR for words the verbs cannot read, pointing at the
  ;; help.
  (with-verbs (args *gateway-verbs* :refusal gateway-usage-error
               :noun "gateway verb" :default "status" :command command
               :usage "usage: ~a [VERB]~%~%The gateway is this home's organism kept running by the operating system: in the background, at every login, after a crash. With no verb, ~a says where it stands.~%~%verbs~%~a")
    (flet ((report (state)
             (gateway-report state
                             :live (and live (or (gateway-serving-p state)
                                                 (orphaned-gateway-p state))
                                        (ignore-errors (funcall live state)))
                             :command command)))
      (let ((force (and (member verb '("off" "restart") :test #'string=)
                        (find "--force" words :test #'string=)
                        t)))
        (when force
          (setf words (remove "--force" words :test #'string=)))
        (unless (member verb '("logs" "run" "setup") :test #'string=)
          (nothing-more))
        (dispatch verb string=
          ("status" (report (gateway-state)))
          ("on" (format nil "the gateway is on~%~a" (report (gateway-on))))
          ("off" (format nil "the gateway is off~%~a" (report (gateway-off :force force))))
          ("restart" (format nil "the gateway restarted~%~a" (report (gateway-restart :force force))))
          ("logs" (when (member "--follow" words :test #'string=)
                    (usage-fail verb "--follow is the command line's: `nodecode gateway logs --follow'."))
                  (nothing-more)
                  (gateway-log-text))
          ("run" (usage-fail verb "run is the command line's own: `nodecode gateway run' serves in the foreground."))
          ("setup" (usage-fail verb "setup runs in the shell: `nodecode gateway setup discord' opens it there, and in a shell already open, /gateway's Set up rows; the web page's Control > Channels sets up the same section."))
          (t (error "the gateway verb ~a has no branch in GATEWAY-TEXT" verb)))))))
