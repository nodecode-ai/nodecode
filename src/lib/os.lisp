;;;; os.lisp --- what the organism asks of the operating system, in one place.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; The organism runs on Linux, macOS and Windows from one source tree, and
;;;; every place the three disagree is a function here with one arm per
;;;; platform behind a reader conditional: the shell a command string runs
;;;; through, a child that must outlive its parent, a bounded run, whether a
;;;; pid is alive, the lock a store owner holds, the flush before a publish,
;;;; the rename that publishes, the stdio severance under a TUI. Callers
;;;; name the need and never the platform; outside this file only the
;;;; terminal core, which owns the console, reads a #+win32, and what a
;;;; caller must say of the platform it says through PLATFORM.
;;;;
;;;; macOS is POSIX with util-linux missing: no setsid(1), so the session a
;;;; child leads and the double fork a detached child needs are spelled with
;;;; what every Mac carries — perl for the session, sh for the fork — and
;;;; SBCL reports the executable by the path it was started through, links
;;;; unresolved (paths.lisp, RESOLVE-RUNTIME).
;;;;
;;;; Windows is bound through the SB-WIN32 package SBCL builds its own
;;;; RUN-PROGRAM and file layer from — CreateProcessW and the STARTUPINFO
;;;; layout, the descriptor-to-HANDLE translation — so the ABI facts live in
;;;; one upstream place; the few calls SBCL does not wrap (a process handle,
;;;; a flush, a std handle) are declared here. A descriptor on Windows is a C
;;;; runtime descriptor over a HANDLE, which is why the file layer speaks
;;;; descriptors to sb-posix and handles to the kernel. The one shell is
;;;; bash on every platform that has it: /bin/bash (else /bin/sh), and on
;;;; Windows the sh.exe Git for Windows carries, itself bash — git is already
;;;; required for layers, so the shell comes with it, and every command
;;;; string, heredoc and exit convention the tool text teaches holds on all
;;;; three.

(in-package #:nodecode.kernel)

;;; --- the platform ------------------------------------------------------------

(defun platform ()
  "The operating system this image runs on, as one word: :LINUX, :DARWIN,
:WINDOWS, or :UNIX for any other POSIX SBCL runs on."
  ;; What a shell says of itself on the wire, what a skill's `platforms' line
  ;; is matched against — the one read, so no caller keeps a reader
  ;; conditional of its own.
  #+win32 :windows
  #+darwin :darwin
  #+linux :linux
  #-(or win32 darwin linux) :unix)

(defun architecture ()
  "The CPU this image runs on, as one word: :X64 or :ARM64."
  ;; Read from the build's own features, like `platform'. Not
  ;; uiop:architecture: the UIOP SBCL ships (3.3.1) maps :x86-64 to :x64 and
  ;; knows 32-bit :arm, but has no row for :arm64, so on Apple Silicon it
  ;; answers NIL -- and a release pointer named for NIL is a 404.
  #+x86-64 :x64
  #+arm64 :arm64
  #-(or x86-64 arm64) (error "no release is built for this CPU"))

(defun errno-text (errno)
  "The C runtime's words for ERRNO, the number a failed sb-posix call or a C
library call carries: `No such file or directory', `Read-only file system'."
  ;; SB-INT:STRERROR reads Windows' own message table there, numbered by
  ;; GetLastError, not by errno: errno 28 read `The printer is out of paper.'
  ;; and 13 `The data is invalid.'. The C runtime's strerror is the table the
  ;; number came from.
  #-win32 (sb-int:strerror errno)
  #+win32 (sb-alien:alien-funcall
           (sb-alien:extern-alien "strerror" (function sb-alien:c-string sb-alien:int))
           errno))

;;; --- Windows bindings SBCL does not carry ---------------------------------

(defmacro define-routines (&body routines)
  "A foreign routine for each row (C-NAME LISP-NAME RESULT (ARG TYPE)...): RESULT
and each TYPE are SB-ALIEN's, or SAP, INT or STR for the three most written."
  (let ((short '((sap . sb-sys:system-area-pointer) (int . sb-alien:int)
                 (str . sb-alien:c-string))))
    `(progn
       ,@(loop for (c-name name . types) in routines
               collect `(sb-alien:define-alien-routine (,c-name ,name) ,@(sublis short types))))))

#+win32
(progn
  (define-routines
    ("OpenProcess" %open-process sb-win32::handle (access sb-win32::dword) (inherit int)
     (pid sb-win32::dword))
    ("CreateFileW" %create-file sb-win32::handle (name sb-win32::system-string)
     (access sb-win32::dword) (share sb-win32::dword) (security (* t))
     (disposition sb-win32::dword) (attributes sb-win32::dword) (template sb-win32::handle))
    ("FlushFileBuffers" %flush-file-buffers int (handle sb-win32::handle))
    ("GetFileType" %get-file-type sb-win32::dword (handle sb-win32::handle))
    ("GetFileAttributesExW" %get-file-attributes-ex int (name sb-win32::system-string)
     (level int) (data sap))
    ("SetStdHandle" %set-std-handle int (which sb-win32::dword) (handle sb-win32::handle))
    ("SetEnvironmentVariableW" %set-environment-variable int (name sb-win32::system-string)
     (value sb-win32::system-string))
    ("GetEnvironmentStringsW" %get-environment-strings sap)
    ("FreeEnvironmentStringsW" %free-environment-strings int (block sap))
    ("SetProcessWorkingSetSize" %set-process-working-set-size int (process sb-win32::handle)
     (minimum (sb-alien:unsigned 64)) (maximum (sb-alien:unsigned 64)))
    ("K32GetProcessMemoryInfo" %get-process-memory-info int (process sb-win32::handle)
     (counters sap) (size sb-win32::dword))
    ("GetFinalPathNameByHandleW" %get-final-path-name sb-win32::dword
     (handle sb-win32::handle) (buffer sap) (size sb-win32::dword) (flags sb-win32::dword))
    ("GetFileInformationByHandle" %get-file-information-by-handle int
     (handle sb-win32::handle) (information sap))
    ("GetHandleInformation" %get-handle-information int (handle sb-win32::handle) (flags sap))
    ("InitializeProcThreadAttributeList" %initialize-attribute-list int (attributes sap)
     (count sb-win32::dword) (flags sb-win32::dword) (size sap))
    ("UpdateProcThreadAttribute" %update-attribute int (attributes sap) (flags sb-win32::dword)
     (attribute (sb-alien:unsigned 64)) (value sap) (size (sb-alien:unsigned 64))
     (previous sap) (returned sap))
    ("DeleteProcThreadAttributeList" %delete-attribute-list sb-alien:void (attributes sap))
    ("GetConsoleProcessList" %get-console-process-list sb-win32::dword (list sap)
     (count sb-win32::dword))
    ("CreateJobObjectW" %create-job-object sb-win32::handle (security (* t)) (name (* t)))
    ("AssignProcessToJobObject" %assign-process-to-job-object int (job sb-win32::handle)
     (process sb-win32::handle))
    ("TerminateJobObject" %terminate-job-object int (job sb-win32::handle) (code sb-win32::dword))
    ("FindFirstFileW" %find-first-file sb-win32::handle (pattern sb-win32::system-string) (data sap))
    ("FindNextFileW" %find-next-file int (handle sb-win32::handle) (data sap))
    ("FindClose" %find-close int (handle sb-win32::handle)))
  (defconstant +handle-flag-inherit+ 1)
  (defconstant +proc-thread-attribute-handle-list+ #x20002)
  (defconstant +extended-startupinfo-present+ #x80000)
  (defconstant +file-share-all+ 7)
  (defconstant +file-flag-backup-semantics+ #x02000000)
  (defconstant +file-attribute-directory+ #x10)
  (defconstant +file-attribute-reparse-point+ #x400)
  (defconstant +file-type-disk+ 1)
  (defconstant +process-query-limited-information+ #x1000)
  (defconstant +process-terminate+ #x0001)
  (defconstant +process-set-quota+ #x0100)
  (defconstant +still-active+ 259)
  (defconstant +error-file-not-found+ 2)
  (defconstant +error-path-not-found+ 3)
  (defconstant +error-access-denied+ 5)
  (defconstant +error-no-more-files+ 18)
  (defconstant +error-sharing-violation+ 32)
  (defconstant +error-directory+ 267)
  (defconstant +generic-read-write+ #xC0000000)
  (defconstant +open-existing+ 3)
  (defconstant +open-always+ 4)
  (defconstant +file-attribute-normal+ #x80)
  (defconstant +detached-process+ #x8)
  (defconstant +create-unicode-environment+ #x400)
  (defconstant +std-input-handle+ #xFFFFFFF6)
  (defconstant +std-output-handle+ #xFFFFFFF5)
  (defconstant +std-error-handle+ #xFFFFFFF4))

;;; --- the shell ---------------------------------------------------------------

(defun executable-names (name)
  "The file names the command NAME is found under in a PATH directory: NAME,
or on Windows, where a command named with no extension the shell runs is
looked for under each PATHEXT one in turn, those -- npx is npx.cmd."
  #-win32 (list name)
  #+win32
  (let ((extensions (remove "" (uiop:split-string (or (uiop:getenv "PATHEXT") ".COM;.EXE;.BAT;.CMD")
                                                  :separator ";")
                            :test #'string=))
        (dot (position #\. name :from-end t)))
    (if (and dot (member (subseq name dot) extensions :test #'string-equal))
        (list name)
        (mapcar (lambda (extension) (concatenate 'string name extension)) extensions))))

(defun executable-on-path (name)
  "NAME's truename in the first PATH directory holding it -- on Windows under
the first PATHEXT extension it is there with (EXECUTABLE-NAMES) -- or NIL."
  ;; Probed for NAME alone, every bare command on Windows read as absent: an
  ;; import skipped each MCP server `npx' starts as not on this box's PATH.
  (loop with files = (executable-names name)
        for directory in (uiop:split-string (or (uiop:getenv "PATH") "")
                                            :separator #+win32 ";" #-win32 ":")
        for folder = (and (plusp (length directory))
                          (ignore-errors (uiop:parse-native-namestring directory :ensure-directory t)))
        thereis (and folder
                     (loop for file in files
                           thereis (ignore-errors (probe-file (merge-pathnames file folder)))))))

;;; --- Git for Windows, past its redirectors -----------------------------------
;;; What Git for Windows puts on PATH are redirectors (git-wrapper.c in
;;; git-for-windows/MINGW-packages): bin\sh.exe and bin\bash.exe are its
;;; compat-bash, which runs usr\bin\bash.exe, and cmd\git.exe (bin\git.exe a
;;; copy) runs mingw64\bin\git.exe. Each is a process of its own that lays
;;; Git's environment over the one it inherited, starts the real program and
;;; waits on it: a command string cost 31.5 ms through bin\sh.exe and 21 ms
;;; through usr\bin\bash.exe, `git --version' 18 ms through cmd\git.exe and
;;; 10 ms through mingw64\bin\git.exe (T-442), and a scoop shim in front is a
;;; third process. So this image starts the real program itself, with the
;;; environment the redirector would have handed it, and keeps today's program
;;; wherever anything of that layout is missing.

(defparameter +git-toolchains+
  '(("mingw64" . "MINGW64") ("clangarm64" . "CLANGARM64") ("mingw32" . "MINGW32"))
  "Git for Windows' toolchain folders, each with the MSYSTEM its redirectors set.")

(defun shim-target (program)
  "The program the scoop shim PROGRAM starts -- the `path =' line of the .shim
file beside it -- or NIL when PROGRAM is no shim."
  (with-handlers ((error () nil))
    (with-open-file (in (make-pathname :type "shim" :defaults program) :if-does-not-exist nil)
      (when in
        (loop for line = (read-line in nil)
              while line
              for text = (string-trim '(#\Space #\Tab #\Return) line)
              for equals = (position #\= text)
              when (and equals (string-equal "path" (string-trim '(#\Space #\Tab) (subseq text 0 equals))))
                return (let ((value (string-trim '(#\Space #\Tab #\") (subseq text (1+ equals)))))
                         (and (plusp (length value)) (uiop:parse-native-namestring value))))))))

(defun real-path (path)
  "PATH with every link on the way to it followed, as a pathname, or NIL
when nothing is there."
  ;; TRUENAME follows a symbolic link, and on Windows leaves a junction -- the
  ;; installer's `current' -- as-is: a binary started through one would take
  ;; `current' for the release it is. The file's own handle says where it lies,
  ;; as \\?\C:\... or \\?\UNC\host\share\...
  #-win32 (ignore-errors (truename path))
  #+win32
  (let ((handle (%create-file (uiop:native-namestring path) 0 +file-share-all+ nil
                              +open-existing+ +file-flag-backup-semantics+ 0)))
    (unless (= handle sb-win32::invalid-handle)
      (with-cleanup ((sb-win32::close-handle handle))
        (let ((buffer (make-array 2048 :element-type '(unsigned-byte 8))))
          (sb-sys:with-pinned-objects (buffer)
            (let ((units (%get-final-path-name handle (sb-sys:vector-sap buffer) 1024 0)))
              (when (< 0 units 1024)
                (let ((name (sb-ext:octets-to-string buffer :external-format :utf-16le
                                                            :end (* 2 units))))
                  (uiop:parse-native-namestring
                   (cond ((uiop:string-prefix-p "\\\\?\\UNC\\" name)
                          (concatenate 'string "\\\\" (subseq name 8)))
                         ((uiop:string-prefix-p "\\\\?\\" name) (subseq name 4))
                         (t name))
                   :ensure-directory (uiop:directory-pathname-p path)))))))))))

#+win32
(defun file-identity (path)
  "Which file PATH, a native namestring, is -- links followed -- as one
string, VOLUME:INDEX, what device:inode is on POSIX; NIL when it cannot be
opened."
  ;; Windows' stat answers 0 for every file's inode, so device:inode names
  ;; one file for the whole volume. The file's own handle carries the volume's
  ;; serial number and the file's 64-bit index on it
  ;; (BY_HANDLE_FILE_INFORMATION: the serial at byte 28, the index's high and
  ;; low halves at 44 and 48).
  (let ((handle (%create-file path 0 +file-share-all+ nil
                              +open-existing+ +file-flag-backup-semantics+ 0)))
    (unless (= handle sb-win32::invalid-handle)
      (with-cleanup ((sb-win32::close-handle handle))
        (let ((information (make-array 52 :element-type '(unsigned-byte 8))))
          (sb-sys:with-pinned-objects (information)
            (let ((sap (sb-sys:vector-sap information)))
              (when (/= 0 (%get-file-information-by-handle handle sap))
                (format nil "~d:~d" (sb-sys:sap-ref-32 sap 28)
                        (logior (ash (sb-sys:sap-ref-32 sap 44) 32)
                                (sb-sys:sap-ref-32 sap 48)))))))))))

(defun git-redirector (program)
  "When PROGRAM is one of Git for Windows' redirectors, itself or behind a scoop
shim: a plist -- :ROOT Git's top folder, :KIND :SHELL (bin\\sh.exe,
bin\\bash.exe) or :GIT (cmd\\git.exe, bin\\git.exe), :FOLDER the redirector's
own folder, :TOOLCHAIN and :MSYSTEM -- and its real program as :PROGRAM, a
native namestring. NIL for anything else, and for a Git whose real programs are
not where its redirectors would look."
  ;; The layout is read where the redirector really lies, as it reads its own
  ;; (find_exe_realpath): through scoop's `current' junction to the version
  ;; folder, the root MSYS maps to /. :REDIRECTOR keeps the path the shim
  ;; names, which an update re-points, for when that folder is retired.
  (let* ((found (and program (ignore-errors (probe-file program)) (pathname program)))
         (target (and found (shim-target found)))
         (named (if target (and (ignore-errors (probe-file target)) target) found))
         (program (and named (real-path named))))
    (when program
      (let* ((name (string-downcase (file-namestring program)))
             (folder (uiop:pathname-directory-pathname program))
             (folder-name (string-downcase (or (car (last (rest (pathname-directory folder)))) "")))
             (root (uiop:pathname-parent-directory-pathname folder))
             (kind (cond ((and (equal folder-name "bin") (member name '("sh.exe" "bash.exe") :test #'equal))
                          :shell)
                         ((and (member folder-name '("cmd" "bin") :test #'equal) (equal name "git.exe"))
                          :git))))
        (when kind
          (loop for (toolchain . msystem) in +git-toolchains+
                for git = (probe-file (merge-pathnames (format nil "~a/bin/git.exe" toolchain) root))
                for bash = (probe-file (merge-pathnames "usr/bin/bash.exe" root))
                when (and git (or bash (eq kind :git)))
                  return (list :root root :kind kind :folder folder
                               :toolchain toolchain :msystem msystem
                               :redirector (uiop:native-namestring named)
                               :program (uiop:native-namestring
                                         (merge-pathnames (if (eq kind :shell)
                                                              "usr/bin/bash.exe"
                                                              (format nil "~a/bin/git.exe" toolchain))
                                                          root)))))))))

(defun native-folder (pathname)
  "PATHNAME, a folder, as a native namestring with no separator at its end."
  (string-right-trim "\\/" (uiop:native-namestring pathname)))

(defun git-redirector-environment (redirector &optional (environment (process-environment)))
  "ENVIRONMENT as REDIRECTOR (GIT-REDIRECTOR's plist) lays it over what it
inherits before it starts its real program -- setup_environment and
maybe_read_config in git-wrapper.c: MSYSTEM; PLINK_PROTOCOL=ssh unless set;
HOME unless set, HOMEDRIVE and HOMEPATH when that names a folder other than
System32, else USERPROFILE; PATH led by the toolchain's bin, usr\\bin and
HOME's bin; for the shell's compat-bash, EXEPATH its own folder; and the MSYS=
lines of etc\\git-bash.config ahead of any MSYS already set."
  (flet ((value (name)
           (let ((entry (find name environment :key #'environment-entry-name :test #'string-equal)))
             (and entry (subseq entry (min (length entry) (1+ (length name))))))))
    (let* ((root (native-folder (getf redirector :root)))
           (home (or (value "HOME")
                     (when-let (homepath (value "HOMEPATH"))
                       (let ((candidate (concatenate 'string (or (value "HOMEDRIVE") "") homepath))
                             (system32 (when-let (windows (value "SystemRoot"))
                                         (concatenate 'string windows "\\system32"))))
                         (and (not (and system32 (string-equal candidate system32)))
                              (uiop:directory-exists-p
                               (uiop:parse-native-namestring candidate :ensure-directory t))
                              candidate)))
                     (value "USERPROFILE")))
           (path (format nil "~a\\~a\\bin;~a\\usr\\bin;~@[~a~]~:[~;bin;~]~a"
                         root (getf redirector :toolchain) root
                         (and home (if (or (zerop (length home)) (find (char home (1- (length home))) "\\"))
                                       home
                                       (concatenate 'string home "\\")))
                         home (or (value "PATH") "")))
           (msys (with-handlers ((error () nil))
                   (with-open-file (in (merge-pathnames "etc/git-bash.config" (getf redirector :root))
                                       :if-does-not-exist nil)
                     (and in (loop for line = (read-line in nil)
                                   while line
                                   for text = (string-right-trim '(#\Return) line)
                                   when (uiop:string-prefix-p "MSYS=" text)
                                     collect (subseq text 5))))))
           (msys-value (let ((old (value "MSYS")))
                         (dolist (piece msys old)
                           (setf old (if old (format nil "~a ~a" piece old) piece))))))
      (environment-with
       (append (list (format nil "MSYSTEM=~a" (getf redirector :msystem))
                     (format nil "PATH=~a" path))
               (unless (value "PLINK_PROTOCOL") (list "PLINK_PROTOCOL=ssh"))
               (when (and home (not (value "HOME"))) (list (format nil "HOME=~a" home)))
               (when (eq (getf redirector :kind) :shell)
                 (list (format nil "EXEPATH=~a" (native-folder (getf redirector :folder)))))
               (when msys (list (format nil "MSYS=~a" msys-value))))
       environment))))

(defun windows-shell-candidate ()
  "The sh.exe a Windows image finds: on PATH, beside the git on PATH
(cmd\\git.exe by bin\\sh.exe), or in Git's two homes; NIL when none."
  (flet ((under (root &rest relative)
           (and root
                (some (lambda (piece)
                        (ignore-errors
                         (probe-file (merge-pathnames piece root))))
                      relative))))
    (or (executable-on-path "sh.exe")
        (when-let (git (executable-on-path "git.exe"))
          (under (uiop:pathname-parent-directory-pathname
                  (uiop:pathname-directory-pathname git))
                 "bin/sh.exe" "usr/bin/sh.exe"))
        (some (lambda (variable &aux (root (uiop:getenv variable)))
                (and (stringp root) (plusp (length root))
                     (under (uiop:parse-native-namestring root :ensure-directory t)
                            "Git/bin/sh.exe" "Programs/Git/bin/sh.exe")))
              '("ProgramFiles" "LOCALAPPDATA")))))

(define-startup-parameter *git-shell*
    #-win32 nil
    #+win32 (let ((redirector (git-redirector (windows-shell-candidate))))
              (and redirector (eq (getf redirector :kind) :shell) redirector))
  "On Windows, when the sh.exe found is Git for Windows' compat-bash: its
GIT-REDIRECTOR plist, whose usr\\bin\\bash.exe *SHELL* then is, started with
the environment the redirector would have laid down; else NIL.")

(define-startup-parameter *git-direct*
    #-win32 nil
    #+win32 (let ((redirector (git-redirector (executable-on-path "git.exe"))))
              (and redirector (eq (getf redirector :kind) :git) redirector))
  "On Windows, when the git.exe on PATH is Git for Windows' cmd\\git.exe
redirector: its GIT-REDIRECTOR plist, whose toolchain git.exe a child named
`git' then is; else NIL.")

(define-startup-parameter *shell*
    ;; Bash where the machine has it: the commands a model writes are bash --
    ;; `time', [[ ]], arrays, brace expansion -- and on Debian and Ubuntu
    ;; /bin/sh is dash, where `time' alone is "not found" (three of four
    ;; benchmark runs lost a call to it). Every script this image runs through
    ;; the shell is POSIX sh, which bash runs as written.
    ;; Windows: Git's bash past its compat-bash redirector, else the sh.exe found.
    #-win32 (or (and (probe-file "/bin/bash") "/bin/bash")
                (executable-on-path "bash")
                "/bin/sh")
    #+win32 (if *git-shell* (getf *git-shell* :program) (windows-shell-candidate))
  "The shell SHELL-ARGV runs command strings through, resolved when the
process starts: bash (/bin/bash, else the first on PATH), else /bin/sh;
Git for Windows' usr\\bin\\bash.exe, which its bin\\sh.exe runs, else the
sh.exe found; or NIL when the machine has none.")

(defun past-git-redirector (argv environment)
  "ARGV and ENVIRONMENT (NIL: this process's) as Git for Windows' redirector
would have started its real program: the shell *GIT-SHELL* names, and a child
named `git' when *GIT-DIRECT* names one, each with the redirector's
environment; anything else unchanged."
  ;; A Git uninstalled or moved under a running image: the redirector it was
  ;; found by, or PATH's own `git', answers as it did before.
  (let ((program (first argv)))
    (cond ((and *git-shell* (stringp program) (string-equal program (getf *git-shell* :program)))
           (if (probe-file program)
               (values argv (git-redirector-environment *git-shell* (or environment (process-environment))))
               (values (cons (getf *git-shell* :redirector) (rest argv)) environment)))
          ((and *git-direct* (stringp program) (member program '("git" "git.exe") :test #'string-equal)
                (probe-file (getf *git-direct* :program)))
           (values (cons (getf *git-direct* :program) (rest argv))
                   (git-redirector-environment *git-direct* (or environment (process-environment)))))
          (t (values argv environment)))))

(defun shell-argv (command &key login)
  "COMMAND, a string, as the argv that runs it through the shell: sh -c, or
sh -lc under LOGIN — a login shell reads the operator's profile, which is
where a credential helper's PATH lives."
  ;; Signals when the machine has no shell; on Windows that means no Git for
  ;; Windows.
  (check-type command string)
  (unless *shell*
    (error "no shell to run a command through: ~a"
           #+win32 "install Git for Windows (winget install Git.Git); its sh.exe is the shell"
           #-win32 "/bin/sh is missing"))
  (list (if (stringp *shell*) *shell* (uiop:native-namestring *shell*))
        (if login "-lc" "-c")
        command))

(define-startup-parameter *session-wrapper*
    #+linux (list "setsid" "-w")
    ;; setsid(1) in perl: forking first, as `setsid -w' does, when this process leads a group.
    #+darwin (and (probe-file "/usr/bin/perl")
                  (list "/usr/bin/perl" "-e" "use POSIX ();
if (getpgrp() == $$) {
  my $pid = fork();
  defined($pid) or exit 127;
  if ($pid) { waitpid($pid, 0); my $s = $?; exit(($s & 127) ? 128 + ($s & 127) : $s >> 8); }
}
defined(POSIX::setsid()) or exit 127;
exec { $ARGV[0] } @ARGV;
exit 127;" "--"))
    #-(or linux darwin) nil
  "What SESSION-ARGV puts in front of a command, resolved when the process
starts: NIL where a child cannot be given a session of its own, and then
the command is itself.")

(defun session-argv (argv)
  "ARGV wrapped so the child leads a session of its own — no controlling
terminal, so a program that touches /dev/tty fails cleanly instead of being
stopped by job control from the TUI's terminal."
  ;; *SESSION-WRAPPER* is the
  ;; wrap: setsid on Linux, perl's setsid on macOS, nothing on Windows, where
  ;; ARGV is itself.
  (append *session-wrapper* argv))

;;; --- processes ---------------------------------------------------------------

(defun pid-live-p (pid)
  "Whether a process PID exists: kill(2) with signal 0, where a refusal other
than `no such process' (a pid owned by another user) still means alive; on
Windows a query handle that reports STILL_ACTIVE, or an access refusal,
which likewise names a process that is there."
  #-win32
  (handler-case (progn (sb-posix:kill pid 0) t)
    (sb-posix:syscall-error (condition)
      (/= (sb-posix:syscall-errno condition) sb-posix:esrch))
    (error () nil))
  #+win32
  (let ((process (%open-process +process-query-limited-information+ 0 pid)))
    (if (zerop process)
        (= (sb-win32::get-last-error) +error-access-denied+)
        (with-cleanup ((sb-win32::close-handle process))
          (multiple-value-bind (ok code) (sb-win32::get-exit-code-process process)
            (and (/= ok 0) (= code +still-active+)))))))

(defun running-executables (&aux (deleted " (deleted)"))
  "The path every process this account can see was started from, as the
kernel names it in /proc/<pid>/exe, less the ` (deleted)' it adds once that
file is gone. NIL where there is no /proc."
  ;; The path, not the file: a file put back where a running one was deleted
  ;; still reads `(deleted)' in its process's name, and the path is what a
  ;; fresh child of that process execs. Another user's process refuses the
  ;; readlink and is not listed.
  #+linux
  (loop for directory in (ignore-errors (directory #p"/proc/*/" :resolve-symlinks nil))
        for exe = (ignore-errors (sb-posix:readlink (uiop:strcat (namestring directory) "exe")))
        when exe
          collect (if (uiop:string-suffix-p exe deleted)
                      (subseq exe 0 (- (length exe) (length deleted)))
                      exe))
  #-linux nil)

;;; Linux: what a process tells the kernel about its own pages.
#+linux
(define-routines
  ("madvise" %madvise int (start sb-alien:unsigned-long) (length sb-alien:unsigned-long)
   (advice int))
  ("prctl" %prctl int (option int) (arg2 sb-alien:unsigned-long) (arg3 sb-alien:unsigned-long)
   (arg4 sb-alien:unsigned-long) (arg5 sb-alien:unsigned-long))
  ("mallopt" %mallopt int (param int) (value int))
  ("__nss_configure_lookup" %nss-configure-lookup int (database str) (service str)))

(defun spawn-detached (command log &key stdout)
  "Launch COMMAND fully detached, output appended to LOG: the child survives
this process's exit and owns no terminal. STDOUT, a descriptor of this
process's, is the child's stdout instead, LOG then its stderr alone."
  ;; => COMMAND, or (values NIL
  ;; REASON). On POSIX the child is double-forked into a session of its own
  ;; (setsid -f, or macOS's wrapped shell), the wrapper started through
  ;; SPAWN-PROGRAM, which creates the log, and reaped here. On Windows one CreateProcessW with
  ;; DETACHED_PROCESS: no console, so the console that closes over the parent
  ;; takes nothing with it; stdin is NUL and both output handles the log.
  (with-handlers ((error (condition)
                    (values nil (princ-to-string condition))))
    (ensure-directories-exist log)
    #-win32
    (bind (((pid _ _ process)
            (spawn-program
             ;; Without setsid(1), macOS's wrapper leads a shell that backgrounds it.
             #+linux (append (list "setsid" "-f") command)
             #-linux (append *session-wrapper*
                             (list "/bin/sh" "-c" "exec \"$0\" \"$@\" &")
                             command)
             :output (or stdout log) :error-output (if stdout log :output))))
      (wait-for-child pid process))
    #+win32
    (let ((null-handle (inheritable-handle (sb-posix:open "NUL" sb-posix:o-rdonly)))
          (log-handle (inheritable-handle
                       (sb-posix:open (uiop:native-namestring log)
                                      (logior sb-posix:o-wronly sb-posix:o-creat
                                              sb-posix:o-append)
                                      #o600))))
      (with-cleanup ((sb-win32::close-handle null-handle) (sb-win32::close-handle log-handle))
        (start-windows-process command (list null-handle log-handle log-handle)
                               +detached-process+)))
    command))

#+win32
(progn
  (defun inheritable-handle (fd)
    "An inheritable handle on what descriptor FD names, FD closed."
    (sb-win32::duplicate-and-unwrap-fd fd :inheritp t))

  (defun start-windows-process (command handles flags)
    "Start COMMAND, a program and its arguments, under creation FLAGS, its
standard input, output and error HANDLES, three inheritable handles, and no
other handle of this process (%CREATE-PROCESS-INHERITING-STD-HANDLES).
=> the child's process id; an error when Windows refuses."
    ;; Quoted the way the C runtime unquotes, by SBCL's own RUN-PROGRAM
    ;; quoting: an argument empty or holding a space, a tab or a quote is
    ;; quoted, and the backslashes before a quote doubled.
    (let ((command-line (sb-impl::prepare-args command t)))
      (sb-alien:with-alien ((information sb-win32::process-information)
                            (startup sb-win32::startup-info))
        (sb-win32::zero-alien startup sb-win32::startup-info)
        (destructuring-bind (stdin stdout stderr) handles
          (setf (sb-alien:slot startup 'sb-win32::cb)
                (sb-alien:alien-size sb-win32::startup-info :bytes)
                (sb-alien:slot startup 'sb-win32::flags)
                sb-win32::+startf-use-std-handles+
                (sb-alien:slot startup 'sb-win32::stdin) stdin
                (sb-alien:slot startup 'sb-win32::stdout) stdout
                (sb-alien:slot startup 'sb-win32::stderr) stderr))
        (unless (sb-win32::create-process
                 nil command-line nil nil t flags nil nil
                 (sb-alien:alien-sap startup) (sb-alien:alien-sap information))
          (error "CreateProcess ~a: Windows error ~d"
                 (first command) (sb-win32::get-last-error)))
        (sb-win32::close-handle (sb-alien:slot information 'sb-win32::thread-handle))
        (sb-win32::close-handle (sb-alien:slot information 'sb-win32::process-handle))
        (sb-alien:slot information 'sb-win32::process-id))))

  (defun start-successor (command)
    "Start COMMAND as this process's successor, as an exec would run it: on
this process's console when it has one, its standard input, output and error
this process's descriptors 0, 1 and 2 -- the null device for one that is
closed -- its environment and folder this process's. => the successor's
process id; an error when Windows refuses."
    ;; Windows has no exec. A console process started without DETACHED_PROCESS
    ;; shares its parent's console, its Ctrl+C included; one whose parent has
    ;; no console would be handed a new console window, so it starts detached.
    (let ((handles '()))
      (with-cleanup ((mapc #'sb-win32::close-handle handles))
        (dotimes (fd 3)
          (push (inheritable-handle
                 (or (ignore-errors (sb-posix:dup fd))
                     (sb-posix:open "NUL" (if (zerop fd) sb-posix:o-rdonly sb-posix:o-wronly))))
                handles))
        (start-windows-process command (reverse handles)
                               (sb-alien:with-alien ((one sb-win32::dword))
                                 (if (zerop (%get-console-process-list
                                             (sb-alien:alien-sap (sb-alien:addr one)) 1))
                                     +detached-process+
                                     0)))))))

;;; --- a child's tree, on Windows ---------------------------------------------
;;; Windows keeps no process group, and a parent's process id draws no tree:
;;; MSYS's sh forks and execs through processes that exit, so the `sleep' a
;;; shell ran names a parent no walk down from the shell reaches. `taskkill
;;; /T' ended the shell and left that sleep holding the shell's pipes, so a
;;; bounded run returned ten seconds past its bound and the child ran on. A
;;; job object holds every process started from inside it, whatever became
;;; of its parent: each child SPAWN-PROGRAM starts is put in a job of its
;;; own, KILL-TREE ends the job, and the job is let go when the child is
;;; reaped -- not ended, so a daemon a child leaves behind on purpose (a
;;; clipboard owner) lives on.

#+win32
(defvar *child-jobs* (make-hash-table :test #'eql :synchronized t)
  "PID -> the job object holding that child's tree, for each child
SPAWN-PROGRAM started that is not reaped yet.")

#+win32
(defun enroll-child (pid)
  "Put the child PID in a job object of its own, so KILL-TREE reaches all
it starts. Never signals: a child it cannot enroll is ended through
`taskkill /T' instead."
  ;; The child runs from CreateProcess on, so what it starts in the moment
  ;; before it is enrolled stays outside the job; a shell takes far longer
  ;; than that to start its first command.
  (let ((job (%create-job-object nil nil)))
    (unless (zerop job)
      (let ((process (%open-process (logior +process-set-quota+ +process-terminate+) 0 pid)))
        (if (or (zerop process) (= process sb-win32::invalid-handle))
            (sb-win32::close-handle job)
            (unwind-protect
                 (if (zerop (%assign-process-to-job-object job process))
                     (sb-win32::close-handle job)
                     (setf (gethash pid *child-jobs*) job))
              (sb-win32::close-handle process)))))))

#+win32
(defun release-child-job (pid)
  "Let go of the job object holding the reaped child PID's tree, leaving
what still runs in it running."
  ;; Under the table's lock, as KILL-TREE ends a job: a handle closed between
  ;; its lookup and its use could by then name another process's job.
  (sb-ext:with-locked-hash-table (*child-jobs*)
    (let ((job (gethash pid *child-jobs*)))
      (when job
        (remhash pid *child-jobs*)
        (sb-win32::close-handle job)))))

(defun kill-tree (pid)
  "End PID and everything under it, now: SIGKILL to PID's process group
(RUN-BOUNDED's and SPAWN-DETACHED's children lead their own groups) and to
PID itself; on Windows the job object a child SPAWN-PROGRAM started runs
in, else `taskkill /T /F', which walks the tree by parent. Never signals."
  #-win32 (ignore-errors (sb-posix:kill (- pid) sb-posix:sigkill))
  #-win32 (ignore-errors (sb-posix:kill pid sb-posix:sigkill))
  #+win32
  (unless (sb-ext:with-locked-hash-table (*child-jobs*)
            (let ((job (gethash pid *child-jobs*)))
              (and job (/= 0 (%terminate-job-object job 1)))))
    (ignore-errors
     (uiop:run-program (list "taskkill" "/PID" (princ-to-string pid) "/T" "/F")
                       :output nil :error-output nil :ignore-error-status t)))
  t)

(defun %drain (in out)
  "Copy IN to OUT a character at a time, so what a child wrote before it
was killed is in OUT even when the pipe never closes."
  (ignore-errors
   (loop for char = (read-char in nil)
         while char
         do (write-char char out))))

(defun symlink-target (path)
  "What the symbolic link at PATH points to, as a native namestring, or NIL
when PATH is not a link (or, on Windows, always: an install there is a
copy carrying a marker, never a link)."
  #-win32
  (let ((native (string-right-trim "/" (sb-ext:native-namestring path))))
    (and (eq :link (lstat-kind native))
         (ignore-errors (sb-posix:readlink native))))
  #+win32
  (progn path nil))

(defun make-symlink (target link)
  "A symbolic link at LINK pointing to TARGET, replacing a link already
there. => LINK, or NIL on Windows, where the caller copies instead."
  #-win32
  (let ((native (string-right-trim "/" (sb-ext:native-namestring link))))
    (when (ignore-errors (sb-posix:lstat native))
      (sb-posix:unlink native))
    (sb-posix:symlink (sb-ext:native-namestring target) native)
    link)
  #+win32
  (progn target link nil))

(defun copy-tree-preserving (from to)
  "Everything under the directory FROM copied under TO — hidden entries,
permissions and symbolic links preserved as they are (a link is copied as
a link, never followed)."
  ;; `cp -a' on POSIX, robocopy on Windows; parents of TO are created. Signals
  ;; when the copy fails.
  (let ((from (uiop:native-namestring (uiop:ensure-directory-pathname from)))
        (to (uiop:native-namestring (uiop:ensure-directory-pathname to))))
    (ensure-directories-exist to)
    #-win32
    (run-checked (list "cp" "-a" (concatenate 'string from ".") to)
                 (lambda (err) (error "copying ~a to ~a failed: ~a" from to err)))
    #+win32
    (bind (((_ err status)
            (run-bounded (list "robocopy" (string-right-trim "\\" from) (string-right-trim "\\" to)
                               "/E" "/NFL" "/NDL" "/NJH" "/NJS" "/NP")
                         :seconds 600)))
      ;; robocopy: 0-7 are success codes, 8 and above failures.
      (unless (and (integerp status) (< status 8))
        (error "copying ~a to ~a failed: ~a" from to (string-trim '(#\Newline) err))))
    to))

#-win32
(defun tree-entries (native)
  "The entries of the directory NATIVE, a native path with no trailing
slash, as (PATH . KIND), KIND :DIRECTORY, :LINK or :FILE as lstat(2) reads
it: a link is never followed."
  (let ((names '()))
    (let ((directory (sb-posix:opendir native)))
      (unwind-protect
           (loop for entry = (sb-posix:readdir directory)
                 until (sb-alien:null-alien entry)
                 do (let ((name (sb-posix:dirent-name entry)))
                      (unless (member name '("." "..") :test #'string=)
                        (push name names))))
        (sb-posix:closedir directory)))
    (loop for name in (nreverse names)
          for path = (concatenate 'string native "/" name)
          for type = (logand (sb-posix:stat-mode (sb-posix:lstat path)) sb-posix:s-ifmt)
          collect (cons path (cond ((= type sb-posix:s-ifdir) :directory)
                                   ((= type sb-posix:s-iflnk) :link)
                                   (t :file))))))

(defun remove-tree (directory)
  "DIRECTORY and everything under it, gone — a symbolic link inside is
removed as a link, never followed into what it points at."
  ;; UIOP's DELETE-DIRECTORY-TREE follows links on SBCL: a home whose cells/
  ;; holds links into the shipped tree would take the shipped cells with it.
  ;; On POSIX a walk that lstat(2)s every entry, in this process: an `rm -rf'
  ;; child cost ~120 ms of a hub install on macOS. `rm -rf' still takes what
  ;; the walk cannot (a name that is not UTF-8); rmdir on Windows. Signals
  ;; when anything is left.
  (let ((native (string-right-trim "/\\" (uiop:native-namestring
                                            (uiop:ensure-directory-pathname directory)))))
    (when (uiop:directory-exists-p directory)
      #-win32
      (labels ((clear (path)
                 (loop for (child . kind) in (tree-entries path)
                       do (if (eq kind :directory) (clear child) (sb-posix:unlink child)))
                 (sb-posix:rmdir path)))
        (handler-case (clear native)
          (error ()
            (run-checked (list "rm" "-rf" native)
                         (lambda (err) (error "removing ~a failed: ~a" native err))))))
      #+win32
      (run-checked (list "cmd" "/c" "rmdir" "/s" "/q" native)
                   (lambda (err) (error "removing ~a failed: ~a" native err))))
    (when (uiop:directory-exists-p directory)
      (error "removing ~a left it in place" native))
    t))

(defun set-environment-variable (name value)
  "NAME=VALUE in this process's environment from now on: what every child
spawned after this inherits, and what this process's own reads answer."
  ;; POSIX setenv; the Win32 process block on Windows, which CreateProcess
  ;; hands a child that names no environment of its own.
  #-win32 (sb-posix:setenv name value 1)
  #+win32 (%set-environment-variable name value)
  value)

(defun process-environment ()
  "This process's environment, as \"NAME=value\" strings."
  ;; SB-EXT:POSIX-ENVIRON on Windows decodes the ANSI block (GetEnvironmentStrings:
  ;; the code page's bytes, a `?' for every character outside it) as UTF-8, so a
  ;; single value holding a `ü' signals. The wide block is the environment itself.
  #-win32 (sb-ext:posix-environ)
  #+win32
  (let ((block (%get-environment-strings)))
    (unless (zerop (sb-sys:sap-int block))
      (with-cleanup ((%free-environment-strings block))
        (loop with start = 0
              until (zerop (sb-sys:sap-ref-16 block start))
              collect (let* ((end (loop for at from start by 2
                                        until (zerop (sb-sys:sap-ref-16 block at))
                                        finally (return at)))
                             (octets (make-array (- end start) :element-type '(unsigned-byte 8))))
                        (dotimes (i (length octets))
                          (setf (aref octets i) (sb-sys:sap-ref-8 block (+ start i))))
                        (setf start (+ end 2))
                        (sb-ext:octets-to-string octets :external-format
                                                 '(:utf-16le :replacement #\?))))))))

(defun environment-entry-name (entry)
  "The NAME of ENTRY, a \"NAME=value\" string or a bare NAME: up to its first `=',
which a name may only begin with (Windows' hidden \"=C:=C:\\work\" entries)."
  (subseq entry 0 (or (position #\= entry :start (min 1 (length entry))) (length entry))))

(defun environment-with (overrides &optional (environment (process-environment)))
  "ENVIRONMENT, this process's by default, with OVERRIDES laid over it: a
\"NAME=value\" replaces every entry of that name (case-blind on Windows, as
the OS reads them), a bare \"NAME\" removes them, the rest ride along."
  (let ((names (mapcar #'environment-entry-name overrides)))
    (append (remove-if (lambda (entry) (string= entry (environment-entry-name entry))) overrides)
            (remove-if (lambda (entry)
                         (member (environment-entry-name entry) names
                                 :test #+win32 #'string-equal #-win32 #'string=))
                       environment))))

;;; --- a Windows child's environment, in Unicode ------------------------------
;;; SBCL's RUN-PROGRAM hands CreateProcessW an explicit environment as bytes in
;;; the C-string external format, UTF-8, with no CREATE_UNICODE_ENVIRONMENT, so
;;; Windows reads them in the ANSI code page: a child given its parent's own
;;; environment read C:\Users\JÃ¼rgen where an inheriting one reads
;;; C:\Users\Jürgen, and a character outside the code page was lost outright.
;;; SPAWN-PROGRAM gives RUN-PROGRAM no environment on Windows and binds the
;;; wide block here instead; SBCL's one CreateProcessW call, wrapped, hands it
;;; on flagged as Unicode, so the child reads every value as an heir would.

#+win32
(progn
  (defvar *unicode-environment* nil
    "The block SPAWN-PROGRAM is starting a child with on this thread, as
UNICODE-ENVIRONMENT-BLOCK makes it, or NIL for a child that inherits.")

  (defun unicode-environment-block (environment)
    "ENVIRONMENT, \"NAME=value\" strings, as the block CreateProcessW takes under
CREATE_UNICODE_ENVIRONMENT: each entry UTF-16LE and NUL-ended, sorted by
name case-blind as Windows keeps its own, one more NUL closing it."
    (sb-ext:string-to-octets
     (with-output-to-string (out)
       (dolist (entry (stable-sort (copy-list environment) #'string<
                                   :key (lambda (entry)
                                          (string-upcase (environment-entry-name entry)))))
         (write-string entry out)
         (write-char #\Nul out))
       (write-char #\Nul out)
       (unless environment (write-char #\Nul out)))
     :external-format :utf-16le))

  (defun %create-process-in-unicode (create-process application command-line
                                     process-security thread-security inheritp
                                     flags environment &rest more)
    "SB-WIN32::CREATE-PROCESS, given *UNICODE-ENVIRONMENT* when one is bound."
    (let ((block *unicode-environment*))
      (if block
          (sb-sys:with-pinned-objects (block)
            (apply create-process application command-line process-security
                   thread-security inheritp (logior flags +create-unicode-environment+)
                   (sb-sys:vector-sap block) more))
          (apply create-process application command-line process-security
                 thread-security inheritp flags environment more))))

  ;; By name, so a reload of the wrapper reaches the encapsulation already in place.
  (sb-ext:without-package-locks
    (sb-int:encapsulate 'sb-win32::create-process 'unicode-environment
                        '%create-process-in-unicode)))

;;; --- a Windows child inherits its three standard handles, no more ---------
;;; CreateProcess told to inherit hands the child every handle of this process
;;; marked inheritable, not only the three its STARTUPINFO names. SBCL's
;;; RUN-PROGRAM marks a child's pipe ends inheritable before it takes its spawn
;;; lock, and every Winsock socket is inheritable, so a child started while
;;; another spawn's pipes were open took those pipes, and the gateway's sockets,
;;; with it. On one gateway the WhatsApp driver, started beside a `git' run,
;;; kept that run's stdout open for as long as it lived: the drain never saw end
;;; of file, and the close RUN-BOUNDED made under it froze every close in the
;;; image (2026-11-05). A PROC_THREAD_ATTRIBUTE_HANDLE_LIST names the three
;;; standard handles as the only ones the child gets -- how Python's subprocess
;;; has started every Windows child since 3.7.

#+win32
(progn
  (defun inheritable-std-handles (startup)
    "The standard handles STARTUP, a STARTUPINFOW's address, gives a child,
each once and only those marked inheritable: the handle list refuses any
other."
    ;; GetHandleInformation reads the handle table, never the file object, so
    ;; it does not wait behind a read another thread has pending on the handle.
    (let ((info (sb-alien:deref (sb-alien:sap-alien startup (* sb-win32::startup-info))))
          (handles '()))
      (sb-alien:with-alien ((flags sb-win32::dword 0))
        (dolist (handle (list (sb-alien:slot info 'sb-win32::stdin)
                              (sb-alien:slot info 'sb-win32::stdout)
                              (sb-alien:slot info 'sb-win32::stderr))
                        (nreverse handles))
          (when (and (plusp handle)
                     ;; A console pseudo-handle ends in binary 11: no kernel handle.
                     (/= 3 (logand handle 3))
                     (not (member handle handles))
                     (/= 0 (%get-handle-information
                            handle (sb-alien:alien-sap (sb-alien:addr flags))))
                     (logtest flags +handle-flag-inherit+))
            (push handle handles))))))

  (defun call-with-handle-list (startup handles function)
    "FUNCTION called with the address of a STARTUPINFOEXW: STARTUP's fields and
an attribute list naming HANDLES as the only handles a child inherits."
    (let* ((size (sb-alien:alien-size sb-win32::startup-info :bytes))
           (array (sb-alien:make-alien (sb-alien:unsigned 64) (length handles)))
           (extended (sb-alien:make-alien (sb-alien:unsigned 8) (+ size 8)))
           (needed (sb-alien:make-alien (sb-alien:unsigned 64)))
           (attributes nil))
      (with-cleanup ((when attributes (sb-alien:free-alien attributes))
                     (sb-alien:free-alien needed)
                     (sb-alien:free-alien extended)
                     (sb-alien:free-alien array))
        (loop for handle in handles
              for index from 0
              do (setf (sb-alien:deref array index) handle))
        ;; Asked with no list, it answers the size one list of one attribute takes.
        (setf (sb-alien:deref needed) 0)
        (%initialize-attribute-list (sb-sys:int-sap 0) 1 0 (sb-alien:alien-sap needed))
        (setf attributes (sb-alien:make-alien (sb-alien:unsigned 8) (sb-alien:deref needed)))
        (when (zerop (%initialize-attribute-list (sb-alien:alien-sap attributes) 1 0
                                                 (sb-alien:alien-sap needed)))
          (error "InitializeProcThreadAttributeList: Windows error ~d"
                 (sb-win32::get-last-error)))
        (with-cleanup ((%delete-attribute-list (sb-alien:alien-sap attributes)))
          (when (zerop (%update-attribute (sb-alien:alien-sap attributes) 0
                                          +proc-thread-attribute-handle-list+
                                          (sb-alien:alien-sap array) (* 8 (length handles))
                                          (sb-sys:int-sap 0) (sb-sys:int-sap 0)))
            (error "UpdateProcThreadAttribute: Windows error ~d" (sb-win32::get-last-error)))
          (let ((sap (sb-alien:alien-sap extended)))
            (sb-kernel:system-area-ub8-copy startup 0 sap 0 size)
            (setf (sb-sys:sap-ref-32 sap 0) (+ size 8)
                  (sb-sys:sap-ref-sap sap size) (sb-alien:alien-sap attributes))
            (funcall function sap))))))

  (defun %create-process-inheriting-std-handles (create-process application command-line
                                                 process-security thread-security inheritp
                                                 flags environment directory startup
                                                 information)
    "SB-WIN32::CREATE-PROCESS, its child inheriting only the standard handles its
STARTUP names when it was to inherit at all."
    (flet ((create (inheritp flags startup)
             (funcall create-process application command-line process-security
                      thread-security inheritp flags environment directory startup
                      information)))
      (if (not (and inheritp
                    (sb-sys:system-area-pointer-p startup)
                    (logtest (sb-alien:slot (sb-alien:deref (sb-alien:sap-alien
                                                             startup (* sb-win32::startup-info)))
                                            'sb-win32::flags)
                             sb-win32::+startf-use-std-handles+)))
          ;; No standard handles named (RUN-PROGRAM's :PRESERVE-FDS alone): as asked.
          (create inheritp flags startup)
          (let ((handles (inheritable-std-handles startup)))
            (if handles
                (call-with-handle-list
                 startup handles
                 (lambda (extended)
                   (create t (logior flags +extended-startupinfo-present+) extended)))
                (create nil flags startup))))))

  (sb-ext:without-package-locks
    (sb-int:encapsulate 'sb-win32::create-process 'inherit-std-handles-only
                        '%create-process-inheriting-std-handles)))

;;; --- starting a child without copying this image --------------------------
;;; SB-EXT:RUN-PROGRAM forks, and a fork copies the page tables of the whole
;;; address space before the exec throws them away. The cost is this image's,
;;; not the child's, and it grows with the heap: 2.6 ms at a 150 MB heap,
;;; 6.4 ms at 400 MB, 26 ms at 900 MB (SBCL 2.6.7, huge pages off, as the
;;; organism runs). A turn pays two of those for every workspace capture and
;;; one more for every command a tool runs, so the organism's own size was
;;; the price of asking the operating system for anything.
;;;
;;; posix_spawn hands the kernel the argv, the environment, the working
;;; directory and the descriptor plan in one call and never copies this
;;; address space: 0.4 ms, whatever the heap holds. What RUN-PROGRAM gave a
;;; child is given here explicitly — its own process group, so KILL-TREE
;;; reaches its descendants; every descriptor above stderr closed, so no
;;; store handle or provider socket rides along; stdin on the null device —
;;; and a libc without the two _np actions that spell the last two falls
;;; back to the fork.

#-win32
(define-routines
  ("posix_spawnp" %posix-spawnp int (pid (* int)) (file str) (actions sap) (attributes sap)
   (argv sap) (envp sap))
  ("posix_spawn_file_actions_init" %spawn-actions-init int (actions sap))
  ("posix_spawn_file_actions_destroy" %spawn-actions-destroy int (actions sap))
  ("posix_spawn_file_actions_adddup2" %spawn-adddup2 int (actions sap) (descriptor int) (as int))
  ("posix_spawn_file_actions_addopen" %spawn-addopen int (actions sap) (descriptor int)
   (path str) (flags int) (mode sb-alien:unsigned-int))
  ("posix_spawn_file_actions_addchdir_np" %spawn-addchdir int (actions sap) (path str))
  ("posix_spawn_file_actions_addclosefrom_np" %spawn-addclosefrom int (actions sap) (from int))
  ("posix_spawnattr_init" %spawnattr-init int (attributes sap))
  ("posix_spawnattr_destroy" %spawnattr-destroy int (attributes sap))
  ("posix_spawnattr_setflags" %spawnattr-setflags int (attributes sap) (flags sb-alien:short))
  ("posix_spawnattr_setpgroup" %spawnattr-setpgroup int (attributes sap) (group int)))

;;; 0x02 on glibc and on Apple's libc alike.
(defconstant +spawn-setpgroup+ 2
  "POSIX_SPAWN_SETPGROUP — the child leads a process group of its own.")

;;; Both are opaque, both are far smaller than this on every libc, and the
;;; init call that follows writes their real shape.
(defconstant +spawn-opaque-bytes+ 512
  "Room for a posix_spawn_file_actions_t and a posix_spawnattr_t.")

;;; Probed per process, never at build time: a dumped image must not carry the
;;; build machine's libc.
(define-startup-parameter *spawn-primitive*
    #+win32 :fork
    #-win32
    ;; The rest of the family is POSIX.1-2001 and comes with posix_spawnp;
    ;; the two _np actions are what a libc may lack.
    (if (every (lambda (name)
                 (ignore-errors (sb-sys:find-dynamic-foreign-symbol-address name)))
               '("posix_spawnp" "posix_spawn_file_actions_addchdir_np"
                 "posix_spawn_file_actions_addclosefrom_np"))
        :posix
        :fork)
  ":POSIX when this machine's libc carries posix_spawn and the actions a
child of this image needs, :FORK when it does not: how this process starts a
child, posix_spawn or SB-EXT:RUN-PROGRAM.")

#-win32
(defmacro with-c-string-vector ((sap strings) &body body &aux (block (gensym "BLOCK"))
                                                              (size (gensym "SIZE")))
  "SAP bound to a null-terminated C array of the STRINGS, freed on exit —
the argv and envp shape every exec call takes, built the way SBCL's own
RUN-PROGRAM builds it."
  `(multiple-value-bind (,block ,sap ,size)
       (sb-impl::string-list-to-c-strvec (coerce ,strings 'list))
     (with-cleanup ((sb-sys:deallocate-system-memory ,block ,size))
       ,@body)))

;; A strict decoder made one stray byte in a command's output -- a Latin-1
;; file name, a binary's banner -- a decoding error in the middle of the
;; read: SH unwound, killed the child's tree, and the output and the exit
;; status were lost with it. PROVIDER.LISP and DIAL.LISP already decode
;; their bytes this lenient way.
(defparameter *child-external-format* '(:utf-8 :replacement #\?)
  "The external format of a child's pipes: UTF-8, a byte that is not UTF-8
read as ? rather than signalled.")

;;; --- no UTF-8 lead byte past U+10FFFF reaches SBCL's stream decoder -------
;;; SBCL's fd-stream UTF-8 decoder (2.6.8, 2.6.9, and its master at this
;;; writing) takes every byte from F5 to FF for the lead of a four-byte
;;; character. F5 91 A9 AE builds a code past U+10FFFF, and CODE-CHAR signals
;;; a TYPE-ERROR before :REPLACEMENT or a decoding-error handler is asked: one
;;; such byte in a command's output -- a binary, /dev/urandom -- ended SH with
;;; all of its output lost (2026-12-05). F8 88 80 80 read as U+8000. No UTF-8
;;; holds a byte from F5 up, and SB-EXT:OCTETS-TO-STRING's decoder refuses
;;; them; the stream's does not. Every byte a stream decodes enters its buffer
;;; through REFILL-INPUT-BUFFER, so there each such byte a UTF-8 character
;;; stream reads becomes C0, which is no UTF-8 either and which the decoder
;;; does refuse: the stream's replacement, one for each byte as
;;; OCTETS-TO-STRING reads them, or its decoding error where it has none. A
;;; binary stream's bytes are never touched; a bivalent one read as bytes
;;; after would see C0 there, which nothing in this image does.

(defun utf-8-character-stream-p (stream)
  "Whether STREAM, an fd-stream, decodes its bytes as UTF-8 characters."
  (and (eq (stream-element-type stream) 'character)
       (let ((format (sb-impl::fd-stream-external-format stream)))
         (member (if (consp format) (first format) format) '(:utf-8 :utf8)))))

(defun %refill-refusing-leads-past-unicode (refill stream)
  "REFILL, SBCL's REFILL-INPUT-BUFFER, on STREAM, each byte from F5 up it
read into a UTF-8 character stream's buffer made C0."
  ;; Interrupts stay off from the read's end to the scan's: a timeout that
  ;; unwound between them would leave the read's bytes unscanned.
  (sb-sys:without-interrupts
    (let ((count (sb-sys:with-local-interrupts (funcall refill stream))))
      (when (and (typep count '(integer 1)) (utf-8-character-stream-p stream))
        (let* ((buffer (sb-impl::fd-stream-ibuf stream))
               (sap (sb-impl::buffer-sap buffer))
               (tail (sb-impl::buffer-tail buffer)))
          (loop for at from (- tail count) below tail
                when (>= (sb-sys:sap-ref-8 sap at) #xf5)
                  do (setf (sb-sys:sap-ref-8 sap at) #xc0))))
      count)))

;; By name, so a reload of the wrapper reaches the encapsulation already in place.
(sb-ext:without-package-locks
  (sb-int:encapsulate 'sb-impl::refill-input-buffer 'utf-8-leads-past-unicode
                      '%refill-refusing-leads-past-unicode))

;;; --- an fd-stream's buffers go back to SBCL's pool once ----------------------
;;; SBCL's RELEASE-FD-STREAM-RESOURCES, the end of every fd-stream's CLOSE,
;;; takes the descriptor with a CAS but reads each buffer slot, clears it and
;;; pushes the buffer on the process-wide pool (SB-IMPL::*AVAILABLE-BUFFERS*)
;;; with nothing between the read and the clear. Two threads closing one
;;; stream at once can both read a slot and push its buffer twice; the next
;;; two streams made then share that buffer, and one reads what the other
;;; wrote. A test's client socket and the gateway's end of that same
;;; connection got one that way (Windows suite, 2026-12-23): the client read
;;; its own request line back as the answer. So the releases of one stream run
;;; one after the other: a release after another finds every slot cleared and
;;; the descriptor taken, and does nothing. Streams apart do not wait on each
;;; other, so a close(2) that blocks holds up only its own stream.

(defvar *fd-stream-release-locks*
  (make-hash-table :test 'eq :weakness :key :synchronized t)
  "Each fd-stream a release has begun on => the mutex its releases share.")

(defun %release-fd-stream-resources-once (release stream)
  "RELEASE, SBCL's RELEASE-FD-STREAM-RESOURCES, on STREAM, after any other
release of STREAM has ended, so no buffer goes back to the pool twice."
  (let ((lock (sb-ext:with-locked-hash-table (*fd-stream-release-locks*)
                (or (gethash stream *fd-stream-release-locks*)
                    (setf (gethash stream *fd-stream-release-locks*)
                          (sb-thread:make-mutex :name "fd-stream release"))))))
    ;; Recursive: a close an interrupt runs on a thread already in here.
    (sb-thread:with-recursive-lock (lock)
      (funcall release stream))))

(sb-ext:without-package-locks
  (sb-int:encapsulate 'sb-impl::release-fd-stream-resources 'released-once
                      '%release-fd-stream-resources-once))

#-win32
(defun %spawn-posix (argv directory environment output errors input)
  "ARGV started through posix_spawn, its stdout as OUTPUT says -- :STREAM, a
pipe; a native namestring, appended to that file -- and its stderr as ERRORS
says: :STREAM, a pipe of its own; :OUTPUT, joined to stdout; a namestring.
=> (values PID OUTPUT-STREAM ERROR-STREAM NIL INPUT-STREAM)."
  (let (out-read out-write err-read err-write in-read in-write pid)
    (with-cleanup ((unless pid
                     (dolist (descriptor (list out-read out-write err-read err-write
                                               in-read in-write))
                       (when descriptor (ignore-errors (sb-posix:close descriptor))))))
      (let ((actions (make-array +spawn-opaque-bytes+ :element-type '(unsigned-byte 8)))
            (attributes (make-array +spawn-opaque-bytes+ :element-type '(unsigned-byte 8))))
        (setf (values out-read out-write) (and (eq output :stream) (sb-posix:pipe)))
        (setf (values err-read err-write) (and (eq errors :stream) (sb-posix:pipe)))
        (setf (values in-read in-write) (and (eq input :stream) (sb-posix:pipe)))
        ;; Lisp octet vectors, so they arrive zeroed and need no freeing; pinned
        ;; for as long as libc holds their addresses.
        (sb-sys:with-pinned-objects (actions attributes)
          (let ((actions-sap (sb-sys:vector-sap actions))
                (attributes-sap (sb-sys:vector-sap attributes)))
            (%spawn-actions-init actions-sap)
            (%spawnattr-init attributes-sap)
            (with-cleanup ((%spawn-actions-destroy actions-sap)
                           (%spawnattr-destroy attributes-sap))
              (sb-alien:with-alien ((child sb-alien:int))
                (%spawnattr-setpgroup attributes-sap 0)
                (%spawnattr-setflags attributes-sap +spawn-setpgroup+)
                ;; In order: the working directory, then stdout and
                ;; stderr -- a pipe, or a file opened for appending --
                ;; stderr joined by duplicating the stdout already in
                ;; place, then the input pipe onto stdin while its
                ;; descriptor is still open, then every other descriptor this
                ;; image holds closed, and the null device as stdin
                ;; when there was no pipe. The stdin dup2 has to
                ;; precede the closefrom: file actions run in the
                ;; order they were added, and the closefrom would
                ;; otherwise take the read end away first.
                (when directory (%spawn-addchdir actions-sap directory))
                (flet ((place (descriptor target)
                         (if (stringp target)
                             (%spawn-addopen actions-sap descriptor target
                                             (logior sb-posix:o-wronly sb-posix:o-creat
                                                     sb-posix:o-append)
                                             #o644)
                             (%spawn-adddup2 actions-sap target descriptor))))
                  (place 1 (or out-write output))
                  (place 2 (case errors (:output 1) (:stream err-write) (t errors))))
                (when in-read (%spawn-adddup2 actions-sap in-read 0))
                (%spawn-addclosefrom actions-sap 3)
                (unless in-read
                  (%spawn-addopen actions-sap 0 "/dev/null" sb-posix:o-rdonly 0))
                (with-c-string-vector (argv-sap argv)
                  (with-c-string-vector (envp-sap (or environment
                                                      (sb-ext:posix-environ)))
                    (let ((code (%posix-spawnp (sb-alien:addr child) (first argv)
                                               actions-sap attributes-sap
                                               argv-sap envp-sap)))
                      (unless (zerop code)
                        ;; A file action can be what failed -- a chdir into a
                        ;; directory that is gone, or an output file in a
                        ;; folder that is not there, returns ENOENT -- so name
                        ;; it, or a missing working directory or log folder
                        ;; reads as a missing program.
                        (error "spawning ~a~@[ in ~a~]~@[, its output to ~a~]: ~a" (first argv) directory
                               (find-if (lambda (target)
                                          (and (stringp target)
                                               (not (uiop:directory-exists-p
                                                     (uiop:pathname-directory-pathname
                                                      (uiop:parse-native-namestring target))))))
                                        (list output errors))
                               (sb-int:strerror code)))
                      (setf pid child))))))))
        (dolist (descriptor (list out-write err-write in-read))
          (when descriptor (sb-posix:close descriptor)))
        (flet ((child-stream (descriptor direction name)
                 (when descriptor
                   (sb-sys:make-fd-stream descriptor direction t
                                          :external-format *child-external-format*
                                          :buffering :full :auto-close t :name name))))
          (values pid
                  (child-stream out-read :input "child stdout")
                  (child-stream err-read :input "child stderr")
                  nil
                  (child-stream in-write :output "child stdin")))))))

(defun spawn-program (argv &key directory environment (output :stream) (error-output :stream)
                                (input :null))
  "Start ARGV — the program first, searched on PATH — as a child of this
process: DIRECTORY its working directory when given, ENVIRONMENT
(\"NAME=value\" strings) its whole environment, this process's own when NIL."
  ;; OUTPUT is :STREAM for a stdout pipe, NIL for the null device, a
  ;; pathname the child's stdout is appended to, created when absent, or a
  ;; descriptor of this process's (an integer) the child's stdout is.
  ;; ERROR-OUTPUT takes the same three, or :OUTPUT to join stderr to stdout in
  ;; the child, so one stream carries both in the order the child wrote them.
  ;; A child that leaves a daemon behind -- a clipboard owner, a browser --
  ;; wants NIL for both: the daemon inherits whatever pipe it was handed and
  ;; holds it open past its parent's exit. INPUT is :NULL
  ;; for the null device on stdin, or :STREAM for a pipe the parent writes the
  ;; child's stdin down — a child this image talks to rather than only reads.
  ;; The child leads its own process group, so KILL-TREE reaches what it starts.
  ;; => (values PID OUTPUT-STREAM ERROR-STREAM PROCESS INPUT-STREAM): each
  ;; stream NIL unless its pipe was asked for, PROCESS the SB-EXT:PROCESS when
  ;; the fork path started it and NIL when posix_spawn did. WAIT-FOR-CHILD takes PID and PROCESS and
  ;; the caller closes the streams.
  (flet ((target (value)
           (cond ((or (null value) (keywordp value)) value)
                 ;; A descriptor: posix_spawn duplicates it into place; the
                 ;; fork path's RUN-PROGRAM takes it as an fd-stream.
                 ((integerp value) (if (eq *spawn-primitive* :posix)
                                       value
                                       (sb-sys:make-fd-stream value :output t :auto-close nil)))
                 (t (uiop:native-namestring value)))))
    (let ((directory (and directory
                          (uiop:native-namestring
                           (uiop:ensure-directory-pathname directory))))
          (output (target output))
          (errors (target error-output)))
      (if (eq *spawn-primitive* :posix)
          #-win32 (%spawn-posix argv directory environment (or output "/dev/null")
                                (or errors "/dev/null") input)
          #+win32 (error "no posix_spawn on this platform")
          (let* (#+win32 (redirected (multiple-value-list (past-git-redirector argv environment)))
                 #+win32 (argv (first redirected))
                 #+win32 (environment (second redirected))
                 #+win32 (*unicode-environment*
                          (and environment (unicode-environment-block environment)))
                 #+win32 (environment nil)
                 (process (apply #'sb-ext:run-program (first argv) (rest argv)
                                 :search t :wait nil
                                 :input (and (eq input :stream) :stream)
                                 :output output :if-output-exists :append
                                 :error errors :if-error-exists :append
                                 :external-format *child-external-format*
                                 :directory directory
                                 (when environment
                                   (list :environment environment)))))
            #+win32 (enroll-child (sb-ext:process-pid process))
            (values (sb-ext:process-pid process)
                    (and (eq output :stream) (sb-ext:process-output process))
                    (and (eq errors :stream) (sb-ext:process-error process))
                    process
                    (and (eq input :stream) (sb-ext:process-input process))))))))

#-win32
(defun wait-status-code (status otherwise)
  "The waitpid STATUS as an exit status: the code the child exited with, 128
plus the signal that ended it, else OTHERWISE."
  (cond ((sb-posix:wifexited status) (sb-posix:wexitstatus status))
        ((sb-posix:wifsignaled status) (+ 128 (sb-posix:wtermsig status)))
        (t otherwise)))

(defun wait-for-child (pid process)
  "Block until the child exits — PID and PROCESS as SPAWN-PROGRAM answered
them."
  ;; => its exit status: the code it exited with, or 128 plus the signal
  ;; that ended it.
  (if process
      (progn (sb-ext:process-wait process)
             (child-exit pid process))
      #-win32
      (loop
        (handler-case
            (return (wait-status-code (nth-value 1 (sb-posix:waitpid pid 0)) 1))
          ;; A signal the image handles — SIGCHLD for a child RUN-PROGRAM
          ;; started, a timer — interrupts the wait, never ends it.
          (sb-posix:syscall-error (condition)
            (unless (eql (sb-posix:syscall-errno condition) sb-posix:eintr)
              (return 1)))))
      #+win32 1))

(defun child-exit (pid process)
  "The child's exit status once it has exited — PID and PROCESS as
SPAWN-PROGRAM answered them — or NIL while it runs: WAIT-FOR-CHILD's answer,
without the wait."
  ;; A child started without a PROCESS is reaped here the moment it is seen
  ;; to have exited, so ask this, or WAIT-FOR-CHILD, never both after it has.
  (if process
      (unless (sb-ext:process-alive-p process)
        #+win32 (release-child-job pid)
        (let ((code (sb-ext:process-exit-code process)))
          (if (eq (sb-ext:process-status process) :signaled) (+ 128 code) code)))
      #-win32
      (handler-case
          (multiple-value-bind (reaped status) (sb-posix:waitpid pid sb-posix:wnohang)
            (when (plusp reaped)
              (wait-status-code status 1)))
        ;; No such child any longer: whatever it was, it has ended.
        (sb-posix:syscall-error () 1))
      #+win32 1))

(defun %join-bounded (thread seconds)
  "THREAD's value, or :TIMEOUT when it is still running SECONDS from now."
  (with-handlers ((error () :timeout))
    (sb-thread:join-thread (bt2:thread-native-thread thread)
                           :default :timeout :timeout seconds)))

(defun %join-bounded-past-gc (thread seconds)
  "THREAD's value, or :TIMEOUT when it is still running after SECONDS of time
it could run in: a collection stops every thread, so the time one takes is
added to the bound rather than spent from it."
  ;; A bound read off the wall clock alone lapses on a thread that was never
  ;; stuck, only stopped: a loaded runner's full collection can stop the
  ;; world for most of a second, and the joiner, woken past its deadline
  ;; when the world starts again, wins the race to run first.
  (let ((collected sb-ext:*gc-real-time*))
    (loop
      (let ((value (%join-bounded thread seconds))
            (stopped (- sb-ext:*gc-real-time* collected)))
        (when (or (not (bt2:thread-alive-p thread)) (not (plusp stopped)))
          (return value))
        (incf collected stopped)
        (setf seconds (/ stopped internal-time-units-per-second))))))

(defun %feed (out text)
  "Write TEXT down OUT and close it, so a child reading its stdin to the end
sees the end; a child that stopped reading first is not an error here."
  (unless (ignore-errors (write-string text out) (close out) t)
    (ignore-errors (close out :abort t))))

;;; A wait on something outside this process -- an index, an archive, a
;;; repository, another nodecode -- is bounded, and while it lasts it is named
;;; to whoever listens. `nodecode add' listens (CALL-SAYING-WAITS) and says on
;;; stderr what it waits on once that has lasted a few seconds: a background
;;; shell that prints nothing for minutes reads as a hang.

(defvar *wait-hook* nil
  "NIL, or a function of TEXT and BOUND that this thread calls as it starts a
wait WITH-NAMED-WAIT names -- TEXT what it waits on, in words, BOUND the
most seconds it waits -- and of NIL and NIL when that wait ends.")

(defvar *wait-step* nil
  "The name of the innermost named wait this thread is in (WITH-NAMED-WAIT):
the name a deadline keeps for a step it cuts short (STEP-RAN-OUT).")

(defmacro with-named-wait ((bound control &rest arguments) &body body)
  "BODY, a wait of at most BOUND seconds that CONTROL and ARGUMENTS name as
FORMAT would, named to *WAIT-HOOK* while it lasts. => BODY's values."
  `(call-with-named-wait (lambda () ,@body) ,bound ,control ,@arguments))

(defun call-with-named-wait (function bound control &rest arguments)
  "FUNCTION's values, its wait named to *WAIT-HOOK* as WITH-NAMED-WAIT says,
and a step inside it that a deadline cuts short named so (*WAIT-STEP*)."
  (let* ((hook *wait-hook*)
         (name (apply #'format nil control arguments))
         (*wait-step* name))
    (if hook
        (progn (funcall hook name bound)
               (unwind-protect (funcall function)
                 (funcall hook nil nil)))
        (funcall function))))

;;; Work done for one waiter -- a cell turned on for `nodecode add', which
;;; holds a wall clock on the answer -- runs in steps each bounded on its own:
;;; an index read, a download, a fetch, a clone, a wait for a lock. Their
;;; bounds add up to far more than the waiter waits, so it could give up on
;;; work that went on and succeeded, and its retry ran beside it. Under
;;; WITH-WAIT-DEADLINE the work has one deadline instead: every step this
;;; thread starts gets what is left of it at most (WAIT-SECONDS) -- a child of
;;; RUN-BOUNDED, an exchange of HTTP, a lock taken through
;;; CALL-WITH-LOCK-IN-TIME -- and a step that finds nothing left signals
;;; WAIT-DEADLINE-PASSED instead of starting. proofs/AddDeadlines.lean proves
;;; such work ends by its deadline whatever each step takes within what it is
;;; given, the lock's waits included.

(defstruct (wait-deadline (:constructor make-wait-deadline (end seconds)) (:copier nil) (:predicate nil))
  "A deadline work for one waiter runs under (WITH-WAIT-DEADLINE): the
internal real time END by which it ends and the SECONDS it was given. SPENT
once a step it cut short ran out (STEP-RAN-OUT), and STEP then that step's
name -- the named wait (WITH-NAMED-WAIT) it ran in -- or NIL for an unnamed one."
  (end 0 :type integer :read-only t)
  (seconds 0 :type real :read-only t)
  (spent nil)
  (step nil :type (or null string)))

(defvar *wait-deadline* nil
  "NIL, or the WAIT-DEADLINE the work this thread does for one waiter runs
under (WITH-WAIT-DEADLINE).")

(define-error wait-deadline-passed (error) (seconds (step :initform nil)) (:export)
  (:report "the ~d s it was given ran out~@[ while ~a~]" seconds step))

(defun wait-deadline-reason (condition &optional (deadline *wait-deadline*))
  "Why work under DEADLINE failed once it passed, for a person: the time ran
out while the step it cut short ran, when that step had a name; else
CONDITION's report, and NIL for a WAIT-DEADLINE-PASSED, which says no more."
  (let ((step (if (typep condition 'wait-deadline-passed)
                  (wait-deadline-passed-step condition)
                  (and deadline (wait-deadline-step deadline)))))
    (cond (step (format nil "the time ran out while ~a" step))
          ((typep condition 'wait-deadline-passed) nil)
          (t (princ-to-string condition)))))

(defun step-ran-out (clipped &optional (deadline *wait-deadline*))
  "Say a step ran out of what it was given: when the deadline gave it that
(CLIPPED, WAIT-SECONDS' second value) the deadline is SPENT, named by the
step running now (*WAIT-STEP*)."
  ;; The clock can read a hair short of END when a timed wait wakes: spent,
  ;; the next step is refused rather than given that hair and failing as
  ;; though it were the one the time ran out in.
  (when (and clipped deadline (not (wait-deadline-spent deadline)))
    (setf (wait-deadline-spent deadline) t
          (wait-deadline-step deadline) *wait-step*)))

(defun wait-seconds (bound &key (deadline *wait-deadline*) (now (get-internal-real-time)))
  "The seconds a step bounded by BOUND -- seconds, or NIL for a step with no
bound of its own -- is given under DEADLINE (*WAIT-DEADLINE*): BOUND, or
what is left of DEADLINE when that is less or BOUND is NIL; BOUND when there
is no deadline. Signals WAIT-DEADLINE-PASSED when nothing is left -- the
clock is past it, or a step it cut short ran out -- so a step never starts
past the deadline."
  ;; GIVEN in proofs/AddDeadlines.lean, whose decided traces the test
  ;; wait-seconds-holds-to-adddeadlines-lean-traces pins here.
  ;; The second value is T when the deadline, not BOUND, gives the step its
  ;; time: a step that runs out of it then says so (STEP-RAN-OUT).
  (if (null deadline)
      (values bound nil)
      (let ((left (/ (- (wait-deadline-end deadline) now) internal-time-units-per-second)))
        (when (or (wait-deadline-spent deadline) (not (plusp left)))
          (error 'wait-deadline-passed :seconds (wait-deadline-seconds deadline)
                                       :step (wait-deadline-step deadline)))
        (if (and bound (< bound left))
            (values bound nil)
            (values left t)))))

(defun wait-deadline-passed-p (&optional (deadline *wait-deadline*) (now (get-internal-real-time)))
  "Whether the thread works under a deadline (*WAIT-DEADLINE*) that has passed."
  (and deadline (or (wait-deadline-spent deadline) (>= now (wait-deadline-end deadline)))))

(defmacro with-wait-deadline ((seconds) &body body)
  "BODY, work for one waiter that must end within SECONDS (WAIT-SECONDS), or
by the deadline it runs under already when that comes first. SECONDS NIL
leaves the deadline as it stands."
  `(call-with-wait-deadline (lambda () ,@body) ,seconds))

(defun call-with-wait-deadline (function seconds)
  "FUNCTION's values under WITH-WAIT-DEADLINE's deadline of SECONDS."
  (let* ((end (and seconds (deadline-after seconds)))
         (*wait-deadline* (if (and end (or (null *wait-deadline*) (< end (wait-deadline-end *wait-deadline*))))
                              (make-wait-deadline end seconds)
                              *wait-deadline*)))
    (funcall function)))

(defun call-with-lock-in-time (lock function &optional step)
  "FUNCTION's values, called holding LOCK: waited for as long as it takes
with no deadline, and under one for what is left of it at most
(WAIT-SECONDS), past which WAIT-DEADLINE-PASSED is signalled. STEP names
the wait for the lock, when it is one, to the deadline (*WAIT-STEP*)."
  (unless (bt2:acquire-lock lock :wait nil)
    (let ((*wait-step* (or step *wait-step*)))
      (multiple-value-bind (seconds clipped) (wait-seconds nil)
        (unless (bt2:acquire-lock lock :timeout seconds)
          (step-ran-out clipped)
          (error 'wait-deadline-passed :seconds (wait-deadline-seconds *wait-deadline*)
                                       :step (wait-deadline-step *wait-deadline*))))))
  (unwind-protect (funcall function)
    (bt2:release-lock lock)))

(defun %threads-released-p (threads)
  "T once none of THREADS -- RUN-BOUNDED's drains and its feeder -- is left
parked on a pipe, so closing the pipes cannot wait on one; NIL when one would
not let go, and the pipes stay open rather than freeze the image."
  ;; On Windows a close waits behind a read or a write another thread has
  ;; pending on the same pipe, and while it waits every other close in the
  ;; process waits behind it: a NUL close started 14 s in finished at 30 s, the
  ;; moment the pipe's last writer exited (2026-11-05, winbox). A thread still
  ;; parked when the bound fell -- a grandchild holds the pipe's other end -- is
  ;; ended first; SBCL's interrupt cancels its pending I/O
  ;; (CancelSynchronousIo). A POSIX close never waits, so there the pipes close
  ;; as they are.
  #-win32 (progn threads t)
  #+win32
  (dolist (thread threads t)
    (when (bt2:thread-alive-p thread)
      (ignore-errors (bt2:destroy-thread thread))
      (%join-bounded thread 5)
      (when (bt2:thread-alive-p thread)
        (return nil)))))

(defun run-bounded (argv &key (seconds 60) directory environment input
                             (output :string) (error-output :string) &aux clipped)
  "Run ARGV — the program first, searched on PATH — to completion or SECONDS,
whichever comes first, stdin the string INPUT when given (written whole, then
closed) and empty otherwise, in DIRECTORY when given, under ENVIRONMENT
(\"NAME=value\" strings laid over this process's, see ENVIRONMENT-WITH)."
  ;; => (values OUTPUT ERROR-OUTPUT STATUS): the child's
  ;; stdout and stderr as strings — NIL for one whose OUTPUT or ERROR-OUTPUT
  ;; was NIL, sent to the null device (SPAWN-PROGRAM) — and its exit status — 128 plus the signal
  ;; that ended it when a signal did, :TIMEOUT when the bound fell first and the
  ;; child's whole tree was killed (KILL-TREE: a shell's sleeping grandchild
  ;; would otherwise hold the pipe open past the bound).
  ;;
  ;; The child is started without forking this image (SPAWN-PROGRAM). Nothing
  ;; here polls: both pipes drain on threads of their own, so a child that
  ;; fills one while the other is read cannot wedge, and a third thread parks
  ;; in wait for the exit so the bound is a timed join rather than a sleep
  ;; loop — the bound is enforced in the image, so no `timeout' binary (GNU,
  ;; absent on macOS and Windows) stands between the organism and its child.
  ;; INPUT is written on a thread of its own for the same reason: a string
  ;; longer than the pipe holds would otherwise block the write against a
  ;; child blocked writing its answer to a pipe nobody reads yet.
  ;; Under a deadline the child is given what is left of it (WAIT-SECONDS),
  ;; and none is started once it has passed.
  (multiple-value-setq (seconds clipped) (wait-seconds seconds))
  (multiple-value-bind (pid output-stream error-stream process input-stream)
      (spawn-program argv :directory directory
                          :environment (and environment
                                            (environment-with environment))
                          :output (and output :stream)
                          :error-output (and error-output :stream)
                          :input (if input :stream :null))
    (let* ((output (and output-stream (make-string-output-stream)))
           (errors (and error-stream (make-string-output-stream)))
           (readers (append
                     (and output (list (spawn "run-bounded stdout" (%drain output-stream output))))
                     (and errors (list (spawn "run-bounded stderr" (%drain error-stream errors))))))
           (feeder (and input-stream (spawn "run-bounded stdin" (%feed input-stream input))))
           (waiter (spawn "run-bounded wait" (wait-for-child pid process)))
           (status nil)
           (settled nil))
      (with-cleanup (;; The caller unwound before the child ended -- an interrupted
                     ;; evaluation, a stopped turn, a terminated thread: the child's
                     ;; tree goes with the call that started it. Left alone it ran
                     ;; on with nobody to read it, holding whatever it had taken.
                     ;; Only while the waiter lives, so the pid is still this
                     ;; child's and never a reaped one the system handed on.
                     (unless settled
                       (when (bt2:thread-alive-p waiter)
                         (kill-tree pid)
                         (%join-bounded waiter 5))
                       (when feeder (%join-bounded feeder 5))
                       (dolist (reader readers) (%join-bounded reader 5)))
                     (when (%threads-released-p (if feeder (cons feeder readers) readers))
                       (when output-stream (ignore-errors (close output-stream)))
                       (when error-stream (ignore-errors (close error-stream)))
                       (when input-stream (ignore-errors (close input-stream :abort t)))
                       ;; Closes the same streams once more: never under a parked thread.
                       (when process (ignore-errors (sb-ext:process-close process)))))
        (setf status (%join-bounded waiter seconds))
        (when (eq status :timeout)
          (step-ran-out clipped)
          (kill-tree pid)
          (%join-bounded waiter 5))
        ;; A killed child's own children may hold the pipes open; the
        ;; drain is bounded so a stray grandchild cannot park the caller.
        (when feeder (%join-bounded feeder 5))
        (dolist (reader readers) (%join-bounded reader 5))
        (setf settled t)
        (values (and output (get-output-stream-string output))
                (and errors (get-output-stream-string errors))
                status)))))

(defun exits-zero-p (argv &key input)
  "T when ARGV runs and exits 0 within a minute, INPUT (a string) on its
stdin; NIL when it fails or is not installed."
  ;; Neither output is read, so neither is a pipe: a clipboard helper
  ;; (wl-copy, xclip) forks the owner that serves the selection, and that
  ;; owner would hold a pipe open for as long as it serves.
  (ignore-errors
   (eql 0 (nth-value 2 (run-bounded argv :input input :output nil :error-output nil)))))

(defun run-checked (argv refuse &key (seconds 600))
  "ARGV run through RUN-BOUNDED, SECONDS at most."
  ;; => its output; unless it
  ;; exits 0, REFUSE is called first with its error output, newlines trimmed.
  (multiple-value-bind (out err status) (run-bounded argv :seconds seconds)
    (unless (eql status 0)
      (funcall refuse (string-trim '(#\Newline) err)))
    out))

;;; --- entropy -----------------------------------------------------------------

(defun random-bytes (count)
  "COUNT bytes from the operating system's entropy source, as an octet
vector: /dev/urandom, or on Windows the cryptographic provider SBCL seeds
its own random state from (CryptGenRandom)."
  ;; Signals when the source cannot answer; a token minted from anything less
  ;; is not a secret.
  #-win32
  (let ((bytes (make-array count :element-type '(unsigned-byte 8))))
    (with-open-file (stream "/dev/urandom" :element-type '(unsigned-byte 8))
      (unless (= count (read-sequence bytes stream))
        (error "/dev/urandom answered fewer than ~d bytes" count)))
    bytes)
  #+win32
  (multiple-value-bind (bytes code) (sb-win32::crypt-gen-random count)
    (unless bytes
      (error "CryptGenRandom refused ~d bytes: Windows error ~d" count code))
    bytes))

;;; --- files -------------------------------------------------------------------

;;; Load-bearing, not bookkeeping: a POSIX record lock dies the moment ANY
;;; descriptor for that file is closed by the holding process, so a holder
;;; that merely PROBED its own lock would lose it — FILE-LOCKED-P answers from
;;; here instead of opening the file. Without this, a probe would let another
;;; process take the lock, leaving two holders on the file.
(defvar *held-locks* (make-hash-table :test #'eql :synchronized t)
  "LOCK -> the native path it holds, for every lock this process took.")

(defun note-held-lock (lock path)
  (setf (gethash lock *held-locks*) path)
  lock)

(defparameter +lock-wait-poll-seconds+ 0.05
  "How often a wait for a lock another process holds asks again on Windows,
where no wait for a file opened with no sharing can be left to the kernel.")

(defun lock-file (path &key wait &aux (native (uiop:native-namestring path)))
  "Take the exclusive lock on the file at PATH, creating it, and answer the
lock — a descriptor, a handle on Windows — or NIL when another live process
holds it. WAIT waits for that process to let go instead."
  (declare (ignorable wait))
  ;; The kernel releases a lock with its process, so a crash cannot
  ;; wedge the next taker: an fcntl record lock (per process, unshared by fork)
  ;; on POSIX; on Windows the file opened with no sharing, which is the same
  ;; promise spelled the other way round. The lock is remembered in
  ;; *HELD-LOCKS*, which is what keeps a later probe from closing it. Signals
  ;; when the file cannot be opened at all. The descriptor closes at an exec
  ;; (FD_CLOEXEC): a successor would hold a lock it does not know of for
  ;; life. A wait is the kernel's on POSIX, taken again when a signal ends it
  ;; early. Windows has no wait for an open the holder's no-sharing refuses, so
  ;; there the open is asked again every +LOCK-WAIT-POLL-SECONDS+; the lock
  ;; this process holds already is refused at once, never waited on, since the
  ;; open that wait asks again would be refused by this very process for ever.
  #-win32
  (let ((fd (sb-posix:open native (logior sb-posix:o-creat sb-posix:o-rdwr) #o600)))
    (sb-posix:fcntl fd sb-posix:f-setfd 1)
    (loop (handler-case (progn (sb-posix:lockf fd (if wait sb-posix:f-lock sb-posix:f-tlock) 0)
                               (return (note-held-lock fd native)))
            (sb-posix:syscall-error (condition)
              (unless (and wait (eql (sb-posix:syscall-errno condition) sb-posix:eintr))
                (sb-posix:close fd)
                (return nil))))))
  #+win32
  (flet ((take ()
           (let ((handle (%create-file native +generic-read-write+ 0 nil
                                       +open-always+ +file-attribute-normal+ 0)))
             (cond ((/= handle sb-win32::invalid-handle) (note-held-lock handle native))
                   ((= (sb-win32::get-last-error) +error-sharing-violation+) nil)
                   (t (error "cannot lock ~a: Windows error ~d"
                             path (sb-win32::get-last-error)))))))
    (if (and wait (not (held-lock path)))
        (loop (let ((lock (take)))
                (when lock (return lock)))
              (sleep +lock-wait-poll-seconds+))
        (take))))

(defun held-lock (path &aux (native (uiop:native-namestring path)))
  "The lock this process holds on the file at PATH (a LOCK-FILE answer), or
NIL when it holds none."
  (sb-ext:with-locked-hash-table (*held-locks*)
    (loop for lock being the hash-keys of *held-locks* using (hash-value held)
          when (equal held native) return lock)))

(defun file-locked-p (path &aux (native (uiop:native-namestring path)))
  "Whether a live process holds the lock on the file at PATH: a probe,
never a claim, so it cannot contend with the holder, and NIL when the file
does not exist."
  ;; A lock THIS process holds answers T from *HELD-LOCKS* without the file
  ;; being opened at all — opening it would be the probe that destroys it,
  ;; since POSIX releases every record lock a process holds on a file as soon
  ;; as it closes any descriptor for it. Another process's lock reads as held
  ;; on every platform.
  (or (sb-ext:with-locked-hash-table (*held-locks*)
        (and (member native (alexandria:hash-table-values *held-locks*) :test #'equal) t))
      #-win32
      (handler-case
          (let ((fd (sb-posix:open native sb-posix:o-rdwr)))
            (with-cleanup ((sb-posix:close fd))
              (handler-case (progn (sb-posix:lockf fd sb-posix:f-test 0) nil)
                (sb-posix:syscall-error () t))))
        (sb-posix:syscall-error () nil))
      #+win32
      (let ((handle (%create-file native +generic-read-write+ 0 nil
                                  +open-existing+ +file-attribute-normal+ 0)))
        (cond ((/= handle sb-win32::invalid-handle)
               (sb-win32::close-handle handle)
               nil)
              (t (= (sb-win32::get-last-error) +error-sharing-violation+))))))

(defun unlock-file (lock)
  "Release LOCK, a LOCK-FILE answer, by closing what holds it, and forget
it: the next probe of that path asks the file again."
  (remhash lock *held-locks*)
  #-win32 (sb-posix:close lock)
  #+win32 (sb-win32::close-handle lock)
  nil)

;;; --- a native path, as text -------------------------------------------------
;;; Joined and compared as strings and never parsed, so `*' and `[' are only
;;; characters in a name, which a pathname would read as wildcards.

(defparameter +path-separators+ #+win32 "/\\" #-win32 "/"
  "What separates the steps of a path: `/', and on Windows `\\' as well, which
Windows walks as it walks `/'.")

(defun native-path (path &aux (native (string-right-trim +path-separators+
                                                         (if (pathnamep path) (sb-ext:native-namestring path) path))))
  "PATH — a string or a pathname — as a native path with no trailing slash
but a Windows drive's root, which keeps its own."
  ;; Windows spells a directory with a closing `\', and its stat refuses one
  ;; that keeps it: a session's folder answered 404 at its own root.
  #+win32 (if (and (= (length native) 2) (char= #\: (char native 1))) (concatenate 'string native "\\") native)
  #-win32 native)

(defun path-under (root path)
  "PATH, relative and `/'-separated, under ROOT, a native directory with no
trailing slash: joined as text and never parsed, so `*' and `[' are only
characters in a name."
  (concatenate 'string root "/" path))

(defun path-parent (path &aux (slash (position #\/ path :from-end t)))
  "PATH without its last `/'-separated step, or NIL when it has only one."
  (and slash (subseq path 0 slash)))

(defun path-within-p (path directory)
  "Whether the native PATH is DIRECTORY or lies beneath it, both with no
trailing slash but a Windows drive's root, which keeps its own."
  ;; A native path on Windows is spelled with `\' (REAL-PATH's): held to `/'
  ;; alone, nothing beneath a folder there lay beneath it.
  (or (string= path directory)
      (and (< (length directory) (length path))
           (uiop:string-prefix-p directory path)
           (or (find (char path (length directory)) +path-separators+)
               (and (plusp (length directory))
                    (find (char directory (1- (length directory))) +path-separators+))))))

(defun directory-names (directory)
  "The names in the native DIRECTORY, `.' and `..' aside; NIL when it cannot
be read. The second value is what each one is, by the listing itself and in
the same order: :DIRECTORY, :FILE (a regular one), :LINK, :OTHER, or NIL
where the file system does not say."
  ;; The listing says it without a stat: a walk that wants the folders among
  ;; many names would otherwise pay a stat a name.
  (with-handlers ((error () nil))
    (let ((handle (sb-posix:opendir directory)))
      (with-cleanup ((sb-posix:closedir handle))
        (loop for entry = (sb-posix:readdir handle)
              until (sb-alien:null-alien entry)
              for name = (sb-posix:dirent-name entry)
              unless (member name '("." "..") :test #'string=)
                collect name into names
                and collect (dirent-kind entry) into kinds
              finally (return (values names kinds)))))))

(defun dirent-kind (entry)
  "The kind the directory ENTRY's d_type says (DIRECTORY-NAMES)."
  ;; d_type is the byte before d_name on Linux and macOS alike. Declared, the
  ;; slot is an offset; undeclared, a lookup per call.
  #+(or linux darwin)
  (declare (type (sb-alien:alien (* sb-posix::dirent)) entry))
  #+(or linux darwin)
  (let* ((sap (sb-alien:alien-sap entry))
         (name (- (sb-sys:sap-int (sb-alien:alien-sap (sb-alien:slot entry 'sb-posix::name)))
                  (sb-sys:sap-int sap))))
    (case (sb-sys:sap-ref-8 sap (1- name))
      (0 nil)
      (4 :directory)
      (8 :file)
      (10 :link)
      (t :other)))
  #-(or linux darwin)
  (progn entry nil))

(defun lstat-kind (path)
  "What is at the native PATH, a last link not followed: :DIRECTORY, :FILE (a
regular one), :LINK, :OTHER or :ABSENT, or :UNKNOWN when the question itself
was refused. The stat is the second value."
  ;; A folder's native namestring ends in its separator, and Windows' stat
  ;; finds nothing by such a name: every folder read :ABSENT there.
  ;; NATIVE-PATH drops it, but for a drive's root, which needs it.
  (handler-case
      (let* ((stat (sb-posix:lstat #-win32 path #+win32 (native-path path)))
             (kind (logand (sb-posix:stat-mode stat) sb-posix:s-ifmt)))
        (values (cond ((= kind sb-posix:s-ifdir) :directory)
                      ((= kind sb-posix:s-ifreg) :file)
                      ((= kind sb-posix:s-iflnk) :link)
                      (t :other))
                stat))
    (sb-posix:syscall-error (condition)
      (if (member (sb-posix:syscall-errno condition) (list sb-posix:enoent sb-posix:enotdir))
          :absent
          :unknown))))

(defun native-folder-path (folder)
  "FOLDER, a pathname or native string, as a native directory path without a
trailing separator unless it names a filesystem root (`/' or Windows `C:\\')."
  (let* ((raw (if (pathnamep folder) (sb-ext:native-namestring folder) (or folder "")))
         (trimmed (native-path raw)))
    (cond ((plusp (length trimmed)) trimmed)
          ((and (plusp (length raw)) (find (char raw 0) +path-separators+))
           (subseq raw 0 1))
          (t "."))))

(defun join-native-path (directory name)
  "Join NAME under native DIRECTORY string without CL pathname wildcard parsing."
  (cond ((zerop (length directory)) name)
        ((find (char directory (1- (length directory))) +path-separators+)
         (concatenate 'string directory name))
        (t (path-under directory name))))

(defun stat-follows-to-kind (path)
  "What lies at native PATH after following symlinks and Windows junctions:
:DIRECTORY, :FILE, :OTHER, or :ABSENT when dangling, looping, or unreadable."
  #-win32
  (handler-case
      (let* ((stat (sb-posix:stat (native-folder-path path)))
             (kind (logand (sb-posix:stat-mode stat) sb-posix:s-ifmt)))
        (cond ((= kind sb-posix:s-ifdir) :directory)
              ((= kind sb-posix:s-ifreg) :file)
              (t :other)))
    (error () :absent))
  #+win32
  (let ((handle (%create-file (native-folder-path path) 0 +file-share-all+ nil
                              +open-existing+ +file-flag-backup-semantics+ 0)))
    (if (= handle sb-win32::invalid-handle)
        :absent
        (with-cleanup ((sb-win32::close-handle handle))
          (let ((information (make-array 52 :element-type '(unsigned-byte 8))))
            (sb-sys:with-pinned-objects (information)
              (let ((sap (sb-sys:vector-sap information)))
                (if (zerop (%get-file-information-by-handle handle sap))
                    :absent
                    (let ((attributes (sb-sys:sap-ref-32 sap 0)))
                      (cond ((logtest attributes +file-attribute-directory+) :directory)
                            ((= (%get-file-type handle) +file-type-disk+) :file)
                            (t :other)))))))))))

(defun read-directory-entries (directory &key max-entries cancel-p)
  "Read entries directly under native DIRECTORY without CL pathname wildcard
parsing. Returns (values ENTRIES TRUNCATED-P STATUS) where ENTRIES is a list of
(NAME . KIND) (KIND :DIRECTORY, :FILE, :LINK, :OTHER, or NIL), TRUNCATED-P is T
when a (MAX-ENTRIES + 1)-th entry exists, and STATUS is :OK, :CANCELLED,
:UNREADABLE, :ABSENT, or :ERROR. Closes its directory handle before returning."
  (let ((native (native-folder-path directory))
        (entries '())
        (count 0)
        (truncated nil)
        (cancelled nil)
        (failed nil))
    (when (and cancel-p (funcall cancel-p))
      (return-from read-directory-entries (values nil nil :cancelled)))
    #+win32
    (let* ((pattern (if (find (char native (1- (length native))) +path-separators+)
                        (concatenate 'string native "*")
                        (concatenate 'string native "\\*")))
           (data (make-array 592 :element-type '(unsigned-byte 8))))
      (sb-sys:with-pinned-objects (data)
        (let* ((sap (sb-sys:vector-sap data))
               (handle (%find-first-file pattern sap)))
          (when (= handle sb-win32::invalid-handle)
            (let ((err (sb-win32::get-last-error)))
              (return-from read-directory-entries
                (values nil nil
                        (cond ((= err +error-access-denied+) :unreadable)
                              ((= err +error-file-not-found+)
                               (sb-alien:with-alien ((attr (sb-alien:array (sb-alien:unsigned 32) 9)))
                                 (if (and (not (zerop (%get-file-attributes-ex
                                                       native 0 (sb-alien:alien-sap attr))))
                                          (logtest (sb-alien:deref attr 0) +file-attribute-directory+))
                                     :ok
                                     :absent)))
                              ((member err (list +error-path-not-found+ +error-directory+)) :absent)
                              (t :error))))))
          (with-cleanup ((%find-close handle))
            (loop
              (let* ((attrs (sb-sys:sap-ref-32 sap 0))
                     (units (loop for i from 0 below 260
                                  when (zerop (sb-sys:sap-ref-16 sap (+ 44 (* 2 i))))
                                    return i
                                  finally (return 260)))
                     (name (sb-ext:octets-to-string data :external-format :utf-16le
                                                    :start 44 :end (+ 44 (* 2 units))))
                     (kind (cond ((logtest attrs +file-attribute-reparse-point+) :link)
                                 ((logtest attrs +file-attribute-directory+) :directory)
                                 (t :file))))
                (unless (member name '("." "..") :test #'string=)
                  (when (and cancel-p (zerop (logand count 255)) (funcall cancel-p))
                    (setf cancelled t)
                    (return))
                  (cond ((and max-entries (>= count max-entries))
                         (setf truncated t)
                         (return))
                        (t
                         (push (cons name kind) entries)
                         (incf count)))))
              (when (zerop (%find-next-file handle sap))
                (unless (= (sb-win32::get-last-error) +error-no-more-files+)
                  (setf failed t))
                (return)))))))
    #-win32
    (let ((handle (handler-case (sb-posix:opendir native)
                    (sb-posix:syscall-error (condition)
                      (let ((errno (sb-posix:syscall-errno condition)))
                        (return-from read-directory-entries
                          (values nil nil
                                  (cond ((member errno (list sb-posix:eacces sb-posix:eperm))
                                         :unreadable)
                                        ((member errno (list sb-posix:enoent sb-posix:enotdir
                                                             sb-posix:eloop))
                                         :absent)
                                        (t :error))))))
                    (error ()
                      (return-from read-directory-entries (values nil nil :error))))))
      (with-cleanup ((sb-posix:closedir handle))
        (loop
          (let ((entry (handler-case (sb-posix:readdir handle)
                         (error ()
                           (setf failed t)
                           nil))))
            (when (or failed (null entry) (sb-alien:null-alien entry))
              (return))
            (let ((name (handler-case (sb-posix:dirent-name entry)
                          (error () nil))))
              (when (and name (not (member name '("." "..") :test #'string=)))
                (when (and cancel-p (zerop (logand count 255)) (funcall cancel-p))
                  (setf cancelled t)
                  (return))
                (cond ((and max-entries (>= count max-entries))
                       (setf truncated t)
                       (return))
                      (t
                       (push (cons name (dirent-kind entry)) entries)
                       (incf count)))))))))
    (values (nreverse entries) truncated (cond (cancelled :cancelled)
                                               (failed :error)
                                               (t :ok)))))

(defun stat-write-time (stat native)
  "When the file at the native path NATIVE, whose STAT this is, was last
written: whole seconds since 1970, UTC."
  ;; Not SB-POSIX:STAT-MTIME alone: on Windows that is msvcrt's _stat, which
  ;; takes the file's UTC time to local time by today's offset and back by
  ;; that date's -- an hour early or late for a time in the other daylight
  ;; saving season, and -1 for one before 1970 local time (T-447). Windows
  ;; keeps the time itself as a FILETIME, which has neither fault.
  #-win32 (declare (ignore native))
  #-win32 (sb-posix:stat-mtime stat)
  #+win32
  ;; GetFileExInfoStandard (0) fills a WIN32_FILE_ATTRIBUTE_DATA: the
  ;; attributes, the creation, access and write FILETIMEs -- each two DWORDs,
  ;; the low first, counting 100 ns from 1601 -- and the size.
  (sb-alien:with-alien ((data (sb-alien:array (sb-alien:unsigned 32) 9)))
    (if (zerop (%get-file-attributes-ex native 0 (sb-alien:alien-sap data)))
        (sb-posix:stat-mtime stat)
        (- (floor (logior (sb-alien:deref data 5) (ash (sb-alien:deref data 6) 32)) 10000000)
           11644473600))))

;;; A cache that keeps what it read from a file, to answer from until the
;;; file changes, keys it on the file's stat. The stat says whole seconds --
;;; and FAT's two-second steps where the folder is on one -- so a write in the
;;; step the file last moved leaves the stat where the read found it: the
;;; same inode, the same size, the same mtime, other bytes. A sub-second
;;; mtime would not close it either: Linux stamps a write with a clock that
;;; ticks every few milliseconds, so two writes within a tick share their
;;; mtime to the nanosecond. What closes it is time itself: a stamp whose
;;; file last moved more than +FILE-STAMP-SETTLE-SECONDS+ before the stat was
;;; taken is settled, and any write after the stat lands in a later step and
;;; moves it. Only a settled stamp may key a kept read. The change time is in
;;; the stamp too: a copy that keeps the source's mtime (cp -p, touch -d)
;;; moves it, and where Windows has none to give, its creation time stands
;;; in and moves nothing.
(defparameter +file-stamp-settle-seconds+ 2
  "How long before its stat a file must have last moved for the stamp to key
a kept read (SETTLED-FILE-STAMP): FAT's mtime step, the coarsest there is.")

(defun settled-file-stamp (path &aux (now (sb-ext:get-time-of-day)))
  "PATH's stat as the stamp a cache keys what it reads from PATH on: (INO SIZE
MTIME CTIME), or NIL when PATH has no stat. The second value is T when the
stamp is settled -- PATH last moved more than +FILE-STAMP-SETTLE-SECONDS+
before now -- and only then may the read the caller makes next be kept under
it. Take the stamp before the read, never after."
  ;; The clock is read before the stat, the stat before the caller's read: a
  ;; write after the read lands past NOW, in a step the stamp does not hold.
  (let ((stat (ignore-errors
               (sb-posix:stat (if (pathnamep path) (sb-ext:native-namestring path) path)))))
    (when stat
      (let ((mtime (sb-posix:stat-mtime stat))
            (ctime (sb-posix:stat-ctime stat)))
        (values (list (sb-posix:stat-ino stat) (sb-posix:stat-size stat) mtime ctime)
                (< (max mtime ctime) (- now +file-stamp-settle-seconds+)))))))

(defun claim-temp-beside (path claim)
  "Call CLAIM with fresh names beside PATH until one is not taken, CLAIM
signalling EEXIST for one that is. => the name claimed."
  ;; A name in PATH's own directory, for a temp renamed over PATH:
  ;; `.nodecode-<pid>-<random>': hidden, and of one length whatever PATH's
  ;; own name, so a name at the filesystem's limit still has a temp beside
  ;; it. Claimed exclusively, so a name already taken -- by a file, or by a
  ;; link waiting to be followed -- is a retry, never a write through it.
  (loop repeat 8
        for temp = (path-under (or (path-parent path) ".")
                               (format nil ".nodecode-~d-~36r" (sb-posix:getpid)
                                       (random (expt 36 8))))
        when (with-handlers ((sb-posix:syscall-error (condition)
                               (unless (= sb-posix:eexist (sb-posix:syscall-errno condition))
                                 (error condition))))
               (funcall claim temp)
               t)
          return temp
        finally (error "no free temp name beside ~a" path)))

;;; --- a folder's lock: what two homes that share one folder contend for ------
;;;
;;; A profile may share a folder rather than copy it (profile.lisp links
;;; secrets/ and the knowledge cells into a new home), which makes two
;;; processes writers of one directory. LOCK-FILE is the claim; what this section adds is where the
;;; lock file is, asked so that both homes answer one path -- the folder's
;;; symbolic links resolved first -- and a bounded wait, because a writer that
;;; cannot take the lock of the folder it shares must not write at all.

(defparameter *folder-lock-wait* 5
  "Seconds LOCK-FOLDER waits for another process to let go before answering
NIL: a write holds the lock for milliseconds, so anything longer is a writer
that is stuck.")

(defvar *folder-locks* (make-hash-table :test #'equal :synchronized t)
  "Native lock-file name -> (LOCK . COUNT) for every folder lock this process
holds. Re-entrancy lives here and nowhere else: POSIX takes a second record
lock from this process without a word, and CLOSING that second descriptor
releases the first lock with it.")

(defun resolved-directory (directory &aux (directory (uiop:ensure-directory-pathname directory)))
  "DIRECTORY with its symbolic links resolved as far as it exists: the
truename of its deepest ancestor that does, the steps below it appended as
spelled."
  ;; One folder answers one path before it is made and after: a writer takes
  ;; a folder's lock, makes the folder, and releases the lock by the same name.
  ;; A truename alone answered the spelling until the folder existed and the
  ;; resolved path after -- a link above it resolved, or on Windows the drive
  ;; a `/tmp/...' path never named -- so the release missed the lock it took.
  (or (ignore-errors (truename directory))
      (let ((steps (pathname-directory directory)))
        (if (and (consp steps) (rest steps) (stringp (car (last steps))))
            (merge-pathnames (make-pathname :directory (list :relative (car (last steps))))
                             (resolved-directory (make-pathname :directory (butlast steps)
                                                                :name nil :type nil :version nil
                                                                :defaults directory)))
            directory))))

(defun folder-lock-path (directory)
  "The file that stands for the folder DIRECTORY: in a `.locks' directory
beside it, named after it -- ~/.nodecode/cells/you-memory/ and
~/.nodecode/cells/.locks/you-memory.lock -- with DIRECTORY's symbolic links
resolved first, as far as it exists (RESOLVED-DIRECTORY), so two homes sharing
one folder contend for one lock rather than two, and a folder answers the same
lock before it is made and after. A dot-directory, so the folder's own
repository never carries it: GIT-EXCLUDE-DOT-DIRECTORIES keeps those out of
every commit."
  (let* ((resolved (resolved-directory directory))
         (name (car (last (pathname-directory resolved)))))
    (merge-pathnames (concatenate 'string ".locks/" name ".lock")
                     (uiop:pathname-parent-directory-pathname resolved))))

(defun lock-folder (directory &key (wait *folder-lock-wait*))
  "The exclusive lock on DIRECTORY's shared folder (FOLDER-LOCK-PATH), waited
for up to WAIT seconds. => the lock, or NIL while another process holds it.
Re-entrant within this process, counted in *FOLDER-LOCKS*."
  (let* ((path (folder-lock-path directory))
         (native (uiop:native-namestring path)))
    ;; The .locks directory is ours to make: LOCK-FILE opens with O_CREAT,
    ;; which fails on a folder that is not there yet (the first writer of a
    ;; folder nobody has written). Its value — the pathname — is not a lock,
    ;; so it must not stand in the OR below.
    (ensure-directories-exist path)
    (or (sb-ext:with-locked-hash-table (*folder-locks*)
          (when-let (held (gethash native *folder-locks*))
            (incf (cdr held))
            (car held)))
        ;; A writer stuck with the lock cannot hold this one for long; past
        ;; the deadline the answer is NIL, and WITH-FOLDER-LOCK turns that
        ;; into a refusal.
        ;; LOCK-FILE's answer, asked every 50 ms until it is a lock or WAIT is spent.
        (when-let (lock (wait-until (lambda () (lock-file path)) (deadline-after wait) 0.05))
          (setf (gethash native *folder-locks*) (cons lock 1))
          lock))))

(defun unlock-folder (directory &aux (path (folder-lock-path directory))
                                     (native (uiop:native-namestring path)))
  "Release this process's hold on DIRECTORY's folder lock, the last holder
out closing it. => T when the lock was forgotten."
  (sb-ext:with-locked-hash-table (*folder-locks*)
    (let ((held (gethash native *folder-locks*)))
      (cond ((null held) nil)
            ((> (cdr held) 1) (decf (cdr held)) t)
            (t (remhash native *folder-locks*)
               (unlock-file (car held))
               t)))))

(defmacro with-folder-lock ((directory &key (wait '*folder-lock-wait*)) &body body)
  "Run BODY holding DIRECTORY's folder lock, released however BODY ends.
DIRECTORY is an expression. Signals when another process has held it for WAIT
seconds: a writer that cannot take the lock of a folder it shares must not
write, or two homes write one index from two stale reads."
  (let ((lock (gensym "LOCK")) (dir (gensym "DIRECTORY")))
    `(let* ((,dir ,directory)
            (,lock (lock-folder ,dir :wait ,wait)))
       (unless ,lock
         (error "~a is held by another process writing to that folder; retry in a moment"
                (namestring (folder-lock-path ,dir))))
       (with-cleanup ((unlock-folder ,dir)) ,@body))))

(defmacro with-output-file ((stream path) &body body &aux (file (gensym "PATH")))
  "Run BODY with STREAM writing the file at PATH, created or replaced, its
directory made first."
  `(let ((,file ,path))
     (ensure-directories-exist ,file)
     (with-open-file (,stream ,file :direction :output :if-exists :supersede
                                    :if-does-not-exist :create)
       ,@body)))

(defun flush-file (stream)
  "Push STREAM's file — an fd-stream — through to the disk: fsync, or
FlushFileBuffers on Windows. Best effort; a refusal is not an error."
  (let ((fd (sb-sys:fd-stream-fd stream)))
    #-win32 (ignore-errors (sb-posix:fsync fd))
    #+win32 (ignore-errors (%flush-file-buffers (sb-win32::get-osfhandle fd)))))

(defparameter *rename-patience-seconds* 2
  "How long a rename over a file asks again while Windows refuses it because
another process has that file open (RENAME-OVER).")

(defun rename-over (from to)
  "rename(2) of the native name FROM over the native name TO: MoveFileEx with
replacement on Windows, asked again for up to *RENAME-PATIENCE-SECONDS* while
another process has TO open. => T, or NIL and the errno it ended on."
  ;; Windows refuses to replace a file any process holds open without
  ;; FILE_SHARE_DELETE -- every SBCL OPEN -- with access denied (5) or a
  ;; sharing violation (32), for as long as that reader holds it; POSIX
  ;; replaces it under the reader. A reader holds a sidecar for the moments
  ;; one read takes, and readers come often: every shell waiting on a store
  ;; polls its holder sidecar each 5 ms, and an owner whose port publication
  ;; they refused served on a port no shell could find.
  (loop with deadline = (+ (get-internal-real-time)
                           (round (* *rename-patience-seconds* internal-time-units-per-second)))
        do (multiple-value-bind (ok errno) (sb-unix:unix-rename from to)
             (when ok (return t))
             (unless (and #+win32 (member errno '(5 32)) #-win32 nil
                          (< (get-internal-real-time) deadline))
               (return (values nil errno)))
             (sleep 0.005))))

(defun replace-file (from to)
  "Rename FROM over TO atomically, TO replaced if it exists: rename(2), and
on Windows MoveFileEx with replacement, which waits out a reader of TO
(RENAME-OVER)."
  ;; Not CL:RENAME-FILE, which merges the target's missing type from the
  ;; source — "nodecode" would quietly stay "nodecode.tmp-<pid>". => TO.
  (multiple-value-bind (ok errno)
      (rename-over (uiop:native-namestring from) (uiop:native-namestring to))
    (unless ok
      (error "cannot replace ~a with ~a: ~a" to from
             (or (ignore-errors (sb-int:strerror errno)) errno)))
    to))

(defun gzip-file (from to)
  "The file at FROM gzipped into the file at TO, TO replaced if it exists,
in this process: Windows ships tar but no gzip program. => TO."
  ;; salza2, the deflater FIT-IMAGE already carries. Its fixed Huffman codes
  ;; run as fast as gzip -6 does and come out about a quarter larger.
  (salza2:gzip-file from to)
  to)

(defun file-bytes (path)
  "The size of the file at PATH in bytes, or NIL when it cannot be opened."
  (ignore-errors (with-open-file (in path :element-type '(unsigned-byte 8)) (file-length in))))

(defun claim-file (path stale-seconds)
  "Create the file at PATH exclusively, this process's pid in it, as a claim
another process honours: one there already is broken, once, when it is
STALE-SECONDS old or older, so a claimant that crashed holds nothing forever.
=> T when this process holds the claim."
  (flet ((create ()
           (with-open-file (out path :direction :output :if-exists nil
                                     :if-does-not-exist :create)
             (when out (format out "~d~%" (sb-posix:getpid)) t))))
    (or (create)
        (let ((date (ignore-errors (file-write-date path))))
          (when (and date (>= (- (get-universal-time) date) stale-seconds))
            (ignore-errors (delete-file path))
            (create))))))

(defun file-octets (path &optional limit)
  "The bytes of the file at PATH, or NIL when it cannot be read or is longer
than LIMIT: the one bounded read the image seams and the sidecars share."
  ;; A file that says no size, as one under /proc does, is read to its end.
  (with-handlers ((error () nil))
    (with-open-file (in path :element-type '(unsigned-byte 8) :if-does-not-exist nil)
      (when (and in (or (null limit) (<= (file-length in) limit)))
        (alexandria:read-stream-content-into-byte-vector in :initial-size (max 1 (file-length in)))))))


#+win32
(defun %std-handles-follow-fds ()
  "Point the process-wide std handles at the HANDLEs behind descriptors 0, 1
and 2, so a child that inherits the defaults and foreign code that asks
GetStdHandle see what the C runtime descriptors now see."
  (loop for which in (list +std-input-handle+ +std-output-handle+ +std-error-handle+)
        for fd from 0
        do (%set-std-handle which (sb-win32::get-osfhandle fd))))

#+win32
(defvar *std-stream-handles* '()
  "SBCL's std streams, each with the handle of its own it reads or writes
through since %STDIO-ONTO first moved a descriptor under it.")

#+win32
(defun %std-streams-follow-fds (&key first)
  "Give SBCL's std streams -- *STDIN*, *STDOUT* and *STDERR* -- handles of
their own: with FIRST, each stream that holds none yet a duplicate of the
handle it reads or writes now; else each a duplicate of the handle behind
descriptor 0, 1 or 2, the one it held before closed."
  ;; SBCL opens each std stream on the very HANDLE the C runtime keeps behind
  ;; descriptor 0, 1 or 2 (GetStdHandle). A dup2 onto the descriptor closes
  ;; that handle and duplicates its source into a new one, which takes the
  ;; closed one's value only when no other thread opened a handle in between.
  ;; When one did, the stream wrote through a closed handle -- `Couldn't write
  ;; to standard output: The handle is invalid' -- or through one that now
  ;; named another thread's file. A handle of the stream's own is closed by
  ;; nothing but this.
  (let ((me (sb-win32::get-current-process)))
    (loop for stream in (list sb-impl::*stdin* sb-impl::*stdout* sb-impl::*stderr*)
          for fd from 0
          for held = (assoc stream *std-stream-handles*)
          when (and (typep stream 'sb-sys:fd-stream) (not (and first held)))
            do (multiple-value-bind (duplicated own)
                   (sb-win32::duplicate-handle
                    me (if first (sb-sys:fd-stream-fd stream) (sb-win32::get-osfhandle fd))
                    me 0 nil sb-win32::+duplicate-same-access+)
                 (when duplicated
                   (setf (sb-sys:fd-stream-fd stream) own)
                   (cond (held (sb-win32::close-handle (cdr held))
                               (setf (cdr held) own))
                         (t (push (cons stream own) *std-stream-handles*))))))))

(defun %stdio-onto (fds &key quietly)
  "Lisp's own buffered output flushed through, then the descriptors FDS moved
onto 0, 1 and 2 in turn, the std handles and SBCL's std streams following on
Windows; QUIETLY a move that refuses is passed over."
  (ignore-errors (finish-output *standard-output*))
  (ignore-errors (finish-output *error-output*))
  #+win32 (when fds (ignore-errors (%std-streams-follow-fds :first t)))
  (loop for fd in fds
        for target from 0
        do (if quietly (ignore-errors (sb-posix:dup2 fd target)) (sb-posix:dup2 fd target)))
  #+win32 (when fds
            (if quietly (ignore-errors (%std-handles-follow-fds)) (%std-handles-follow-fds))
            (ignore-errors (%std-streams-follow-fds))))

(defvar *severed-stdio* nil
  "Duplicates of the process's own descriptors 0, 1 and 2 while the outermost
CALL-WITH-SEVERED-STDIO has them severed, else NIL: what an exec hands its
successor back (CALL-WITH-UNSEVERED-STDIO).")

(defun call-with-severed-stdio (log-path thunk &aux null-fd log-fd saved outermost)
  "Run THUNK with the process's OS-level stdio severed from the terminal:
fd 0 reads the null device (children see EOF instead of stealing raw-mode
keystrokes), fds 1 and 2 append to LOG-PATH."
  ;; Lisp streams already wrapping
  ;; those fds keep working and land in the log; child processes inherit the
  ;; severed fds. The original fds are restored on unwind, so post-TUI output
  ;; (resume hints, crash reports) reaches the shell again. A severance inside
  ;; another one saves the severed set, so only the outermost names the
  ;; originals (*SEVERED-STDIO*).
  ;;
  ;; Severance is skipped — THUNK runs bare — when the terminal cannot be
  ;; opened or any syscall refuses: with no controlling terminal there is no
  ;; viewport to protect, and the log must never eat the only visible output.
  ;; On Windows the terminal is CONOUT$ and the null device NUL, and the three
  ;; std handles follow the descriptors both ways, as do SBCL's std streams,
  ;; each through a handle of its own (%STD-STREAMS-FOLLOW-FDS).
  (with-cleanup (;; Stray Lisp-stream buffers flush into whatever fd 1/2 point at now
                 ;; (the log when severed), then the fds move back. Restoring a saved
                 ;; fd onto an unmoved original (the partial-severance states) is a
                 ;; harmless self-assignment.
                 (when outermost (setf *severed-stdio* nil))
                 (%stdio-onto saved :quietly t)
                 (dolist (fd (list* null-fd log-fd saved))
                   (when fd (ignore-errors (sb-posix:close fd)))))
    (with-handlers ((sb-posix:syscall-error () nil))
      (sb-posix:close (sb-posix:open #-win32 "/dev/tty" #+win32 "CONOUT$"
                                     sb-posix:o-rdwr))
      ;; A first-run home has no folder yet while the shell paints ahead of its organism.
      (ignore-errors (ensure-directories-exist log-path))
      (setf null-fd (sb-posix:open #-win32 "/dev/null" #+win32 "NUL"
                                   sb-posix:o-rdonly)
            log-fd (sb-posix:open (uiop:native-namestring log-path)
                                  (logior sb-posix:o-wronly
                                          sb-posix:o-creat
                                          sb-posix:o-append)
                                  #o600))
      ;; SAVED holds the originals of 0, 1 and 2 in that order, as many
      ;; as were taken before a refusal.
      (dotimes (fd 3) (setf saved (nconc saved (list (sb-posix:dup fd)))))
      ;; Output written so far belongs on the terminal, not in
      ;; the log; flush it through the fds before they move.
      (%stdio-onto (list null-fd log-fd log-fd))
      (unless *severed-stdio*
        (setf *severed-stdio* saved outermost t))
      ;; fd 1 is the log from here: stamp whose bytes follow, so
      ;; a shared append-only file stays attributable per run.
      (format *standard-output* ";; stdio severed: pid ~d ~a~%"
              (sb-posix:getpid) (iso-now))
      (ignore-errors (finish-output *standard-output*)))
    (funcall thunk)))

(defun call-with-unsevered-stdio (thunk &aux (severed '()))
  "THUNK with the process's own descriptors back on 0, 1 and 2 while
CALL-WITH-SEVERED-STDIO has them severed, and severed again after: what THUNK
writes reaches the terminal, and an exec inside it hands its successor the
terminal, never the log."
  ;; A successor behind the frame (a warm image, the origin a stale image hands
  ;; back to) inherited fds 1 and 2 on the log, saved them as its own, and put
  ;; them back at its exit: its last lines -- the resume line, why a launch
  ;; could not start -- went to the log and the terminal showed nothing.
  ;; The severed set is held close-on-exec (FD_CLOEXEC, 1), so
  ;; a successor inherits none of it.
  (with-cleanup ((when severed
                   (%stdio-onto severed :quietly t)
                   (dolist (fd severed) (ignore-errors (sb-posix:close fd)))))
    (when *severed-stdio*
      (dotimes (fd 3)
        (let ((copy (sb-posix:dup fd)))
          #-win32 (sb-posix:fcntl copy sb-posix:f-setfd 1)
          (setf severed (nconc severed (list copy)))))
      (%stdio-onto *severed-stdio*))
    (funcall thunk)))

;;; --- memory: what the kernel does with the organism's pages ------------------
;;; The organism's resident size is mostly not its live data: it is what the
;;; kernel and the C allocator chose to back a touched byte with, and what
;;; stays mapped after a phase that read widely has ended. The asks are
;;; Linux-only and NIL elsewhere, so a caller reads the answer and never the
;;; platform.

(defun disable-huge-pages ()
  "Ask the kernel to back this process with ordinary pages from here on."
  ;; => T when the request was made, NIL where the platform has no such setting.
  ;;
  ;; With transparent huge pages on (`always' on this kernel), the first touch
  ;; of any 2 MB-aligned range of anonymous memory is backed by one 2 MB page.
  ;; A thread's stack is touched at its top and its struct is memset at
  ;; creation, so every thread costs two huge pages — some 4 MB resident for a
  ;; thread that holds a few hundred bytes of stack — and the runtime's guard
  ;; mprotect then splits them into ordinary pages that stay resident. A huge
  ;; page repays its size on a large hot heap; this program's memory is many
  ;; small idle regions. Process-wide (PR_SET_THP_DISABLE): every mapping made
  ;; after the call, which is why MAIN makes it first. The flag is inherited
  ;; across fork and exec, so children the organism spawns run without huge
  ;; pages too — the posture most distributions ship as their default.
  #+linux
  (zerop (%prctl 41 1 0 0 0))
  #-linux nil)

(defun cap-malloc-arenas ()
  "Ask the C allocator to serve every thread from at most two arenas."
  ;; => T when the request was made, NIL where the platform has no such setting.
  ;;
  ;; glibc hands a thread that finds its arena contended an arena of its own,
  ;; up to eight per core, and memory one arena frees serves only the threads
  ;; bound to that arena. What mallocs here is SQLite, TLS and the runtime's
  ;; thread setup — small and bursty, from many threads — while Lisp allocation
  ;; never passes through malloc. Without this, those allocations would scatter
  ;; across many arenas and keep their freed memory resident. M_ARENA_MAX (-8)
  ;; bounds the arenas made after the call, which is why MAIN makes it first.
  #+linux
  (= 1 (%mallopt -8 2))
  #-linux nil)

(defun resolve-names-directly ()
  "Have the C library resolve host names from /etc/hosts and DNS itself, not
through the plugins nsswitch.conf lists."
  ;; => T when asked, NIL where the platform has no such setting.
  ;;
  ;; systemd's plugins (resolve, mymachines) block SIGUSR2 for the length of
  ;; a lookup, and SIGUSR2 is how SBCL stops a thread for a collection.
  ;; Without this, a collection that lands during a lookup would park every
  ;; other thread where it stands -- one of them inside malloc, holding one
  ;; of the two arenas every thread shares (CAP-MALLOC-ARENAS) -- and the
  ;; lookup would then wait on that arena and could not park, and the
  ;; collector would wait on the lookup: the whole process would stop, input
  ;; and SIGTERM with it. /models asks every provider for its listing at
  ;; once, so lookups run beside TLS handshakes. On a system running
  ;; systemd-resolved, resolv.conf most often names its stub, which still
  ;; answers; a name only systemd's plugins know (a .local host, a
  ;; container) does not resolve in this process. Before the first lookup,
  ;; which is why MAIN asks first.
  #+linux
  (zerop (%nss-configure-lookup "hosts" "files dns"))
  #-linux nil)

(defun skip-openssl-exit-cleanup ()
  "Ask OpenSSL not to register its cleanup at exit(3)."
  ;; => T when asked, NIL where no libcrypto is loaded.
  ;;
  ;; OPENSSL_cleanup runs from exit(3) and takes OpenSSL's own locks. An
  ;; HTTPS read on another thread when exit ends can leave one held; without
  ;; this flag, the process would hang in exit forever, SIGTERM included.
  ;; Cleaning up a process that is leaving buys nothing. OPENSSL_INIT_NO_ATEXIT
  ;; is honoured only by the first initialisation, and cl+ssl initialises at
  ;; its first TLS use, which is why MAIN asks first.
  (when-let (address (sb-sys:find-foreign-symbol-address "OPENSSL_init_crypto"))
    (/= 0 (sb-alien:alien-funcall
           (sb-alien:sap-alien (sb-sys:int-sap address)
                               (function sb-alien:int (sb-alien:unsigned 64)
                                         sb-alien:system-area-pointer))
           #x00080000 (sb-sys:int-sap 0)))))

(defun bind-asn1-string-get0 ()
  "Point CL+SSL's ASN1-STRING-DATA at ASN1_STRING_get0_data, the name OpenSSL kept."
  ;; => :GET0 when it bound it; NIL where libcrypto carries neither name, or
  ;; is not loaded yet.
  ;;
  ;; OpenSSL 4.0.0 removed ASN1_STRING_data() and kept ASN1_STRING_get0_data(),
  ;; which has returned the same pointer, under a const qualifier, since 1.1.0.
  ;; cl+ssl still calls the removed name wherever it reads a certificate
  ;; (x509.lisp: ASN1-STRING-BYTES-VECTOR and TRY-GET-ASN1-STRING-DATA), and
  ;; every name the image takes off a certificate - the subject common names,
  ;; the issuer, the subjectAltName a verified handshake checks the host
  ;; against - goes through it. Homebrew's `openssl' alias moved to openssl@4,
  ;; so a Mac that upgraded stopped at the first HTTPS the image made: "The
  ;; alien function \"ASN1_STRING_data\" is undefined", nodecode login on
  ;; danishsaleem's MacBook, 2026-11-07. The image loads whichever OpenSSL the
  ;; box has (tools/install/install.sh), so it binds the name every 1.1.0 and
  ;; later carries instead of the one 4.0 dropped.
  ;;
  ;; The address is resolved here, at every start, and never held in the image:
  ;; a shared object sits where its own load put it, not where the build's did.
  (let ((address (sb-sys:find-foreign-symbol-address "ASN1_STRING_get0_data")))
    (when address
      (let ((get0 (sb-alien:sap-alien (sb-sys:int-sap address)
                                       (function sb-alien:system-area-pointer
                                                 sb-alien:system-area-pointer))))
        (setf (symbol-function 'cl+ssl::asn1-string-data)
              (lambda (asn1-string)
                (sb-alien:alien-funcall get0 asn1-string))))
      :get0)))

;;; The shared objects a saved image opens again. The image opens libcrypto,
;;; libssl and libsqlite3 (on a Mac the OpenSSL 3 the release carries in its
;;; lib/ folder, on Windows the DLLs it carries beside nodecode.exe), and
;;; SBCL opens each one again at the start of a saved image, before any of the
;;; image's own code runs. A machine that lacked one stopped right there in
;;; SBCL's error and a full backtrace, `--version' included: "Error opening
;;; shared object "libsqlite3.so.0"" on a bare ubuntu:22.04, the kind of
;;; minimal container a benchmark task runs in (2026-11-11). So the image
;;; opens them itself: a save hands the list to *IMAGE-LIBRARIES* and takes
;;; each one off SBCL's reopen, and the first init hook opens them again in
;;; the same order. A library this machine lacks is one line, what the loader
;;; said and the package that carries it, and exit status 1.

(defvar *image-libraries* '()
  "The shared objects the image opens at its start, in the order it first
opened them: the pathnames the last save took off SB-SYS:*SHARED-OBJECTS*.")

(defun hand-over-image-libraries ()
  "Save hook: take the image's shared objects off SBCL's reopen and onto
OPEN-IMAGE-LIBRARIES, the first init hook."
  ;; One a library loaded as DONT-SAVE itself stays SBCL's to drop; one an
  ;; earlier save marked and then did not finish is still the image's.
  (setf *image-libraries*
        (loop for object in sb-sys:*shared-objects*
              for pathname = (sb-alien::shared-object-pathname object)
              when (or (not (sb-alien::shared-object-dont-save object))
                       (member pathname *image-libraries* :test #'equal))
                collect pathname
                and do (setf (sb-alien::shared-object-dont-save object) t)))
  ;; First: every other init hook may reach into a library.
  (setf sb-ext:*init-hooks*
        (cons 'open-image-libraries (remove 'open-image-libraries sb-ext:*init-hooks*))))

(pushnew 'hand-over-image-libraries sb-ext:*save-hooks*)

(defun library-install-hint (name)
  "How a person gets the shared object NAME onto this platform, or NIL."
  (flet ((named (&rest prefixes)
           (some (lambda (prefix) (eql 0 (search prefix name))) prefixes)))
    (case (platform)
      (:linux
       (cond ((named "libsqlite3")
              "apt install libsqlite3-0 (Debian, Ubuntu) or dnf install sqlite-libs (Fedora, RHEL)")
             ((named "libssl" "libcrypto")
              "apt install openssl (Debian, Ubuntu) or dnf install openssl-libs (Fedora, RHEL)")))
      (:darwin
       (when (named "libssl" "libcrypto")
         "install the release again, which carries it in the lib folder beside nodecode"))
      (:windows
       (when (named "libsqlite3" "libssl" "libcrypto")
         "install the release again, which carries it beside nodecode.exe")))))

(defun missing-library-line (pathname condition)
  "The line a start that could not open PATHNAME says: what the loader said,
and how to install it here."
  ;; SBCL's error carries the name and the loader's own words (dlerror,
  ;; LoadLibrary's message) as its two arguments; the words alone say it.
  (let* ((name (file-namestring pathname))
         (arguments (and (typep condition 'simple-condition)
                         (simple-condition-format-arguments condition)))
         (said (string-trim '(#\Space #\. #\Newline #\Return)
                            (substitute #\Space #\Newline
                                        (if (stringp (second arguments))
                                            (second arguments)
                                            (princ-to-string condition)))))
         (hint (library-install-hint name)))
    (format nil "nodecode: cannot start: ~@[~a: ~]~a.~@[ Install it: ~a.~]"
            (unless (search name said) name) said hint)))

;;; A Mac release carries the OpenSSL 3 it opens in a lib/ folder beside the
;;; executable (tools/build/openssl/build.sh, pack.sh), so no Mac needs
;;; Homebrew to start it: the build recorded the path of the OpenSSL it was
;;; built against, on the box that built it, and a start opens the file of
;;; that name in lib/ instead. Builds through 0.1.18 opened Homebrew's
;;; openssl@3 and zstd by their Homebrew paths, and a fresh Intel Mac, which
;;; Homebrew no longer installs on, could not start them at all.

(defun carried-library (pathname &optional (folder (ignore-errors (runtime-directory))))
  "PATHNAME, a shared object the image opens, or the file of its name the
release carries in the lib/ folder of FOLDER (the executable's), when there
is one."
  (or (and folder
           (probe-file (merge-pathnames (make-pathname :directory '(:relative "lib")
                                                       :name (pathname-name pathname)
                                                       :type (pathname-type pathname))
                                        folder)))
      pathname))

(defun open-image-libraries (&key (exit (lambda (code) (sb-ext:exit :code code :abort t))))
  "Init hook: open *IMAGE-LIBRARIES* again, in order. => T when every one
opened; else one line each for the ones this machine lacks, and EXIT gets 1."
  ;; Every one is tried, so one start names all a person must install.
  (let ((lines (loop for pathname in *image-libraries*
                     for line = (handler-case
                                    (progn (sb-alien:load-shared-object (carried-library pathname)) nil)
                                  (error (condition)
                                    (missing-library-line pathname condition)))
                     when line collect line)))
    (when lines
      (format *error-output* "~{~a~%~}" lines)
      (finish-output *error-output*)
      (funcall exit 1))
    (null lines)))

;;; The open-file limit. Every descriptor the organism holds -- a socket, a
;;; pipe, the store, a log -- counts against its soft limit, and past it
;;; nothing opens: no connection, and no name resolves either. macOS starts
;;; every login process at 256 (Linux at 1024), and a gateway that leaked
;;; sockets for a day and a half reached it (Sai's Mac, 2026-10-21: 240 of
;;; 256 descriptors on sockets to the release host, then "host not found"
;;; for every request). The hard limit is the ceiling a process may raise
;;; itself to; SELECT-SAFE-DESCRIPTORS caps the raise.

(defconstant +select-safe-descriptors+ 1024
  "FD_SETSIZE: the highest descriptor count select(2) can watch. SBCL's own
waits poll (WAIT-UNTIL-FD-USABLE, SERVE-EVENT), but usocket's WAIT-FOR-INPUT
selects, and Hunchentoot's accept loop waits on the gateway's listener with
it: a listener numbered past this would be written outside its fd_set.")

#-win32
(define-routines
  ("getrlimit" %getrlimit int (resource int) (limits (* (sb-alien:unsigned 64))))
  ("setrlimit" %setrlimit int (resource int) (limits (* (sb-alien:unsigned 64)))))

(defun file-limit (&optional soft)
  "This process's open-file limits as (values SOFT HARD), after asking for
SOFT as the soft one when given; NIL on Windows, or where the system refuses
to say."
  ;; RLIMIT_NOFILE is 7 on Linux and 8 on the BSDs and macOS; rlim_t is 64
  ;; bits on every platform a release is built for. A refused raise leaves the
  ;; limit as it was, so the answer is always read back, never assumed.
  #-win32
  (let ((limits (sb-alien:make-alien (sb-alien:unsigned 64) 2))
        (resource #+linux 7 #-linux 8))
    (unwind-protect
         (when (zerop (%getrlimit resource limits))
           (when soft
             (setf (sb-alien:deref limits 0) soft)
             (%setrlimit resource limits)
             (%getrlimit resource limits))
           (values (sb-alien:deref limits 0) (sb-alien:deref limits 1)))
      (sb-alien:free-alien limits)))
  #+win32 (progn soft nil))

(defvar *file-limit* nil
  "What RAISE-FILE-LIMIT found and left: (:was SOFT :soft SOFT :hard HARD
:cap CAP), NIL before it ran and on Windows.")

(defun raise-file-limit (&optional (cap +select-safe-descriptors+))
  "Raise this process's soft open-file limit toward its hard limit, to CAP at
most, and never lower it. => (:was :soft :hard :cap), kept in *FILE-LIMIT*;
NIL where the platform has no limit to ask."
  ;; Process-wide and inherited across fork and exec, so the organism a shell
  ;; spawns, a warm image and every child start from it -- which is why MAIN
  ;; asks first. setrlimit past OPEN_MAX (10240) is refused on macOS; the cap
  ;; sits under it.
  (multiple-value-bind (was hard) (file-limit)
    (when was
      (let* ((want (min hard cap))
             (soft (if (< was want) (or (file-limit want) was) was)))
        (setf *file-limit* (list :was was :soft soft :hard hard :cap cap))))))

(defun file-limit-line (&optional (limit *file-limit*))
  "One line saying what the open-file limit was and is, for a log; NIL when
nothing was asked."
  (when limit
    (destructuring-bind (&key was soft hard cap) limit
      (format nil "open files: ~d~:[ (raised from ~d)~;~*~]; hard limit ~a, select-safe cap ~d"
              soft (= soft was) was
              (if (>= hard (expt 2 62)) "unlimited" hard) cap))))

(defun resident-bytes ()
  "Bytes of this process resident in memory right now — the RSS a process
monitor shows, the working set on Windows — or NIL where the platform does not
say."
  #+linux
  (let* ((line (uiop:read-file-line "/proc/self/statm" :external-format :latin-1))
         (space (position #\Space line)))
    (* (parse-integer line :start (1+ space) :junk-allowed t) (sb-posix:getpagesize)))
  ;; PROCESS_MEMORY_COUNTERS on x64: cb and PageFaultCount, two DWORDs, then
  ;; SIZE_Ts, WorkingSetSize the second of them.
  #+win32
  (let ((counters (make-array 72 :element-type '(unsigned-byte 8) :initial-element 0)))
    (sb-sys:with-pinned-objects (counters)
      (let ((sap (sb-sys:vector-sap counters)))
        (setf (sb-sys:sap-ref-32 sap 0) 72)
        (and (/= 0 (%get-process-memory-info (sb-win32::get-current-process) sap 72))
             (sb-sys:sap-ref-64 sap 16)))))
  #-(or linux win32) nil)

#+linux
(defun map-file-mappings (function image)
  "Call FUNCTION with START, END, KIND and RSS for every mapping of a file
in /proc/self/smaps: KIND :IMAGE for a mapping of the file IMAGE, :CLEAN for
a read-only mapping of any other file that holds no page of this process's
own, resident or swapped, NIL for the rest; RSS its resident bytes."
  ;; Read as octets through two small buffers, never a string per line: the
  ;; idle collector asks this inside the interval it measures for quiet, and
  ;; READ-LINE over the operator's smaps would cons most of what an interval
  ;; may cons before it counts as work. A mapping is reported at the next
  ;; header, once its Rss:, Anonymous: and Swap: are read.
  (let ((name (sb-ext:string-to-octets (sb-ext:native-namestring image) :external-format :utf-8))
        (chunk (make-array 16384 :element-type '(unsigned-byte 8)))
        (line (make-array 1024 :element-type '(unsigned-byte 8)))
        (fill 0) (file nil) (kind nil) (start 0) (end 0) (rss 0) (own 0))
    (labels ((parse (from to radix)
               (loop with value = 0
                     for i from from below to
                     for weight = (digit-char-p (code-char (aref line i)) radix)
                     do (cond (weight (setf value (+ (* radix value) weight)))
                              ((plusp value) (return value)))
                     finally (return value)))
             (field-p (field end-at)
               (and (> end-at (length field)) (not (mismatch field line :end2 (length field)))))
             (report ()
               (when file
                 (funcall function start end (if (and (eq kind :clean) (plusp own)) nil kind) rss)))
             (end-line (&aux (end-at (min fill (length line))))
               (let ((dash (position 45 line :end end-at))    ; -
                     (space (position 32 line :end end-at))   ; SPC
                     (slash (position 47 line :end end-at)))  ; /
                 ;; A mapping's header: its range precedes its first space.
                 ;; Every field line below one (Rss:, VmFlags:) has none. A
                 ;; line past the buffer is a path too long to be the image.
                 (cond ((and dash space (< dash space))
                        (report)
                        (setf file slash
                              start (parse 0 dash 16)
                              end (parse (1+ dash) space 16)
                              rss 0
                              own 0
                              kind (cond ((null slash) nil)
                                         ((and (<= fill (length line))
                                               (= (- end-at slash) (length name))
                                               (not (mismatch name line :start2 slash :end2 end-at)))
                                          :image)
                                         ((/= (aref line (+ space 2)) 119) :clean)))) ; w
                       ((field-p #.(sb-ext:string-to-octets "Rss:") end-at)
                        (setf rss (* 1024 (parse 4 end-at 10))))
                       ;; A page of its own is resident (Anonymous:) or in
                       ;; swap (Swap:), and both are what DONTNEED would throw
                       ;; away: a library's RELRO swapped out reads
                       ;; Anonymous: 0, and dropping it would hand back the
                       ;; file's unrelocated GOT.
                       ((field-p #.(sb-ext:string-to-octets "Anonymous:") end-at)
                        (incf own (parse 10 end-at 10)))
                       ((field-p #.(sb-ext:string-to-octets "Swap:") end-at)
                        (incf own (parse 5 end-at 10)))))
               (setf fill 0)))
      (with-open-file (smaps "/proc/self/smaps" :element-type '(unsigned-byte 8))
        (loop for count = (read-sequence chunk smaps)
              while (plusp count)
              do (dotimes (i count)
                   (let ((octet (aref chunk i)))
                     (cond ((= octet 10) (end-line))
                           ((< fill (length line)) (setf (aref line fill) octet) (incf fill))
                           (t (setf fill (1+ (length line)))))))))
      (when (plusp fill) (end-line))
      (report)
      (values))))

(defun mapped-resident-bytes (image)
  "Bytes of file pages this process holds that RELEASE-MAPPED-PAGES gives
back: its mappings of the file IMAGE, and the read-only mappings of every
other file it never wrote to -- the libraries' code and constants."
  ;; => an integer, or NIL where the platform does not say.
  ;;
  ;; The measure a release acts on: how much this process has touched back
  ;; in since it last gave those pages up. Costs a walk of every mapping,
  ;; which is why a caller reads RESIDENT-BYTES — one short line — first.
  #+linux
  (let ((total 0))
    (map-file-mappings (lambda-ignoring (start end kind rss)
                         (when kind (incf total rss)))
                       image)
    total)
  #-linux
  (progn image nil))

(defun trim-working-set ()
  "Take every page this process holds out of its working set."
  ;; => T when the request was made, NIL where the platform has no such call.
  ;;
  ;; Windows gives a process no way to hand back one mapping's pages the way
  ;; MADV_PAGEOUT does, only its whole working set: SetProcessWorkingSetSize
  ;; with both sizes (SIZE_T)-1. The pages stay committed and come back on
  ;; their next touch, from the standby list while memory allows.
  #+win32
  (/= 0 (%set-process-working-set-size (sb-win32::get-current-process)
                                       (ldb (byte 64 0) -1) (ldb (byte 64 0) -1)))
  #-win32 nil)

(defun release-mapped-pages (image)
  "Give the kernel back every page this process maps from the file IMAGE,
and every page of a read-only mapping of another file it never wrote to (a
library's code and constants); stop the read-around on them all, so each
page comes back alone when next touched."
  ;; => bytes of mappings released, or NIL where the
  ;; platform has no such call.
  ;;
  ;; The contents are untouched. The image's mappings are written to --
  ;; heap the image carried, code the loader patched -- so they are paged
  ;; out (MADV_PAGEOUT): a clean page drops and rereads from the file, a
  ;; private page this process wrote goes to swap where there is one and
  ;; stays where there is none. A library's read-only mapping with no
  ;; private page, in memory or in swap, is dropped outright (MADV_DONTNEED):
  ;; the page cache keeps it for every other process mapping the file, and it
  ;; comes back to this one on its next touch without a read. PAGEOUT would
  ;; pass those over: it
  ;; leaves alone any page another process maps too -- libc's, libcrypto's.
  ;; What changes is accounting and locality — the pages count against the
  ;; organism again only as it uses them, one at a time instead of sixteen
  ;; around every fault (MADV_RANDOM).
  #+linux
  (let ((released 0))
    (map-file-mappings (lambda-ignoring (start end kind rss)
                         (when kind
                           (%madvise start (- end start) 1) ; MADV_RANDOM
                           (%madvise start (- end start) (if (eq kind :image) 21 4)) ; PAGEOUT, DONTNEED
                           (incf released (- end start))))
                       image)
    released)
  #-linux
  (progn image nil))

;;; --- interrupting a thread: where an unwind may land ------------------------
;;; An interruption runs on top of whatever its thread was doing, C frames
;;; included: SBCL delivers it inside foreign code as readily as in Lisp. One
;;; that unwinds -- a THROW, an ERROR, ABORT-THREAD -- discards those C frames
;;; without their cleanup, and a C function that held a lock when it was
;;; interrupted holds it for good. malloc's arena lock is the one that bites:
;;; every thread shares two arenas (CAP-MALLOC-ARENAS), so the next malloc or
;;; free that misses its thread's cache, on any thread, waits on it forever,
;;; at 0% CPU and deaf to SIGINT. A full `just test' froze so for six hours:
;;; the main thread joining a thread, in free, on the main arena, and no live
;;; thread holding it. The test it froze in had done nothing wrong; an earlier
;;; stop had unwound a thread out of malloc.
;;;
;;; So an interruption that may unwind goes through INTERRUPT-THREAD-SAFELY.
;;; It runs where the interrupted pc is Lisp code, or where the thread is
;;; parked in a system call that waits -- a read, a poll, an accept, a sleep,
;;; a wait for a child or a futex the runtime itself sleeps on -- across which
;;; no C library lock is held. Landed anywhere else in C it does nothing, and
;;; is sent again a moment later, by when the thread is past the malloc it
;;; found. The parked case is what a stop is for (a turn waiting on its
;;; provider, an evaluation in SLEEP or SH), so it stays reachable; the
;;; classification reads the interrupted context's pc and result register.
;;; Where that reading is not written (x86-64 Linux and arm64 Darwin have
;;; it; x86-64 Darwin does not yet), every landing counts as safe, as it did
;;; before; Windows interrupts at safepoints only.

#+(and linux x86-64)
(defparameter +waiting-syscalls+
  '(0 1 7 17 18 19 20 23 34 35 42 43 44 45 46 47 61 72 73 202 230 232 247 270 271 281 288)
  "x86-64 Linux system calls a thread parks in while it waits on something
outside it: read, write, poll, pread64, pwrite64, readv, writev, select,
pause, nanosleep, connect, accept, sendto, recvfrom, sendmsg, recvmsg, wait4,
fcntl, flock, futex, clock_nanosleep, epoll_wait, waitid, pselect6, ppoll,
epoll_pwait, accept4.")

#+(and darwin arm64)
(defparameter +waiting-syscalls+
  '(3 4 7 27 28 29 30 92 93 98 111 120 121 131 133 153 154 173 230 334 363 369 374
    394 395 396 397 400 401 402 403 404 406 407 409 410 411 412 413 414 415 416 417 423
    515 544)
  "arm64 Darwin system calls, by the number svc reads from x16, a thread parks in
while it waits on something outside it: read, write, wait4, recvmsg, sendmsg,
recvfrom, accept, fcntl, select, connect, sigsuspend, readv, writev, flock,
sendto, pread, pwrite, waitid, poll, __semwait_signal (nanosleep's), kevent,
kevent64, kevent_qos, pselect and the _nocancel twin of each; then __ulock_wait
and __ulock_wait2, the futex.")

;;; The classification compares the interrupted pc -- or, for a ulock wait, the
;;; return address -- with where the runtime's own wait lives: libc's SYSCALL
;;; on x86-64 Linux, the runtime's FUTEX_WAIT on arm64 Darwin. Resolving that
;;; by name inside the handler would call DLADDR, which takes the loader's
;;; lock, and cons the name, on top of a thread that may hold malloc's lock.
;;; So it is resolved once, here, before any handler runs; a saved image
;;; resolves it again at its start, because ASLR moves it at every exec.

#+(or (and linux x86-64) (and darwin arm64))
(defvar *futex-wait-code* nil
  "Where the runtime's own park is, resolved outside every interruption:
on x86-64 Linux the address of the SYSCALL instruction in libc's SYSCALL;
on arm64 Darwin the half-open range (START . END) of the runtime's FUTEX_WAIT.
NIL until resolved, and in a saved image until its start resolves it again.")

#+(and linux x86-64)
(defun %dlsym-default (name)
  "NAME's address in the global scope, or NIL."
  ;; RTLD_DEFAULT is NULL on Linux.
  (let ((symbol (sb-alien:alien-funcall
                 (sb-alien:extern-alien "dlsym"
                                        (function sb-sys:system-area-pointer
                                                  sb-sys:system-area-pointer
                                                  sb-alien:c-string))
                 (sb-sys:int-sap 0) name)))
    (unless (zerop (sb-sys:sap-int symbol)) symbol)))

#+(and darwin arm64)
(defun %dlsym-default (name)
  "NAME's address in the global scope, or NIL."
  ;; Darwin's RTLD_DEFAULT is (void *)-2, not NULL.
  (let ((symbol (sb-alien:alien-funcall
                 (sb-alien:extern-alien "dlsym"
                                        (function sb-sys:system-area-pointer
                                                  sb-sys:system-area-pointer
                                                  sb-alien:c-string))
                 (sb-sys:int-sap (ldb (byte 64 0) -2)) name)))
    (unless (zerop (sb-sys:sap-int symbol)) symbol)))

#+(and linux x86-64)
(defun resolve-futex-wait-code ()
  "Resolve *FUTEX-WAIT-CODE*: the SYSCALL instruction in libc's SYSCALL.
A failure leaves it NIL, which classifies a futex park as unsafe rather than
refusing a boot."
  (setf *futex-wait-code*
        (ignore-errors
         (let ((start (%dlsym-default "syscall")))
           (when start
             ;; SYSCALL is a handful of moves and one `syscall' (0F 05); the
             ;; first one in its first 64 bytes is the instruction a thread
             ;; parked in it has pc on.
             (loop for offset from 0 below 64
                   when (and (= #x0f (sb-sys:sap-ref-8 start offset))
                             (= #x05 (sb-sys:sap-ref-8 start (1+ offset))))
                     do (return (+ (sb-sys:sap-int start) offset))))))))

#+(and darwin arm64)
(defun %uleb128 (sap offset limit)
  "The ULEB128 at SAP+OFFSET, read no further than LIMIT.
=> (values VALUE NEXT-OFFSET), or NIL when the bytes run out."
  (let ((value 0) (shift 0) (position offset))
    (loop
      (when (>= position limit) (return nil))
      (let ((byte (sb-sys:sap-ref-8 sap position)))
        (incf position)
        (setf value (logior value (ash (logand byte #x7f) shift)))
        (when (zerop (logand byte #x80))
          (return (values value position)))
        (incf shift 7)
        (when (> shift 63) (return nil))))))

#+(and darwin arm64)
(defconstant +macho-64-magic+ #xfeedfacf
  "The magic every 64-bit Mach-O image begins with.")

#+(and darwin arm64)
(defconstant +lc-segment-64+ #x19
  "LC_SEGMENT_64: a segment's name, vmaddr and file range.")

#+(and darwin arm64)
(defconstant +lc-function-starts+ #x26
  "LC_FUNCTION_STARTS: the __LINKEDIT offset and size of the function starts.")

#+(and darwin arm64)
(defun %macho-segment-name (header offset)
  "The segment name at HEADER+OFFSET, a 16-byte field that ends at its first
zero byte, read no further than those 16 bytes."
  (let ((name (make-string 16))
        (length 0))
    (loop for i from 0 below 16
          for byte = (sb-sys:sap-ref-8 header (+ offset i))
          until (zerop byte)
          do (setf (char name i) (code-char byte)
                   length (1+ i)))
    (subseq name 0 length)))

#+(and darwin arm64)
(defun %macho-function-starts (header &optional limit)
  "The offsets from HEADER at which its image's functions start, read from
LC_FUNCTION_STARTS, or NIL when the header carries none or does not hold
together. LIMIT, the bytes of HEADER that may be read, is the header and the
commands its sizeofcmds names by default."
  ;; The data is a run of ULEB128 deltas, each the distance from the last
  ;; start, beginning at zero. It lies in __LINKEDIT, whose file offset maps
  ;; to the image by its own segment, not by the header's: __DATA's zero-fill
  ;; puts the two out of step. Every command and every field read is held
  ;; inside the header's own sizeofcmds, so a truncated or malformed header
  ;; answers NIL instead of reading past what it declared.
  (when (and (or (null limit) (<= 32 limit))
             (= +macho-64-magic+ (sb-sys:sap-ref-32 header 0)))
    (let ((ncmds (sb-sys:sap-ref-32 header 16))
          (limit (or limit (+ 32 (sb-sys:sap-ref-32 header 20))))
          (text-vmaddr nil)
          (linkedit nil)
          (data nil)
          (offset 32))
      (dotimes (i ncmds)
        (when (> (+ offset 8) limit) (return))
        (let ((cmd (sb-sys:sap-ref-32 header offset))
              (size (sb-sys:sap-ref-32 header (+ offset 4))))
          (when (or (< size 8) (> (+ offset size) limit)) (return))
          (cond
            ((= cmd +lc-segment-64+)
             ;; segname, vmaddr, fileoff and filesize end at offset 56; a
             ;; command smaller than 72 holds no whole segment.
             (when (>= size 72)
               (let ((name (%macho-segment-name header (+ offset 8)))
                     (vmaddr (sb-sys:sap-ref-64 header (+ offset 24)))
                     (fileoff (sb-sys:sap-ref-64 header (+ offset 40)))
                     (filesize (sb-sys:sap-ref-64 header (+ offset 48))))
                 (cond ((string= name "__TEXT") (setf text-vmaddr vmaddr))
                       ((string= name "__LINKEDIT")
                        (setf linkedit (list vmaddr fileoff filesize)))))))
            ((= cmd +lc-function-starts+)
             ;; dataoff and datasize end at offset 16.
             (when (>= size 16)
               (setf data (cons (sb-sys:sap-ref-32 header (+ offset 8))
                                (sb-sys:sap-ref-32 header (+ offset 12)))))))
          (incf offset size)))
      (when (and text-vmaddr linkedit data)
        (let* ((dataoff (car data))
               (datasize (cdr data))
               (linkedit-vmaddr (first linkedit))
               (linkedit-fileoff (second linkedit))
               (linkedit-filesize (third linkedit)))
          (when (and (>= linkedit-vmaddr text-vmaddr)
                     (<= linkedit-fileoff dataoff)
                     (<= (+ dataoff datasize) (+ linkedit-fileoff linkedit-filesize)))
            (let* ((base (sb-sys:sap+ header
                                      (+ (- linkedit-vmaddr text-vmaddr)
                                         (- dataoff linkedit-fileoff))))
                   (address 0)
                   (starts '()))
              (loop with position = 0
                    do (multiple-value-bind (delta next) (%uleb128 base position datasize)
                         (unless (and delta (plusp delta)) (return))
                         (setf position next)
                         (incf address delta)
                         (push address starts)))
              (nreverse starts))))))))

#+(and darwin arm64)
(defun resolve-futex-wait-code ()
  "Resolve *FUTEX-WAIT-CODE*: the half-open range of the runtime's FUTEX_WAIT.
A failure leaves it NIL, which classifies a futex park as unsafe rather than
refusing a boot."
  (setf *futex-wait-code*
        (ignore-errors
         (let ((symbol (%dlsym-default "futex_wait"))
               (header (sb-alien:alien-funcall
                        (sb-alien:extern-alien "_dyld_get_image_header"
                                               (function sb-sys:system-area-pointer
                                                         sb-alien:unsigned-int))
                        0)))
           (when (and symbol header)
             (let* ((start (sb-sys:sap-int symbol))
                    (offset (- start (sb-sys:sap-int header)))
                    (starts (%macho-function-starts header)))
               (loop for (begin end) on starts
                     when (and end (= begin offset))
                       do (return (cons start (+ (sb-sys:sap-int header) end))))))))))

#+(or (and linux x86-64) (and darwin arm64))
(defun forget-futex-wait-code ()
  "Forget where the runtime's own park is: ASLR moves it at the next exec."
  (setf *futex-wait-code* nil))

#+(or (and linux x86-64) (and darwin arm64))
(pushnew 'forget-futex-wait-code sb-ext:*save-hooks*)

#+(or (and linux x86-64) (and darwin arm64))
(pushnew 'resolve-futex-wait-code sb-ext:*init-hooks*)

;; The test image and the builder are not restored from a core, so they
;; resolve here; a saved image resolves at its start instead.
#+(or (and linux x86-64) (and darwin arm64))
(resolve-futex-wait-code)

#+(or (and linux x86-64) (and darwin arm64))
(progn
  ;; The runtime's own accessors return a SAP or an alien pointer, each a heap
  ;; object; building one inside a handler would cons on top of whatever lock
  ;; the interrupted thread holds. These return the address itself as an
  ;; integer, and the reads below wrap it in a dynamic-extent SAP that stays
  ;; on the stack.
  (sb-alien:define-alien-routine ("os_context_pc" %context-pc-word) sb-alien:unsigned
    (context sb-sys:system-area-pointer))
  (sb-alien:define-alien-routine ("os_context_register_addr" %context-register-address)
      sb-alien:unsigned
    (context sb-sys:system-area-pointer)
    (index sb-alien:int))
  (sb-alien:define-alien-routine ("os_context_flags_addr" %context-flags-address)
      sb-alien:unsigned
    (context sb-sys:system-area-pointer)))

#+(or (and linux x86-64) (and darwin arm64))
(defun %context-register-word (context index)
  "The low 32 bits of register INDEX, read as a fixnum.
A register read whole may hold a word wider than a fixnum -- the -EINTR a
broken wait leaves in the result register is one -- and boxing it would cons
on top of whatever lock the interrupted thread holds. Every value this
classification reads (a system call number, its result, errno) fits 32 bits."
  (let ((sap (sb-sys:int-sap (%context-register-address context index))))
    (declare (dynamic-extent sap))
    (sb-sys:sap-ref-32 sap 0)))

#+(or (and linux x86-64) (and darwin arm64))
(defun %context-register-long (context index)
  "The whole register INDEX, read without consing."
  (let ((sap (sb-sys:int-sap (%context-register-address context index))))
    (declare (dynamic-extent sap))
    (sb-sys:sap-ref-64 sap 0)))

#+(and darwin arm64)
(defun %context-flags (context)
  "The flags register, read without consing."
  (let ((sap (sb-sys:int-sap (%context-flags-address context))))
    (declare (dynamic-extent sap))
    (sb-sys:sap-ref-32 sap 0)))

#+(or (and linux x86-64) (and darwin arm64))
(defun %pc-in-code-p (address)
  "Whether ADDRESS lies in a Lisp code object, asked of the runtime by
address: CODE-HEADER-FROM-PC would build a SAP and cons. The lookup runs as
that function ran it, code pages pinned and the collector held off."
  (sb-sys:with-code-pages-pinned (:dynamic)
    (sb-sys:without-gcing
      (plusp (sb-alien:alien-funcall
              (sb-alien:extern-alien "lisp_component_ptr_from_pc"
                                     (function sb-alien:unsigned sb-alien:unsigned))
              address)))))

(defun interruption-may-unwind-p (&aux (context sb-kernel:*current-internal-error-context*))
  "Inside an interruption, true when unwinding out of it strands no C
library's lock: its thread was running Lisp code, or was parked in a system
call that waits (+WAITING-SYSCALLS+)."
  ;; Nothing here may take a lock or cons: this can run on top of a malloc
  ;; that holds its arena's lock, and the lock is not recursive. What it
  ;; compares with was resolved before any handler ran (*FUTEX-WAIT-CODE*).
  #+(and linux x86-64)
  (or (null context)                    ; run outside a signal: Lisp
      (let* ((address (%context-pc-word context))
             (result (%context-register-word context sb-vm::rax-offset)))
        (flet ((syscall-at (offset)
                 ;; the two bytes of `syscall' (0F 05), read only inside pc's page
                 (let ((sap (sb-sys:int-sap address)))
                   (declare (dynamic-extent sap))
                   (let ((byte (+ (logand address #xfff) offset)))
                     (and (<= 0 byte) (<= (+ byte 2) #x1000)
                          (= #x0f (sb-sys:sap-ref-8 sap offset))
                          (= #x05 (sb-sys:sap-ref-8 sap (1+ offset))))))))
          (or (%pc-in-code-p address)
              ;; A wait the signal broke: the call returned -EINTR, pc past it.
              (and (= result #xfffffffc) (syscall-at -2))
              ;; A wait the kernel will restart: pc back on the call, and the
              ;; result register holding its number again. A futex only from
              ;; libc's syscall(), which is how the runtime sleeps; glibc's own
              ;; lock waits (__lll_lock_wait) may sit inside another lock.
              (and (member result +waiting-syscalls+)
                   (syscall-at 0)
                   (or (/= result 202)
                       (eql address *futex-wait-code*)))))))
  ;; arm64 Darwin: `svc #0x80' (D4001001) traps with the call's number in x16.
  ;; A wait the signal broke returns past it with EINTR, the carry flag set and
  ;; errno in x0 -- the ulock waits answer -EINTR in x0 instead; a wait the
  ;; kernel will restart has pc back on the svc. A ulock wait is safe only from
  ;; the runtime's futex_wait, which is how it sleeps: os_unfair_lock waits
  ;; there too, malloc's among them, inside whatever lock its caller holds.
  ;; The stub is a leaf, so lr names its caller, and it is compared with the
  ;; range resolved before any handler ran.
  #+(and darwin arm64)
  (or (null context)                    ; run outside a signal: Lisp
      (let* ((address (%context-pc-word context))
             (call (%context-register-word context 16))
             (result (%context-register-word context 0))
             (lr (%context-register-long context sb-vm::lr-offset))
             (ulock (member call '(515 544))))
        (flet ((svc-at (offset)
                 ;; the four bytes of `svc #0x80', read only inside pc's page
                 (let ((sap (sb-sys:int-sap address)))
                   (declare (dynamic-extent sap))
                   (let ((byte (+ (logand address #xfff) offset)))
                     (and (<= 0 byte) (<= (+ byte 4) #x1000)
                          (= #xd4001001 (sb-sys:sap-ref-32 sap offset)))))))
          (or (%pc-in-code-p address)
              (and (member call +waiting-syscalls+)
                   (or (and (svc-at -4)
                            (if ulock
                                (= result #xfffffffc)
                                (and (= result 4)
                                     (logbitp 29 (%context-flags context)))))
                       (svc-at 0))
                   (or (not ulock)
                       (let ((range *futex-wait-code*))
                         (and range
                              (<= (car range) lr)
                              (< lr (cdr range))))))))))
  #-(or (and linux x86-64) (and darwin arm64))
  (progn context t))

(defparameter *interrupt-resend-seconds* 0.001
  "How long INTERRUPT-THREAD-SAFELY waits before sending again an
interruption that landed inside C code.")

;;; Windows' SBCL wakes a thread for an interruption by flipping its safepoint
;;; state, so that the thread traps at its next safepoint and runs what is
;;; queued (wake_thread_impl, src/runtime/safepoint.c). A thread inside a
;;; foreign call during the flip has no safepoint to trap at, and when it
;;; comes back out after the flip nothing makes it look: the interruption
;;; waits for the next GC. Sending again does not help, since a wake is not
;;; made while the first one's mark (*THRUPTION-PENDING*) still stands.
;;; Probed on the winbox: a thread calling malloc in a loop missed one stop in
;;; fifteen, and fifty sends over ten seconds did not reach it.

#+win32
(defun rewake-thread (thread)
  "Wake THREAD once more for the interruptions queued on it, as the runtime's
first wake would have, had THREAD not been inside a foreign call."
  ;; The mark is cleared so the wake is made, and a no-op carries it.
  (ignore-errors
   (setf (sb-thread::symbol-value-in-thread 'sb-sys:*thruption-pending* thread) nil)
   (sb-thread:interrupt-thread thread (lambda ()))))

(defun await-landing (landed thread seconds)
  "Wait up to SECONDS on the semaphore LANDED, which an interruption sent to
THREAD signals when it runs. => true once it ran."
  #-win32 (progn thread (sb-thread:wait-on-semaphore landed :timeout seconds))
  ;; On Windows the wait is cut in twentieths of a second, and the thread
  ;; woken again after each (REWAKE-THREAD).
  #+win32
  (let ((deadline (+ (get-internal-real-time) (* seconds internal-time-units-per-second))))
    (loop (let ((left (/ (- deadline (get-internal-real-time)) internal-time-units-per-second)))
            (when (sb-thread:wait-on-semaphore landed :timeout (max 0.001 (min 0.05 left)))
              (return t))
            (when (<= left 0.05)
              (return nil))
            (rewake-thread thread)))))

(defun interrupt-thread-safely (thread function &key (within 2))
  "Run FUNCTION in THREAD as BT2:INTERRUPT-THREAD does, but only where an
unwind out of it strands nothing (INTERRUPTION-MAY-UNWIND-P): landed inside
other C code it is sent again, until it runs or WITHIN seconds pass.
=> :RAN; :GONE when THREAD has ended; :QUEUED when THREAD holds interruptions
back past WITHIN (it runs, in Lisp, once they are allowed again); NIL when
THREAD stayed inside C code for WITHIN seconds and FUNCTION did not run."
  ;; THREAD a bordeaux or an SBCL thread. The call waits for each delivery to
  ;; land, which is microseconds unless THREAD defers interruptions
  ;; (WITHOUT-INTERRUPTS, a guarded SQLite call): at least a twentieth of a
  ;; second, so WITHIN 0 makes one delivery and a probe that may skip a pass
  ;; asks that.
  ;;
  ;; A saved image resolves the runtime's wait at its start; a caller here in
  ;; a fresh image, or in one whose start could not, resolves it now, where
  ;; no handler runs.
  #+(or (and linux x86-64) (and darwin arm64))
  (when (and (null *futex-wait-code*)
             (null sb-kernel:*current-internal-error-context*))
    (resolve-futex-wait-code))
  (let ((native (if (typep thread 'sb-thread:thread) thread (bt2:thread-native-thread thread)))
        (deadline (+ (get-internal-real-time) (* within internal-time-units-per-second))))
    (loop
      (let ((landed (sb-thread:make-semaphore))
            (where (list nil)))
        (unless (ignore-errors
                 (sb-thread:interrupt-thread
                  native (lambda ()
                           (let ((safe (interruption-may-unwind-p)))
                             (setf (car where) (if safe :ran :deferred))
                             (sb-thread:signal-semaphore landed)
                             (when safe (funcall function)))))
                 t)
          (return :gone))
        (unless (await-landing
                 landed native (max 0.05 (/ (- deadline (get-internal-real-time))
                                            internal-time-units-per-second)))
          (return (if (sb-thread:thread-alive-p native) :queued :gone)))
        (when (eq (car where) :ran)
          (return :ran))
        (when (>= (get-internal-real-time) deadline)
          (return nil))
        (sleep *interrupt-resend-seconds*)))))

(defun terminate-thread-safely (thread &key (within 2))
  "End THREAD as SB-THREAD:TERMINATE-THREAD does, delivered where its unwind
strands nothing (INTERRUPT-THREAD-SAFELY, whose answer this is)."
  (interrupt-thread-safely thread (lambda () (sb-thread:abort-thread :allow-exit t))
                           :within within))

;;; Libraries end their own threads through BT2:DESTROY-THREAD -- the
;;; websocket client its reader on every close, clack its acceptor -- so the
;;; entry itself goes through TERMINATE-THREAD-SAFELY. A caller that assumed
;;; the thread was dead may find it alive when the delivery could not land;
;;; each caller that does is safe anyway: the websocket client closes the
;;; socket first, so its reader ends on its own, clack's stop goes on to the
;;; gateway's quiesce, which refuses a save beside a thread it cannot stop,
;;; and %THREADS-RELEASED-P joins and asks again. Idempotent: a reload
;;; replaces the advice rather than stacking it.
(when (sb-int:encapsulated-p 'bt2:destroy-thread 'safe-point)
  (sb-int:unencapsulate 'bt2:destroy-thread 'safe-point))
(sb-int:encapsulate 'bt2:destroy-thread 'safe-point
                    (lambda (next thread)
                      (if (eq thread (bt2:current-thread))
                          (funcall next thread) ; its own refusal
                          (progn (terminate-thread-safely thread) thread))))

(defun shutdown-fd (fd)
  "SHUT_RDWR on FD. Does not close it: another thread closing would race
with fd reuse. A reader blocked in read returns with end of file or an
error. => T when shutdown returned 0."
  #-win32
  (and (integerp fd) (not (minusp fd))
       (zerop (sb-alien:alien-funcall
               (sb-alien:extern-alien "shutdown"
                                      (function sb-alien:int sb-alien:int sb-alien:int))
               fd 2)))
  #+win32 (progn fd nil))

(defstruct cancel-fd-region
  entries parent requested-p)

(defvar *cancel-wake-fds* nil
  "The current cancellable wait's socket ownership region, or NIL. Parent
regions retire their entries too when a nested wait returns one to a pool.")

(defvar *cancel-fd-lock* (bt2:make-lock :name "cancel-fds")
  "Held to change any region, and for the whole of a waker's shutdowns: a socket
forgotten (pooled) before the lock is taken is never cut by that waker.")

;;; A descriptor number is not an ownership: closed, it is handed to the next
;;; open in any thread, and a pooled connection keeps its number under a new
;;; owner. The region keeps what the socket IS (device and inode, unique among
;;; live sockets), the waker acts through a private duplicate of the number,
;;; and only when that duplicate is still the socket noted. A duplicate pins
;;; what it names, so nothing can change between the check and the shutdown.

(defun socket-endpoint-identity (fd)
  "Local and peer sockaddr bytes of connected socket FD, or NIL: identifies
sockets on kernels (such as Darwin) where fstat zeroes st_dev and st_ino."
  #-win32
  (handler-case
      (sb-alien:with-alien ((lbuf (array sb-alien:unsigned-char 128))
                            (pbuf (array sb-alien:unsigned-char 128))
                            (llen sb-alien:unsigned-int 128)
                            (plen sb-alien:unsigned-int 128))
        (let ((r1 (sb-alien:alien-funcall
                   (sb-alien:extern-alien "getsockname"
                                          (function sb-alien:int sb-alien:int
                                                    (* sb-alien:unsigned-char)
                                                    (* sb-alien:unsigned-int)))
                   fd (sb-alien:cast lbuf (* sb-alien:unsigned-char)) (sb-alien:addr llen)))
              (r2 (sb-alien:alien-funcall
                   (sb-alien:extern-alien "getpeername"
                                          (function sb-alien:int sb-alien:int
                                                    (* sb-alien:unsigned-char)
                                                    (* sb-alien:unsigned-int)))
                   fd (sb-alien:cast pbuf (* sb-alien:unsigned-char)) (sb-alien:addr plen))))
          (when (and (zerop r1) (zerop r2) (< 0 llen 129) (< 0 plen 129))
            (cons (loop for i below llen collect (sb-alien:deref lbuf i))
                  (loop for i below plen collect (sb-alien:deref pbuf i))))))
    (error () nil))
  #+win32 (progn fd nil))

(defun fd-identity (fd)
  "(DEV . INO) of the open file FD names when non-zero, else its connected
socket endpoints (Darwin fstat zeroes dev/ino on sockets), or NIL."
  #-win32
  (handler-case
      (let* ((stat (sb-posix:fstat fd))
             (dev (sb-posix:stat-dev stat))
             (ino (sb-posix:stat-ino stat)))
        (if (and (zerop dev) (zerop ino))
            (socket-endpoint-identity fd)
            (cons dev ino)))
    (error () nil))
  #+win32 (progn fd nil))

(defun duplicate-fd (fd)
  "A new close-on-exec descriptor for what FD names now, or NIL."
  #-win32 (handler-case (sb-posix:fcntl fd #+linux 1030 #+darwin 67 #-(or linux darwin) 0 0)
            (error () nil))
  #+win32 (progn fd nil))

(defun shutdown-owned-fd (fd identity)
  "Shut down FD only through a duplicate still naming IDENTITY. Caller holds
*cancel-fd-lock*, so pool publication cannot race the ownership check."
  #-win32
  (when-let (copy (duplicate-fd fd))
    (unwind-protect (and (equal identity (fd-identity copy)) (shutdown-fd copy))
      (ignore-errors (sb-posix:close copy))))
  #+win32 (progn fd identity nil))

(defun note-cancel-fd (fd)
  "Remember FD for this wait. If cancellation won before a connect returned,
wake its newly enrolled socket too; the empty-region wake is not lost."
  (when (and *cancel-wake-fds* (integerp fd) (not (minusp fd)))
    (let ((identity (fd-identity fd)))
      (when identity
        (bt2:with-lock-held (*cancel-fd-lock*)
          (setf (cancel-fd-region-entries *cancel-wake-fds*)
                (acons fd identity (remove fd (cancel-fd-region-entries *cancel-wake-fds*) :key #'car)))
          (when (cancel-fd-region-requested-p *cancel-wake-fds*)
            (shutdown-owned-fd fd identity)))))))

(defun forget-cancel-fd (fd)
  "A pool return retires FD from every enclosing wait before publication."
  (when (integerp fd)
    (bt2:with-lock-held (*cancel-fd-lock*)
      (loop for region = *cancel-wake-fds* then (cancel-fd-region-parent region)
            while region
            do (setf (cancel-fd-region-entries region)
                     (remove fd (cancel-fd-region-entries region) :key #'car))))))

(defun shutdown-owned-fds (region)
  "Latch cancellation and SHUT_RDWR only sockets REGION still owns.
The shared lock orders enrollment, pool return and shutdown. => count cut."
  (bt2:with-lock-held (*cancel-fd-lock*)
    (setf (cancel-fd-region-requested-p region) t)
    (loop for (fd . identity) in (cancel-fd-region-entries region)
          count (shutdown-owned-fd fd identity))))

(defun stream-fd (stream &optional (depth 4))
  "A socket or file descriptor STREAM reads through, or NIL. Walks a
keep-alive or TLS wrapper. Does not close anything."
  (when (and stream (plusp depth) (streamp stream))
    (cond ((sb-sys:fd-stream-p stream) (sb-sys:fd-stream-fd stream))
          (t (or (let ((package (find-package :dexador.keep-alive-stream)))
                   (when (and package (find-symbol "KEEP-ALIVE-STREAM" package)
                              (typep stream (find-symbol "KEEP-ALIVE-STREAM" package)))
                     (stream-fd (funcall (find-symbol "KEEP-ALIVE-STREAM-STREAM" package) stream)
                                (1- depth))))
                 (let ((package (find-package :cl+ssl)))
                   (when (and package (find-symbol "SSL-STREAM" package)
                              (typep stream (find-symbol "SSL-STREAM" package)))
                     (stream-fd (funcall (find-symbol "SSL-STREAM-SOCKET" package) stream)
                                (1- depth))))
                 (dolist (slot (sb-mop:class-slots (class-of stream)))
                   (let* ((name (sb-mop:slot-definition-name slot))
                          (value (and (slot-boundp stream name) (slot-value stream name))))
                     (when (streamp value)
                       (let ((found (stream-fd value (1- depth))))
                         (when found (return found)))))))))))

(defun note-cancel-stream (stream)
  (note-cancel-fd (ignore-errors (stream-fd stream))))

(defvar *cancel-socket-hooks* nil)

(defvar *closing-keep-alive* nil
  "The dexador keep-alive body whose MAYBE-CLOSE runs on this thread, or NIL.")

;;; Dexador's close action hands a finished body's socket to the pool, and only
;;; after it returns does MAYBE-CLOSE empty the body's slot. A cancel unwinding
;;; the read between the two left the body holding a socket the pool may already
;;; have handed to another request, and the walk's cleanup
;;; (CLOSE-PROVIDER-STREAM-BODY) closed that request's connection. So the pool
;;; return empties the slot itself, in one uninterruptible step with the
;;; publication: before it the body still owns the socket and its cleanup closes
;;; it, after it the body holds nothing.
(defun publish-pooled-socket (next host-port stream more)
  "Return STREAM to the pool (NEXT is dexador's PUSH-CONNECTION); when it is
the socket of the keep-alive body closing on this thread, that body lets go of
it in the same step."
  (let ((body *closing-keep-alive*))
    (if (and body (eq stream (dexador.keep-alive-stream:keep-alive-stream-stream body)))
        (sb-sys:without-interrupts
          (multiple-value-prog1 (apply next host-port stream more)
            (setf (dexador.keep-alive-stream:keep-alive-stream-stream body) nil)))
        (apply next host-port stream more))))

(defun install-cancel-socket-hooks ()
  "Note the fd of a socket this thread opens or borrows while a cancellable
wait is running. Idempotent. A missing library is skipped."
  (unless *cancel-socket-hooks*
    (bt2:with-lock-held (*cancel-fd-lock*)
      (unless *cancel-socket-hooks*
        (when (and (fboundp 'usocket:socket-connect)
                   (not (sb-int:encapsulated-p 'usocket:socket-connect 'cancel-fd)))
          (sb-int:encapsulate
           'usocket:socket-connect 'cancel-fd
           (lambda (next &rest args)
             (let ((socket (apply next args)))
               (ignore-errors
                (note-cancel-fd (sb-bsd-sockets:socket-file-descriptor (usocket:socket socket))))
               socket))))
        (when (and (fboundp 'dexador.connection-cache:steal-connection)
                   (not (sb-int:encapsulated-p 'dexador.connection-cache:steal-connection 'cancel-fd)))
          (sb-int:encapsulate
           'dexador.connection-cache:steal-connection 'cancel-fd
           (lambda (next &rest args)
             (let ((stream (apply next args)))
               (note-cancel-stream stream)
               stream))))
        ;; Pooled, a connection's next owner may be any thread: the wait that
        ;; used it stops owning it before the pool can hand it out.
        (when (and (fboundp 'dexador.connection-cache:push-connection)
                   (not (sb-int:encapsulated-p 'dexador.connection-cache:push-connection 'cancel-fd)))
          (sb-int:encapsulate
           'dexador.connection-cache:push-connection 'cancel-fd
           (lambda (next host-port stream &rest more)
             (forget-cancel-fd (ignore-errors (stream-fd stream)))
             (publish-pooled-socket next host-port stream more))))
        ;; The body a pool return comes from (PUBLISH-POOLED-SOCKET).
        (when (and (fboundp 'dexador.keep-alive-stream::maybe-close)
                   (not (sb-int:encapsulated-p 'dexador.keep-alive-stream::maybe-close 'cancel-fd)))
          (sb-int:encapsulate
           'dexador.keep-alive-stream::maybe-close 'cancel-fd
           (lambda (next stream &rest more)
             (let ((*closing-keep-alive* stream))
               (apply next stream more)))))
        (setf *cancel-socket-hooks* t))))
  t)

