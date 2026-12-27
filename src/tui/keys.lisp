;;;; keys.lisp --- input material: dialog search, keybinds, composer catalogs,
;;;; and paste normalization. Evolved package.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; Pure material the shells consume:
;;;;   - dialog search   the tokenized, tiered fuzzy matcher every dialog
;;;;                     filters AND ranks through (matches scattered
;;;;                     subsequences and scores how well they matched)
;;;;   - keybinds        declarative default keymap resolved through user
;;;;                     config overrides
;;;;   - file catalog    the @-mention workspace walk (fixed skip list, no
;;;;                     .gitignore parsing)
;;;;   - frontmatter     the SKILL.md parser the import cell reads
;;;;   - paste collapse  normalization plus 10-line / 1000-char collapse bounds

(in-package #:nodecode.evolved)

;;; --- dialog search ---------------------------------------------------------
;;;
;;; A query is tokenized on blanks; every token must answer the row, over the
;;; fields the row exposes. A token answers a field in one of five tiers — the
;;; whole field, its prefix, a substring opening a word, a substring anywhere,
;;; a fuzzy subsequence — and the row's score is the sum of its tokens'.
;;;
;;; The score is a rank, not only a filter: SEARCH-SCORE says both whether a
;;; row survives (NIL, or a number) and where it belongs among the survivors.
;;; Within a tier it says nothing, deliberately — the caller sorts stably, so
;;; a list whose own order already means something (a session's recency, a
;;; provider's grouping) is lifted, never scrambled.

(defparameter *max-dialog-search-chars* 128
  "Bound on one dialog's search buffer.")

(defun search-separator-p (ch)
  "The word-boundary set: the punctuation names are built out of, so
`select-model', `select_model', `select model' and `select/model' all read
as the same two words."
  (member ch '(#\Space #\Tab #\Return #\Newline #\/ #\\ #\_ #\- #\. #\:)))

(defun search-word-start-p (text index)
  "Whether TEXT's character at INDEX opens a word: the first character, the
one after a separator, or the upper of a camelCase hump."
  (and (< index (length text))
       (or (zerop index)
           (search-separator-p (char text (1- index)))
           (and (upper-case-p (char text index))
                (not (upper-case-p (char text (1- index))))))))

(defun search-subsequence-p (needle haystack &key word-starts &aux (pos 0))
  "Whether NEEDLE's characters appear in HAYSTACK in order, case
insensitively — the fuzzy match itself."
  ;; Separators in NEEDLE are ignored,
  ;; so `select-model' and `selectmodel' ask the same question. WORD-STARTS
  ;; restricts every character to a word start, which is what lets an acronym
  ;; (`sm') answer `select-model' without letting it answer every string that
  ;; happens to carry an s somewhere before an m.
  (loop for ch across needle
        always (or (search-separator-p ch)
                   (loop for at from pos below (length haystack)
                         thereis (and (char-equal ch (char haystack at))
                                      (or (not word-starts) (search-word-start-p haystack at))
                                      (setf pos (1+ at)))))))

(defun search-lead-tier (needle field at)
  "The tier NEEDLE found AT FIELD's start earns: the whole field 5, its prefix 4."
  (and (eql at 0) (if (= (length needle) (length field)) 5 4)))

(defun prepare-search-query (search)
  "Tokenize SEARCH once for repeated SEARCH-SCORE-PREPARED calls: up to 16
(TOKEN . BARE) pairs with separators stripped from BARE."
  (loop for token in (split-words search)
        for count below 16              ; the bound on tokens one query contributes
        collect (cons token (remove-if #'search-separator-p token))))

(defun search-score-prepared (prepared fields)
  "Score FIELDS against PREPARED, the output of PREPARE-SEARCH-QUERY."
  ;; The row's score is the sum of its tokens', so a row answering a token
  ;; outright outranks one answering it by a scattered subsequence. A blank
  ;; query scores every row 0, which leaves the caller's own order untouched.
  ;; FIELDS are in priority order.
  (loop for (token . bare) in prepared
        for best = nil
        ;; Four points a tier per field TOKEN answers, one less per earlier field.
        do (loop for field in fields
                 for index from 0
                 for at = (search token field :test #'char-equal)
                 for tier = (cond
                              ((zerop (length field)) nil)
                              ((search-lead-tier token field at))
                              (at (if (search-word-start-p field at) 3 2))
                              ;; Then with separators dropped: `gpt5' finds "gpt-5".
                              (t
                               (let* ((plain (remove-if #'search-separator-p field))
                                      (bat (and (plusp (length bare))
                                                (search bare plain :test #'char-equal))))
                                 (cond ((search-lead-tier bare plain bat))
                                       ((search-subsequence-p token field
                                                              :word-starts t)
                                        3)
                                       (bat 2)
                                       ((search-subsequence-p token field) 1)))))
                 when tier
                   do (let ((score (- (* 4 tier) index)))
                        (when (or (null best) (> score best))
                          (setf best score))))
        unless best return nil
        sum best))

(defun search-score (search fields)
  "How well a row exposing FIELDS answers SEARCH — the number it ranks by,
or NIL when it does not answer at all: every query token must answer some
field, and one unmatched token rejects the row."
  (search-score-prepared (prepare-search-query search) fields))

;;; --- keybinds -------------------------------------------------------------

(defstruct (key-chord (:constructor key-chord (code &key ctrl alt shift)))
  "One configured key: CODE is a character (letters stored lowercase) or a
key keyword (:enter :tab :escape :backspace :delete :up :down :left
:right :home :end :page-up :page-down)."
  code ctrl alt shift)

(nlk:access (chord key-chord))

;;; A label is a config spelling too: spellings are matched ignoring case.
(defparameter +key-names+
  '((:enter "Enter") (:tab "Tab") (:escape "Esc" "escape")
    (:backspace "Backspace") (:delete "Delete" "del")
    (:up "Up") (:down "Down") (:left "Left") (:right "Right") (#\Space "Space")
    (:page-up "PgUp" "pageup")
    (:page-down "PgDn" "pagedown" "pgdown")
    (:home "Home") (:end "End")
    (:f1 "F1") (:f2 "F2") (:f3 "F3") (:f4 "F4") (:f5 "F5") (:f6 "F6") (:f7 "F7") (:f8 "F8")
    (:f9 "F9") (:f10 "F10") (:f11 "F11") (:f12 "F12"))
  "The named keys: (CODE LABEL . CONFIG-SPELLINGS), including paging/home/end
names that actions
bind, with the label writeKeySpecLabel prints for each.")

(defun parse-key-chord (text &aux (trimmed (nlk:trimmed (or text ""))) ctrl alt shift code)
  "Parse a `+`-joined key chord: modifier parts (ctrl/alt/shift; mod = ctrl)
around one key part."
  ;; "none" disables the action (returns :none); malformed input returns NIL.
  ;; Supports named keys including pgup/pgdn/home/end.
  (cond
    ((string-equal trimmed "none") :none)
    (t
     (dolist (raw (uiop:split-string trimmed :separator "+"))
       (let ((part (string-trim '(#\Space #\Tab) raw)))
         (cond
           ((member part '("ctrl" "mod") :test #'string-equal) (setf ctrl t))
           ((string-equal part "alt") (setf alt t))
           ((string-equal part "shift") (setf shift t))
           ((null code)
            (setf code (or (car (find-if (lambda (row) (member part (cdr row) :test #'string-equal))
                                         +key-names+))
                           (and (= 1 (length part)) (char-downcase (char part 0)))
                           (return-from parse-key-chord nil))))
           (t (return-from parse-key-chord nil)))))
     (when code
       (key-chord code :ctrl ctrl :alt alt :shift shift)))))

(defparameter +hint-arrow-keys+ '(("←" . :left) ("→" . :right) ("↑" . :up) ("↓" . :down))
  "The arrow glyphs a key hint names an arrow key by.")

(defun hint-key-press (label &aux (label (nlk:trimmed (or label ""))))
  "The key press the key hint LABEL names -- `esc', `enter', `ctrl+f', `→',
a lowercase letter -- as a fresh message, the one a terminal sends for it;
NIL for a label naming no single key: `↑↓', `up/down', `type', prose."
  ;; A click on a key's hint is that key (DIALOG-PANEL-ROWS, PAINT-KEYS). A
  ;; hint is written in lowercase, so a capital -- the first word of a
  ;; sentence a dialog says there instead -- names no key.
  (let ((chord (if-let (arrow (cdr (assoc label +hint-arrow-keys+ :test #'string=)))
                 (key-chord arrow)
                 (and (string= label (string-downcase label)) (parse-key-chord label)))))
    (when (and (key-chord-p chord)
               (or (keywordp chord.code) (standard-char-p chord.code)))
      (nlt:make-key-press-msg
       :code chord.code
       :mod (logior (if chord.ctrl nlt:+mod-ctrl+ 0) (if chord.alt nlt:+mod-alt+ 0)
                    (if chord.shift nlt:+mod-shift+ 0))
       :text (if (and (characterp chord.code) (not chord.ctrl) (not chord.alt))
                 (string chord.code)
                 "")))))

(defun hint-key-label-p (word)
  "Whether WORD, a key hint's first word, is a cap's: one key HINT-KEY-PRESS
knows, a run of arrow glyphs (`↑↓', `←→'), those joined by `/' (`up/down',
`del/ctrl+x'), or `type', the letters a search reads -- the caps a sheet
names too (PAINT-KEYS)."
  ;; Broader than HINT-KEY-PRESS, which answers one key: a cap may name a
  ;; pair, and only a cap naming one key is a click target.
  (flet ((key-p (part)
           (and (plusp (length part))
                (or (every (lambda (char) (assoc (string char) +hint-arrow-keys+ :test #'string=))
                           part)
                    (and (hint-key-press part) t)))))
    (or (equal word "type")
        (every #'key-p (uiop:split-string (or word "") :separator "/")))))

;;; One row per action the shells dispatch.
(defparameter *keybind-actions*
  '((:quit "Quit" ("ctrl+q" "ctrl+d"))
    (:submit "Submit message" ("enter"))
    ;; Tab is deliberately double-booked: submit-turn-queue wins only while
    ;; a turn runs - the gateway shell checks it ahead of accept-suggestion.
    (:submit-turn-queue "Submit turn-queue message" ("tab"))
    (:insert-newline "Insert newline" ("shift+enter" "alt+enter" "ctrl+j"))
    (:accept-suggestion "Accept suggestion" ("tab"))
    ;; Shift+Tab in the composer's file lane triggers a bounded deeper
    ;; workspace search on demand when the shallow catalog is truncated.
    (:search-files-deeper "Search workspace files deeper" ("shift+tab"))
    (:history-previous "Previous prompt / suggestion" ("up"))
    (:history-next "Next prompt / suggestion" ("down"))
    ;; Up/Down walk the prompt ring one entry at a time; this opens the whole
    ;; ring in a dialog. Ctrl+R is free (Ctrl+P is the palette, Ctrl+O the
    ;; tool cards, Ctrl+F the dialog height) and is the history chord an
    ;; operator already has in their fingers.
    (:history-dialog "Browse every past prompt" ("ctrl+r"))
    ;; Opens or closes the /sessions picker. Ctrl+S is unowned in both
    ;; dispatch ladders (the base update and the gateway shell's), and raw mode
    ;; clears IXON (term/terminal.lisp), so the terminal never eats it as the XOFF
    ;; flow-control character.
    (:sessions-dialog "Open or close the sessions picker" ("ctrl+s"))
    ;; F2 is the rename key file managers taught, and free: a picker's typing
    ;; is its search, so a letter cannot open the name field.
    (:rename "Rename the highlighted session in the sessions picker" ("f2"))
    (:toggle-viewport "Switch Developer / Standard viewport" ("ctrl+o"))
    ;; Ctrl+F while a dialog is open: the docked panel takes every row the
    ;; window can give it (TOGGLE-DIALOG-FULLSCREEN).
    (:toggle-dialog-fullscreen "Expand dialog to full height" ("ctrl+f"))
    (:page-up "Scroll transcript up" ("pgup"))
    (:page-down "Scroll transcript down" ("pgdn"))
    (:scroll-home "Jump to transcript top" ("home"))
    (:scroll-end "Jump to transcript bottom" ("end"))
    (:help "Open keyboard help" ("?"))
    ;; Ctrl+P on an empty composer inserts "/" - the command palette IS the
    ;; slash dropdown under another binding.
    (:open-command-palette "Open command palette" ("ctrl+p"))
    ;; Image paste is a regular bound action so it needs no separate fixed row.
    (:paste-image "Paste image from clipboard" ("ctrl+v" "ctrl+alt+v"))
    (:copy-selection "Copy selection" ("ctrl+shift+c"))
    ;; Ctrl+Y marks the transcript from the keyboard (TRANSCRIPT-SELECT-KEY):
    ;; y is the copy key of vi, tmux's copy mode and Codex's select mode, and
    ;; the chord is free in both key ladders and in the editor, which keeps
    ;; no kill ring for readline's yank to paste from.
    (:select-transcript "Select transcript text with the keyboard" ("ctrl+y")))
  "The declarative default keymap: (ACTION LABEL DEFAULT-CHORD-STRINGS).")

(define-startup-parameter *keybinds-path*
  (home "keybinds.json")
  "Where user keybind overrides live: a JSON object of action name (snake
case, e.g. \"toggle_viewport\") to one config chord string.
NIL disables overrides; tests bind.")

(defun load-keybind-overrides ()
  "The persisted override document as an alist (ACTION . CHORD-STRING),
or NIL — the document keys actions by their snake-case names. A key that
is a slash line (\"/codeblocks\") rides along as (LINE . CHORD-STRING)."
  ;; Unreadable state is ignored: keybinds are convenience, never worth
  ;; refusing the shell over.
  (when *keybinds-path*
    (with-handlers ((error () nil))
      (let ((document (nlk:decode-json (nlk:read-text *keybinds-path*))))
        (append
         (loop for (action) in *keybind-actions*
               for value = (json-value document :string
                                       (substitute #\_ #\- (string-downcase (symbol-name action))))
               when value
                 collect (cons action value))
         (when (hash-table-p document)
           (loop for line being the hash-keys of document using (hash-value value)
                 when (and (stringp value) (eql 0 (position #\/ line)))
                   collect (cons (nlk:trimmed line) value))))))))

;;; It is how a reader tells whether a resolved keymap still speaks for the
;;; action table now in force, which is what makes a keybind row defined into
;;; a running image reach the keyboard at the next keystroke instead of a
;;; relaunch (REFRESH-MODEL-KEYMAP).
(defparameter +keybind-source-key+ :keybind-source
  "The entry RESOLVE-KEYBINDS files its own source table under inside the
keymap it answers — never an action name, so no reader of a chord can meet
it.")

(defparameter +keybind-slash-key+ :keybind-slash-lines
  "The entry RESOLVE-KEYBINDS files the slash-line bindings under: a list of
(KEY-CHORD . LINE), never an action name.")

(defun keybind-slash-lines (keymap)
  "KEYMAP's slash-line bindings, (KEY-CHORD . LINE) in file order."
  (gethash +keybind-slash-key+ keymap))

(defun function-key-p (code)
  "Whether CODE is one of F1-F12, a key no typing makes."
  (and (member code +key-names+ :key #'car)
       (keywordp code)
       (char= #\F (char (symbol-name code) 0))
       (every #'digit-char-p (subseq (symbol-name code) 1))))

(defun key-chords-overlap-p (a b)
  "Whether one key press could match both chords A and B."
  ;; KEY-CHORD-MATCHES-P lets a letter's case stand in for shift, so a
  ;; letter chord with shift and one without both answer a capital. A
  ;; capital comes only without ctrl (ESC Y for alt+shift+y): a terminal
  ;; sends ctrl+shift+y as the control code ctrl+y is, or, under the kitty
  ;; protocol the shell asks for, as y with ctrl and shift. So with ctrl
  ;; the shift decides, as it does for every key that is not a letter.
  (flet ((same (reader) (eq (not (funcall reader a)) (not (funcall reader b)))))
    (let ((code (key-chord-code a)) (other (key-chord-code b)))
      (and (same #'key-chord-ctrl) (same #'key-chord-alt)
           (if (characterp code)
               (and (characterp other) (char-equal code other)
                    (or (and (alpha-char-p code) (not (key-chord-ctrl a)))
                        (same #'key-chord-shift)))
               (and (eq code other) (same #'key-chord-shift)))))))

(defun resolve-keybinds (&optional (overrides (load-keybind-overrides)))
  "The resolved keymap: ACTION -> list of KEY-CHORD, and the slash-line
bindings under +KEYBIND-SLASH-KEY+."
  ;; An override replaces every default chord for its action with the one
  ;; configured spec; "none" unbinds the action; a malformed spec keeps the
  ;; defaults (skip-on-parse-failure). The
  ;; table it was built from rides along under +KEYBIND-SOURCE-KEY+.
  (let ((keymap (make-hash-table :test #'eq)))
    (loop for (action nil defaults) in *keybind-actions*
          do (setf (gethash action keymap)
                   (remove-if-not #'key-chord-p (mapcar #'parse-key-chord defaults))))
    (loop for (action . spec) in overrides
          for chord = (parse-key-chord spec)
          when (symbolp action)
            do (cond ((eq chord :none) (setf (gethash action keymap) '()))
                     ((key-chord-p chord)
                      (setf (gethash action keymap) (list chord)))))
    ;; A slash line binds only a chord that parses, that typing does not make,
    ;; and that no action holds once the overrides are in: a built-in action
    ;; wins its chord, so a binding never takes a key the shell already
    ;; answers to, and the binding is read ahead of the editor, so a chord
    ;; without ctrl or alt would take a key from the draft.
    (setf (gethash +keybind-slash-key+ keymap)
          (loop for (line . spec) in overrides
                for chord = (and (stringp line) (parse-key-chord spec))
                when (and (key-chord-p chord)
                          (or chord.ctrl chord.alt (function-key-p chord.code))
                          (loop for (action) in *keybind-actions*
                                never (find chord (gethash action keymap) :test #'key-chords-overlap-p)))
                  collect (cons chord line)))
    (setf (gethash +keybind-source-key+ keymap) *keybind-actions*)
    keymap))

;;; Input decoder conventions for the chord table above: 0x09 arrives as Tab
;;; and 0x0D as Enter with no modifiers (a legacy
;;; terminal cannot say Ctrl+Enter, so the ctrl bit on those bytes would be
;;; an encoding artifact), 0x08 keeps its ctrl bit (a real gesture, distinct
;;; from DEL), and 0x0A is Ctrl+J — Enter sends CR in raw mode, so an LF can
;;; only be that chord, which is the whole point of the "ctrl+j" default.
;;; Where the terminal honours SHELL-VIEW's kitty disambiguation (CSI >1u)
;;; every chord arrives fully modified; a kitty-reported Ctrl+Enter keeps
;;; its ctrl bit and matches no default.

(defun key-chord-matches-p (chord code mod &aux (spec-code chord.code))
  "Whether the pressed CODE+MOD is CHORD."
  (flet ((agrees (bit flag) (eq (not (nlt:mod-contains mod bit)) (not flag))))
    (let ((shifted (agrees nlt:+mod-shift+ chord.shift)))
      (and (agrees nlt:+mod-ctrl+ chord.ctrl)
           (agrees nlt:+mod-alt+ chord.alt)
           ;; A letter's case stands in for shift either way.
           (if (characterp spec-code)
               (and (characterp code) (char-equal spec-code code)
                    (or (not (alpha-char-p code)) (upper-case-p code) shifted))
               (and (eq spec-code code) shifted))))))

(defun keybind-matches-p (keymap action code mod)
  "Whether the pressed key dispatches ACTION under KEYMAP."
  (some (lambda (chord) (key-chord-matches-p chord code mod))
        (gethash action keymap)))

(defun keybind-slash-line (keymap code mod)
  "The slash line KEYMAP binds to the pressed CODE+MOD, else NIL."
  (cdr (find-if (lambda (chord) (key-chord-matches-p chord code mod))
                (keybind-slash-lines keymap) :key #'car)))

(defun key-chord-label (chord &aux (code chord.code)
                                   (row (assoc code +key-names+)))
  "Display label for a key chord: Ctrl+Alt+Shift prefixes then
the base key name."
  (format nil "~:[~;Ctrl+~]~:[~;Alt+~]~:[~;Shift+~]~a"
          chord.ctrl chord.alt chord.shift
          (cond (row (second row))
                ((characterp code) (string (char-upcase code)))
                (t (string-capitalize (symbol-name code))))))

(defun keybind-line-label (keymap line)
  "Every chord KEYMAP binds to the slash LINE itself joined with \" / \", or
NIL when no key runs it (KEYBIND-SLASH-LINES)."
  (when-let (chords (loop for (chord . bound) in (keybind-slash-lines keymap)
                          when (equal bound line) collect chord))
    (format nil "~{~a~^ / ~}" (mapcar #'key-chord-label chords))))

(defun keybind-chords-label (keymap action &key (unbound "Unbound"))
  "Every bound chord for ACTION joined with \" / \" — the help dialog's key
column."
  ;; UNBOUND is what an action with no chord answers; NIL asks for a
  ;; deliberately empty answer instead, which is what a surface that shows a
  ;; chord only when there is one (the / dropdown's hotkey lane) means by a
  ;; command 'having' a hotkey.
  (if-let (chords (gethash action keymap))
    (format nil "~{~a~^ / ~}" (mapcar #'key-chord-label chords))
    unbound))

;;; --- workspace file catalog ------------------------------------------------

(defun file-catalog-skip-name-p (name)
  "Hidden entries and fixed build/vendor directories skipped by the workspace
walk (no .gitignore parsing - the skip list is the filter)."
  (or (zerop (length name))
      (char= (char name 0) #\.)
      (member name '("bazel-bin" "bazel-out" "bazel-testlogs" "node_modules"
                     "target" "zig-cache" "zig-out")
              :test #'string=)))

(defun catalog-entry-kind (dir name raw-kind)
  "Resolve RAW-KIND for NAME inside native DIR for recursive workspace walks:
:DIRECTORY (real non-symlink folder only, preventing symlink cycles and root
escapes), :FILE (regular file or symlink resolving to a regular file), or NIL."
  (let ((actual (or raw-kind (nlk::lstat-kind (nlk:join-native-path dir name)))))
    (case actual
      (:directory :directory)
      (:file :file)
      (:link (when (eq :file (nlk:stat-follows-to-kind (nlk:join-native-path dir name))) :file)))))

(defparameter *file-catalog-max-entries* 2048
  "The most workspace files the @ catalog holds.")

(defparameter *file-catalog-max-dirs* 4096
  "The most directories one shallow @ catalog walk enters.")

(defun workspace-file-catalog (root &key (max-entries *file-catalog-max-entries*) (max-depth 10)
                                    (max-dirs *file-catalog-max-dirs*) cancel-p
                                    &aux (entries '()) (count 0) (visited-dirs 0) (truncated nil))
  "Relative paths of the workspace files @-mentions complete against:
hidden and vendored names skipped, depth, entry, and directory bounded, sorted
case-insensitively. Second value is T when the workspace could not be walked in
full within those bounds or an unreadable/errored directory was skipped."
  ;; Breadth first, a folder's files before the folders under it: a bound that
  ;; cuts the walk short drops the deepest files, never one beside the
  ;; operator. Uses literal native directory reads so wildcard characters in
  ;; names (`*' or `[') survive and directory symlinks are never descended.
  ;; LEVEL is one depth's folders as (NATIVE-DIR . RELATIVE), RELATIVE NIL at the root.
  (flet ((entry (relative name) (if relative (concatenate 'string relative "/" name) name)))
    (loop with level = (list (cons (nlk:native-folder-path root) nil))
          for depth from 0 to max-depth
          while level
          do (let ((next '()))
               (loop for (dir . relative) in level
                     do (when (and cancel-p (funcall cancel-p))
                          (return-from workspace-file-catalog
                            (values (sort entries #'string-lessp) t)))
                        (when (>= visited-dirs max-dirs)
                          (setf truncated t)
                          (return-from workspace-file-catalog
                            (values (sort entries #'string-lessp) t)))
                        (incf visited-dirs)
                        (multiple-value-bind (raw dir-truncated status)
                            (nlk:read-directory-entries dir :cancel-p cancel-p)
                          (cond
                            ((eq status :cancelled)
                             (return-from workspace-file-catalog
                               (values (sort entries #'string-lessp) t)))
                            ((member status '(:unreadable :error))
                             (setf truncated t))
                            ((eq status :ok)
                             (when dir-truncated (setf truncated t))
                             (let ((sorted (sort raw #'string-lessp :key #'car))
                                   (subdirs '()))
                               (dolist (pair sorted)
                                 (let ((name (car pair)))
                                   (unless (file-catalog-skip-name-p name)
                                     (case (catalog-entry-kind dir name (cdr pair))
                                       (:file
                                        (if (>= count max-entries)
                                            (return-from workspace-file-catalog
                                              (values (sort entries #'string-lessp) t))
                                            (progn
                                              (push (entry relative name) entries)
                                              (incf count))))
                                       (:directory
                                        (push name subdirs))))))
                               (dolist (name (nreverse subdirs))
                                 (if (< depth max-depth)
                                     (push (cons (nlk:join-native-path dir name)
                                                 (entry relative name))
                                           next)
                                     (setf truncated t))))))))
               (setf level (nreverse next)))))
  (values (sort entries #'string-lessp) truncated))

(defparameter *path-listing-max-entries* 4096
  "The most entries one folder's listing keeps for an @ path token.")

(defun path-listing (folder &key (max-entries *path-listing-max-entries*) cancel-p
                            &aux (entries '()) (checked 0))
  "FOLDER's own entries for an @ path token (`@~/', `@../', `@/', or relative
path head), one level and no skip list, as (NAME . FOLDERP) sorted
case-insensitively: hidden names are kept, since the typed name decides
whether they show. Bounded by MAX-ENTRIES; returns (values ENTRIES TRUNCATED-P
STATUS), with ENTRIES NIL when FOLDER cannot be read."
  ;; A missing or unreadable folder is what a half-typed path names on most
  ;; keystrokes, so it answers no rows rather than an error toast.
  (let ((native (nlk:native-folder-path folder)))
    (multiple-value-bind (raw truncated status)
        (nlk:read-directory-entries native :max-entries max-entries :cancel-p cancel-p)
      (unless (eq status :ok)
        (return-from path-listing (values nil nil status)))
      (dolist (pair raw)
        (when (and cancel-p (zerop (logand checked 255)) (plusp checked) (funcall cancel-p))
          (return-from path-listing (values nil nil :cancelled)))
        (incf checked)
        (let* ((name (car pair))
               (raw-kind (cdr pair))
               (actual (or raw-kind (nlk::lstat-kind (nlk:join-native-path native name))))
               (folderp (case actual
                          (:directory t)
                          (:link (eq :directory
                                     (nlk:stat-follows-to-kind (nlk:join-native-path native name))))
                          (t nil))))
          (push (cons name folderp) entries)))
      (values (sort entries #'string-lessp :key #'car) truncated :ok))))

;;; --- bounded on-demand deep workspace search -------------------------------

(defparameter *deep-search-max-results* 64
  "Maximum ranked matches retained by one on-demand deep workspace search.")

(defparameter *deep-search-max-entries* 40000
  "Maximum filesystem entries inspected by one on-demand deep search.")

(defparameter *deep-search-max-dirs* 4096
  "Maximum directories entered by one on-demand deep search.")

(defparameter *deep-search-max-depth* 16
  "Maximum directory depth descended by one on-demand deep search.")

(defparameter *deep-search-max-seconds* 1.5
  "Wall-clock budget in seconds for one on-demand deep workspace search.")

(defun deep-search-start-dir (root-native query &key (windows (uiop:os-windows-p)) cancel-p)
  "Longest existing non-symlink directory prefix of QUERY under ROOT-NATIVE =>
(values NATIVE-DIR RELATIVE-PREFIX CANCELLED-P). Falls back to (values ROOT-NATIVE NIL NIL)."
  (let ((last-sep (position-if (lambda (ch) (or (char= ch #\/) (and windows (char= ch #\\))))
                               query :from-end t)))
    (if (null last-sep)
        (values root-native nil nil)
        (let* ((head (subseq query 0 last-sep))
               (parts (remove-if (lambda (s) (zerop (length s)))
                                 (uiop:split-string head :separator (if windows "/\\" "/"))))
               (dir root-native)
               (rel nil))
          (dolist (part parts (values dir rel nil))
            (when (and cancel-p (funcall cancel-p))
              (return (values dir rel t)))
            (when (or (string= part ".") (string= part ".."))
              (return (values dir rel nil)))
            (let ((candidate (nlk:join-native-path dir part)))
              (if (eq :directory (nlk::lstat-kind candidate))
                  (setf dir candidate
                        rel (if rel (concatenate 'string rel "/" part) part))
                  (return (values dir rel nil)))))))))

(defun deep-search-sort-hits (hits)
  "Order (SCORE . PATH) hits: best score first, shorter path next, then name."
  (sort hits (lambda (a b)
               (or (> (car a) (car b))
                   (and (= (car a) (car b))
                        (let ((la (length (cdr a))) (lb (length (cdr b))))
                          (or (< la lb)
                              (and (= la lb) (string-lessp (cdr a) (cdr b))))))))))

(defun workspace-deep-search (root query
                              &key (max-results *deep-search-max-results*)
                              (max-entries *deep-search-max-entries*)
                              (max-dirs *deep-search-max-dirs*)
                              (max-depth *deep-search-max-depth*)
                              (max-seconds *deep-search-max-seconds*)
                              cancel-p)
  "Bounded breadth-first search under ROOT for files matching QUERY through
SEARCH-SCORE-PREPARED. Never descends into directory symlinks or skipped
hidden/vendor folders. Returns a plist (:PATHS :TRUNCATED-P :REASON
:RESULTS-CAPPED-P :CANCELLED-P :VISITED-ENTRIES :VISITED-DIRS :UNREADABLE-DIRS
:ERROR-DIRS)."
  (let* ((root-native (nlk:native-folder-path root))
         (prepared (prepare-search-query (or query "")))
         (deadline (+ (get-internal-real-time)
                      (round (* (max 0 max-seconds) internal-time-units-per-second))))
         (hits '())
         (hit-count 0)
         (total-hits 0)
         (visited-entries 0)
         (visited-dirs 0)
         (unreadable-dirs 0)
         (error-dirs 0)
         (truncated nil)
         (reason nil)
         (depth-cut nil))
    (flet ((cancelled-p () (and cancel-p (funcall cancel-p)))
           (expired-p () (>= (get-internal-real-time) deadline))
           (finish (&key cancelled)
             (when (and (not cancelled) depth-cut (not truncated))
               (setf truncated t reason :depth))
             (let* ((sorted (deep-search-sort-hits hits))
                    (trimmed (if (> (length sorted) max-results)
                                 (subseq sorted 0 max-results)
                                 sorted)))
               (return-from workspace-deep-search
                 (list :paths (mapcar #'cdr trimmed)
                       :truncated-p truncated
                       :reason reason
                       :results-capped-p (> total-hits max-results)
                       :cancelled-p cancelled
                       :visited-entries visited-entries
                       :visited-dirs visited-dirs
                       :unreadable-dirs unreadable-dirs
                       :error-dirs error-dirs)))))
      (when (or (null prepared) (cancelled-p))
        (finish :cancelled (and (cancelled-p) t)))
      (multiple-value-bind (start-dir start-rel prefix-cancelled)
          (deep-search-start-dir root-native query :cancel-p cancel-p)
        (when prefix-cancelled
          (finish :cancelled t))
        (loop with level = (list (cons start-dir start-rel))
              for depth from 0 to max-depth
              while level
              do (let ((next '()))
                   (loop for (dir . relative) in level
                         do (when (cancelled-p) (finish :cancelled t))
                            (when (>= visited-dirs max-dirs)
                              (setf truncated t reason :dirs)
                              (finish))
                            (when (expired-p)
                              (setf truncated t reason :time)
                              (finish))
                            (incf visited-dirs)
                            (let ((remaining (max 1 (- max-entries visited-entries))))
                              (multiple-value-bind (raw dir-truncated status)
                                  (nlk:read-directory-entries
                                   dir
                                   :max-entries remaining
                                   :cancel-p (lambda () (or (cancelled-p) (expired-p))))
                                (cond
                                  ((eq status :cancelled)
                                   (if (cancelled-p)
                                       (finish :cancelled t)
                                       (progn (setf truncated t reason :time) (finish))))
                                  ((eq status :unreadable) (incf unreadable-dirs))
                                  ((eq status :error) (incf error-dirs))
                                  ((eq status :ok)
                                   (let ((sorted (sort raw #'string-lessp :key #'car))
                                         (subdirs '()))
                                     (dolist (pair sorted)
                                       (when (and (zerop (logand visited-entries 255))
                                                  (plusp visited-entries))
                                         (when (cancelled-p) (finish :cancelled t))
                                         (when (expired-p)
                                           (setf truncated t reason :time)
                                           (finish)))
                                       (when (>= visited-entries max-entries)
                                         (setf truncated t reason :entries)
                                         (finish))
                                       (incf visited-entries)
                                       (let ((name (car pair)))
                                         (unless (file-catalog-skip-name-p name)
                                           (case (catalog-entry-kind dir name (cdr pair))
                                             (:file
                                              (let* ((rel (if relative
                                                              (concatenate 'string relative "/" name)
                                                              name))
                                                     (score (search-score-prepared prepared
                                                                                   (list name rel))))
                                                (when score
                                                  (incf total-hits)
                                                  (push (cons score rel) hits)
                                                  (incf hit-count)
                                                  (when (>= hit-count (* 2 max-results))
                                                    (setf hits (subseq (deep-search-sort-hits hits)
                                                                       0 max-results)
                                                          hit-count max-results)))))
                                             (:directory
                                              (push name subdirs))))))
                                     (when dir-truncated
                                       (setf truncated t reason :entries)
                                       (finish))
                                     (dolist (name (nreverse subdirs))
                                       (if (< depth max-depth)
                                           (push (cons (nlk:join-native-path dir name)
                                                       (if relative
                                                           (concatenate 'string relative "/" name)
                                                           name))
                                                 next)
                                           (setf depth-cut t)))))))))
                   (setf level (nreverse next))))
        (finish)))))

;;; --- SKILL.md frontmatter --------------------------------------------------
;;; The import cell reads another harness's SKILL.md name and description
;;; through this one parser.

(defun frontmatter-block (text &aux (length (length text)))
  "(LINES . BODY): the lines between TEXT's leading `---' line and the next
one, each without the CR before its LF, and the text after that line; NIL
when TEXT opens with no such block."
  ;; Only the block is split: without this, the whole text would be split twice
  ;; for every memory file of a home to learn whether it opened with one.
  (flet ((line-end (start) (or (position #\Newline text :start start) length))
         (line (start end)
           (subseq text start (if (and (< end length) (> end start)
                                       (char= #\Return (char text (1- end))))
                                  (1- end)
                                  end))))
    (let ((opening (line-end 0)))
      (when (and (< opening length) (string= "---" (nlk:trimmed (line 0 opening))))
        (loop with lines = '()
              for start = (1+ opening) then (1+ end)
              for end = (line-end start)
              for line = (line start end)
              when (string= "---" (nlk:trimmed line))
                return (cons (nreverse lines) (subseq text (min length (1+ end))))
              do (push line lines)
              until (= end length))))))

(defun frontmatter-field (lines dotted-key)
  "The raw value of DOTTED-KEY (\"name\" or \"metadata.short-description\")
across LINES, with `#` comments stripped and one level of section nesting
tracked; a block scalar value reads as its joined
lines."
  (let* ((dot (position #\. dotted-key))
         (want-section (and dot (subseq dotted-key 0 dot)))
         (want-key (if dot (subseq dotted-key (1+ dot)) dotted-key))
         (section ""))
    (loop for (raw . rest) on lines
          for line = (nlk:trimmed (subseq raw 0 (or (position #\# raw) (length raw))))
          for colon = (position #\: line)
          do (cond
               ((zerop (length line)))
               ((char= (char line (1- (length line))) #\:)
                (setf section (nlk:trimmed (subseq line 0 (1- (length line))))))
               ((and colon
                     (string-equal (string-trim '(#\Space #\Tab) (subseq line 0 colon)) want-key)
                     (or (null want-section)
                         (string-equal section want-section)))
                (let* ((value (string-trim '(#\Space #\Tab #\" #\') (subseq line (1+ colon))))
                       ;; A YAML block scalar: the lines indented under its key, space-joined.
                       (text (if (member value '("|" ">" "|-" ">-" "|+" ">+") :test #'string=)
                                 (format nil "~{~a~^ ~}"
                                         (loop for next in rest
                                               for trimmed = (nlk:trimmed next)
                                               while (or (zerop (length trimmed))
                                                         (member (char next 0)
                                                                 '(#\Space #\Tab)))
                                               when (plusp (length trimmed)) collect trimmed))
                                 value)))
                  (when (plusp (length text))
                    (return text))))))))

(defun parse-skill-frontmatter (text)
  "=> (values NAME DESCRIPTION) from SKILL.md frontmatter, or NIL."
  ;; The description resolves through the frontmatter fallback chain.
  (when-let (lines (car (frontmatter-block text)))
    (let ((name (one-line (frontmatter-field lines "name")))
          (description
            (one-line
             (or (frontmatter-field lines "metadata.short-description")
                 (frontmatter-field lines "short-description")
                 (frontmatter-field lines "description")))))
      (when (and (<= 1 (length name) 64) (<= 1 (length description) 1024))
        (values name description)))))

;;; --- paste normalization ---------------------------------------------------

(defparameter *paste-collapse-max-lines* 10
  "Maximum pasted lines before collapsing to a [Paste #N] marker.")

(defparameter *paste-collapse-max-chars* 1000
  "Maximum pasted characters before collapsing to a [Paste #N] marker.")

(defun pictured-text (text)
  "TEXT as the composer takes it in: CR and CRLF collapse to LF, and every
other control codepoint becomes its Control Picture; its blanks stay."
  ;; The editor wraps at the renderer's widths — an ESC sequence at zero
  ;; columns — while the composer row paints through the display authority at
  ;; one column per control, so a raw control would overflow the box on a
  ;; full line. Pictured here, it wraps, paints, and reaches the model as the
  ;; one visible thing the operator saw in the box.
  (map 'string (lambda (ch) (if (char= ch #\Newline) ch (display-glyph ch)))
       (ppcre:regex-replace-all "\\r\\n?" text (string #\Newline))))

(defun normalize-pasted-text (text)
  "CR and CRLF collapse to LF; outer blanks trim; every other control
codepoint becomes its Control Picture."
  ;; The paste is one composer ingress that can carry a control; a status
  ;; row's draft (frame.lisp TAKE-STATUS-ROW) is the other, and keeps its
  ;; blanks.
  (string-trim '(#\Space #\Tab #\Newline) (pictured-text text)))
