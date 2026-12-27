;;;; composer.lisp --- the composer: list surfaces, slash drops, status, autocomplete, paste. Evolved package.
;;;;
;;;; SPDX-License-Identifier: MIT

(in-package #:nodecode.evolved)

;;; --- keyboard list surfaces ------------------------------------------------
;;; The three primitives every keyboard-driven list or field surface below
;;; shares — the composer's two dropdown lanes, the docked picker, and the
;;; /models wizard. Each surface keeps its own bindings and its own refusal
;;; copy; only the arithmetic is shared.

(defun wrap-selection (selection count delta)
  "SELECTION moved by DELTA over COUNT rows with wraparound."
  ;; SELECTION is clamped first, so an index left behind by a list that shrank
  ;; still lands in range; an empty list selects 0.
  (if (plusp count)
      (mod (+ (min selection (1- count)) delta) count)
      0))

(defun selected-of (rows selection)
  "The row SELECTION points at, clamped to ROWS, or NIL when ROWS is empty."
  (when rows
    (nth (min selection (1- (length rows))) rows)))

(defun past-headings (rows at delta &aux (count (length rows)))
  "AT, or the first index from it that is no heading row (PICKER-ROW-HEADING),
stepping DELTA through ROWS with wraparound."
  (loop repeat count
        while (picker-row-heading (nth at rows))
        do (setf at (wrap-selection at count delta)))
  at)

(defun edit-text-field (text key &key ctrl alt max)
  "One keystroke against a one-line text field => the field's new TEXT, or NIL
when the key is none of the field's own."
  ;; The shared edit ladder: Ctrl+U clears, Ctrl+W and Ctrl/Alt+Backspace
  ;; delete the trailing word, Backspace deletes one character, and a bare
  ;; printable character appends while the field is shorter than MAX (NIL for
  ;; no cap). Any other key — and Backspace on an empty field, which must not
  ;; disturb the surface's selection — declines, so the caller falls through
  ;; to its own bindings instead of the field swallowing them. The cleared
  ;; field answers "", which is a field's answer like any other.
  (cond ((and ctrl (characterp key) (char-equal key #\u)) "")
        ((or (and ctrl (characterp key) (char-equal key #\w))
             (and (eq key :backspace) (or ctrl alt)))
         ;; The trailing word goes, and the blanks after it.
         (values (ppcre:regex-replace "[^ \\t]*[ \\t]*\\z" text "")))
        ((eq key :backspace)
         (when (plusp (length text)) (subseq text 0 (1- (length text)))))
        ((and (characterp key) (not ctrl) (not alt) (graphic-char-p key))
         (if (or (null max) (< (length text) max))
             (concatenate 'string text (string key))
             text))))

;;; --- slash dropdown + dispatch --------------------------------------------
;;; The composer's command lane (slash.lisp owns the catalog/parser). The
;;; dropdown is derived from the live composer text every frame — no open/
;;; closed flag to fall out of sync — and only the selection index is stored.
;;; Both shells share these: the gateway model inherits the navigation keys
;;; through CALL-NEXT-METHOD and calls SUBMIT-SLASH from its own Enter branch.

;;; --- keybind consultation ---------------------------------------------------
;;; The update function dispatches through the resolved keymap (keys.lisp)
;;; instead of hardcoded characters.

(defun model-key-matches-p (model action code mod)
  "Whether the pressed CODE+MOD dispatches ACTION under MODEL's keymap."
  (keybind-matches-p (chat-model-keymap model) action code mod))

(defun refresh-model-keymap (model)
  "Re-resolve MODEL's keymap when it was built from another action table than
the one now in force — what makes a keybind row (or an override) defined
into a running image live at the next keystroke."
  ;; One identity check per keystroke otherwise: the resolved keymap carries
  ;; its own source table.
  (unless (eq (gethash +keybind-source-key+ (chat-model-keymap model))
              *keybind-actions*)
    (setf (chat-model-keymap model) (resolve-keybinds))))

(defun composer-empty-p (model)
  "True when the composer text is empty after trimming."
  (zerop (length (nlk:trimmed (editor-value (chat-model-editor model))))))

;;; --- the composer status ------------------------------------------------------
;;; Everything the shell says about what the operator just did or asked -- a
;;; pick landed, a key saved, a command's answer, a prompt the gateway
;;; refused -- stands in the composer's placeholder, where the eye already is,
;;; and nowhere else. A lane of its own above the composer would take the home
;;; screen away and stand until the next prompt, and a failure that toasted
;;; would not show while popups were off. A line said once is news and goes
;;; after five seconds; a status that wraps, and a failure, stand until the
;;; composer is edited, a prompt is sent or another status takes the place. A
;;; failure paints in the danger tone. The status wraps rather than clips, so
;;; a failure is shown whole; one taller than the composer can grow opens as a
;;; list instead (SHOW-STATUS).

(defstruct (composer-status (:constructor make-composer-status (text error-p held draft)))
  "One composer status: its TEXT; ERROR-P, whether it says a failure; HELD,
whether it stands until the composer moves, and DRAFT, the composer's text
when it was said, which an edit moves off; BORN, when it was said."
  text error-p held draft (born (get-internal-real-time)))

(defparameter +selection-copy-failed-hint+
  "Copy failed: no clipboard path worked here. Shift+drag selects with the terminal's own selection"
  "The one thing a copy says: that neither a clipboard tool nor the
terminal's OSC 52 took the text. A copy that lands says nothing, and nor
does one with nothing marked: the empty composer is the caret alone.")

(defun status-text-lines (text width)
  "TEXT as the composer status shows it at WIDTH columns: its lines, each
wrapped (WRAPPED-LINES), a blank line kept."
  (loop for line in (or (split-lines text) (list ""))
        append (or (wrapped-lines line (max 1 width)) (list ""))))

(defun show-status (model text &key error-p (title "Answer"))
  "Say TEXT in MODEL's composer status, as a failure with ERROR-P; NIL or an
empty TEXT takes the status down. A TEXT taller than the composer can grow
opens as a list titled TITLE while no dialog is open. => NIL."
  (let* ((text (and (stringp text) (string-right-trim '(#\Space #\Tab #\Return #\Newline) text)))
         (lines (and text (plusp (length text))
                     (status-text-lines text (composer-text-width (or (chat-model-term-width model) 80))))))
    (cond ((null lines)
           (setf (chat-model-composer-status model) nil))
          ((and (> (length lines) (composer-max-rows (or (chat-model-term-height model) 24)))
                (null (chat-model-dialog model)))
           (setf (chat-model-composer-status model) nil)
           (open-picker-dialog model title
                               (mapcar (lambda (line) (make-picker-row :label line)) lines)
                               nil
                               :searchable t :search-placeholder "Search"
                               :hint "esc close  ↑↓ navigate  type search"))
          (t
           (setf (chat-model-composer-status model)
                 (make-composer-status text (and error-p t) (and (or error-p (rest lines)) t)
                                       (composer-draft model))))))
  nil)

(defun composer-draft (model)
  "The text in MODEL's composer, or NIL for a model that has none."
  (when-let (editor (chat-model-editor model)) (editor-value editor)))

(defun active-status (model)
  "MODEL's composer status while it stands, else NIL: news for five seconds,
a held one until the composer's text moves off the draft it was said over."
  (when-let (status (chat-model-composer-status model))
    (if (if (composer-status-held status)
            (equal (composer-status-draft status) (composer-draft model))
            (< (since-ms (composer-status-born status)) 5000)) ; notice visible duration (ms)
        status
        (setf (chat-model-composer-status model) nil))))

(defun status-said (model)
  "The words MODEL's composer status says while it stands, else NIL."
  (when-let (status (active-status model)) (composer-status-text status)))

;;; --- composer autocomplete: the slash and @file lanes -----------------------
;;; Composer suggestion triggers beside the slash dropdown: `/`
;;; completes catalog commands, `@` workspace paths. Both produce the same
;;; row, so the panel, the ghost, the navigation and the accept below are each
;;; written once. Every list is derived from the live composer text every
;;; frame — no open/closed flag to fall out of sync with — and only the
;;; selection index (the shared SLASH-SELECTION slot) is stored.

(defstruct (composer-suggestion
            (:constructor composer-suggestion (text remainder source
                                               &key detail alias entry replace)))
  "One dropdown row, whatever lane produced it."
  ;; TEXT is the completion
  ;; target as the row paints it, REMAINDER what the ghost shows after the cursor
  ;; (and what a token lane inserts there), SOURCE :slash, :file or :folder (an
  ;; @ path row that goes on into a folder, ACCEPT-SUGGESTION), DETAIL the
  ;; description column, ALIAS the command's other triggers painted beside the
  ;; label (slash rows only, empty elsewhere), and ENTRY the catalog
  ;; SLASH-COMMAND the row dispatches on Enter. REPLACE is the typed token a
  ;; workspace row completes by replacing it with TEXT -- a fuzzy match need
  ;; not extend what was typed -- and empty for a row that inserts REMAINDER.
  (text "" :type string)
  (remainder "" :type string)
  (replace "" :type string)
  (source nil)
  (detail "" :type string)
  (alias "" :type string)
  (entry nil))

(nlk:access (suggestion composer-suggestion))

(defun slash-active-suggestions (model &aux (text (editor-value (chat-model-editor model)))
                                            (prefix (subseq text (min 1 (length text)))))
  "The slash lane's rows: every catalog entry the live composer text matches."
  ;; TEXT is the canonical `/name` the label paints and Tab writes; REMAINDER
  ;; completes the trigger the operator is ACTUALLY typing, so a command
  ;; reached through an alias ghosts that alias while accepting it still
  ;; writes the canonical name (ghost/accept split).
  (mapcar (lambda (entry)
            (let* ((name (slash-command-name entry))
                   (aliases entry.aliases)
                   (target (find-if (lambda (trigger) (slash-name-prefix-p prefix trigger))
                                    (cons name aliases))))
              (composer-suggestion
               (format nil "/~a" name)
               (if target (subseq target (length prefix)) "")
               :slash
               :detail (slash-command-description entry)
               :alias (format nil "~{/~a~^ ~}" aliases)
               :entry entry)))
          (slash-suggestions text)))

(defun submit-slash (model text &key (dropdown t))
  "Execute the slash command TEXT names; DROPDOWN NIL runs the line as it
stands, whatever the composer's dropdown highlights."
  ;; The dropdown selection wins while open — Enter on a bare prefix runs the
  ;; highlighted command — and a literal name (typically with arguments)
  ;; parses directly. A known command resets the composer; an unknown name
  ;; keeps the text for editing and explains itself in the composer status.
  ;; Returns (values handled cmd).
  (multiple-value-bind (name args) (parse-slash-input text)
    (let ((entry (or (let ((row (and dropdown
                                     (selected-of (slash-active-suggestions model)
                                                  (chat-model-slash-selection model)))))
                       (and row (composer-suggestion-entry row)))
                     (find-slash-command name))))
      (setf (chat-model-slash-selection model) 0)
      (cond (entry
             (editor-reset (chat-model-editor model))
             (run-slash-entry model entry args))
            (t (show-unknown-slash model name))))))

(defun run-slash-entry (model entry args)
  "Run the catalog ENTRY with ARGS and say its answer in the composer status.
Returns (values t cmd), SUBMIT-SLASH's."
  ;; What stood there before is over; an op that says its own status
  ;; (/fork, /themes NAME) answers NIL, and its line stands.
  (show-status model nil)
  (multiple-value-bind (notice cmd)
      (execute-slash-command model (slash-command-name entry) args)
    ;; The answer stands in the composer status.
    (when notice
      (show-status model notice :title (format nil "/~a~@[ ~a~]" (slash-command-name entry)
                                               (json-value args :text))))
    (render-state model)
    (values t cmd)))

(defun show-unknown-slash (model name)
  "Say that no command is named NAME. Returns (values t nil)."
  (show-status model (format nil "unknown command /~a — /help lists commands" name)
               :error-p t)
  (render-state model)
  (values t nil))

(defun run-bound-slash-line (model line)
  "Run LINE, a slash line keybinds.json binds to a chord, as if typed and
entered -- but around the composer: its draft and the dropdown stay as they
stand. Returns the command to run after the update, or NIL."
  ;; The draft is left alone because a bound line is a gesture over it, not
  ;; its replacement: a command that sets the draft aside reads it as it was.
  (multiple-value-bind (name args) (parse-slash-input line)
    (nth-value 1 (if-let (entry (find-slash-command name))
                   (run-slash-entry model entry args)
                   (show-unknown-slash model name)))))

(defun composer-token-filter (text trigger)
  "The bare token after the last TRIGGER character, or NIL once whitespace
follows it (with the cursor at end of text)."
  (when-let (pos (position trigger text :from-end t))
    (let ((filter (subseq text (1+ pos))))
      (unless (find-if #'blank-char-p filter)
        filter))))

;;; --- the sigil table ------------------------------------------------------------
;;; Which character opens an inline lane is a table, not a literal at the call
;;; site, so a profile can move a lane: `sigils.json' holding {"file": "&"}
;;; frees @ for prose such as mail addresses. The default sigil keeps its
;;; historical reading (it opens even inside a word, a@b.de); a moved one opens
;;; only at the start of the text or after whitespace, so a&b or costs$5 stay
;;; text. The document is read once per path, so a change shows at the next
;;; launch, as keybinds.json's does. The lanes cells offer through the
;;; gateway (*GATEWAY-LANES*) join the table under their names and sigils, after
;;; the builtin ones; a sigil already taken leaves the later lane closed, so
;;; @ stays the file lane's until sigils.json moves it.

(defparameter *composer-sigils* '((:file #\@))
  "The declarative default sigil table: (LANE CHARACTER). :FILE is the lane of
workspace and folder paths (TOKEN-SUGGESTIONS-FOR).")

(define-startup-parameter *composer-sigils-path*
  (home "sigils.json")
  "Where a profile moves a lane to another sigil: a JSON object of lane name to
one character, e.g. {\"file\": \"&\"}. NIL disables overrides; tests bind.")

(define-startup-parameter *composer-sigils-read* nil
  "(PATH LANES . TABLE): the sigil table last read, and the path and gateway
lanes it was read from. Forget it at image start: a warm image may have read
a table whose path is unchanged but whose bytes have since changed.")

(defvar *gateway-lanes* '()
  "The composer lanes the attached gateway's cells offer, plists (:NAME
:SIGIL :DESCRIPTION) as GET /api/gateway/lanes lists them, oldest first.")

(defun composer-sigil-char-p (char)
  "Whether CHAR can open a lane: printable punctuation other than the slash
lane's own /, never a letter, digit or blank."
  (and (graphic-char-p char) (not (alphanumericp char))
       (not (blank-char-p char)) (char/= char #\/)))

(defun read-composer-sigils ()
  "The sigil table in force: the defaults, each lane moved where the override
document names a usable character. An unreadable document or an unusable entry
leaves the default: sigils are convenience, never worth refusing the shell over."
  (let ((document (when *composer-sigils-path*
                    (with-handlers ((error () nil))
                      (nlk:decode-json (nlk:read-text *composer-sigils-path*))))))
    (flet ((usable (value)
             (and (stringp value) (= 1 (length value))
                  (composer-sigil-char-p (char value 0))
                  (char value 0))))
      (loop with taken = '()
            for (lane default) in (append *composer-sigils*
                                          (loop for lane in *gateway-lanes*
                                                collect (list (getf lane :name)
                                                              (usable (getf lane :sigil)))))
            for value = (when (hash-table-p document)
                          (gethash (string-downcase (string lane)) document))
            for sigil = (or (usable value) default)
            unless (find lane seen :test #'string-equal)
              collect lane into seen
              and collect (list lane (unless (member sigil taken) (push sigil taken) sigil))
                    into table
            finally (return table)))))

(defun composer-sigil (lane &aux (read *composer-sigils-read*))
  "The character that opens LANE now -- :FILE, or a gateway lane's name --
or NIL while it is closed."
  (unless (and read (equal (first read) *composer-sigils-path*)
               (eq (second read) *gateway-lanes*))
    (setf read (list* *composer-sigils-path* *gateway-lanes* (read-composer-sigils))
          *composer-sigils-read* read))
  (second (assoc lane (cddr read) :test #'string-equal)))

(defun composer-sigil-table ()
  "The lanes open now, as (NAME . SIGIL) strings in table order: what this
shell's composer reads, and so what a prompt it sends was written against."
  (composer-sigil :file)
  (loop for (lane sigil) in (cddr *composer-sigils-read*)
        when sigil collect (cons (string-downcase (string lane)) (string sigil))))

(defun composer-sigils-json ()
  "COMPOSER-SIGIL-TABLE as the JSON object a start_turn carries."
  (let ((object (make-json-object)))
    (loop for (name . sigil) in (composer-sigil-table) do (setf (gethash name object) sigil))
    object))

(defun composer-lane-filter (text lane &aux (sigil (composer-sigil lane)))
  "The token LANE's sigil opens at the end of TEXT, or NIL."
  (when-let (filter (and sigil (composer-token-filter text sigil)))
    (let ((at (- (length text) (length filter) 1)))
      (when (or (eql sigil (second (assoc lane *composer-sigils* :test #'string-equal)))
                (if (zerop at)
                    ;; The upstream shell owns a leading !, even once a
                    ;; profile chooses it to open a file token within prose.
                    (char/= sigil #\!)
                    (blank-char-p (char text (1- at)))))
        filter))))

(defun file-suggestion-rows (filter paths)
  "The @ lane's rows for FILTER over PATHS, the workspace catalog: every path
whose file name or whole path answers FILTER through the dialogs' fuzzy
matcher (SEARCH-SCORE), best first, the shorter path first among equals."
  ;; `@brief' finds docs/2026-11-08-brief.md, `@2026' too, and `@srmain'
  ;; src/main.lisp: the file name is the field asked first, the path after.
  ;; A row completes by replacing the typed token with its path, so a match
  ;; anywhere completes; the ghost shows only where the path extends what was
  ;; typed, since a dim tail can only continue the text.
  (let ((prepared (prepare-search-query filter)))
    (flet ((file-name (path)
             (subseq path (1+ (or (position #\/ path :from-end t) -1)))))
      (let ((scored (loop for path in paths
                          for score = (search-score-prepared prepared (list (file-name path) path))
                          when score collect (cons score path))))
        (mapcar (lambda (scored &aux (path (cdr scored)))
                  (composer-suggestion path
                                       (if (slash-name-prefix-p filter path)
                                           (subseq path (length filter))
                                           "")
                                       :file :detail "file" :replace filter))
                (stable-sort scored (lambda (a b)
                                      (or (> (car a) (car b))
                                          (and (= (car a) (car b))
                                               (< (length (cdr a)) (length (cdr b))))))))))))

(defun file-token-suggestions (model filter &aux (catalog (chat-model-file-catalog model))
                                                 (memo (chat-model-file-rows-memo model)))
  "FILE-SUGGESTION-ROWS for FILTER over MODEL's catalog, scored once per
filter and catalog."
  (if (and memo (string= filter (first memo)) (eq catalog (second memo)))
      (cddr memo)
      (let ((rows (file-suggestion-rows filter catalog)))
        (setf (chat-model-file-rows-memo model) (list* filter catalog rows))
        rows)))

(defun token-suggestions-for (model &aux (text (editor-value (chat-model-editor model))))
  "The active @ suggestion list, or NIL."
  ;; The slash lane owns `/` inputs outright; the list exists only while the
  ;; caret sits at the end of the text, so completions always land on the
  ;; trigger token. The catalog is
  ;; walked off this path: an unloaded one asks for the walk
  ;; (START-COMPOSER-CATALOG-WALK) and this reads whatever has landed, so no
  ;; keystroke ever waits on the filesystem. Each new @ token asks for a fresh
  ;; walk while it paints from the catalog in hand, so a file written since
  ;; the last walk -- the agent's own, mid-session -- is offered once the walk
  ;; lands; the catalog was walked once per process before, and never offered
  ;; it. A token that starts at a root of its own takes the path lane instead
  ;; (PATH-TOKEN-SUGGESTIONS); while none is typed the lane forgets its last
  ;; folder, so the next one lists fresh.
  (multiple-value-bind (lane token)
      (unless (or (slash-input-p text)
                  (not (composer-cursor-at-end-p (chat-model-editor model))))
        (composer-active-lane text))
    ;; A lane a cell offers paints from its own rows (LANE-TOKEN-SUGGESTIONS);
    ;; the file lane's marks are dropped as when no token is typed, and the
    ;; other way round.
    (cond ((and lane (not (eq lane :file)))
           (when (chat-model-file-catalog-asked model)
             (setf (chat-model-file-catalog-asked model) nil))
           (when (chat-model-path-listing-asked model)
             (setf (chat-model-path-listing-asked model) nil))
           (invalidate-active-deep-search model)
           (lane-token-suggestions model lane token text))
          (t
           (when (chat-model-lane-asked model)
             (setf (chat-model-lane-asked model) nil))
           (file-lane-suggestions model token text)))))

(defun composer-active-lane (text)
  "The lane whose token TEXT ends in, and the token: of the open lanes, the
one whose sigil sits nearest the end. => (values LANE TOKEN), or NIL."
  (loop with best and best-token
        for (lane) in (cddr (progn (composer-sigil :file) *composer-sigils-read*))
        for token = (composer-lane-filter text lane)
        when (and token (or (null best-token) (< (length token) (length best-token))))
          do (setf best lane best-token token)
        finally (return (values best best-token))))

(defun composer-live-file-filter (model)
  "The active :FILE lane filter at the end of MODEL's composer draft, or NIL."
  (when-let (editor (and (null (chat-model-dialog model))
                         (null (chat-model-composer-ask model))
                         (chat-model-editor model)))
    (let ((text (editor-value editor)))
      (unless (or (slash-input-p text)
                  (not (composer-cursor-at-end-p editor)))
        (multiple-value-bind (lane token) (composer-active-lane text)
          (when (eq lane :file) token))))))

(defun sync-deep-search-for-filter (model root filter)
  "Invalidate any in-flight or settled deep search whose query or root no
longer matches live (ROOT, FILTER). Returns immediately when none stands."
  (let ((inflight (chat-model-deep-search-in-flight model))
        (settled (chat-model-deep-search-result model)))
    (when (and (null inflight) (null settled))
      (return-from sync-deep-search-for-filter nil))
    (when (and inflight
               (not (and filter
                         (string= root (getf inflight :root))
                         (string= filter (getf inflight :query)))))
      (incf (chat-model-deep-search-generation model))
      (setf (chat-model-deep-search-in-flight model) nil
            (chat-model-merged-file-rows-memo model) nil))
    (when (and settled
               (not (and filter
                         (string= root (getf settled :root))
                         (string= filter (getf settled :query)))))
      (setf (chat-model-deep-search-result model) nil
            (chat-model-merged-file-rows-memo model) nil))))

(defun active-deep-search-result (model root filter)
  "MODEL's settled deep-search result plist when it matches live (ROOT, FILTER)."
  (let ((res (chat-model-deep-search-result model)))
    (when (and res filter
               (string= root (getf res :root))
               (string= filter (getf res :query)))
      res)))

(defun deep-search-rows (filter paths)
  "Turn already-ranked deep-search PATHS into suggestion rows for FILTER
without re-scoring or re-sorting them."
  (mapcar (lambda (path)
            (composer-suggestion path
                                 (if (slash-name-prefix-p filter path)
                                     (subseq path (length filter))
                                     "")
                                 :file :detail "file" :replace filter))
          paths))

(defun cached-path-listing (model root head)
  "Cached PATH-LISTING-ENTRY for (ROOT . HEAD) in MODEL, or NIL."
  (cdr (assoc (cons root head) (chat-model-path-listings model) :test #'equal)))

(defun ensure-catalog-walk-for-token (model filter text)
  "Request a background catalog refresh once per new @ token start."
  (let ((start (- (length text) (length filter))))
    (unless (and (chat-model-file-catalog-loaded model)
                 (eql start (chat-model-file-catalog-asked model)))
      (setf (chat-model-file-catalog-asked model) start)
      (start-composer-catalog-walk model))))

(defun merge-suggestion-tiers (&rest args)
  "Concatenate suggestion tier lists in priority order, deduplicating by
suggestion TEXT. Accepts a trailing :WINDOWS boolean keyword to normalize
Windows separators during deduplication."
  (let ((windows (uiop:os-windows-p))
        (tier-lists '()))
    (loop for rest on args
          do (cond ((eq (car rest) :windows)
                    (setf windows (cadr rest))
                    (return))
                   (t (push (car rest) tier-lists))))
    (let ((seen (make-hash-table :test #'equal))
          (out '()))
      (dolist (rows (nreverse tier-lists) (nreverse out))
        (dolist (row rows)
          (let* ((text (composer-suggestion-text row))
                 (key (if windows (substitute #\/ #\\ text) text)))
            (unless (gethash key seen)
              (setf (gethash key seen) t)
              (push row out))))))))

(defun relative-path-token-p (filter &optional (windows (uiop:os-windows-p)))
  "Whether FILTER is an ordinary workspace-relative path containing a separator
(not a root-anchored PATH-TOKEN-P such as `./', `../', `~/', or `/')."
  (and (stringp filter)
       (not (path-token-p filter windows))
       (not (null (path-token-head filter windows)))))

(defun relative-path-rows (filter entries &key (windows (uiop:os-windows-p)))
  "Directory-aware completion rows for an ordinary relative path FILTER from
ENTRIES, the listing of FILTER's folder head: exact-case prefix matches first
(with ghost remainder), then case-folded prefix matches (replacing the typed
token so acceptance lands exact case), then fuzzy leaf matches through
SEARCH-SCORE. Hidden entries show only when the typed leaf starts with `.'."
  (when-let (head (and entries (path-token-head filter windows)))
    (let* ((leaf (subseq filter (length head)))
           (leaf-len (length leaf))
           (show-hidden (and (plusp leaf-len) (char= #\. (char leaf 0))))
           (separator (char head (1- (length head))))
           (prepared (and (plusp leaf-len) (prepare-search-query leaf)))
           (exact-prefix '())
           (fold-prefix '())
           (fuzzy-pool '()))
      (flet ((format-target (entry folderp)
               (format nil "~a~a~:[~;~c~]" head entry folderp separator)))
        (dolist (pair entries)
          (let ((entry (car pair))
                (folderp (cdr pair)))
            (when (or show-hidden (zerop (length entry)) (char/= #\. (char entry 0)))
              (cond
                ((and (<= leaf-len (length entry))
                      (string= leaf entry :end2 leaf-len))
                 (let ((target (format-target entry folderp)))
                   (push (composer-suggestion target (subseq target (length filter))
                                              (if folderp :folder :file)
                                              :detail (if folderp "folder" "file"))
                         exact-prefix)))
                ((and (plusp leaf-len)
                      (<= leaf-len (length entry))
                      (string-equal leaf entry :end2 leaf-len))
                 (let ((target (format-target entry folderp)))
                   (push (composer-suggestion target ""
                                              (if folderp :folder :file)
                                              :detail (if folderp "folder" "file")
                                              :replace filter)
                         fold-prefix)))
                (prepared
                 (when-let (score (search-score-prepared prepared (list entry)))
                   (push (list score entry folderp) fuzzy-pool)))))))
        (let* ((fuzzy-sorted
                 (stable-sort (nreverse fuzzy-pool)
                              (lambda (a b)
                                (or (> (first a) (first b))
                                    (and (= (first a) (first b))
                                         (< (length (second a)) (length (second b))))))))
               (fuzzy-rows
                 (mapcar (lambda (item)
                           (destructuring-bind (score entry folderp) item
                             (declare (ignore score))
                             (composer-suggestion (format-target entry folderp) ""
                                                  (if folderp :folder :file)
                                                  :detail (if folderp "folder" "file")
                                                  :replace filter)))
                         fuzzy-sorted)))
          (append (nreverse exact-prefix)
                  (nreverse fold-prefix)
                  fuzzy-rows))))))

(defun relative-path-suggestions (model filter text root)
  "Merged rows for a workspace-relative path FILTER containing a separator:
direct children of FILTER's folder head first, then settled deep-search hits
for FILTER, then fuzzy catalog matches for FILTER. Memoized per hot frame."
  (let* ((head (path-token-head filter))
         (key (cons root head)))
    (ensure-catalog-walk-for-token model filter text)
    (when (and head (not (equal key (chat-model-path-listing-asked model))))
      (setf (chat-model-path-listing-asked model) key)
      (ask-path-listing model head root))
    (let* ((entry (cached-path-listing model root head))
           (catalog (chat-model-file-catalog model))
           (deep (active-deep-search-result model root filter))
           (memo (chat-model-merged-file-rows-memo model)))
      (if (and memo
               (string= filter (first memo))
               (eq entry (second memo))
               (eq deep (third memo))
               (eq catalog (fourth memo)))
          (cddddr memo)
          (let* ((direct (relative-path-rows filter (and entry (path-listing-entry-entries entry))))
                 (deep-rows (and deep (deep-search-rows filter (getf deep :paths))))
                 (catalog-rows (file-token-suggestions model filter))
                 (merged (merge-suggestion-tiers direct deep-rows catalog-rows)))
            (setf (chat-model-merged-file-rows-memo model)
                  (list* filter entry deep catalog merged))
            merged)))))

(defun bare-file-suggestions (model filter text root)
  "Rows for a bare workspace file FILTER: settled deep-search hits merged
ahead of fuzzy catalog matches when present."
  (when (chat-model-path-listing-asked model)
    (setf (chat-model-path-listing-asked model) nil))
  (ensure-catalog-walk-for-token model filter text)
  (let ((deep (active-deep-search-result model root filter)))
    (if (null deep)
        (file-token-suggestions model filter)
        (let ((catalog (chat-model-file-catalog model))
              (memo (chat-model-merged-file-rows-memo model)))
          (if (and memo
                   (string= filter (first memo))
                   (null (second memo))
                   (eq deep (third memo))
                   (eq catalog (fourth memo)))
              (cddddr memo)
              (let ((merged (merge-suggestion-tiers
                             (deep-search-rows filter (getf deep :paths))
                             (file-token-suggestions model filter))))
                (setf (chat-model-merged-file-rows-memo model)
                      (list* filter nil deep catalog merged))
                merged))))))

(defun file-lane-suggestions-for (model filter text root)
  "The file lane's rows for non-NIL FILTER under workspace ROOT."
  (cond ((path-token-p filter)
         (invalidate-active-deep-search model)
         (path-token-suggestions model filter root))
        ((relative-path-token-p filter)
         (sync-deep-search-for-filter model root filter)
         (relative-path-suggestions model filter text root))
        (t
         (sync-deep-search-for-filter model root filter)
         (bare-file-suggestions model filter text root))))

(defun file-lane-suggestions (model filter text)
  "The file lane's rows for FILTER, the token after its sigil in TEXT, or
NIL while none is typed."
  ;; Fast path when no file token is typed: zero workspace lookup or allocation.
  (when (null filter)
    (when (chat-model-file-catalog-asked model)
      (setf (chat-model-file-catalog-asked model) nil))
    (when (chat-model-path-listing-asked model)
      (setf (chat-model-path-listing-asked model) nil))
    (invalidate-active-deep-search model)
    (return-from file-lane-suggestions nil))
  (file-lane-suggestions-for model filter text (ensure-completion-workspace model)))

(defun key-chord-spec (chord)
  "CHORD formatted as a lowercase key-hint spec suitable for HINT-KEY-PRESS."
  (let* ((code (key-chord-code chord))
         (row (assoc code +key-names+)))
    (format nil "~:[~;ctrl+~]~:[~;alt+~]~:[~;shift+~]~a"
            (key-chord-ctrl chord) (key-chord-alt chord) (key-chord-shift chord)
            (cond (row (string-downcase (second row)))
                  ((characterp code) (string (char-downcase code)))
                  (t (string-downcase (symbol-name code)))))))

(defun deep-search-action-chord (model)
  "The lowercase chord spec bound to :SEARCH-FILES-DEEPER, or NIL if unbound."
  (when-let (chord (first (gethash :search-files-deeper (chat-model-keymap model))))
    (key-chord-spec chord)))

(defun can-search-files-deeper-p (model)
  "Return the live workspace file FILTER when on-demand deep search is
available for MODEL's active file token, else NIL."
  (when-let (filter (composer-live-file-filter model))
    (when (and (plusp (length filter)) (not (path-token-p filter)))
      (let* ((root (ensure-completion-workspace model))
             (head (and (relative-path-token-p filter) (path-token-head filter)))
             (entry (and head (cached-path-listing model root head))))
        (when (or (chat-model-file-catalog-truncated model)
                  (and entry
                       (or (path-listing-entry-truncated-p entry)
                           (member (path-listing-entry-status entry) '(:unreadable :error)))))
          filter)))))

(defun deep-search-status-text (res)
  "Honest user-facing status summary for settled deep-search result RES."
  (let ((paths (getf res :paths))
        (truncated-p (getf res :truncated-p))
        (reason (getf res :reason))
        (results-capped-p (getf res :results-capped-p))
        (unreadable (or (getf res :unreadable-dirs) 0))
        (errors (or (getf res :error-dirs) 0)))
    (cond
      ((getf res :error-p) "deeper search failed")
      ((or truncated-p (plusp unreadable) (plusp errors))
       (case reason
         (:entries (format nil "search incomplete: ~d entries reached" *deep-search-max-entries*))
         (:dirs (format nil "search incomplete: ~d folders reached" *deep-search-max-dirs*))
         (:time "search incomplete: time limit reached")
         (:depth "search incomplete: depth limit reached")
         (t "search incomplete: some folders unreadable")))
      (results-capped-p
       (format nil "showing top ~d deeper matches" *deep-search-max-results*))
      ((null paths) "no deeper matches found")
      (t (format nil "deeper search: ~d ~a"
                 (length paths) (if (= 1 (length paths)) "match" "matches"))))))

(defun file-lane-status-chrome-for (model filter root)
  "Non-selectable status chrome plist for the active :FILE lane FILTER under
ROOT, or NIL when completion is complete and quiet."
  (let* ((inflight (chat-model-deep-search-in-flight model))
         (deep (active-deep-search-result model root filter))
         (chord (deep-search-action-chord model))
         (root-anchored (path-token-p filter))
         (head (and (or root-anchored (relative-path-token-p filter))
                    (path-token-head filter)))
         (entry (and head (cached-path-listing model root head))))
    (cond
      ((and inflight
            (string= root (getf inflight :root))
            (string= filter (getf inflight :query)))
       (list :text "searching workspace deeper…"
             :cancel-gen (getf inflight :gen)))
      (deep
       (let ((retry (and (getf deep :error-p) chord)))
         (list :text (deep-search-status-text deep)
               :action-key retry
               :action-label (and retry "retry"))))
      ((and entry (path-listing-entry-truncated-p entry))
       (let ((offer (and (not root-anchored) (plusp (length filter)) chord)))
         (list :text (format nil "folder capped (~d entries)" *path-listing-max-entries*)
               :action-key offer
               :action-label (and offer "search deeper"))))
      ((and entry (member (path-listing-entry-status entry) '(:unreadable :error)))
       (let ((offer (and (not root-anchored) (plusp (length filter)) chord)))
         (list :text "folder unreadable"
               :action-key offer
               :action-label (and offer "search deeper"))))
      ((and (chat-model-file-catalog-truncated model) (not root-anchored))
       (if (plusp (length filter))
           (list :text (format nil "index capped (~d files)" *file-catalog-max-entries*)
                 :action-key chord
                 :action-label (and chord "search deeper"))
           (list :text (format nil "index capped (~d files) — type to filter or path/"
                               *file-catalog-max-entries*)))))))

;;; --- the @ lane's paths outside the workspace --------------------------------
;;; A token that starts at a root of its own -- the home `~/', the folder `./',
;;; its parent `../', an absolute `/', and on Windows `C:\' and `\' with
;;; either separator -- completes shell-style from a listing of the one folder
;;; it names, not from the workspace catalog. The listing runs off the input
;;; path as the catalog's walk does (ASK-PATH-LISTING), so no keystroke waits
;;; on the disk. The accepted text is the path as typed (`@~/notes.md'): a sent
;;; @path is plain text the agent reads with its own tools, so this lane opens
;;; no file to anyone.

(defun path-token-separator-p (char &optional (windows (uiop:os-windows-p)))
  "Whether CHAR separates the folders of an @ path token: `/', and on
Windows `\\' too."
  (or (char= char #\/) (and windows (char= char #\\))))

(defun path-token-p (filter &optional (windows (uiop:os-windows-p)) &aux (length (length filter)))
  "Whether FILTER, the text after an `@', names a path from a root of its own
rather than one in the workspace catalog. A bare `~' or `..' counts: it
completes to its folder."
  (flet ((separator-at (index)
           (and (< index length) (path-token-separator-p (char filter index) windows))))
    (or (member filter '("~" "..") :test #'string=)
        (separator-at 0)
        (and (plusp length) (member (char filter 0) '(#\~ #\.)) (separator-at 1))
        (and (uiop:string-prefix-p ".." filter) (separator-at 2))
        (and windows (> length 2) (alpha-char-p (char filter 0)) (char= #\: (char filter 1))
             (separator-at 2)))))

(defun path-token-head (filter &optional (windows (uiop:os-windows-p)))
  "FILTER, an @ path token, up to and including its last separator: the
folder it lists. NIL for a bare `~' or `..'."
  (when-let (last (position-if (lambda (char) (path-token-separator-p char windows))
                               filter :from-end t))
    (subseq filter 0 (1+ last))))

(defun path-token-home-head-p (head &optional (windows (uiop:os-windows-p)))
  "Whether HEAD opens with `~/' (or `~\\' on Windows), naming the operator's
home rather than a workspace-relative folder such as `~foo/'."
  (and (>= (length head) 2)
       (char= #\~ (char head 0))
       (path-token-separator-p (char head 1) windows)))

(defun path-token-folder (head &optional (workspace (uiop:getcwd))
                                         (windows (uiop:os-windows-p)))
  "The folder HEAD, an @ path token's head, names: `~/' read against the
operator's home, `./', `../', and ordinary relative paths against WORKSPACE,
an absolute path as itself."
  (let* ((home (path-token-home-head-p head windows))
         (folder (uiop:parse-native-namestring (if home (subseq head 2) head)
                                               :ensure-directory t)))
    (cond (home (nlk:home-path folder))
          ((uiop:relative-pathname-p folder)
           (uiop:merge-pathnames* folder (uiop:ensure-directory-pathname workspace)))
          (t folder))))

(defun path-token-native-folder (head &optional (workspace (uiop:getcwd))
                                                (windows (uiop:os-windows-p)))
  "Native directory path string for HEAD against WORKSPACE without CL pathname
wildcard parsing, so literal `*' or `[' in folder names stay intact."
  (let ((len (length head))
        (seps (if windows "/\\" "/")))
    (cond
      ((zerop len) (nlk:native-folder-path workspace))
      ((path-token-home-head-p head windows)
       (let ((home (nlk:native-folder-path (user-homedir-pathname)))
             (rest (string-right-trim seps (subseq head 2))))
         (if (plusp (length rest)) (nlk:join-native-path home rest) home)))
      ((or (path-token-separator-p (char head 0) windows)
           (and windows (> len 2) (alpha-char-p (char head 0)) (char= #\: (char head 1))
                (path-token-separator-p (char head 2) windows)))
       (nlk:native-folder-path head))
      (t
       (let ((base (nlk:native-folder-path workspace))
             (rest (string-right-trim seps head)))
         (if (or (zerop (length rest)) (string= rest "."))
             base
             (nlk:join-native-path base rest)))))))

(defun path-token-rows (filter entries &key (windows (uiop:os-windows-p))
                                            (fold-case (or windows (uiop:os-macosx-p))))
  "The @ path rows ENTRIES, the listing of FILTER's folder, offer FILTER: each
entry whose name starts with what FILTER typed past its head, a hidden one
only once that starts with `.'. A folder row ends in the separator FILTER
uses, so accepting it goes on into the folder. FOLD-CASE matches names as a
case-insensitive file system does; elsewhere a row's case is exact, so the
completed path names the file."
  (if-let (head (path-token-head filter windows))
    (let* ((name (subseq filter (length head)))
           (name-len (length name))
           (show-hidden (and (plusp name-len) (char= #\. (char name 0))))
           (separator (char head (1- (length head)))))
      (loop for (entry . folderp) in entries
            when (and (or show-hidden (zerop (length entry)) (char/= #\. (char entry 0)))
                      (<= name-len (length entry))
                      (if fold-case
                          (string-equal name entry :end2 name-len)
                          (string= name entry :end2 name-len)))
              collect (let* ((exact (string= name entry :end2 name-len))
                             (target (format nil "~a~a~:[~;~c~]" head entry folderp separator)))
                        (composer-suggestion target
                                             (if exact (subseq target (length filter)) "")
                                             (if folderp :folder :file)
                                             :detail (if folderp "folder" "file")
                                             :replace (if exact "" filter)))))
    ;; A bare `~' or `..' is one row: its folder.
    (list (composer-suggestion (uiop:strcat filter "/") "/" :folder :detail "folder"))))

(defun path-token-suggestions (model filter &optional (root (ensure-completion-workspace model))
                                            &aux (head (path-token-head filter)))
  "The path lane's rows for FILTER from the listing MODEL holds for its head,
asking for that folder whenever the token moved to another one."
  ;; A listing in hand paints at once while the fresh one is read, so the
  ;; rows a folder answered before stand until its new listing lands.
  (let ((key (and head (cons root head))))
    (when (and head (not (equal key (chat-model-path-listing-asked model))))
      (setf (chat-model-path-listing-asked model) key)
      (ask-path-listing model head root))
    (let ((entry (and head (cached-path-listing model root head))))
      (path-token-rows filter (and entry (path-listing-entry-entries entry))))))

(defun composer-trigger-command (model msg &aux (key (nlt:key-event-code msg)))
  "The cell command whose TRIGGER the key MSG just typed as the draft's
first character, or NIL."
  ;; The core's `$' opens /index here, so a definition is named from the
  ;; index's own list. Only as the whole draft so far: anywhere later in it
  ;; -- `a$b', `costs $5', a second line's start -- the character is text.
  (when (and (characterp key)
             (string= (editor-value (chat-model-editor model)) (string key)))
    (find (string key) *gateway-commands*
          :key #'slash-command-trigger :test #'equal)))

(defun composer-suggestions-for (model)
  "The live dropdown's rows, from whichever lane matches: the slash catalog
owns `/` inputs outright and
the token lanes take everything else."
  ;; NIL is also every caller's reading of `no dropdown is open`. Under an
  ;; ask the text is the ask's, never a command or a token to complete.
  (unless (chat-model-composer-ask model)
    (or (slash-active-suggestions model)
        (token-suggestions-for model))))

(defun selected-composer-suggestion (model)
  "The highlighted row of whichever lane is live, else NIL."
  (selected-of (composer-suggestions-for model)
               (chat-model-slash-selection model)))

(defun accept-suggestion (model)
  "Complete the highlighted row."
  ;; A slash row rewrites the whole composer with the canonical name alone:
  ;; a command is its name, so nothing is invited after it, and the dropdown
  ;; stays on the row, Enter running it. A token row inserts its remainder
  ;; plus a space at the cursor; a folder row its remainder alone, which ends
  ;; in the separator, so the dropdown goes on into the folder. A workspace
  ;; row replaces the typed token with its path instead: its match can sit
  ;; anywhere in the path. => T when a completion landed.
  (when-let (suggestion (selected-composer-suggestion model))
    (let* ((editor (chat-model-editor model)) (slash (eq :slash suggestion.source))
           (replace (plusp (length suggestion.replace))))
      (when slash (editor-reset editor))
      (when replace (editor-delete-before editor (length suggestion.replace)))
      (editor-insert editor (case suggestion.source
                              (:slash suggestion.text)
                              (:folder (if replace suggestion.text suggestion.remainder))
                              (t (uiop:strcat (if replace suggestion.text suggestion.remainder)
                                              " ")))))
    (setf (chat-model-slash-selection model) 0)
    t))

(defun accept-token-suggestion-for-submit (model)
  "Enter over an open TOKEN dropdown completes instead of submitting, but
only when the completion would actually change the text."
  ;; The slash lane is not this lane: Enter there dispatches the command.
  (let ((suggestion (selected-composer-suggestion model)))
    (when (and suggestion (not (eq :slash suggestion.source))
               ;; Tab may still complete a cell row in a local command, but
               ;; installing a lane must not give Enter a new meaning there.
               (not (and (eq :lane suggestion.source)
                         (uiop:string-prefix-p "!" (editor-value (chat-model-editor model)))))
               (or (plusp (length suggestion.remainder))
                   (let ((typed suggestion.replace))
                     (and (plusp (length typed)) (string/= typed suggestion.text)))))
      (accept-suggestion model))))

(defun composer-dropdown-key (model key &aux (count (length (composer-suggestions-for model)))
                                             (selection (chat-model-slash-selection model)))
  "One dropdown navigation key over whichever completion lane is live."
  ;; Every lane shares the selection slot and the row type, so they share the
  ;; whole ladder: :up/:down move the selection with wraparound and :tab
  ;; accepts the highlighted row. => T when a live lane took the key.
  (when (plusp count)
    (if (eq key :tab)
        (accept-suggestion model)
        (setf (chat-model-slash-selection model)
              (wrap-selection selection count (ecase key (:up -1) (:down 1)))))
    t))

(defun composer-ghost-remainder (model &aux (ta (chat-model-editor model)))
  "The inline dim completion after the cursor: the selected row's remainder,
only while the caret sits at the end of the text. NIL when nothing completes."
  (when (and (plusp (length (editor-value ta)))
             (composer-cursor-at-end-p ta))
    (let ((suggestion (selected-composer-suggestion model)))
      (and suggestion (json-value suggestion.remainder :text)))))

;;; --- the composer dropdown panel ---------------------------------------------
;;; The composer dropdown: one row
;;; shape for the slash and @file lanes, docked BELOW the composer
;;; box — the composer lifts and the transcript band yields the rows — on
;;; the composer's own content surface with the box's two-column canvas
;;; margins. Rows have no selection bar: the completion target always
;;; paints in the composer token style (composerMarkerStyle) and selection
;;; brightens the description column from muted to the surface foreground.
;;; The token style is :syntax-command rather than :syntax-builtin: every
;;; bundled theme keeps builtin green while the rest of the palette runs
;;; warm (Tungstene: builtin #65a30d against accents #fca864/#fa8b3e), so
;;; the green lane read as off-theme chrome. :syntax-command is the warm
;;; command-word tone the shell lexer already paints (#fdba74), and a
;;; completion target is a command word. A list longer than the window grows
;;; a scrollbar lane at the rect's right edge, and the panel ends in
;;; one surface-filled padding row (composer_dropdown_rows = visible + 1).

(defun composer-dropdown-geometry (model)
  "=> (values PANEL-ROWS VISIBLE-COUNT TOTAL-COUNT CHROME ENTRIES) for the
active dropdown, or NIL."
  ;; PANEL-ROWS counts the visible entries, any non-selectable status chrome
  ;; row, and the bottom padding row, clamped so the transcript band keeps a
  ;; row. Computed in a single lane lookup so ordinary non-@ frames allocate
  ;; nothing and never scan composer text twice.
  (when (and (null (chat-model-dialog model))
             (null (chat-model-composer-ask model)))
    (let* ((editor (chat-model-editor model))
           (text (editor-value editor))
           (entries nil)
           (chrome nil))
      (cond
        ((slash-input-p text)
         (setf entries (slash-active-suggestions model)))
        ((composer-cursor-at-end-p editor)
         (multiple-value-bind (lane token) (composer-active-lane text)
           (cond
             ((null lane)
              (when (chat-model-file-catalog-asked model)
                (setf (chat-model-file-catalog-asked model) nil))
              (when (chat-model-path-listing-asked model)
                (setf (chat-model-path-listing-asked model) nil))
              (when (chat-model-lane-asked model)
                (setf (chat-model-lane-asked model) nil))
              (invalidate-active-deep-search model))
             ((not (eq lane :file))
              (when (chat-model-file-catalog-asked model)
                (setf (chat-model-file-catalog-asked model) nil))
              (when (chat-model-path-listing-asked model)
                (setf (chat-model-path-listing-asked model) nil))
              (invalidate-active-deep-search model)
              (setf entries (lane-token-suggestions model lane token text)))
             (t
              (when (chat-model-lane-asked model)
                (setf (chat-model-lane-asked model) nil))
              (let ((root (ensure-completion-workspace model)))
                (setf entries (file-lane-suggestions-for model token text root)
                      chrome (file-lane-status-chrome-for model token root))))))))
      (let ((count (length entries)))
        (when (or (plusp count) chrome)
          (let* ((height (chat-model-term-height model))
                 (room (max 0 (- height (shell-overhead height (composer-visible-rows model)) 1))))
            (cond
              ((null chrome)
               (let ((panel (min (1+ (min count 8)) room)))
                 (when (>= panel 2)
                   (values panel (1- panel) count nil entries))))
              ((zerop count)
               (when (>= room 1)
                 (values (min 2 room) 0 0 chrome nil)))
              ((= room 2)
               (values 2 1 count chrome entries))
              ((>= room 3)
               (let ((panel (min (+ (min count 8) 2) room)))
                 (values panel (- panel 2) count chrome entries))))))))))

(defun dropdown-label-width (suggestion)
  "Display columns SUGGESTION spends before the detail column: the
completion target plus the parenthesized alias."
  (+ (text-display-width suggestion.text)
     (if (plusp (length suggestion.alias))
         (+ 2 (text-display-width suggestion.alias) 1)
         0)))

(defun composer-suggestion-hotkey (model suggestion)
  "The chord SUGGESTION's command also answers to, or NIL when it has none —
the / dropdown's hotkey lane (SLASH-COMMAND-KEYBIND)."
  ;; Read through MODEL's own resolved keymap, so an override in keybinds.json
  ;; shows the chord the operator actually has and a command whose action was
  ;; unbound shows nothing: a hotkey exists here only when a key really fires
  ;; it. NIL for a lane that is no command at all (@file), which is
  ;; every row without a catalog entry.
  ;; A chord keybinds.json binds to the bare command (#199) is its hotkey too.
  (when-let (entry suggestion.entry)
    (or (when-let (action (slash-command-keybind entry))
          (keybind-chords-label (chat-model-keymap model) action :unbound nil))
        (keybind-line-label (chat-model-keymap model) (format nil "/~a" (slash-command-name entry))))))

(defun dropdown-hotkey-lane (model suggestion key-width)
  "The row's right lane for SUGGESTION, or NIL when its command has no
chord: the label padded to KEY-WIDTH so every chord in the window starts at
the same column."
  ;; The lane is painted flush right, so that shared start falls out of the
  ;; lane's own width — one column for the whole window, never one per row.
  (when-let (label (composer-suggestion-hotkey model suggestion))
    (list (seg (pad-frame-row label (text-display-width label) key-width nil) :muted))))

(defun dropdown-panel-row (segs width bg surface margin &key scrollbar right)
  "One full-WIDTH dropdown row on the composer box's columns: MARGIN canvas
columns on its left (the composer's own, COMPOSER-LEFT-MARGIN) and the rest
of the row on its right — painted with the box's own bg, not the dropdown
surface — around a DOCKED-PANEL-ROW with no side padding and the 2 + 1 + 2
scrollbar lane the dropdown reserves (*SCROLLBAR-RESERVED-COLUMNS*)."
  ;; A description too long for the row ends in `…' at the cut; without this
  ;; it would stop mid-word at the edge.
  (let* ((box (composer-box-width width))
         (inner (docked-panel-row segs box surface
                                  :col 0 :pad-left 0 :pad-right 0
                                  :bar-gap 2 :scrollbar scrollbar
                                  :right right :mark "…"))
         (row (concatenate 'string
                           (blank-frame-row margin bg)
                           inner
                           (blank-frame-row (- width margin box) bg))))
    ;; The panel row's targets stand MARGIN columns in on the frame's row.
    (if-let (links (plain-row-links inner))
      (link-plain-row (nlk:narrow-string row)
                      (loop for (start end target) in links
                            collect (list (+ start margin) (+ end margin) target)))
      row)))

(defun dropdown-status-chrome-row (chrome indent width bg surface margin)
  "Render CHROME (:TEXT :ACTION-KEY :ACTION-LABEL :CANCEL-GEN) as a
non-selectable dropdown status row on SURFACE, parking any action in the right
lane so narrow terminals keep the affordance visible and clickable."
  (let* ((text (getf chrome :text))
         (cancel-gen (getf chrome :cancel-gen))
         (action-key (getf chrome :action-key))
         (action-label (getf chrome :action-label))
         (left (list (seg (make-string indent :initial-element #\Space) :user-block)
                     (seg text :muted)))
         (right (cond
                  (cancel-gen
                   (let ((link (cons :cancel-deep-search cancel-gen)))
                     (list (seg "esc" :syntax-command :link link)
                           (seg " cancel" :muted :link link))))
                  ((and action-key action-label)
                   (let ((link (cons :key action-key)))
                     (list (seg action-key :syntax-command :link link)
                           (seg (format nil " ~a" action-label) :muted :link link)))))))
    (dropdown-panel-row left width bg surface margin :right right)))

(defun composer-dropdown-panel-rows (model width bg)
  "The active dropdown's panel rows: the windowed entries, optional file-lane
status chrome row, and bottom padding row, all on the composer surface. NIL
while no lane matches and no status chrome stands, or the window has no room."
  (multiple-value-bind (panel visible count chrome entries)
      (composer-dropdown-geometry model)
    (when panel
      (bind ((height (chat-model-term-height model))
             ;; The composer's own columns: a completion target starts on
             ;; the column its typed text does, so `/mo' and the `/models'
             ;; it completes to read as one word.
             (margin (composer-left-margin height))
             (indent (composer-text-indent height))
             (selection (if (plusp count)
                            (min (chat-model-slash-selection model) (1- count))
                            0))
             (top (if (plusp visible)
                      (max 0 (min (- count visible) (1+ (- selection visible))))
                      0))
             (window (if (plusp visible) (subseq entries top (+ top visible)) nil))
             (label-width (reduce #'max window
                                  :key #'dropdown-label-width
                                  :initial-value 0))
             ;; The hotkey column: the chords of the commands in this window
             ;; ("/sessions Ctrl+S"), one shared width so every chord starts
             ;; at the same column and the description column reads the same
             ;; on every row. A window with no chords spends no columns —
             ;; the lane disappears rather than reserving blank space.
             (hotkey-width (loop for entry in window
                                 for label = (composer-suggestion-hotkey model entry)
                                 maximize (if label (text-display-width label) 0)))
             ;; The dropdown paints on the composer's content surface —
             ;; :user-block, the tone the box itself flips to once the
             ;; operator types, and a dropdown only exists over typed text
             ;; - or NIL under :none.
             (surface (unless (eq (effective-color-profile) :none)
                        (visual-style-bg (style-for-tone :user-block))))
             (bar-p (and (plusp visible) (> count visible)))
             ;; The dropdown's bar spans its own window, so the track is
             ;; also the visible count.
             ((thumb-top thumb-height) (when bar-p (scrollbar-thumb visible visible count top)))
             (pad-p (< (+ visible (if chrome 1 0)) panel)))
        (append
         (loop for entry in window
               for row from 0
               for selected = (= (+ top row) selection)
               for alias = (composer-suggestion-alias entry)
               for gap = (+ 2 (- label-width (dropdown-label-width entry)))
               ;; A row is the pointer's to choose, as Enter chooses the
               ;; highlighted one (HANDLE-MOUSE-RELEASE).
               for target = (cons :suggestion (+ top row))
               collect (dropdown-panel-row
                        (append
                         ;; The text indent, ending in the selection mark where
                         ;; no surface brightens the selected row.
                         (list (seg (format nil "~v@a" indent (if (and (null surface) selected) "> " ""))
                                    :user-block :link target)
                               (seg (composer-suggestion-text entry) :syntax-command :link target))
                         (when (plusp (length alias))
                           (list (seg (format nil " (~a)" alias) :muted :link target)))
                         ;; Two columns past the window's widest label, the
                         ;; docked rows' separator: at one, the widest row's
                         ;; alias would run into its description, `/tree
                         ;; (/checkpoints) Browse'.
                         (list (seg (format nil "~va" gap "") :user-block :link target)
                               (seg (composer-suggestion-detail entry) (if selected :user-block :muted) :link target)))
                        width bg surface margin
                        ;; The chord this command also answers to, parked
                        ;; at the row's right edge — past the description,
                        ;; the way a menu names a command's key.
                        :right (dropdown-hotkey-lane model entry hotkey-width)
                        :scrollbar (scrollbar-cell thumb-top thumb-height row)))
         (when chrome
           (list (dropdown-status-chrome-row chrome indent width bg surface margin)))
         ;; The panel's own bottom padding row: surface fill, no
         ;; scrollbar cell (the bar draws on the row window only).
         (when pad-p
           (list (dropdown-panel-row '() width bg surface margin))))))))

(defun attach-composer-prompt (model text)
  "Put TEXT, a prompt the command line gave (#141), in the composer exactly:
verbatim when a paste of it would land unchanged, else collapsed to a
`[Paste #N] ' marker whose stash is TEXT itself, so the prompt that goes out
is byte for byte the one given -- its tabs, controls and outer blanks
included, which a paste would picture or trim."
  (if (and (string= text (normalize-pasted-text text))
           (<= (length text) *paste-collapse-max-chars*)
           (<= (1+ (count #\Newline text)) *paste-collapse-max-lines*))
      (editor-insert (chat-model-editor model) text)
      (let ((id (incf (chat-model-paste-counter model))))
        ;; No space after it: the marker's expansion is the whole prompt.
        (editor-insert (chat-model-editor model) (format nil "[Paste #~d]" id))
        (push (cons id text) (chat-model-pastes model)))))

;;; --- paste capture and image attachments -------------------------------------
;;; Paste capture and image attachments: large pastes
;;; collapse to a [Paste #N] marker re-expanded at submit; Ctrl+V probes the
;;; system clipboard for an image and stages it as a pending attachment.

(defun attach-composer-paste (model text &aux (normalized (normalize-pasted-text (or text ""))))
  "Insert pasted TEXT: verbatim when small, collapsed to a `[Paste #N] `
marker with the content stashed for submit-time expansion when large."
  ;; => T when anything landed.
  (when (plusp (length normalized))
    ;; Past either bound the paste collapses.
    (if (or (> (length normalized) *paste-collapse-max-chars*)
            (> (1+ (count #\Newline normalized)) *paste-collapse-max-lines*))
        (let ((id (incf (chat-model-paste-counter model))))
          (editor-insert (chat-model-editor model) (format nil "[Paste #~d] " id))
          (push (cons id normalized) (chat-model-pastes model)))
        (editor-insert (chat-model-editor model) normalized))
    t))

(defun expand-composer-pastes (model prompt)
  "PROMPT with every stored `[Paste #N]` marker replaced by its captured
content; markers without a store pass through."
  ;; A marker matches a store entry only as that entry spells it, so
  ;; `[Paste #03]' is text, not paste 3.
  (ppcre:regex-replace-all "\\[Paste #\\d+\\]" prompt
                           (lambda (marker)
                             (or (cdr (find marker (chat-model-pastes model)
                                            :key (lambda (paste)
                                                   (format nil "[Paste #~d]" (car paste)))
                                            :test #'string=))
                                 marker))
                           :simple-calls t))

(defun clear-composer-attachments (model)
  "Drop stored pastes and staged images after a submit consumed them."
  (setf (chat-model-pastes model) nil
        (chat-model-pending-images model) nil))

(defun command-output (argvs &key stripped)
  "The output of the first of ARGVS that exits 0 with some, or NIL: each an
argv run through RUN-BOUNDED, its output without its final newline when
STRIPPED."
  ;; The clipboard readers' ladder: the first helper this box has answers.
  (dolist (argv argvs)
    (bind (((output _ status)
            (ignore-errors (run-bounded argv :seconds 10 :error-output nil))))
      (let ((output (and (eql status 0) (stringp output)
                         (if stripped (string-right-trim '(#\Newline #\Return) output) output))))
        (when (plusp (length output))
          (return output))))))

(defparameter *mac-clipboard-png*
  "ObjC.import('AppKit');
var p = $.NSPasteboard.generalPasteboard, d = p.dataForType('public.png');
if (d.isNil()) { var t = p.dataForType('public.tiff');
  if (!t.isNil()) d = $.NSBitmapImageRep.imageRepWithData(t).representationUsingTypeProperties($.NSBitmapImageFileTypePNG, $({})); }
d.isNil() ? '' : d.base64EncodedStringWithOptions(0).js"
  "The Mac pasteboard's image as base64 PNG, through osascript's JavaScript:
a screenshot lands there as PNG, an image copied from Preview or a page as
TIFF, which is re-encoded.")

(defparameter *windows-clipboard-image*
  "$ProgressPreference = 'SilentlyContinue'
$ErrorActionPreference = 'Stop'
[void][Reflection.Assembly]::LoadWithPartialName('System.Windows.Forms')
[void][Reflection.Assembly]::LoadWithPartialName('System.Drawing')
$types = @{ '.png' = 'image/png'; '.jpg' = 'image/jpeg'; '.jpeg' = 'image/jpeg'; '.gif' = 'image/gif'; '.webp' = 'image/webp' }
$d = [Windows.Forms.Clipboard]::GetDataObject()
if ($d -eq $null) { exit 1 }
$png = $d.GetData('PNG')
if ($png -is [IO.MemoryStream]) { 'image/png ' + [Convert]::ToBase64String($png.ToArray()); exit 0 }
if ($d.GetDataPresent([Windows.Forms.DataFormats]::FileDrop)) {
  foreach ($f in $d.GetData([Windows.Forms.DataFormats]::FileDrop)) {
    $t = $types[[IO.Path]::GetExtension($f).ToLowerInvariant()]
    if ($t) { $t + ' ' + [Convert]::ToBase64String([IO.File]::ReadAllBytes($f)); exit 0 }
  }
}
$i = [Windows.Forms.Clipboard]::GetImage()
if ($i -ne $null) { $m = [IO.MemoryStream]::new(); $i.Save($m, [Drawing.Imaging.ImageFormat]::Png); 'image/png ' + [Convert]::ToBase64String($m.ToArray()); exit 0 }
exit 1"
  "The Windows clipboard's image as one `MEDIA-TYPE BASE64' line, through
Windows PowerShell: the PNG a browser or the snipping tool puts there, else
the first image file copied in Explorer, else the bitmap a screenshot key
leaves, re-encoded as PNG. Nothing is printed, and the exit is 1, when the
clipboard holds no image. No cmdlet runs, so no module loads: a cold run
is the .NET start alone, about a fifth of a second.")

(defun windows-clipboard-image-argv ()
  "The argv that runs *WINDOWS-CLIPBOARD-IMAGE*: Windows PowerShell, which
every Windows box carries, single-threaded as the clipboard requires, the
script passed as -EncodedCommand (UTF-16LE base64) so no quote of it meets
the command line."
  (list "powershell.exe" "-NoProfile" "-NonInteractive" "-STA" "-EncodedCommand"
        (cl-base64:usb8-array-to-base64-string
         (sb-ext:string-to-octets *windows-clipboard-image* :external-format :utf-16le))))

(defun clipboard-image-line (line)
  "LINE as *WINDOWS-CLIPBOARD-IMAGE* prints it => (values MEDIA-TYPE BASE64),
or NIL when it names no image type or carries no payload."
  (when-let (space (and line (position #\Space line)))
    (let ((media-type (subseq line 0 space))
          (base64 (subseq line (1+ space))))
      (when (and (member media-type '("image/png" "image/jpeg" "image/webp" "image/gif")
                         :test #'string=)
                 (plusp (length base64)))
        (values media-type base64)))))

(defun read-clipboard-image-base64 ()
  "=> (values MEDIA-TYPE BASE64) for the system clipboard's image, or NIL."
  ;; Probes Wayland/X11 clipboard image helpers,
  ;; capturing through `base64` so the payload never transits a character
  ;; decode; a Mac has neither, and answers PNG from its pasteboard; Windows
  ;; answers the type and the payload together, in one PowerShell run.
  #+win32
  (clipboard-image-line (command-output (list (windows-clipboard-image-argv)) :stripped t))
  #-win32
  (dolist (media-type '("image/png" "image/jpeg" "image/webp" "image/gif")) ; supported image media types
    (when-let (output (command-output
                       #+darwin (and (equal media-type "image/png")
                                     (list (list "osascript" "-l" "JavaScript"
                                                 "-e" *mac-clipboard-png*)))
                       #-(or win32 darwin)
                       (list (shell-argv (format nil "wl-paste --type ~a | base64 -w0" media-type))
                             (shell-argv (format nil "xclip -selection clipboard -t ~a -o ~
                                                      | base64 -w0"
                                                 media-type)))
                       :stripped t))
      (return (values media-type output)))))

(defun stage-composer-image (model media-type base64)
  "Stage one image as a pending attachment of MODEL's next submit, behind an
`[Image #N] ' marker typed where the cursor is. => T."
  (editor-insert (chat-model-editor model)
                 (format nil "[Image #~d] "
                         (1+ (length (chat-model-pending-images model)))))
  (alexandria:appendf (chat-model-pending-images model)
                      (list (cons media-type base64)))
  t)

(defun paste-clipboard-image (model)
  "Stage the system clipboard's image in MODEL's composer. => T when there
was one."
  (multiple-value-bind (media-type base64) (read-clipboard-image-base64)
    (when media-type
      (stage-composer-image model media-type base64))))

(defun pasted-image-file (text)
  "TEXT, a paste, when it is nothing but the path of an image file on this
machine => (values MEDIA-TYPE BASE64), else NIL."
  ;; What Windows Terminal pastes for a snip (Win+Shift+S, PrintScreen) or an
  ;; image copied in Explorer -- the clipboard carries the file too, and the
  ;; terminal pastes files as their paths -- and what a file dragged onto a
  ;; terminal types. The path may come quoted; dragged onto a POSIX terminal,
  ;; its spaces may come backslashed. The type is the file's own bytes, and a
  ;; file past the provider's ceiling stays a path.
  (let* ((path (string-trim '(#\Space #\Tab #\Newline #\Return) text))
         (path (if (and (>= (length path) 2)
                        (find (char path 0) "\"'")
                        (char= (char path 0) (char path (1- (length path)))))
                   (subseq path 1 (1- (length path)))
                   path)))
    (when (and (< 0 (length path) 4096)
               (not (find #\Newline path))
               (some (lambda (extension)
                       (let ((end (- (length path) (length extension))))
                         (and (plusp end) (string-equal extension path :start2 end))))
                     '(".png" ".jpg" ".jpeg" ".gif" ".webp")))
      (dolist (candidate (remove-duplicates
                          (list path #-win32 (ppcre:regex-replace-all "\\\\(.)" path "\\1"))
                          :test #'equal))
        (let* ((octets (ignore-errors
                        (nlt:file-octets (uiop:parse-native-namestring candidate) *image-max-bytes*)))
               (media-type (nlt:image-media-type octets)))
          (when media-type
            (return (values media-type (cl-base64:usb8-array-to-base64-string octets)))))))))

