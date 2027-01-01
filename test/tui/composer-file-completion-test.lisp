;;;; composer-file-completion-test.lisp --- relative path directory-aware
;;;; completion, edge cases, and stale-result fencing for the @ file lane.
;;;;
;;;; SPDX-License-Identifier: MIT

(in-package #:nodecode.test)

(defun create-native-file (dir relative &optional (content ""))
  "Create RELATIVE under DIR using native namestrings so literal `*' and `['
characters never trip CL pathname wildcard parsing."
  (let* ((full (nlk:join-native-path (nlk:native-folder-path dir) relative))
         (slash (position #\/ full :from-end t)))
    (when slash
      (ensure-directories-exist
       (sb-ext:parse-native-namestring (concatenate 'string (subseq full 0 slash) "/"))))
    (with-open-file (out (sb-ext:parse-native-namestring full)
                         :direction :output :if-exists :supersede :if-does-not-exist :create)
      (write-string content out))
    full))

(defun type-keys (model text)
  "Deliver every character of TEXT through UPDATE, exercising the real keystroke
and sync-viewport-geometry path."
  (loop for ch across text
        do (nle:update model (nlt:make-key-press-msg :code ch :text (string ch))))
  model)

(defun land-until (model program predicate &key (timeout 10.0))
  "Drain ticks from PROGRAM and land completions on MODEL until PREDICATE holds
or TIMEOUT seconds pass."
  (let ((deadline (+ (get-internal-real-time)
                     (round (* timeout internal-time-units-per-second)))))
    (loop for left = (/ (- deadline (get-internal-real-time))
                        (float internal-time-units-per-second 1d0))
          when (funcall predicate) return t
          while (plusp left)
          do (nlt::mailbox-drain (nlt::program-mailbox program) :timeout (min 0.25 left))
             (nle::land-composer-catalog-walks model)
          finally (return (and (funcall predicate) t)))))

(defun populate-oversized-tree (dir &optional (buckets 11) (per-bucket 200))
  "Fill DIR with BUCKETS * PER-BUCKET (>2048) shallow files plus nested targets
and shallow decoys."
  (dotimes (b buckets)
    (let ((folder (format nil "~a/b~2,'0d/" (nlk:native-folder-path dir) b)))
      (ensure-directories-exist (sb-ext:parse-native-namestring folder))
      (dotimes (i per-bucket)
        (with-open-file (out (sb-ext:parse-native-namestring
                              (format nil "~af~3,'0d.txt" folder i))
                             :direction :output :if-exists :supersede
                             :if-does-not-exist :create)
          (write-char #\x out)))))
  (create-native-file dir "packages/arch-decoy.md")
  (create-native-file dir "packages/core-kernel/docs/guides/architecture-notes.md")
  (create-native-file dir "packages/core-kernel/docs/guides/only-deep-unique.md")
  (create-native-file dir "packages/core-kernel/docs/guides/.hidden-note.md")
  (create-native-file dir "alpha/same-name.md")
  (create-native-file dir "beta/same-name.md"))

;;; --- (A) Ordinary relative paths beyond 2048-entry catalog cap -------------

(deftest file-completion-relative-paths-work-past-2048-cap ()
  (with-temp-workspace (dir)
    (populate-oversized-tree dir)
    (multiple-value-bind (catalog truncated) (nle::workspace-file-catalog dir)
      (is (= nle::*file-catalog-max-entries* (length catalog)) "catalog stops at 2048 cap")
      (is truncated "oversized workspace reports truncation")
      (is (not (member "packages/core-kernel/docs/guides/architecture-notes.md"
                       catalog :test #'string=)) "depth-4 target is outside the shallow catalog"))
    (with-saved-globals ((nle::*composer-catalog-cache-path* nil))
      (uiop:with-current-directory (dir)
        (dolist (case '(("&" "{\"file\": \"&\"}") ("@" nil)))
          (destructuring-bind (sigil sigils-doc) case
            (let ((nle::*composer-sigils-read* nil))
              (with-temp-file (nle::*composer-sigils-path* :contents sigils-doc)
                (with-frame-model (model 100 24 :session-id "rel-cap")
                  (let ((program (nlt:make-program model)))
                    (setf (nlt:program-running program) t model.program program)
                    (unwind-protect
                         (progn
                           (type-keys model (format nil "read ~apackages/core-kernel/docs/guides/arch-" sigil))
                           (is (null (nle::composer-suggestions-for model)) "keystroke never lists synchronously")
                           (is (land-until model program
                                           (lambda ()
                                             (let ((first (first (nle::composer-suggestions-for model))))
                                               (and first
                                                    (equal "packages/core-kernel/docs/guides/architecture-notes.md"
                                                           (nle::composer-suggestion-text first)))))) "folder listing lands off-keystroke with exact nested match")
                           (let ((texts (mapcar #'nle::composer-suggestion-text
                                                (nle::composer-suggestions-for model))))
                             (is (not (find "packages/arch-decoy.md" texts :test #'string=)) "shallow decoy does not match nested prefix"))
                           (press model :tab)
                           (is-composer model
                                        (format nil "read ~apackages/core-kernel/docs/guides/architecture-notes.md " sigil)
                                        "Tab accepts exact relative path retaining prose and sigil"))
                      (setf (nlt:program-running program) nil))))))))))))

(deftest file-completion-steps-through-relative-folders-and-fuzzy-folder-replace ()
  (with-temp-workspace (dir "packages/core-kernel/docs/guides/architecture-notes.md")
    (with-saved-globals ((nle::*composer-catalog-cache-path* nil))
      (let ((nle::*composer-sigils-read* nil))
        (uiop:with-current-directory (dir)
          (with-temp-file (nle::*composer-sigils-path* :contents "{\"file\": \"&\"}")
            (with-frame-model (model 100 24 :session-id "rel-step")
              (let ((program (nlt:make-program model)))
                (setf (nlt:program-running program) t model.program program)
                (flet ((texts () (mapcar #'nle::composer-suggestion-text
                                         (nle::composer-suggestions-for model))))
                  (unwind-protect
                       (progn
                         (type-keys model "read &packages/")
                         (is (land-until model program
                                         (lambda () (member "packages/core-kernel/" (texts) :test #'string=))) "first nested folder lands")
                         ;; Fuzzy folder match uses :REPLACE; Tab must keep the head and trailing /
                         (type-keys model "ck")
                         (is (equal "packages/core-kernel/" (first (texts))) "fuzzy leaf finds nested folder")
                         (press model :tab)
                         (is-composer model "read &packages/core-kernel/" "Tab on fuzzy folder replaces leaf with no trailing space")
                         (is (land-until model program
                                         (lambda () (member "packages/core-kernel/docs/" (texts) :test #'string=))) "next folder lists automatically")
                         (press model :tab)
                         (is-composer model "read &packages/core-kernel/docs/" "stepping into docs keeps the mention open")
                         (is (land-until model program
                                         (lambda () (member "packages/core-kernel/docs/guides/" (texts) :test #'string=))) "guides folder lands")
                         (press model :tab)
                         (is (land-until model program
                                         (lambda () (member "packages/core-kernel/docs/guides/architecture-notes.md"
                                                            (texts) :test #'string=))) "file inside guides lands")
                         (press model :tab)
                         (is-composer model "read &packages/core-kernel/docs/guides/architecture-notes.md " "Tab on final file closes with space"))
                    (setf (nlt:program-running program) nil)))))))))))

;;; --- (B) Preserved behaviors, tilde folder fix, case-fold, tie order -------

(deftest file-completion-preserves-fuzzy-root-paths-and-tilde-folder ()
  (with-temp-workspace (dir "README.md" "src/main.lisp" "docs/guide.md")
    (let ((root (nlk:native-folder-path dir)))
      ;; ~foo/ is a workspace-relative folder named ~foo, NOT home + "oo".
      (is (equal (nlk:join-native-path root "~foo")
                 (nle::path-token-native-folder "~foo/" dir nil)) "tilde without separator stays workspace-relative")
      (is (equal (nlk:join-native-path root "~foo")
                 (nlk:native-folder-path (nle::path-token-folder "~foo/" dir))) "path-token-folder matches for ~foo/")
      (is (equal (nlk:native-folder-path (user-homedir-pathname))
                 (nle::path-token-native-folder "~/" dir nil)) "~/ still resolves to home")
      (is (equal (nlk:join-native-path (nlk:native-folder-path (user-homedir-pathname)) "notes")
                 (nle::path-token-native-folder "~/notes/" dir nil)) "~/notes/ resolves under home")
      (with-frame-model (model 80 24 :session-id "preserve")
        (setf model.file-catalog (nle::workspace-file-catalog dir)
              model.file-catalog-loaded t)
        (uiop:with-current-directory (dir)
          (type-keys model "@srmain")
          (is (equal '("src/main.lisp")
                     (mapcar #'nle::composer-suggestion-text
                             (nle::token-suggestions-for model))) "bare fuzzy path matching stays intact"))))))

(deftest file-completion-case-fold-replaces-and-windows-dedupes ()
  (let* ((entries '(("a-foo.txt" . nil) ("b-foo.txt" . nil) ("README.md" . nil) ("Docs" . t)))
         (rel-fold (nle::relative-path-rows "src/rea" entries :windows nil))
         (rel-exact (nle::relative-path-rows "src/REA" entries :windows nil))
         (path-fold (nle::path-token-rows "~/rea" entries :windows nil :fold-case t))
         (fuzzy-ties (nle::relative-path-rows "src/foo" entries :windows nil)))
    ;; Case-folded match replaces the typed token so Tab yields src/README.md, never src/reaDME.md.
    (is (equal "src/README.md" (nle::composer-suggestion-text (first rel-fold))))
    (is (equal "" (nle::composer-suggestion-remainder (first rel-fold))) "case-folded relative match uses replace, not ghost remainder")
    (is (equal "src/rea" (nle::composer-suggestion-replace (first rel-fold))) "case-folded relative match sets :replace")
    ;; Exact-case match keeps inline ghost remainder.
    (is (equal "DME.md" (nle::composer-suggestion-remainder (first rel-exact))) "exact-case relative match keeps ghost remainder")
    (is (equal "" (nle::composer-suggestion-replace (first rel-exact))))
    ;; Root-anchored path token also replaces on case-fold difference.
    (is (equal "~/README.md" (nle::composer-suggestion-text (first path-fold))))
    (is (equal "" (nle::composer-suggestion-remainder (first path-fold))) "case-folded path token uses replace, not broken remainder")
    (is (equal "~/rea" (nle::composer-suggestion-replace (first path-fold))))
    ;; Equal-score fuzzy matches preserve alphabetical order.
    (is (equal '("src/a-foo.txt" "src/b-foo.txt")
               (mapcar #'nle::composer-suggestion-text fuzzy-ties)) "fuzzy ties preserve alphabetical order")
    ;; Windows separator deduplication collapses backslash and slash spellings.
    (let* ((tier1 (list (nle::composer-suggestion "src\\main.lisp" "" :file :detail "file")))
           (tier2 (list (nle::composer-suggestion "src/main.lisp" "" :file :detail "file")))
           (merged (nle::merge-suggestion-tiers tier1 tier2 :windows t)))
      (is (= 1 (length merged)) "Windows merge deduplicates backslash and slash variants")
      (is (equal "src\\main.lisp" (nle::composer-suggestion-text (first merged)))))))

;;; --- (C) Edge cases: hidden, unreadable, symlinks, literal names, bounds ---

(deftest file-completion-edge-cases-hidden-unreadable-symlinks-and-literals ()
  (with-temp-workspace (dir "packages/core.md" "packages/.secret.md" "packages/sub/ok.txt")
    (let ((root (nlk:native-folder-path dir)))
      (create-native-file dir "packages/lit[1].txt")
      #-win32
      (create-native-file dir "packages/lit*.txt")
      #-win32
      (progn
        (sb-posix:symlink (nlk:join-native-path root "packages/core.md")
                          (nlk:join-native-path root "packages/link-file.md"))
        (sb-posix:symlink ".." (nlk:join-native-path root "packages/sub/loop"))
        (sb-posix:symlink "nowhere" (nlk:join-native-path root "packages/dangling.md")))
      ;; Catalog walk terminates safely on symlink cycles and skips hidden/dangling.
      (multiple-value-bind (catalog truncated) (nle::workspace-file-catalog dir)
        (is (null truncated) "small workspace is not truncated")
        (is (member "packages/core.md" catalog :test #'string=))
        (is (member "packages/lit[1].txt" catalog :test #'string=))
        #-win32
        (is (member "packages/lit*.txt" catalog :test #'string=))
        #-win32
        (is (member "packages/link-file.md" catalog :test #'string=) "file symlink included")
        (is (not (member "packages/.secret.md" catalog :test #'string=)) "hidden file excluded from catalog")
        #-win32
        (is (not (member "packages/dangling.md" catalog :test #'string=)) "dangling symlink excluded"))
      ;; Exact catalog fit is NOT truncated; exceeding max-entries or max-dirs IS truncated.
      (multiple-value-bind (exact trunc-exact)
          (nle::workspace-file-catalog dir :max-entries (length (nle::workspace-file-catalog dir)))
        (is (plusp (length exact)))
        (is (null trunc-exact) "exact fit reports not truncated"))
      (multiple-value-bind (capped trunc-cap)
          (nle::workspace-file-catalog dir :max-entries 1)
        (is (= 1 (length capped)))
        (is trunc-cap "overflowing max-entries reports truncated"))
      (multiple-value-bind (_ trunc-dirs)
          (nle::workspace-file-catalog dir :max-dirs 1)
        (declare (ignore _))
        (is trunc-dirs "exceeding max-dirs budget reports truncated"))
      ;; Hidden entries only show when leaf begins with dot; glob '*' does not expand.
      (multiple-value-bind (entries truncated status)
          (nle::path-listing (nlk:join-native-path root "packages"))
        (declare (ignore truncated))
        (is (eq :ok status))
        (is (not (find "packages/.secret.md"
                       (mapcar #'nle::composer-suggestion-text
                               (nle::relative-path-rows "packages/" entries :windows nil))
                       :test #'string=)) "hidden entry hidden without leading dot")
        (is (find "packages/.secret.md"
                  (mapcar #'nle::composer-suggestion-text
                          (nle::relative-path-rows "packages/." entries :windows nil))
                  :test #'string=) "hidden entry shown once leaf starts with dot")
        (is (not (find "packages/core.md"
                       (mapcar #'nle::composer-suggestion-text
                               (nle::relative-path-rows "packages/*.md" entries :windows nil))
                       :test #'string=)) "glob asterisk does not wildcard-match ordinary files"))
      ;; Unreadable directory degrades cleanly without throwing.
      #-win32
      (unless (zerop (sb-posix:getuid))
        (let ((locked (nlk:join-native-path root "locked")))
          (sb-posix:mkdir locked #o700)
          (nlk:with-cleanup ((ignore-errors (sb-posix:chmod locked #o700)))
            (sb-posix:chmod locked #o000)
            (multiple-value-bind (entries truncated status)
                (nle::path-listing locked)
              (declare (ignore truncated))
              (is (null entries))
              (is (eq :unreadable status) "unreadable folder returns :unreadable"))))))))

;;; --- (D) Stale result fencing across edits, roots, sessions, and clicks ----

(deftest file-completion-stale-fencing-across-edits-roots-sessions-and-clicks ()
  (with-temp-workspace (dir1 "alpha/first.md" "alpha/second.md" "beta/other.md")
    (with-temp-workspace (dir2 "gamma/only-in-two.md")
      (with-saved-globals ((nle::*composer-catalog-cache-path* nil))
        (uiop:with-current-directory (dir1)
          (with-frame-model (model 100 24 :session-id "fence")
            (let ((program (nlt:make-program model)))
              (setf (nlt:program-running program) t model.program program)
              (flet ((texts () (mapcar #'nle::composer-suggestion-text
                                       (nle::composer-suggestions-for model))))
                (unwind-protect
                     (progn
                       ;; Rapid edit from alpha/ to missing folder never shows stale alpha entries.
                       (type-keys model "@alpha/")
                       (is (land-until model program
                                       (lambda () (member "alpha/first.md" (texts) :test #'string=))))
                       (nle::editor-reset (nle::chat-model-editor model))
                       (type-keys model "@missing-dir/fi")
                       (is (not (find "alpha/first.md" (texts) :test #'string=)) "missing folder does not inherit alpha rows")
                       ;; Mouse press-to-release immunity while keeping (:suggestion . 0) target shape.
                       ;; Move selection to row 1 so the composer's ghost shows alpha/second.md
                       ;; and alpha/first.md appears only in dropdown row 0.
                       (nle::editor-reset (nle::chat-model-editor model))
                       (type-keys model "@alpha/")
                       (press model :down)
                       (nle::compose-frame model)
                       (multiple-value-bind (x y) (frame-cell-of model "alpha/first.md")
                         (is (equal '(:suggestion . 0)
                                    (nle::frame-target-at-position model (1+ x) y)) "painted row keeps (:suggestion . 0) target shape")
                         (nle:update model (nlt:make-mouse-click-msg :x (1+ x) :y y :button :left))
                         ;; Simulate a fresh listing arriving between press and release that shifts alpha/first.md to index 1.
                         (let* ((root1 (nlk:native-folder-path dir1))
                                (key (cons root1 "alpha/")))
                           (setf (nle::chat-model-path-listings model)
                                 (list (cons key (nle::make-path-listing-entry
                                                  '(("00-new.md" . nil) ("first.md" . nil) ("second.md" . nil)))))
                                 (nle::chat-model-merged-file-rows-memo model) nil))
                         (nle:update model (nlt:make-mouse-release-msg :x (1+ x) :y y :button :left))
                         (is-composer model "@alpha/first.md " "release selects the armed row even when a newer row slid into index 0"))
                       ;; If the armed row disappears before release, release does not accept a different row.
                       (nle::editor-reset (nle::chat-model-editor model))
                       (type-keys model "@alpha/")
                       (press model :down)
                       (nle::compose-frame model)
                       (multiple-value-bind (x y) (frame-cell-of model "alpha/00-new.md")
                         (is (equal '(:suggestion . 0)
                                    (nle::frame-target-at-position model (1+ x) y)))
                         (nle:update model (nlt:make-mouse-click-msg :x (1+ x) :y y :button :left))
                         (let* ((root1 (nlk:native-folder-path dir1))
                                (key (cons root1 "alpha/")))
                           (setf (nle::chat-model-path-listings model)
                                 (list (cons key (nle::make-path-listing-entry
                                                  '(("first.md" . nil) ("second.md" . nil)))))
                                 (nle::chat-model-merged-file-rows-memo model) nil))
                         (nle:update model (nlt:make-mouse-release-msg :x (1+ x) :y y :button :left))
                         (is-composer model "@alpha/" "disappeared armed row is not replaced by whatever slid into index 0"))
                       ;; Session reset drops cached listings and memos.
                       (nle::reset-composer-file-completions model)
                       (is (null (nle::chat-model-path-listings model)) "session reset clears cached path listings")
                       ;; Workspace root change invalidates old catalog and ignores stale root results.
                       (uiop:with-current-directory (dir2)
                         (nle::editor-reset (nle::chat-model-editor model))
                         (type-keys model "@gamma/")
                         (is (null (nle::chat-model-file-catalog model)) "changing cwd drops old workspace catalog")
                         ;; Injecting a stale catalog walk from dir1 must be ignored.
                         (is (null (nle::install-composer-catalogs
                                    model
                                    (list :files '("alpha/first.md")
                                          :files-loaded t
                                          :workspace (nlk:native-folder-path dir1)))) "stale walk from previous workspace root is ignored")
                         (is (land-until model program
                                         (lambda () (member "gamma/only-in-two.md" (texts) :test #'string=))) "new workspace root lists its own files")))
                  (setf (nlt:program-running program) nil))))))))))

;;; --- (E) Bounded deep search, truncation cache, and worker lifecycle -------

(deftest deep-search-finds-uncatalogued-file-and-enforces-bounds ()
  (with-temp-workspace (dir)
    (populate-oversized-tree dir)
    (let ((res (nle::workspace-deep-search dir "only-deep-unique")))
      (is (member "packages/core-kernel/docs/guides/only-deep-unique.md"
                  (getf res :paths) :test #'string=) "deep search locates uncatalogued depth-4 target")
      (is (null (getf res :cancelled-p))))
    (let ((capped-entries (nle::workspace-deep-search dir "only-deep-unique" :max-entries 20)))
      (is (getf capped-entries :truncated-p))
      (is (eq :entries (getf capped-entries :reason)) "entry cap reports :entries"))
    (let ((capped-dirs (nle::workspace-deep-search dir "only-deep-unique" :max-dirs 2)))
      (is (getf capped-dirs :truncated-p))
      (is (eq :dirs (getf capped-dirs :reason)) "dir cap reports :dirs"))
    (let ((capped-depth (nle::workspace-deep-search dir "only-deep-unique" :max-depth 1)))
      (is (getf capped-depth :truncated-p))
      (is (eq :depth (getf capped-depth :reason)) "depth cap reports :depth"))
    (let ((capped-time (nle::workspace-deep-search dir "only-deep-unique" :max-seconds 0)))
      (is (getf capped-time :truncated-p))
      (is (eq :time (getf capped-time :reason)) "time budget reports :time"))
    (let ((cancelled (nle::workspace-deep-search dir "only-deep-unique" :cancel-p (constantly t))))
      (is (getf cancelled :cancelled-p) "cooperative cancel reports :cancelled-p"))
    (let ((capped-results (nle::workspace-deep-search dir "same-name" :max-results 1)))
      (is (= 1 (length (getf capped-results :paths))))
      (is (getf capped-results :results-capped-p) "result cap tracked separately from traversal truncation"))))

(deftest deep-search-catalog-truncation-cache-round-trip-and-dialog-landing ()
  ;; Keybind registration and override.
  (let ((keymap (nle::resolve-keybinds '())))
    (is (nle::keybind-matches-p keymap :search-files-deeper :tab nlt:+mod-shift+) "default Shift+Tab binds :search-files-deeper"))
  (let ((unbound (nle::resolve-keybinds '((:search-files-deeper . "none")))))
    (is (not (nle::keybind-matches-p unbound :search-files-deeper :tab nlt:+mod-shift+)) "none unbinds :search-files-deeper"))
  ;; Persisted :files-truncated round-trip and legacy cache fallback.
  (with-temp-workspace (dir "a.txt" "b.txt")
    (with-temp-file (nle::*composer-catalog-cache-path* :contents nil)
      (uiop:with-current-directory (dir)
        (let ((result (list :files '("a.txt" "b.txt") :files-loaded t :files-truncated t)))
          (nle::write-composer-catalog-cache dir result)
          (let ((reloaded (nle::read-composer-catalog-cache dir)))
            (is (eq t (getf reloaded :files-truncated)) "disk cache persists :files-truncated"))
          (with-frame-model (model 80 24 :session-id "cache-rt")
            (nle::install-composer-catalogs model (nle::read-composer-catalog-cache dir))
            (is (nle::chat-model-file-catalog-truncated model) "installed model reflects persisted truncation"))
          ;; Legacy cache without :files-truncated key infers truncation from max-entries.
          (let ((legacy (list :files (loop for i below nle::*file-catalog-max-entries*
                                           collect (format nil "f~d.txt" i))
                              :files-loaded t)))
            (with-frame-model (model 80 24 :session-id "cache-legacy")
              (nle::install-composer-catalogs model legacy)
              (is (nle::chat-model-file-catalog-truncated model) "legacy full cache infers truncation")))))))
  ;; Landing while a dialog is open MUST still clear deep-search-in-flight (never strand it).
  (with-temp-workspace (dir "nested/deep-target.md")
    (with-saved-globals ((nle::*composer-catalog-cache-path* nil))
      (uiop:with-current-directory (dir)
        (with-frame-model (model 100 24 :session-id "dialog-land")
          (let ((program (nlt:make-program model)))
            (setf (nlt:program-running program) t model.program program)
            (unwind-protect
                 (progn
                   (type-keys model "@deep-target")
                   (is (nle::start-composer-deep-search model "deep-target"))
                   ;; Open a dialog before the deep search result lands.
                   (setf (nle::chat-model-dialog model)
                         (nle::make-picker-dialog :title "Test" :rows nil))
                   (is (land-until model program
                                   (lambda () (null (nle::chat-model-deep-search-in-flight model)))) "landing under open dialog still retires in-flight flag")
                   (is (null (nle::chat-model-deep-search-result model)) "stale display payload is not installed while dialog hides composer")
                   ;; Worker error must also retire in-flight and publish :error-p.
                   (setf (nle::chat-model-dialog model) nil)
                   (with-stubbed-fdefinition (nle::workspace-deep-search (&rest args)
                                               (declare (ignore args))
                                               (error "simulated search failure"))
                     (is (nle::start-composer-deep-search model "deep-target"))
                     (is (land-until model program
                                     (lambda () (null (nle::chat-model-deep-search-in-flight model)))) "worker error retires in-flight flag")
                     (is (getf (nle::chat-model-deep-search-result model) :error-p) "worker error lands terminal :error-p result")))
              (setf (nlt:program-running program) nil))))))))

;;; --- (F) Incomplete-index chrome, Shift+Tab UX, Esc & cancel click safety --

(defun press-shift-tab (model)
  "Deliver Shift+Tab (CSI Z / Mod-Shift Tab) to MODEL."
  (nle:update model (nlt:make-key-press-msg :code :tab :mod nlt:+mod-shift+)))

(deftest deep-search-ui-chrome-shift-tab-and-honest-incomplete-states ()
  (with-temp-workspace (dir)
    (populate-oversized-tree dir)
    (with-saved-globals ((nle::*composer-catalog-cache-path* nil))
      (uiop:with-current-directory (dir)
        (with-frame-model (model 100 24 :session-id "deep-ui")
          (let ((program (nlt:make-program model)))
            (setf (nlt:program-running program) t model.program program)
            (flet ((frame-text ()
                     (format nil "~{~a~%~}" (mapcar #'nle::plain-frame-row (nle::compose-frame model))))
                   (texts ()
                     (mapcar #'nle::composer-suggestion-text (nle::composer-suggestions-for model))))
              (unwind-protect
                   (progn
                     ;; Walk catalog first so model knows workspace is truncated.
                     (type-keys model "check @only-deep-unique")
                     (is (land-until model program (lambda () (nle::chat-model-file-catalog-loaded model))))
                     (is (nle::chat-model-file-catalog-truncated model))
                     (is (null (texts)) "uncatalogued target is absent before deep search")
                     ;; Chrome shows honest capped status and Shift+Tab affordance even with 0 rows.
                     (let ((rendered (frame-text)))
                       (is (search "index capped (2048 files)" rendered) "truncated index chrome is visible")
                       (is (search "shift+tab" rendered) "Shift+Tab affordance is visible"))
                     ;; Mouse wheel over a 0-row chrome-only dropdown does not error.
                     (let* ((rows (nle::compose-frame model))
                            (y (1+ (or (position-if (lambda (r) (search "index capped" (nle::plain-frame-row r))) rows) 0))))
                       (nle:update model (nlt:make-mouse-wheel-msg :x 5 :y y :direction :down :count 1))
                       (is (= 0 (nle::chat-model-slash-selection model)) "wheel on chrome-only dropdown keeps selection at 0"))
                     ;; Shift+Tab starts bounded deep search and renders generation-scoped cancel link.
                     (press-shift-tab model)
                     (let* ((inflight (nle::chat-model-deep-search-in-flight model))
                            (gen (getf inflight :gen))
                            (rendered (frame-text)))
                       (is inflight "Shift+Tab starts deep search")
                       (is (search "searching workspace deeper" rendered) "in-flight chrome renders")
                       (multiple-value-bind (x y) (frame-cell-of model "cancel")
                         (is (equal (cons :cancel-deep-search gen)
                                    (nle::frame-target-at-position model (1+ x) y)) "cancel link uses generation-specific target, never generic (:key . \"esc\")")))
                     ;; Landing reveals the uncatalogued match and Tab accepts it retaining prose.
                     (is (land-until model program
                                     (lambda () (member "packages/core-kernel/docs/guides/only-deep-unique.md"
                                                        (texts) :test #'string=))) "deep search lands uncatalogued target")
                     (press model :tab)
                     (is-composer model "check @packages/core-kernel/docs/guides/only-deep-unique.md " "Tab accepts deep result retaining prose")
                     ;; Honest incomplete states: exhausted entry bound, error dirs, results cap, folder cap.
                     (nle::editor-reset (nle::chat-model-editor model))
                     (type-keys model "@missing-thing")
                     (let ((root (nlk:native-folder-path dir)))
                       (setf (nle::chat-model-deep-search-result model)
                             (list :gen (nle::chat-model-deep-search-generation model)
                                   :root root :query "missing-thing" :paths nil
                                   :truncated-p t :reason :entries :unreadable-dirs 0 :error-dirs 0))
                       (is (search "search incomplete: 40000 entries reached" (frame-text)) "exhausted entry bound names exact limit")
                       (setf (nle::chat-model-deep-search-result model)
                             (list :gen (nle::chat-model-deep-search-generation model)
                                   :root root :query "missing-thing" :paths nil
                                   :truncated-p nil :reason nil :unreadable-dirs 0 :error-dirs 1))
                       (let ((rendered (frame-text)))
                         (is (search "search incomplete" rendered) "errored dirs never claim complete")
                         (is (null (search "no deeper matches found" rendered)) "errored dirs never say no matches found"))
                       (setf (nle::chat-model-deep-search-result model)
                             (list :gen (nle::chat-model-deep-search-generation model)
                                   :root root :query "missing-thing" :paths '("a.txt")
                                   :truncated-p nil :results-capped-p t :unreadable-dirs 0 :error-dirs 0))
                       (is (search "showing top 64 deeper matches" (frame-text)) "results-capped state renders distinctly")
                       ;; Capped relative folder listing shows honest folder-capped chrome.
                       (nle::editor-reset (nle::chat-model-editor model))
                       (type-keys model "@packages/")
                       (setf (nle::chat-model-path-listings model)
                             (list (cons (cons root "packages/")
                                         (nle::make-path-listing-entry '(("arch-decoy.md" . nil))
                                                                       :truncated-p t :status :ok)))
                             (nle::chat-model-merged-file-rows-memo model) nil)
                       (is (search "folder capped (4096 entries)" (frame-text)) "capped folder listing names exact limit")))
                (setf (nlt:program-running program) nil)))))))))

(deftest deep-search-esc-and-cancel-click-protect-running-turn ()
  (with-temp-workspace (dir "a.txt")
    (with-saved-globals ((nle::*composer-catalog-cache-path* nil))
      (uiop:with-current-directory (dir)
        (let ((model (make-instance 'nle:gateway-chat-model :ws nil :session-id "deep-esc"))
              (interrupted nil))
          (nle::initialize-chat-model-ui model)
          (setf (nle::chat-model-state model) (nle::initial-chat-state)
                (nle::chat-model-term-width model) 100
                (nle::chat-model-term-height model) 24
                (nle::chat-model-turn-in-flight model) t
                (nle::chat-model-file-catalog-loaded model) t
                (nle::chat-model-file-catalog-truncated model) t)
          (type-keys model "@something")
          (let ((root (nlk:native-folder-path dir)))
            ;; Simulate an active deep search while a turn is running.
            (setf (nle::chat-model-deep-search-generation model) 7
                  (nle::chat-model-deep-search-in-flight model)
                  (list :gen 7 :root root :query "something"))
            (with-stubbed-fdefinition (nle::interrupt-turn (m)
                                        (declare (ignore m))
                                        (setf interrupted t))
              ;; Esc cancels deep search WITHOUT interrupting the running turn.
              (press model :escape)
              (is (null (nle::chat-model-deep-search-in-flight model)) "Esc cancels in-flight deep search")
              (is (null interrupted) "Esc during deep search does not interrupt running turn")
              ;; Stale cancel click after search already settled is a no-op and never interrupts turn.
              (setf (nle::chat-model-deep-search-generation model) 9
                    (nle::chat-model-deep-search-in-flight model)
                    (list :gen 9 :root root :query "something"))
              (nle::compose-frame model)
              (multiple-value-bind (x y) (frame-cell-of model "cancel")
                (nle:update model (nlt:make-mouse-click-msg :x (1+ x) :y y :button :left))
                ;; Search settles before mouse release.
                (setf (nle::chat-model-deep-search-in-flight model) nil)
                (nle:update model (nlt:make-mouse-release-msg :x (1+ x) :y y :button :left))
                (is (null interrupted) "stale cancel release never triggers interrupt-turn"))
              ;; Typing invalidates a settled deep result immediately.
              (setf (nle::chat-model-deep-search-result model)
                    (list :gen 9 :root root :query "something" :paths '("a.txt")))
              (type-keys model "x")
              (is (null (nle::chat-model-deep-search-result model)) "typing invalidates settled deep result"))))))))
