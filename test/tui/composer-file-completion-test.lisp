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
