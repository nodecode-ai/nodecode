;;;; composer-lanes-test.lisp --- lanes a cell provides, in the composer.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; Claims:
;;;;   1. A lane the gateway serves joins the sigil table under its name and
;;;;      its own sigil, which sigils.json moves as it moves the file lane.
;;;;   2. A lane's sigil opens it only at the start of the text or after
;;;;      whitespace, so x#include and costs$5 stay text.
;;;;   3. A sigil already taken -- the file lane's @ first, then the earlier
;;;;      lane -- leaves the later lane closed; moving the file lane frees @.
;;;;   4. The shell's effective table, as the lanes that opened, is what a
;;;;      start_turn carries.
;;;;   5. A lane's rows are the ones its last fetch landed, filtered by the
;;;;      typed token; no row answers, no list; Tab completes the name.
;;;;   6. A fetch's answer lands on the tick, into the model.

(in-package #:nodecode.test)

(defmacro with-lanes ((&rest lanes) &body body)
  "Run BODY with the gateway's lanes bound to LANES, (NAME SIGIL) each, and
no sigils.json."
  `(let ((nle::*gateway-lanes*
           (list ,@(mapcar (lambda (lane)
                             `(list :name ,(first lane) :sigil ,(second lane)
                                    :description ""))
                           lanes)))
         (nle::*composer-sigils-path* nil)
         (nle::*composer-sigils-read* nil))
     ,@body))

(deftest composer-lanes-join-the-sigil-table ()
  (with-lanes (("session" "#"))
    (is (eql #\# (nle::composer-sigil "session")))
    (is (eql #\@ (nle::composer-sigil :file)) "the file lane keeps @")
    (is (equal "ri" (nle::composer-lane-filter "ask #ri" "session")))
    (is (equal "ri" (nle::composer-lane-filter "#ri" "session")))
    (is (null (nle::composer-lane-filter "x#include" "session")) "inside a word it is text")
    (is (null (nle::composer-lane-filter "ask #ri now" "session")))))

(deftest composer-lanes-move-through-sigils-json ()
  (with-lanes (("session" "#"))
    (with-temp-file (nle::*composer-sigils-path* :contents "{\"session\": \"!\"}")
      (is (eql #\! (nle::composer-sigil "session")))
      (is (null (nle::composer-lane-filter "ask #ri" "session")))
      (is (equal "ri" (nle::composer-lane-filter "ask !ri" "session"))))))

(deftest composer-lanes-a-taken-sigil-leaves-the-later-lane-closed ()
  (with-lanes (("session" "@") ("domain" "#") ("room" "#") ("bad" "a"))
    (is (eql #\@ (nle::composer-sigil :file)))
    (is (null (nle::composer-sigil "session")) "the file lane holds @")
    (is (eql #\# (nle::composer-sigil "domain")))
    (is (null (nle::composer-sigil "room")) "the earlier lane holds #")
    (is (null (nle::composer-sigil "bad")) "a letter opens nothing")
    (is (null (nle::composer-lane-filter "ask #x" "room"))))
  (with-lanes (("session" "@"))
    (with-temp-file (nle::*composer-sigils-path* :contents "{\"file\": \"&\"}")
      (is (eql #\& (nle::composer-sigil :file)))
      (is (eql #\@ (nle::composer-sigil "session")) "moving the file lane frees @"))))

(deftest composer-lanes-effective-table-rides-start-turn ()
  (with-lanes (("session" "#") ("room" "#"))
    (is (equal '(("file" . "@") ("session" . "#")) (nle::composer-sigil-table)))
    (let ((sigils (gethash "sigils" (nle::start-turn-request "s" "hi"))))
      (is (hash-table-p sigils))
      (is (equal "@" (gethash "file" sigils)))
      (is (equal "#" (gethash "session" sigils)))
      (is (null (gethash "room" sigils)) "a closed lane is not in force"))))

(deftest composer-lanes-rows-filter-and-complete ()
  (with-lanes (("session" "#"))
    (with-frame-model (model 80 24 :session-id "lane-rows")
      (setf (nle::chat-model-lane-rows model)
            (list (list "session" (cons "right" "teachingco") (cons "left" "pult")
                        (cons "previous" "nodecode-cells"))))
      (type-string model "ask #ri")
      (is (equal '("right") (mapcar #'nle::composer-suggestion-text (nle::token-suggestions-for model))))
      (is (equal "teachingco" (nle::composer-suggestion-detail
                               (first (nle::token-suggestions-for model)))))
      (press model :tab)
      (is-composer model "ask #right " "Tab completes the lane's name after its sigil")
      (type-string model "#zz")
      (is (null (nle::token-suggestions-for model)) "no row answers, no list")
      (press model :backspace) (press model :backspace) (press model :backspace)
      (type-string model "x#ri")
      (is (null (nle::token-suggestions-for model)) "x#ri is text"))))

(deftest composer-lanes-leave-the-file-lane-alone ()
  (with-lanes (("session" "#"))
    (with-temp-workspace (dir "README.md" "src/main.lisp")
      (with-frame-model (model 80 24 :session-id "lane-files")
        (setf model.file-catalog (nle::workspace-file-catalog dir) model.file-catalog-loaded t)
        (setf (nle::chat-model-lane-rows model) (list (list "session" (cons "src" ""))))
        (type-string model "#x @sr")
        ;; the token nearest the caret decides the lane
        (is (equal '("src/main.lisp")
                   (mapcar #'nle::composer-suggestion-text (nle::token-suggestions-for model))))))))

(deftest composer-lanes-fetch-lands-on-the-tick ()
  (with-lanes (("session" "#"))
    (with-frame-model (model 80 24 :session-id "lane-land")
      (nle::hand-over-lane-rows model "session" (list (cons "right" "teachingco")))
      (is (null (nle::chat-model-lane-rows model)) "nothing moves before the tick")
      (is (nle::land-composer-catalog-walks model) "the tick says something landed")
      (is (equal '(("session" ("right" . "teachingco"))) (nle::chat-model-lane-rows model))))))

(deftest composer-completion-worker-coalesces-and-restarts ()
  (with-frame-model (model 80 24 :session-id "completion-worker")
    (let ((queue (nle::make-completion-queue "test-completion"))
          (entered (sb-thread:make-semaphore))
          (release (sb-thread:make-semaphore))
          (workers nil))
      (setf model.program (nlt:make-program model))
      (labels ((answer (model name program)
                 (declare (ignore program))
                 (when (equal name "first")
                   (sb-thread:signal-semaphore entered)
                   (unless (sb-thread:wait-on-semaphore release :timeout 10)
                     (return-from answer nil)))
                 (nle::publish-completion queue model name (list name)))
               (ask (name)
                 (let ((thread (nle::queue-completion queue model name #'answer)))
                   (when thread (push thread workers))
                   thread)))
        (unwind-protect
             (let ((first (ask "first")))
               (is first)
               (when first
                 (let ((inside (sb-thread:wait-on-semaphore entered :timeout 10)))
                   (is inside "the first request is in flight")
                   (when inside
                     (is (null (ask "superseded")))
                     (is (null (ask "newest")))))
                 (sb-thread:signal-semaphore release)
                 (bt2:join-thread first)
                 (is (equal '(("newest" "newest") ("first" "first")) (nle::drain-completions queue model)))
                 (let ((again (ask "after idle")))
                   (is again "the next ask starts a worker after idle")
                   (when again (bt2:join-thread again)))
                 (is (equal '(("after idle" "after idle")) (nle::drain-completions queue model)))))
          (sb-thread:signal-semaphore release)
          (dolist (thread workers)
            (when (bt2:thread-alive-p thread) (bt2:join-thread thread))))))))

(deftest composer-completion-result-policies-keep-empty-answers ()
  (with-frame-model (model 80 24 :session-id "completion-keys")
    (let ((paths (nle::make-completion-queue "test-paths"))
          (lanes (nle::make-completion-queue "test-lanes" :key-test #'string-equal)))
      (dolist (queue (list paths lanes))
        (nle::publish-completion queue model "NAME" '("previous"))
        (nle::publish-completion queue model "name" nil))
      (is (equal '(("name") ("NAME" "previous")) (nle::drain-completions paths model)))
      (is (equal '(("name")) (nle::drain-completions lanes model)))
      (is (null (nle::drain-completions lanes model))))))

(deftest composer-lanes-command-enter-does-not-accept-a-cell-row ()
  (with-lanes (("session" "#"))
    (with-frame-model (model 80 24 :session-id "bang-completion")
      (setf (nle::chat-model-lane-rows model) (list (list "session" (cons "right" "project"))))
      (type-string model "!true #ri")
      (is (equal '("right") (mapcar #'nle::composer-suggestion-text (nle::token-suggestions-for model))) "a cell can still preview command arguments")
      (is (not (nle::accept-token-suggestion-for-submit model)) "a newly installed lane must not take the command's Enter")
      (press model :tab)
      (is-composer model "!true #right " "explicit Tab can accept the row")
      (press model :enter)
      (is (eq :local-command (nle::picker-dialog-kind (nle::chat-model-dialog model))) "the command runs instead of sending a prompt")
      (press model :escape))
    (is (eq :file (nle::composer-active-lane "!cat @src")) "the existing file lane still works in commands")))
