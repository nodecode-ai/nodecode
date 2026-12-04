;;;; control-cells-test.lisp --- the cells on and off from the web page,
;;;; and the hub's entries beside them.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; A scratch release -- two shipped folders, one standing on the other --
;;;; and an empty cell folder, both SETF where the gateway's threads read
;;;; them, with ASDF's registry and the report fenced to the test. The hub's
;;;; index is served by the test gateway itself: never the network.

(in-package #:nodecode.test)

(defun write-switch-folder (root name &rest options)
  "A shipped peripheral NAME under ROOT whose start and stop count in
<NAME>::*RUNS*; OPTIONS reach the folder writer."
  (apply #'write-peripheral-folder root name :exports '("*runs*") :forms '("(defvar *runs* 0)")
         :start "(declare (ignore config)) (incf *runs*) (lambda () (decf *runs*))" options))

(defmacro with-switch-fixture ((port base top) &body body)
  "BODY over a gateway on PORT and a scratch release shipping BASE and TOP
(standing on BASE), per-process names, into an empty cell folder."
  ;; The cell folder is a home's cells/, as ~/.nodecode/cells/ is: an install
  ;; keeps the repositories it fetches (hub/git/) and stages its clone
  ;; (.cell-staging/) beside it, in the folder's parent, which is then this
  ;; fixture's own tree and not the temp directory every run and every user
  ;; of the box share. There a copy another run left, or one this user cannot
  ;; write, decided which step an install took.
  `(with-temp-gateway (,port)
     (with-temp-trees ((release "switch-release") (switch-home "switch-home"))
       (let ((folder (merge-pathnames "cells/" switch-home))
             (,base (format nil "nl-sw-base-~36r" (random (expt 36 6))))
             (,top (format nil "nl-sw-top-~36r" (random (expt 36 6)))))
         (ensure-directories-exist (merge-pathnames "src/" release))
         (write-switch-folder (merge-pathnames "cells/" release) ,base)
         (write-switch-folder (merge-pathnames "cells/" release) ,top
                              :depends-on (list ,base) :description "Does the top thing")
         (ensure-directories-exist folder)
         (with-saved-globals ((nlk::*source-root* (merge-pathnames "src/" release))
                              (nlk::*cells-directory* folder)
                              nlk::*cells* asdf:*central-registry* asdf::*immutable-systems*)
           (nlk:with-cleanup ((nle::stop-cells)) ,@body))))))

(defun serve-hub (path &rest entries &aux (index (apply #'hub-index-text entries)))
  "Serve the hub index of ENTRIES (HUB-INDEX-TEXT) at PATH on the test gateway."
  (nle:route path (constantly (list 200 '(:content-type "application/json") (list index)))
             :public t))

(defun switch-row (body name)
  "NAME's row of a cells answer BODY."
  (wire-row name (nlk:json-value body :array "cells") "name"))

(defun switch-body (name on)
  "The POST body turning NAME on, or off when ON is NIL."
  (format nil "{\"name\": ~s, \"on\": ~:[false~;true~]}" name on))

(defun switch-runs (name)
  "How many times the fixture peripheral NAME runs now."
  (symbol-value (uiop:find-symbol* '#:*runs* (string-upcase name))))

(deftest control-cells-on-brings-what-it-stands-on-and-off-takes-it-out
    (with-switch-fixture (port base top))
  (with-gateway-http (port :get "/api/gateway/cells" :status 200)
    (is-present (row (switch-row body top)) "the shipped folder is listed"
      (is-shape row ((:string "description") "Does the top thing" "with what it is for")
        ((:string "source") "shipped") ((:any "on") not "off: its folder is not there"))
      (is (equalp (vector base) (nlk:json-value row :array "brings")) "and what turning it on brings")))
  (with-gateway-http (port :post "/api/gateway/cells" :body (switch-body top t) :status 200)
    (is (search (format nil "~a is on, with ~a" top base) (nlk:json-value body :string "text")))
    (is (nlk:json-value (switch-row body top) :any "loaded") "loaded into the organism now")
    (is (nlk:json-value (switch-row body base) :any "on") "with the folder it stands on"))
  (is (and (nlk:installed-cell-p top) (nlk:installed-cell-p base)) "both are in the one folder")
  (is (= 1 (switch-runs top)) "and it started")
  (with-gateway-http (port :post "/api/gateway/cells" :body (switch-body base nil))
    (is (= 400 status) "a folder another stands on stays on")
    (is (search (format nil "~a needs it" top) (nlk:json-value body :string "error" "message")) "saying which"))
  (is (nlk:installed-cell-p base))
  (with-gateway-http (port :post "/api/gateway/cells" :body (switch-body top nil) :status 200)
    (is (search "stays loaded in this organism until a restart" (nlk:json-value body :string "text")))
    (is-present (row (switch-row body top)) "its row"
      (is-shape row ((:any "on") not "off") ((:any "loaded") is "its code still in this image"))))
  (is (not (nlk:installed-cell-p top)) "its folder is out")
  (is (= 0 (switch-runs top)) "and its peripheral stopped")
  (nle::start-cells)
  (is (= 0 (switch-runs top)) "a start of every peripheral passes it over: presence is consent")
  (is-route (port :post "/api/gateway/cells" :body (switch-body top t)) 200 "on again")
  (is-shape top (nlk:installed-cell-p is) (switch-runs = 1 "started from the code already loaded"))
  (is-route (port :post "/api/gateway/cells" :body (format nil "{\"name\": ~s}" top)) 200
            "a name alone restarts the peripheral")
  (is (= 1 (switch-runs top)) "once"))

(deftest control-cells-a-library-named-alone-restarts-the-peripheral-it-plugs-into
    (with-switch-fixture (port base top))
  ;; A channel is a library the channel kit runs: the kit's start reads the
  ;; channel's section, and the channel has no start of its own. Its name
  ;; alone answered 200 and restarted nothing, so a channel added to its
  ;; section stayed unread until the kit was named instead.
  (let ((kit (format nil "nl-sw-kit-~36r" (random (expt 36 6))))
        (plug (format nil "nl-sw-plug-~36r" (random (expt 36 6))))
        (loose (format nil "nl-sw-loose-~36r" (random (expt 36 6)))))
    (write-peripheral-folder (nlk:shipped-cells-directory) kit :exports '("*starts*") :forms '("(defvar *starts* 0)")
                             :start "(declare (ignore config)) (incf *starts*) nil" :depends-on (list base))
    (dolist (library (list plug loose))
      (write-cell-folder (nlk:shipped-cells-directory) library
                         (list (cons "cell" (format nil "(defpackage #:~a (:use #:cl))" library)))
                         :depends-on (and (string= library plug) (list kit))))
    (dolist (name (list plug loose top))
      (is-route (port :post "/api/gateway/cells" :body (switch-body name t)) 200 "on"))
    (flet ((starts () (symbol-value (uiop:find-symbol* '#:*starts* (string-upcase kit)))))
      (is (and (eq :library (nlk:cell-kind (nlk:find-cell plug))) (= 1 (starts))) "the plug is a library, its kit started once")
      (with-gateway-http (port :post "/api/gateway/cells" :body (format nil "{\"name\": ~s}" plug) :status 200)
        (is (equal (format nil "~a has no start of its own: restarted ~a, which runs it" plug kit) (nlk:json-value body :string "text")) "saying what it restarted for it"))
      (is (= 2 (starts)) "the kit it plugs into was started again")
      (is (and (= 1 (switch-runs base)) (= 1 (switch-runs top))) "the others run on")
      (with-gateway-http (port :post "/api/gateway/cells" :body (format nil "{\"name\": ~s}" loose))
        (is (= 400 status) "a library standing on nothing that starts is refused")
        (is (search (format nil "~a is a library: it has no start of its own and stands on no folder that has one" loose) (nlk:json-value body :string "error" "message")) "saying so"))
      (is (= 2 (starts)) "and nothing restarted")
      (multiple-value-bind (report said) (nle::restart-cells plug)
        (is (eql 0 (search (format nil "~a has no start of its own: restarted ~a" plug kit) report)) "the eval's report opens with it")
        (is (equal said (subseq report 0 (position #\Newline report))) "and answers it as its second value"))
      (multiple-value-bind (report said) (nle::restart-cells top)
        (is (null said) "a peripheral named alone restarts itself, saying nothing more")
        (is (search top report))))))

(deftest control-cells-on-tells-every-shell-to-load-what-it-turned-on
    (with-switch-fixture (port base top))
  ;; A shell in another process loads the folders the organism turned on, as
  ;; its boot would have, so its /cells lists them without a restart; it
  ;; starts none -- the organism runs the peripherals.
  (dolist (name (list base top)) (nlk:install-cell name))
  (feed-wire (detached-shell) (nlk:encode-unsequenced-frame "organism.cells" (nlk:json-object "names" (vector base top))))
  (is (and (nlk:find-cell base) (nlk:find-cell top)) "the shell loaded both")
  (is (= 0 (switch-runs top)) "and started neither")
  (let ((told '()))
    (nle:hook :frame "control-cells-test"
              (lambda (op next)
                (when (equal "organism.cells" (getf op :kind))
                  (push (coerce (gethash "names" (getf op :payload)) 'list) told))
                (funcall next op)))
    (nlk:with-cleanup ((nle:unhook :frame "control-cells-test"))
      (is-route (port :post "/api/gateway/cells" :body (switch-body top t)) 200))
    (is (equal (list (list base top)) told) "on names what it turned on, dependencies first")))

(deftest control-cells-row-says-how-a-cell-stands-whole
    (with-switch-fixture (port base top))
  ;; What /cells lays open beside its list is the listing's: whether the
  ;; cell runs, each failure and skipped file whole, the files slow to load,
  ;; the commands it registered, its folder and where that points; an own
  ;; folder says what its .asd says it is for.
  (is-route (port :post "/api/gateway/cells" :body (switch-body top t)) 200)
  (let ((record (nlk:find-cell top)))
    (setf (nlk::cell-skipped record) '(("probe.lisp" . "it reads a symbol this image no longer has"))
          (nlk::cell-timings record) '(("fast.lisp" . 12) ("slow.lisp" . 310))
          (nlk::cell-failures record) (list (cons "late.lisp" (format nil "line one~%line two")))))
  (write-temp-file (merge-pathnames "nl-sw-mine/nl-sw-mine.asd" nlk::*cells-directory*)
                   "(defsystem \"nl-sw-mine\" :description \"Mine, and it says so\")")
  (nle:register-command top "toppy" (constantly nil))
  (nlk:with-cleanup ((nle:unregister-commands top))
    (with-gateway-http (port :get "/api/gateway/cells" :status 200)
      (let ((row (switch-row body top)))
        (is (nlk:json-value row :boolean "started") "it runs")
        (is (equalp #("toppy") (nlk:json-value row :array "commands")) "the commands it registered")
        (is (equal (format nil "line one~%line two")
                   (nlk:json-value (aref (nlk:json-value row :array "failures") 0) :string "text")) "a failure, whole")
        (is (equal "late.lisp" (nlk:json-value (aref (nlk:json-value row :array "failures") 0) :string "file")))
        (is (equal "it reads a symbol this image no longer has"
                   (nlk:json-value (aref (nlk:json-value row :array "skipped") 0) :string "reason")))
        (is (equalp '(("slow.lisp" 310))
                    (map 'list (lambda (slow) (list (nlk:json-value slow :string "file") (nlk:json-value slow :integer "ms")))
                         (nlk:json-value row :array "slow"))) "only the file past the slow line")
        (is (equal (namestring (merge-pathnames (format nil "~a/" top) nlk::*cells-directory*))
                   (nlk:json-value row :string "folder")))
        (is (nlk:json-value row :text "from") "a shipped folder is a link to where it ships from"))
      (is (equal "Mine, and it says so" (nlk:json-value (switch-row body "nl-sw-mine") :string "description"))))))

(deftest control-cells-off-parks-the-operators-own-folder-and-on-loads-it-again
    (with-switch-fixture (port base top))
  ;; A folder of the operator's own holds the only copy of its work: off
  ;; never takes it out. It parks it -- the folder whole, the boot passing
  ;; over it -- and on loads it again.
  (let* ((root nlk::*cells-directory*)
         (own (merge-pathnames "nl-sw-mine/nl-sw-mine.asd" root))
         (marker (merge-pathnames "nl-sw-mine/.off" root))
         (booted (lambda () (mapcar #'nlk:folder-name (nlk::cell-folders root)))))
    (write-temp-file own "(defsystem \"nl-sw-mine\")")
    (with-gateway-http (port :get "/api/gateway/cells")
      (is-present (row (switch-row body "nl-sw-mine")) "the operator's own folder is listed"
        (is-shape row ((:string "source") "own") ((:any "on") is))
        (is (nlk:json-value row :boolean "parks") "and says off would park it")))
    (with-gateway-http (port :post "/api/gateway/cells" :body (switch-body "nl-sw-mine" nil) :status 200)
      (is (search "its folder stays as it is" (nlk:json-value body :string "text")) "off says what it kept")
      (is-present (row (switch-row body "nl-sw-mine")) "a parked folder is still listed"
        (is (equal "own" (nlk:json-value row :string "source")))
        (is (not (nlk:json-value row :any "on")) "off")))
    (is (probe-file own) "the folder is left whole")
    (is (probe-file marker) "with the off marker in it")
    (is (not (member "nl-sw-mine" (funcall booted) :test #'string=)) "which the next boot passes over")
    (is (member "nl-sw-mine" (mapcar #'nlk:folder-name (nlk:every-cell-folder root)) :test #'string=))
    (with-gateway-http (port :post "/api/gateway/cells" :body (switch-body "nl-sw-mine" t) :status 200)
      (is-present (row (switch-row body "nl-sw-mine")) "on again"
        (is (nlk:json-value row :any "on"))))
    (is (not (probe-file marker)) "on takes the marker out")
    (is (member "nl-sw-mine" (funcall booted) :test #'string=) "so the next boot loads it")
    (is (nlk:find-cell "nl-sw-mine") "and this image has it now")))

#-win32
(deftest control-cells-off-parks-a-link-to-the-operators-own-folder-and-on-loads-it-again
    (with-switch-fixture (port base top))
  ;; A link in the cell folder that leads to no folder a build ships is the
  ;; operator's own -- put there by hand while the organism runs, never
  ;; loaded, or by NEW-CELL :SOURCE -- and the folder it leads to may hold
  ;; the only copy of its work. Off parks it as it parks a folder: the link
  ;; stays, so on finds it again. A link to a shipped folder is still the
  ;; installer's, and off takes it out.
  (let* ((root nlk::*cells-directory*)
         (source (merge-pathnames "own-source/nl-sw-linked/" (uiop:pathname-parent-directory-pathname root)))
         (link (merge-pathnames "nl-sw-linked" root))
         (marker (merge-pathnames ".off" source))
         (booted (lambda () (mapcar #'nlk:folder-name (nlk::cell-folders root)))))
    (write-temp-file (merge-pathnames "nl-sw-linked.asd" source) "(defsystem \"nl-sw-linked\")")
    (nlk::make-symlink source link)
    (is-route (port :post "/api/gateway/cells" :body (switch-body top t)) 200)
    (is (nlk::installer-put-p top) "a link to a shipped folder is the installer's")
    (is (not (nlk::installer-put-p "nl-sw-linked")) "a link to the operator's own folder is not")
    (with-gateway-http (port :get "/api/gateway/cells")
      (is-present (row (switch-row body "nl-sw-linked")) "the linked folder is listed"
        (is (equal "own" (nlk:json-value row :string "source")))
        (is (nlk:json-value row :boolean "parks") "and says off would park it")))
    (with-gateway-http (port :post "/api/gateway/cells" :body (switch-body "nl-sw-linked" nil) :status 200)
      (let ((text (nlk:json-value body :string "text")))
        (is (search "its folder stays as it is" text) "off parks it")
        (is (not (search "stays loaded" text)) "and claims no code of a folder this image never loaded"))
      (is-present (row (switch-row body "nl-sw-linked")) "a parked link is still listed"
        (is (not (nlk:json-value row :any "on")) "off")))
    (is (nlk::symlink-target link) "the link is left")
    (is (probe-file (merge-pathnames "nl-sw-linked.asd" source)) "and the folder it leads to whole")
    (is (probe-file marker) "with the off marker in it")
    (is (not (member "nl-sw-linked" (funcall booted) :test #'string=)) "which the next boot passes over")
    (with-gateway-http (port :post "/api/gateway/cells" :body (switch-body "nl-sw-linked" t) :status 200)
      (is-present (row (switch-row body "nl-sw-linked")) "on again"
        (is (nlk:json-value row :any "on"))))
    (is (not (probe-file marker)) "on takes the marker out")
    (is (member "nl-sw-linked" (funcall booted) :test #'string=) "so the next boot loads it")
    (is (nlk:find-cell "nl-sw-linked") "and this image has it now")
    (is-route (port :post "/api/gateway/cells" :body (switch-body top nil)) 200)
    (is (not (nlk:installed-cell-p top)) "off still takes a shipped folder's link out")))

(deftest control-cells-off-refuses-the-organisms-layer-and-what-an-advice-keeps
    (with-switch-fixture (port base top))
  ;; The layer the organism writes to is never parked: it is what keeps.
  (with-saved-globals ((nlk::*layer-name* "nl-sw-layer"))
    (let ((layer (merge-pathnames "nl-sw-layer/nl-sw-layer.asd" nlk::*cells-directory*)))
      (write-temp-file layer "(defsystem \"nl-sw-layer\")")
      (with-gateway-http (port :get "/api/gateway/cells")
        (is-present (row (switch-row body "nl-sw-layer")) "the layer is listed"
          (is (not (nlk:json-value row :any "parks")) "with no switch")))
      (with-gateway-http (port :post "/api/gateway/cells" :body (switch-body "nl-sw-layer" nil))
        (is (= 400 status))
        (is (search "your own folder" (nlk:json-value body :string "error" "message")) "never the page's to remove"))
      (is (probe-file layer) "and it is left where it is")
      (is (not (probe-file (merge-pathnames "nl-sw-layer/.off" nlk::*cells-directory*))) "unparked")))
  ;; A cell that must stay for a reason of its own says so through advice.
  (nlk:with-cleanup ((nle:unhook 'nle::cell-off-refusal "control-cells-test"))
    (nle:hook 'nle::cell-off-refusal "control-cells-test"
              (lambda (next name) (if (string= name top) "it is the one in use" (funcall next name))))
    (is-route (port :post "/api/gateway/cells" :body (switch-body top t)) 200)
    (with-gateway-http (port :get "/api/gateway/cells")
      (let ((kept (nlk:json-value (switch-row body top) :string "kept")))
        (is (equal "it is the one in use" kept) "the listing says why before anyone asks")))
    (with-gateway-http (port :post "/api/gateway/cells" :body (switch-body top nil) :status 400)
      (is (search "it is the one in use" (nlk:json-value body :string "error" "message"))))
    (is (nlk:installed-cell-p top)))
  (is-route (port :post "/api/gateway/cells" :body (switch-body "nl-sw-nowhere" t)) 400
            "a name neither shipped nor on the hub"))

(deftest control-cells-hub-lists-a-local-index-and-says-when-it-cannot-be-read
    (with-switch-fixture (port base top))
  (let ((commit (make-string 40 :initial-element #\b))
        (git "https://127.0.0.1:9/o/nl-sw-hubbed.git"))
    (serve-hub "/test-hub/index.json"
               (list :name "nl-sw-hubbed" :git git :commit commit :path "cells/nl-sw-hubbed"))
    (nlk:with-cleanup ((nle:route "/test-hub/index.json" nil))
      (with-saved-globals ((nlk:*hub-index-url* (format nil "http://127.0.0.1:~d/test-hub/index.json" port)))
        (with-gateway-http (port :get "/api/gateway/cells/hub" :status 200)
          (is-present (row (switch-row body "nl-sw-hubbed")) "the entry"
            (is-shape row ((:string "source") "hub") ((:string "git") git "its repository")
              ((:string "commit") commit "the commit it is pinned at")
              ((:string "path") "cells/nl-sw-hubbed"))
            (is (not (nlk:json-value row :any "on")))))
        ;; On looks a name the release does not ship up on the hub and clones
        ;; from there; a clone that cannot be made leaves nothing behind.
        (with-gateway-http (port :post "/api/gateway/cells" :body (switch-body "nl-sw-hubbed" t))
          (is (= 400 status))
          (is (search "git clone failed" (nlk:json-value body :string "error" "message"))))
        (is (not (nlk:installed-cell-p "nl-sw-hubbed")))
        (setf nlk:*hub-index-url* (format nil "http://127.0.0.1:~d/test-hub/none.json" port))
        (with-gateway-http (port :get "/api/gateway/cells/hub")
          (is (= 200 status) "an index that cannot be read is still an answer")
          (is (search "answered 404" (nlk:json-value body :string "error")) "saying why"))))))

(deftest control-cells-hub-offers-the-index-as-last-read-when-it-cannot-be-read
    (with-switch-fixture (port base top))
  ;; An index read is kept under the home: a later read that fails -- preview
  ;; down, a tester's address gone out of its allowed range -- offers that
  ;; copy and says why, where the page shows it.
  (let ((up t)
        (index (hub-index-text (list :name "nl-sw-kept" :git "https://127.0.0.1:9/o/nl-sw-kept.git"
                                     :commit (make-string 40 :initial-element #\d)))))
    (nle:route "/test-hub/flaky.json"
               (nlk:lambda-ignoring (env)
                 (if up
                     (list 200 '(:content-type "application/json") (list index))
                     (list 403 '(:content-type "text/plain") (list "not from there"))))
               :public t)
    (nlk:with-cleanup ((nle:route "/test-hub/flaky.json" nil))
      (with-saved-globals ((nlk:*hub-index-url* (format nil "http://127.0.0.1:~d/test-hub/flaky.json" port)))
        (is (equal '("nl-sw-kept") (mapcar #'nlk:offer-name (nlk:hub-cells :shipped '()))))
        (setf up nil)
        (multiple-value-bind (offers stale) (nlk:hub-cells :shipped '())
          (is (equal '("nl-sw-kept") (mapcar #'nlk:offer-name offers)) "the copy last read")
          (is (search "answered 403" stale) "and why"))
        (with-gateway-http (port :get "/api/gateway/cells/hub")
          (is (switch-row body "nl-sw-kept"))
          (is (search "answered 403" (nlk:json-value body :string "stale"))))))))

(defun add-answer (port ask &rest words &aux (*standard-output* (make-string-output-stream)))
  "NODECODE ADD's answer to WORDS against the organism on PORT (none for NIL),
ASK its terminal: (TEXT CODE STREAM PREVIEW), PREVIEW what it printed first."
  (append (multiple-value-list (nle::add-text words :ask ask :port port :token "test-token"))
          (list (get-output-stream-string *standard-output*))))

(deftest control-cells-add-turns-a-shipped-folder-on-here-or-at-the-next-launch
    (with-switch-fixture (port base top))
  ;; A shipped folder asks nothing. With no organism its folder goes in the
  ;; one folder for the next launch; with one, the route turns it on there.
  (flet ((never (question) (error "asked ~a" question)))
    (is-values (text code) (values-list (add-answer nil #'never (format nil "nc://~a" base)))
      (code = 0) ((search "is installed; nodecode is not running, so it loads at the next launch" text) is))
    (is-shape base (nlk:installed-cell-p is) (nlk:find-cell null "nothing loaded in this image"))
    (is-values (text code) (values-list (add-answer port #'never top))
      (code = 0) ((search (format nil "~a is on" top) text) is "the organism's own sentence"))
    (is (= 1 (switch-runs top)) "started in the organism")
    (is (search "already installed" (first (add-answer port #'never top))))
    (is (= 1 (switch-runs top)) "and not started twice")
    (is-values (text code stream) (values-list (add-answer port #'never (subseq top 1)))
      (code = 1) (stream eq :error)
      ((search (format nil "Did you mean ~s?" top) text) is "a typo names the nearest"))
    (is (= 2 (second (add-answer port #'never "a" "b"))) "one cell at a time")))

(deftest control-cells-add-shows-hub-code-and-installs-it-on-a-yes-at-that-commit
    (with-switch-fixture (port base top))
  (let ((commit (make-string 40 :initial-element #\b))
        (git "https://127.0.0.1:9/o/nl-sw-hubbed.git"))
    (serve-hub "/test-hub/index.json"
               (list :name "nodecode-nl-sw-hubbed" :git git :commit commit :depends-on (list base)))
    (nlk:with-cleanup ((nle:route "/test-hub/index.json" nil))
      (with-saved-globals ((nlk:*hub-index-url* (format nil "http://127.0.0.1:~d/test-hub/index.json" port)))
        (destructuring-bind (text code stream preview) (add-answer port (constantly nil) "nc://nl-sw-hubbed")
          (is (= 1 code)) (is (eq :error stream))
          (is (search "no terminal to ask: nothing was installed; add --yes" text))
          (dolist (shown (list git commit (format nil "brings  ~a" base) "full access to your files and keys"))
            (is (search shown preview) shown)))
        (is (equal "nothing was installed" (first (add-answer port (constantly "n") "nodecode-nl-sw-hubbed"))))
        (is (search "Did you mean \"nl-sw-hubbed\"?" (first (add-answer port (constantly nil) "nl-sw-hubed"))))
        (is (not (or (nlk:installed-cell-p "nodecode-nl-sw-hubbed") (nlk:installed-cell-p base))))
        ;; A yes reaches the organism with the commit it showed, which clones:
        ;; this one cannot be made. A commit the hub no longer pins is refused.
        (is (search "git clone failed"
                    (refusal-text nle::gateway-http-error
                      (add-answer port (lambda (question) (error "asked ~a" question)) "nl-sw-hubbed" "--yes"))))
        (with-gateway-http (port :post "/api/gateway/cells"
                            :body (format nil "{\"name\": \"nodecode-nl-sw-hubbed\", \"on\": true, \"commit\": ~s}"
                                          (make-string 40 :initial-element #\c)) :status 400)
          (is (search "the hub moved nl-sw-hubbed" (nlk:json-value body :string "error" "message"))))
        (is (not (nlk:installed-cell-p "nodecode-nl-sw-hubbed")))))))

(deftest control-cells-add-moves-a-hub-cell-on-to-the-pin-its-index-moved-to
    (with-switch-fixture (port base top))
  ;; A cell installed from the hub stays at the commit it was cloned at; when
  ;; Nodecode's index moves its pin, `nodecode add' of it showed nothing and
  ;; answered `already installed', so a published fix never came in short of
  ;; deleting the folder. Now it shows the move, and on a yes replaces the
  ;; folder at the new pin: here with no organism, then through one -- a
  ;; folder it had not loaded loads at once, one it had runs on until the
  ;; next restart -- and a move that fails leaves the folder where it was.
  (with-temp-trees ((remote "add-move-remote"))
    (let* ((name (format nil "nl-sw-moving-~36r" (random (expt 36 6))))
           (folder (merge-pathnames (format nil "~a/" name) nlk::*cells-directory*))
           (pins '()))
      (multiple-value-bind (git first-pin) (hub-fixture-repository remote name)
        (push first-pin pins)
        (labels ((commit (file)
                   (flet ((git (&rest args)
                            (string-trim '(#\Newline)
                                         (nlk::run-checked (append (list "git" "-C" git "-c" "user.name=nl" "-c" "user.email=nl@nl"
                                                                         "-c" "commit.gpgsign=false")
                                                                   *fixture-git-config* args)
                                                           (lambda (err) (error "git ~a: ~a" (first args) err))))))
                     (alexandria:write-string-into-file
                      file (merge-pathnames file (uiop:ensure-directory-pathname git)))
                     (git "add" "-A")
                     (git "commit" "--quiet" "-m" file)
                     (push (git "rev-parse" "HEAD") pins)
                     (first pins)))
                 (pin () (second (uiop:read-file-lines (merge-pathnames ".hub" folder))))
                 (short (commit) (subseq commit 0 9))
                 (never (question) (error "asked ~a" question)))
          (with-stubbed-fdefinition (nlk:hub-cells (&rest arguments)
                                      (declare (ignore arguments))
                                      (list (hub-offer name git (first pins))))
            (is (zerop (second (add-answer nil #'never name "--yes"))))
            (is (equal first-pin (pin)))
            (is (search "already installed" (first (add-answer nil #'never name))) "an unmoved pin moves nothing")
            (let ((fix (commit "fix-one.txt")))
              ;; shown, and asked; a no and no terminal both move nothing
              (destructuring-bind (text code stream preview) (add-answer nil (constantly "n") name)
                (is (= 1 code)) (is (eq :error stream))
                (is (equal (format nil "nothing was moved: ~a stays at ~a" name (short first-pin)) text))
                (is (search (format nil "commit  ~a" fix) preview))
                (is (search (format nil "now at  ~a: this replaces that folder" first-pin) preview)))
              (is (search "nothing was moved; add --yes to move it" (first (add-answer nil (constantly nil) name))))
              (is (equal first-pin (pin)))
              ;; no organism: the folder moves for the next launch
              (destructuring-bind (text code &rest more)
                  (add-answer nil (lambda (question)
                                    (is (equal (format nil "Move ~a to ~a? [y/N]" name (short fix)) question))
                                    "y")
                              (format nil "nc://~a" name))
                (declare (ignore more))
                (is (= 0 code))
                (is (equal (format nil "~a moved from ~a to ~a; nodecode is not running, so it loads at the next launch"
                                   name (short first-pin) (short fix))
                           text)))
              (is (equal fix (pin)))
              (is (probe-file (merge-pathnames "fix-one.txt" folder)) "the new commit's files")
              (is (null (nlk:find-cell name)) "nothing loaded in this image")
              ;; through the organism: a folder it has not loaded comes on at the new pin
              (let ((next (commit "fix-two.txt")))
                (destructuring-bind (text code &rest more) (add-answer port #'never name "--yes")
                  (declare (ignore more))
                  (is (= 0 code))
                  (is (equal (format nil "~a moved from ~a to ~a; ~a is on" name (short fix) (short next) name) text)))
                (is (equal next (pin)))
                (is (eq :loaded (nlk::cell-state (nlk:find-cell name))) "loaded in the organism")
                ;; one it has loaded converges live when its changes are hot
                (let ((hot (progn
                             (alexandria:write-string-into-file
                              (format nil "(defpackage #:~a (:use #:cl) (:export #:start-cell #:live-val))~%(in-package #:~a)~%(defstruct cell-rec a)~%(defun live-val () :hot-live)~%(defun start-cell (config) (declare (ignore config)) nil)~%"
                                      name name)
                              (merge-pathnames "cell.lisp" (uiop:ensure-directory-pathname git))
                              :if-exists :supersede)
                             (commit "fix-three.txt"))))
                  (let ((answer (first (add-answer port #'never name "--yes"))))
                    (is (search (format nil "~a moved from ~a to ~a; ~a is on"
                                        name (short next) (short hot) name)
                                answer))
                    (is (not (search "until the next restart" answer)) "hot cell update goes live without waiting for restart"))
                  (is (equal hot (pin)))
                  (is (probe-file (merge-pathnames "fix-three.txt" folder)))
                  (is (eq :hot-live (funcall (find-symbol "LIVE-VAL" (string-upcase name)))) "converged function runs live")
                  ;; a boot-state change (changed defstruct) waits for the next restart
                  (let ((held (progn
                                (alexandria:write-string-into-file
                                 (format nil "(defpackage #:~a (:use #:cl) (:export #:start-cell #:live-val))~%(in-package #:~a)~%(defstruct cell-rec a b)~%(defun live-val () :held-only)~%(defun start-cell (config) (declare (ignore config)) nil)~%"
                                         name name)
                                 (merge-pathnames "cell.lisp" (uiop:ensure-directory-pathname git))
                                 :if-exists :supersede)
                                (commit "fix-four.txt"))))
                    (is (search (format nil "~a moved from ~a to ~a; ~a is on; it runs ~a until the next restart"
                                        name (short hot) (short held) name (short hot))
                                (first (add-answer port #'never name "--yes"))))
                    (is (equal held (pin)))
                    (is (eq :hot-live (funcall (find-symbol "LIVE-VAL" (string-upcase name)))) "boot-state change keeps old code")
                    ;; a pin the repository lacks: refused, and the folder stays as it was
                    (push (make-string 40 :initial-element #\0) pins)
                    (is (search (format nil "~a stays at ~a: " name (short held))
                                (refusal-text nle::gateway-http-error (add-answer port #'never name "--yes"))))
                    (is (equal held (pin)))
                    (is (probe-file (merge-pathnames "fix-four.txt" folder)))
                    (let ((home (uiop:pathname-parent-directory-pathname nlk::*cells-directory*)))
                      (is (null (probe-file (merge-pathnames ".cell-staging/" home))) "nothing is left aside"))))))))))))

(deftest control-cells-add-says-a-wait-that-lasts-and-not-one-that-ends-sooner ()
  ;; `nodecode add' says on stderr what it waits on once that has lasted
  ;; AFTER seconds, with its bound; a wait that ends sooner says nothing, so
  ;; a quick install prints what it printed before.
  (let ((said (make-string-output-stream)))
    (is (equal '(:done) (multiple-value-list
                         (nle::call-saying-waits (lambda () (nlk:with-named-wait (7 "reading a quick index") :done))
                                                 :stream said :after 5))))
    (is (equal "" (get-output-stream-string said)) "a quick wait says nothing")
    (is (equal '(:a :b) (multiple-value-list
                         (nle::call-saying-waits (lambda ()
                                                   (nlk:with-named-wait (7 "fetching x from https://y") (sleep 0.6))
                                                   (values :a :b))
                                                 :stream said :after 0.1 :every 60))))
    (let ((lines (remove "" (uiop:split-string (get-output-stream-string said) :separator '(#\Newline))
                         :test #'string=)))
      (is (= 1 (length lines)) "said once by 0.6 s, the next line due a minute on")
      (is (uiop:string-prefix-p "nodecode: still fetching x from https://y (" (first lines)))
      (is (search " s of at most 7 s)" (first lines))))))

(deftest control-cells-an-index-that-cannot-be-reached-is-named ()
  ;; An index nobody answers at fails naming itself, as its status and its
  ;; size do, and its read is a wait a listener hears with its URL.
  (let ((url "http://127.0.0.1:9/test-hub/unreachable.json")
        (heard '()))
    (with-saved-globals ((nlk:*hub-index-url* url) (nlk:*community-index-url* nil))
      (let ((nlk:*wait-hook* (lambda (text bound) (push (list text bound) heard))))
        (is (search (format nil "the hub index at ~a could not be read: " url)
                    (refusal-text error (nlk:hub-cells :shipped '()))))))
    (is (equal (list (list (format nil "reading the hub index at ~a" url) 10) '(nil nil)) (reverse heard)))))

#-win32
(deftest control-cells-a-hub-git-run-is-named-by-its-verb-and-its-bound ()
  ;; A hub git run that fails names its verb, not the -C ahead of it, and
  ;; one killed at *HUB-GIT-SECONDS* says it did not finish, where its error
  ;; output said nothing.
  (is (search "git fetch failed: "
              (refusal-text error (nlk::hub-git (list "-C" "/nonexistent-nodecode-test" "fetch" "--quiet")))))
  (with-temp-trees ((bin "slow-git"))
    (let ((git (uiop:native-namestring (ensure-directories-exist (merge-pathnames "git" bin)))))
      (with-open-file (out git :direction :output)
        (format out "#!/bin/sh~%sleep 30~%"))
      (nlk::run-checked (list "chmod" "+x" git) #'error)
      (with-saved-globals ((nlk::*git-program* git) (nlk::*hub-git-seconds* 1))
        (is (equal "git fetch did not finish within 1 s"
                   (refusal-text error (nlk::hub-git (list "-C" "/tmp" "fetch" "--quiet")))))))))

(deftest control-cells-a-pick-at-the-pin-just-read-reads-no-index-again
    (with-switch-fixture (port base top))
  ;; The picker read the index a moment ago: turning on its entry at the pin
  ;; it read takes that read's copy. Another pin reads the hub again, and is
  ;; refused when the hub pins its own.
  (let ((reads 0)
        (commit (make-string 40 :initial-element #\b))
        (index (hub-index-text (list :name "nl-sw-picked" :git "https://127.0.0.1:9/o/nl-sw-picked.git"
                                     :commit (make-string 40 :initial-element #\b)
                                     :path "cells/nl-sw-picked"))))
    (nle:route "/test-hub/counted.json"
               (nlk:lambda-ignoring (env)
                 (incf reads)
                 (list 200 '(:content-type "application/json") (list index)))
               :public t)
    (nlk:with-cleanup ((nle:route "/test-hub/counted.json" nil))
      (with-saved-globals ((nlk:*hub-index-url* (format nil "http://127.0.0.1:~d/test-hub/counted.json" port))
                           (nlk:*community-index-url* nil))
        (nlk:hub-cells :shipped '())
        (is (= 1 reads) "the picker's read")
        (with-gateway-http (port :post "/api/gateway/cells" :status 400
                            :body (format nil "{\"name\": \"nl-sw-picked\", \"on\": true, \"commit\": ~s}" commit))
          (is (search "git clone failed" (nlk:json-value body :string "error" "message")) "it clones, which fails here"))
        (is (= 1 reads) "with no second read of the index")
        (with-gateway-http (port :post "/api/gateway/cells" :status 400
                            :body (format nil "{\"name\": \"nl-sw-picked\", \"on\": true, \"commit\": ~s}"
                                          (make-string 40 :initial-element #\c)))
          (is (search "the hub moved nl-sw-picked" (nlk:json-value body :string "error" "message"))))
        (is (= 2 reads) "another pin reads the hub again")))))

(deftest control-cells-reading-the-offers-fetches-no-folder
    (with-switch-fixture (port base top))
  ;; The offers are read at every launch, for /models: that read downloads
  ;; no cell, and the first pick of one fetches it. A fetch would make the
  ;; home's copy before its git failed against the dead port.
  (with-temp-trees ((home "offers-home"))
    (nle:route "/test-hub/offered.json"
               (constantly
                (list 200 '(:content-type "application/json")
                      (list (format nil "{\"format\": 1, \"cells\": [{\"name\": \"nl-sw-offered\", \"git\": \"https://127.0.0.1:9/o/cells.git\", \"commit\": ~s, \"path\": \"cells/nl-sw-offered\", \"description\": \"d\", \"serves\": [{\"provider\": \"nl-sw-offered\", \"sign_in\": \"key\"}]}]}"
                                    (make-string 40 :initial-element #\d)))))
               :public t)
    (nlk:with-cleanup ((nle:route "/test-hub/offered.json" nil))
      (with-saved-globals ((nlk:*hub-index-url* (format nil "http://127.0.0.1:~d/test-hub/offered.json" port))
                           (nlk:*community-index-url* nil)
                           (nlk::*cells-directory* (merge-pathnames "cells/" home))
                           nle::*provider-offers*)
        (ensure-directories-exist (merge-pathnames "cells/" home))
        (is (find "nl-sw-offered" (cdr (nle::read-provider-offers)) :key #'nlk:offer-name :test #'string=) "the hub's entry is offered")
        (dolist (thread (bt2:all-threads))
          (when (search "hub-warm-up" (bt2:thread-name thread))
            (bt2:join-thread thread)))
        (is (null (probe-file (merge-pathnames "hub/" home))) "and nothing was fetched")))))

(deftest control-cells-a-hub-folder-unpacks-from-its-index-archive
    (with-switch-fixture (port base top))
  ;; A PATH entry whose index names an archive of its folder installs out of
  ;; it, off the /dl beside the index, with no git at all: here its git is a
  ;; dead port. Bytes that are not the index's sha256 are never unpacked, and
  ;; the install falls back to git, which then fails.
  (with-temp-trees ((remote "archive-remote") (home "archive-home"))
    (multiple-value-bind (repository commit)
        (hub-fixture-repository remote "nl-sw-archived"
                                (lambda (folder) (write-peripheral-folder (merge-pathnames "cells/" folder) "nl-sw-packed")))
      (let* ((root (merge-pathnames "cells/" home))
             (file (merge-pathnames "packed.tar.gz" remote))
             (dead "https://127.0.0.1:9/o/cells.git")
             (url (format nil "http://127.0.0.1:~d/test-hub/nl-sw-packed.tar.gz" port)))
        (nlk::run-checked (list "git" "-C" repository "archive" "--format=tar.gz" "-o" (uiop:native-namestring file)
                                commit "--" "cells/nl-sw-packed")
                          (lambda (err) (error "git archive: ~a" err)))
        (let* ((bytes (with-open-file (in file :element-type '(unsigned-byte 8))
                        (let ((octets (make-array (file-length in) :element-type '(unsigned-byte 8))))
                          (read-sequence octets in)
                          octets)))
               (sha (subseq (nlk::sha256-text bytes) 7)))
          (nle:route "/test-hub/nl-sw-packed.tar.gz"
                     (constantly (list 200 '(:content-type "application/gzip") bytes))
                     :public t)
          (nlk:with-cleanup ((nle:route "/test-hub/nl-sw-packed.tar.gz" nil))
            (flet ((entry (sha256)
                     (hub-offer "nl-sw-packed" dead commit :path "cells/nl-sw-packed" :archive url :sha256 sha256)))
              (is (hub-install (entry sha) root) "the archive installs with no git")
              (let ((folder (merge-pathnames "nl-sw-packed/" root)))
                (is (probe-file (merge-pathnames "nl-sw-packed.asd" folder)))
                (is (null (probe-file (merge-pathnames ".archive.tar.gz" folder))) "the archive itself goes")
                (is (equal (list dead commit "cells/nl-sw-packed") (uiop:read-file-lines (merge-pathnames ".hub" folder)))))
              (is (null (probe-file (merge-pathnames "hub/" home))) "and no repository was fetched")
              (is (nlk:uninstall-cell "nl-sw-packed" :root root))
              (is (search "git clone failed" (hub-refusal (entry (reverse sha)) root)) "other bytes are refused")
              (is (not (nlk:installed-cell-p "nl-sw-packed" root)))
              (is (null (probe-file (merge-pathnames ".cell-staging/" home))) "and leave nothing staged"))))))))

(deftest control-cells-hub-reads-both-indexes-and-each-answers-for-itself
    (with-switch-fixture (port base top))
  ;; Nodecode's own index and the community's are read side by side: a name
  ;; Nodecode's lists is never the community's, an index that cannot be read
  ;; leaves the other's entries on offer, and only both failing is a refusal.
  (let ((commit (make-string 40 :initial-element #\c))
        (git "https://127.0.0.1:9/o/nl-sw-listed.git"))
    (flet ((at (path) (format nil "http://127.0.0.1:~d~a" port path)))
      (serve-hub "/test-hub/own.json" (list :name "nl-sw-both" :git git :commit commit))
      (serve-hub "/test-hub/community.json"
                 (list :name "nl-sw-both" :git "https://127.0.0.1:9/o/impostor.git" :commit commit)
                 (list :name "nl-sw-theirs" :git git :commit commit))
      (nlk:with-cleanup ((nle:route "/test-hub/own.json" nil) (nle:route "/test-hub/community.json" nil))
        (let ((offers (nlk:hub-cells :url (at "/test-hub/own.json") :community (at "/test-hub/community.json") :shipped '())))
          (is (equal '("nl-sw-both" "nl-sw-theirs") (mapcar #'nlk:offer-name offers)))
          (is (equal '("hub" "community") (mapcar #'nlk:offer-index offers)))
          (is (equal git (nlk:offer-git (first offers))) "Nodecode's entry, not the community's of the same name"))
        ;; Nodecode's index unread, the community's still offered.
        (is (equal '("nl-sw-both" "nl-sw-theirs")
                   (mapcar #'nlk:offer-name (nlk:hub-cells :url (at "/test-hub/none.json") :community (at "/test-hub/community.json") :shipped '()))))
        (is (equal '("nl-sw-both")
                   (mapcar #'nlk:offer-name (nlk:hub-cells :url (at "/test-hub/own.json") :community (at "/test-hub/none.json") :shipped '()))))
        ;; Every index asked for unread: a refusal naming why.
        (is (search "answered 404"
                    (refusal-text error (nlk:hub-cells :url (at "/test-hub/none.json") :community (at "/test-hub/gone.json") :shipped '()))))
        (is (null (nlk:hub-cells :url nil :community nil :shipped '())))
        ;; `nodecode add' says where a community entry came from, and nothing new of Nodecode's own.
        (with-saved-globals ((nlk:*hub-index-url* (at "/test-hub/own.json"))
                             (nlk:*community-index-url* (at "/test-hub/community.json")))
          (let ((theirs (fourth (add-answer port (constantly "n") "nc://nl-sw-theirs")))
                (own (fourth (add-answer port (constantly "n") "nc://nl-sw-both"))))
            (is (search "index   community" theirs))
            (is (search git theirs))
            (is (not (search "index" own)) "Nodecode's own prints as it did")))))))

(deftest control-cells-add-says-an-unread-hub-and-not-a-missing-cell
    (with-switch-fixture (port base top))
  ;; Nodecode's own index unread -- one that outran its 10 s, here one
  ;; answering 404 -- with the community's read: a name only Nodecode's lists
  ;; is not known to be absent. `nodecode add nc://claude-code' said `no cell
  ;; "claude-code" is shipped or on the hub' when the read timed out, and a
  ;; retry installed it (2026-11-11).
  (let ((commit (make-string 40 :initial-element #\c))
        (git "https://127.0.0.1:9/o/nl-sw-listed.git"))
    (flet ((at (path) (format nil "http://127.0.0.1:~d~a" port path)))
      (serve-hub "/test-hub/community.json" (list :name "nl-sw-theirs" :git git :commit commit))
      (nlk:with-cleanup ((nle:route "/test-hub/community.json" nil))
        (multiple-value-bind (offers stale unread)
            (nlk:hub-cells :url (at "/test-hub/unread.json") :community (at "/test-hub/community.json") :shipped '())
          (is (equal '("nl-sw-theirs") (mapcar #'nlk:offer-name offers)) "the community's entries stay on offer")
          (is (null stale))
          (is (search "answered 404" unread) "why Nodecode's index went unread is said beside them"))
        (with-saved-globals ((nlk:*hub-index-url* (at "/test-hub/unread.json"))
                             (nlk:*community-index-url* (at "/test-hub/community.json")))
          (flet ((never (question) (error "asked ~a" question)))
            (is-values (text code) (values-list (add-answer nil #'never "nc://nl-sw-gone"))
              (code = 1)
              ((search "the hub could not be read" text) is)
              ((search "answered 404" text) is)
              ((search "is shipped or on the hub" text) null)))
          ;; The organism's turn-on reads the hub the same way.
          (let ((refusal (refusal-text error (nle::switch-cell-on "nl-sw-gone"))))
            (is (search "the hub could not be read" refusal))
            (is (search "answered 404" refusal))))))))

#-win32
(deftest control-cells-add-gives-the-turn-on-its-wait-and-hears-how-it-ended
    (with-switch-fixture (port base top))
  ;; `nodecode add --wait 4' tells the organism it waits 4 s, and the
  ;; organism gives the reads and the installs 2 of them
  ;; (CELL-SWITCH-DEADLINE). With git hanging on every fetch and clone it
  ;; answers by then that the cell did not come on and nothing was installed,
  ;; naming the step the time ran out in: the entry is a folder of its
  ;; repository, so its first git run is the fetch into the copy the home
  ;; keeps (HUB-REPOSITORY), and the clone it would fall back on never starts.
  ;; Add hears how the turn-on ended within its wait, where main gave up at
  ;; 600 s on an install that ran on. proofs/AddDeadlines.lean, `answer_lands'.
  (with-temp-trees ((bin "add-late-bin"))
    (serve-hub "/test-hub/late.json"
               (list :name "nodecode-nl-sw-late" :git "https://127.0.0.1:9/o/nl-sw-late.git"
                     :commit (make-string 40 :initial-element #\d) :path "cells/nl-sw-late"))
    (nlk:with-cleanup ((nle:route "/test-hub/late.json" nil))
      (with-saved-globals ((nlk:*hub-index-url* (format nil "http://127.0.0.1:~d/test-hub/late.json" port))
                           (nlk::*git-program* (write-hanging-git bin)))
        (let* ((started (get-internal-real-time))
               (text (refusal-text nle::gateway-http-error
                       (add-answer port (lambda (question) (error "asked ~a" question))
                                   "nc://nl-sw-late" "--yes" "--wait" "4")))
               (took (/ (- (get-internal-real-time) started) internal-time-units-per-second)))
          (is (search "nl-sw-late did not come on within 2 s: the time ran out while fetching nodecode-nl-sw-late from https://127.0.0.1:9/o/nl-sw-late.git; nothing was installed" text) text)
          (is (< took 4) (format nil "the answer landed within add's wait: ~,1f s" took))
          (is (null (hanging-git-alive bin)) "its hung runs are killed")
          (is (notany #'nlk:installed-cell-p (list "nodecode-nl-sw-late" base top))))))
    (is (search "--wait takes the seconds add waits" (first (add-answer port (constantly nil) top "--wait" "soon"))))
    (is (search "--wait takes the seconds add waits" (first (add-answer port (constantly nil) top "--wait"))))
    (is (search "add takes one cell" (first (add-answer port (constantly nil) "--wait" "9"))))))
