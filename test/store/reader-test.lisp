;;;; reader-test.lisp --- a long read holds no writer's lock (T-331).
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; A cold Dashboard usage scan held *STORE-LOCK* for 9-17 s on the store's one
;;;; connection, and every durable write waited behind it. WITH-STORE-READER
;;;; moves a scope's reads to a read-only connection of their own: the gates
;;;; below are that the lock stays free while such a read is mid-flight, that
;;;; the reader sees committed rows and refuses writes, and that a writer's own
;;;; reads stay on the transaction's connection.

(in-package #:nodecode.test)

(deftest a-store-reader-reads-off-the-writers-lock (with-session-store ("s-reader"))
  (nlk:record-event "s-reader" "probe" (list :n 1))
  (let ((committed (nlk:events :session-id "s-reader" :as :count))
        (held (sb-thread:make-semaphore))
        (release (sb-thread:make-semaphore))
        (seen nil))
    (let ((reader (sb-thread:make-thread
                   (lambda ()
                     (nlk::with-store-reader ()
                       (nlk::with-store-handle (handle)
                         (setf seen (list (eq handle (nlk::store-handle nlk::*store*))
                                          (nlk:events :session-id "s-reader" :as :count)))
                         (sb-thread:signal-semaphore held)
                         (sb-thread:wait-on-semaphore release :timeout 10))))
                   :name "reader-test")))
      (is (sb-thread:wait-on-semaphore held :timeout 10) "the reader entered its read")
      ;; A writer's turn at the lock, from a third thread, while the reader
      ;; is parked mid-read: it gets the lock and writes within two seconds.
      (let* ((wrote (sb-thread:make-semaphore))
             (writer (sb-thread:make-thread
                      (lambda ()
                        (nlk:record-event "s-reader" "probe" (list :n 2))
                        (sb-thread:signal-semaphore wrote))
                      :name "reader-test-writer")))
        (is (sb-thread:wait-on-semaphore wrote :timeout 2) "a write lands while the reader is mid-read")
        (sb-thread:signal-semaphore release)
        (sb-thread:join-thread reader)
        (sb-thread:join-thread writer))
      (is (equal (list nil committed) seen) "the read ran on its own connection and saw the committed row"))))

(deftest a-store-reader-is-no-second-writer (with-session-store ("s-reader"))
  (let ((before (nlk:events :session-id "s-reader" :as :count)))
    (nlk::with-store-reader ()
      (is (signals-error error (nlk::with-store-handle (handle) (sqlite:execute-non-query handle "create table reader_probe (a)"))) "the reader connection refuses a write")
      (nlk:record-event "s-reader" "probe" (list :n 1)))
    (is (= (1+ before) (nlk:events :session-id "s-reader" :as :count)) "a durable write inside the scope still lands through the writer")))

(deftest a-writers-reads-stay-on-its-transaction (with-temp-store ())
  (nlk::with-store-transaction (handle)
    (nlk::with-store-reader ()
      (nlk::with-store-handle (inner)
        (is (eq handle inner) "inside a transaction the reader scope keeps the transaction's connection")))))


(deftest a-store-reader-closes-once-its-thread-has-ended (with-session-store ("s-reader-ends"))
  ;; Every provider round keeps its request body through a reader on the
  ;; turn's own thread (KEEP-REQUEST-BODY). The table held those readers by
  ;; weak keys: a thread's end dropped the entry and left its connection open,
  ;; two descriptors a turn, until a gateway up for a day failed its accept
  ;; with EMFILE and restarted.
  (let ((closed 0)
        (opened '()))
    (flet ((read-on-a-thread ()
             (let ((reader nil))
               (sb-thread:join-thread
                (sb-thread:make-thread
                 (lambda ()
                   (nlk::with-store-reader ()
                     (setf reader nlk::*store-reader*)
                     (nlk:events :session-id "s-reader-ends" :as :count)))
                 :name "reader-ends-test"))
               reader))
           (store-descriptors ()
             (let ((name (file-namestring (nlk:store-path nlk::*store*))))
               (loop for entry in (directory "/proc/self/fd/*" :resolve-symlinks nil)
                     for link = (ignore-errors (sb-posix:readlink (namestring entry)))
                     count (and link (search name link))))))
      (sb-int:encapsulate 'sqlite:disconnect 'reader-ends-test
                          (lambda (next handle)
                            (when (member handle opened)
                              (incf closed))
                            (funcall next handle)))
      (nlk:with-cleanup ((sb-int:unencapsulate 'sqlite:disconnect 'reader-ends-test))
        (let ((before (store-descriptors)))
          (loop repeat 20
                do (push (read-on-a-thread) opened))
          ;; A collection is what let the weak table forget the ended threads.
          (sb-ext:gc :full t)
          (let ((last (read-on-a-thread)))
            (is (= 20 (length (remove-duplicates opened))) "each of the 20 threads read on a connection of its own")
            (is (= 20 closed)
                (format nil "the next reader to open closed the 20 of the ended threads: ~d closed" closed))
            (let ((kept (loop for reader being the hash-values of (nlk::store-readers nlk::*store*) collect reader)))
              (is (and (member last kept) (notany (lambda (reader) (member reader kept)) opened)) "the table keeps the newest thread's reader and none of the ended ones"))
            #+linux
            (is (<= (store-descriptors) (+ before 2))
                (format nil "the store file holds at most one more connection's descriptors: ~d before, ~d after"
                        before (store-descriptors)))))))))

;; What a thread reads on outlives a CLOSE-STORE under it, and goes with it.
(deftest a-store-closed-under-a-reader-leaves-it-its-connection (with-session-store ("s-under"))
  (nlk:record-event "s-under" "probe" (list :n 1))
  (let ((store nlk::*store*)
        (count (nlk:events :session-id "s-under" :as :count))
        (entered (sb-thread:make-semaphore))
        (closed (sb-thread:make-semaphore))
        (reader nil)
        (idle nil))
    (nlk::with-store-reader ()
      (setf idle nlk::*store-reader*))
    (let ((thread (sb-thread:make-thread
                   (lambda ()
                     (nlk::with-store-reader ()
                       (setf reader nlk::*store-reader*)
                       (nlk:events :session-id "s-under" :as :count)
                       (sb-thread:signal-semaphore entered)
                       (sb-thread:wait-on-semaphore closed :timeout 10)
                       (ignore-errors
                        (list (nlk:events :session-id "s-under" :as :count)
                              (nlk::with-store-reader () (eq reader nlk::*store-reader*))))))
                   :name "under-test")))
      (is (sb-thread:wait-on-semaphore entered :timeout 10))
      (nlk:close-store store)
      (is (not (slot-boundp idle 'sqlite::handle)) "a reader no thread is on is closed")
      (is (slot-boundp reader 'sqlite::handle) "the one being read on is not")
      (sb-thread:signal-semaphore closed)
      (is (equal (list count t) (sb-thread:join-thread thread :default nil)) "its reads go on")
      (is (not (slot-boundp reader 'sqlite::handle)) "and its thread closes it on the way out")
      (is (null (nlk::store-reading store)))
      (is (zerop (hash-table-count (nlk::store-readers store)))))))

(deftest a-reader-taken-as-its-thread-is-interrupted-is-given-back (with-session-store ("s-cut"))
  (let ((store nlk::*store*) (reader nil) (ran nil))
    ;; The interruption arrives with the reader just taken, first a new one
    ;; and then the kept one.
    (dolist (which '("a new reader" "a kept reader"))
      (is (eq :cut (catch 'cut
                     (with-stubbed-fdefinition (nlk::enter-reader (store)
                                                 (setf reader (funcall original store))
                                                 (let ((self sb-thread:*current-thread*))
                                                   (sb-thread:join-thread
                                                    (sb-thread:make-thread
                                                     (lambda ()
                                                       (sb-thread:interrupt-thread self (lambda () (throw 'cut :cut)))))))
                                                 reader)
                       (nlk::with-store-reader () (sleep 5) (setf ran t)))))
          which)
      (is (not ran) "the scope's body can be interrupted")
      (is (null (nlk::store-reading store)) which))
    (nlk:close-store store)
    (is (not (slot-boundp reader 'sqlite::handle)) "so the store's close closes it")))

(deftest a-reader-scope-keeps-its-callers-interrupt-mask (with-session-store ("s-mask"))
  (is (nlk::with-store-reader () sb-sys:*interrupts-enabled*))
  (is (not (sb-sys:without-interrupts (nlk::with-store-reader () sb-sys:*interrupts-enabled*)))))

(deftest a-deadline-running-out-as-a-reader-is-left-does-not-keep-it (with-session-store ("s-late"))
  (let ((store nlk::*store*) (go (sb-thread:make-semaphore)) (held (sb-thread:make-semaphore)) (holder nil))
    (setf holder (sb-thread:make-thread
                  (lambda ()
                    (sb-thread:wait-on-semaphore go :timeout 10)
                    (sb-ext:with-locked-hash-table ((nlk::store-readers store))
                      (sb-thread:signal-semaphore held)
                      (sleep 1)))
                  :name "holder-test"))
    (handler-case (sb-sys:with-deadline (:seconds 0.5)
                    (nlk::with-store-reader ()
                      (sb-thread:signal-semaphore go)
                      (sb-thread:wait-on-semaphore held)))
      (sb-sys:deadline-timeout () nil))
    (sb-thread:join-thread holder)
    (is (null (nlk::store-reading store)))))

(deftest a-forked-child-leaves-the-parents-reader-open (with-session-store ("s-fork"))
  (let* ((store nlk::*store*) (reader nil) (pid (sb-posix:getpid))
         (handle (nlk::store-handle store)) (lock-fd (nlk::store-lock-fd store)))
    ;; What a child sees: a store whose owner is another process.
    (nlk::with-store-reader ()
      (setf reader nlk::*store-reader*
            (nlk::store-owner-pid store) (1+ pid))
      (nlk:close-store store))
    (is (slot-boundp reader 'sqlite::handle) "the child's scope ends without closing it")
    ;; The parent's again, to close what the child disowned.
    (setf (nlk::store-owner-pid store) pid
          (nlk::store-handle store) handle
          (nlk::store-lock-fd store) lock-fd)
    (sqlite:disconnect reader)
    (nlk:close-store store)))

(deftest a-reader-belongs-to-the-store-its-scope-looked-at (with-session-store ("s-gone"))
  (let ((store nlk::*store*) (seen nil))
    (nlk:with-cleanup ((setf nlk::*store* store))
      ;; Another thread's close, landing between the look and the reader.
      (with-stubbed-fdefinition (nlk::store-open-p (&optional (each nlk::*store*))
                                  (prog1 (funcall original each) (setf nlk::*store* nil)))
        (nlk::with-store-reader () (setf seen nlk::*store-reader*))))
    (is (and seen (eq seen (gethash (bt2:current-thread) (nlk::store-readers store)))))))

(deftest a-reader-that-fails-is-closed-when-it-is-replaced (with-session-store ("s-fails"))
  (let ((first nil) (second nil) (failed nil))
    (nlk::with-store-reader () (setf first nlk::*store-reader*))
    ;; The first use of the kept connection fails, and it stays open.
    (with-stubbed-fdefinition (nlk::call-guarding-connection (db thunk)
                                (if (and (eq db first) (not (shiftf failed t)))
                                    (error "disk I/O error")
                                    (funcall original db thunk)))
      (nlk::with-store-reader () (setf second nlk::*store-reader*)))
    (is failed)
    (is (not (eq first second)) "it is replaced")
    (is (not (slot-boundp first 'sqlite::handle)) "and its connection is not left open")))

(deftest open-store-readonly-reads-alongside-locked-writer (with-session-store ("s-ro"))
  (nlk:record-event "s-ro" "probe" (list :n 42))
  (let* ((writer nlk::*store*)
         (path (nlk:store-path writer))
         (lease (nlk::store-lease-path writer)))
    (is (probe-file lease) "writer holds a lease sidecar")
    ;; Simulate a second client process opening the same WAL database read-only
    ;; while the writer holds the exclusive .lock file and .owner sidecar.
    (let ((nlk::*store* nil))
      (unwind-protect
           (let ((ro (nlk:open-store-readonly :path path)))
             (is (nlk:store-open-p ro) "read-only store is open")
             (is (nlk:store-read-only-p ro) "read-only predicate is true")
             (is (null (nlk::store-lock-fd ro)) "read-only store takes no lock fd")
             (is (null (nlk::store-lease-path ro)) "read-only store owns no lease sidecar")
             (is (plusp (nlk:events :session-id "s-ro" :as :count)) "read-only store reads committed rows via WAL")
             (is (plusp (nlk::with-store-reader () (nlk:events :session-id "s-ro" :as :count))) "with-store-reader works on a read-only store")
             (is (signals-error error (nlk::with-store-handle (h) (sqlite:execute-non-query h "create table ro_probe (a)"))) "query_only refuses writes on the read-only connection"))
        (nlk:close-store)))
    (is (probe-file lease) "closing read-only store leaves writer lease untouched")
    (nlk:record-event "s-ro" "probe" (list :n 43))
    (is (>= (nlk:events :session-id "s-ro" :as :count) 2) "writer keeps writing cleanly after read-only store closes")))

(deftest open-store-readonly-refuses-missing-file ()
  (let ((missing (merge-pathnames "no-such-store-readonly.db" (uiop:temporary-directory)))
        (nlk::*store* nil))
    (ignore-errors (delete-file missing))
    (is (signals-error nlk::store-unreadable (nlk:open-store-readonly :path missing)) "missing database signals store-unreadable")
    (is (not (probe-file missing)) "does not create an empty database file")))
