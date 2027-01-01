"""Run the shipped macOS spawn path with MCP-style pipes during forced GC."""
import os
import subprocess
import sys
import tempfile

trial = r'''
(progn
  (assert (eq nlk::*spawn-primitive* :posix))
  (let* ((done (cons 0 nil))
         (workers
           (loop repeat 8 collect
             (bt2:make-thread
              (lambda ()
                (dotimes (i 40)
                  (multiple-value-bind (pid out err process in)
                      (nlk:spawn-program
                       '("/bin/sh" "-c" "read x; echo $x; echo err >&2; exit 7")
                       :input :stream)
                    (assert (null process))
                    (unwind-protect
                         (progn
                           (write-line "ready" in)
                           (finish-output in)
                           (assert (equal "ready" (read-line out)))
                           (assert (equal "err" (read-line err))))
                      (close in) (close out) (close err)
                      (assert (= 7 (nlk:wait-for-child pid process))))))
                (sb-ext:atomic-incf (car done)))))))
    (loop until (= (car done) 8) do (sb-ext:gc) (sleep 0.003))
    (mapc #'bt2:join-thread workers)
    1))
'''
with tempfile.TemporaryDirectory() as home:
    run = subprocess.run(
        [sys.argv[1], "trial"], input=trial, text=True, timeout=60,
        env=dict(os.environ, HOME=home, NODECODE_HOME=home),
        stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
    )
    if run.returncode or "nodecode-trial-score 1" not in run.stdout.splitlines():
        sys.exit("Darwin spawn check failed\n" + run.stdout)
    print("Darwin spawn passed (8 workers x 40 launches with GC)")
