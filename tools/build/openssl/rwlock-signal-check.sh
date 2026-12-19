#!/bin/sh
# rwlock-signal-check.sh --- verify a built macOS OpenSSL prefix has no
# pthread_rwlock_* imports and survives concurrent EVP fetches under a SIGUSR2
# storm (and, when a nodecode binary is passed, under live SBCL GC storms).
#
#   tools/build/openssl/rwlock-signal-check.sh PREFIX [NODECODE_BIN]
#
# SPDX-License-Identifier: MIT
set -eu

if [ $# -lt 1 ]; then
  echo "usage: $0 OPENSSL_PREFIX [NODECODE_BIN]" >&2
  exit 64
fi

prefix="$1"
nodecode_bin="${2:-}"
here="$(cd "$(dirname "$0")" && pwd)"
libcrypto="$prefix/lib/libcrypto.3.dylib"
libssl="$prefix/lib/libssl.3.dylib"

[ -f "$libcrypto" ] || { echo "rwlock-signal-check: missing $libcrypto" >&2; exit 1; }
[ -f "$libssl" ] || { echo "rwlock-signal-check: missing $libssl" >&2; exit 1; }

if nm -u "$libcrypto" "$libssl" | grep -E 'pthread_rwlock_'; then
  echo "rwlock-signal-check: FAIL ($libcrypto/$libssl still imports pthread_rwlock_*)" >&2
  exit 1
fi
echo "rwlock-signal-check: ok (zero pthread_rwlock_* imports in $prefix/lib)"

# The pinned OpenSSL otherwise imports no pthread_sigmask. Stress alone
# misses a worker parked inside pthread_key_delete on many runs.
if ! nm -u "$libcrypto" | grep -q '_pthread_sigmask$'; then
  echo "rwlock-signal-check: FAIL (libcrypto lacks Darwin GC signal masking)" >&2
  exit 1
fi

tmp="$(mktemp -d)"
trap 'rm -rf "$tmp"' EXIT

cc -O2 -Wall -pthread -o "$tmp/rwlock-signal-check" "$here/rwlock-signal-check.c"
"$tmp/rwlock-signal-check" "$libcrypto" 200

if [ -n "$nodecode_bin" ]; then
  home="$tmp/trial-home"
  mkdir -p "$home"
  # 8 SBCL threads hammering OSSL_LIB_CTX_new + EVP_KDF_fetch("TLS13-KDF") +
  # EVP_MAC_fetch("HMAC") under continuous full GC for 200+ rounds.
  cat >"$tmp/trial.lisp" <<'LISP'
(let* ((rounds 220)
       (nthreads 8)
       (done (cons 0 nil))
       (gc-runs 0)
       (stop nil)
       (loaded (mapcar #'sb-alien::shared-object-namestring sb-sys:*shared-objects*))
       (gc-thread
         (bt2:make-thread
          (lambda ()
            (loop until stop
                  do (sb-ext:gc :full t)
                     (incf gc-runs)
                     (sleep 0.002)))
          :name "rwlock-gc"))
       (workers
         (loop for i below nthreads
               collect (bt2:make-thread
                        (lambda ()
                          (dotimes (r rounds)
                            (let* ((ctx (cffi:foreign-funcall "OSSL_LIB_CTX_new" :pointer))
                                   (kdf (cffi:foreign-funcall "EVP_KDF_fetch"
                                                              :pointer ctx :string "TLS13-KDF"
                                                              :pointer (cffi:null-pointer) :pointer))
                                   (mac (cffi:foreign-funcall "EVP_MAC_fetch"
                                                              :pointer ctx :string "HMAC"
                                                              :pointer (cffi:null-pointer) :pointer)))
                              (when (or (cffi:null-pointer-p ctx)
                                        (cffi:null-pointer-p kdf)
                                        (cffi:null-pointer-p mac))
                                (error "null OpenSSL handle on round ~d" r))
                              (cffi:foreign-funcall "EVP_MAC_free" :pointer mac :void)
                              (cffi:foreign-funcall "EVP_KDF_free" :pointer kdf :void)
                              (cffi:foreign-funcall "OSSL_LIB_CTX_free" :pointer ctx :void)))
                          (sb-ext:atomic-incf (car done)))
                        :name (format nil "rwlock-worker-~d" i)))))
  (unwind-protect
       (mapc #'bt2:join-thread workers)
    (setf stop t)
    (bt2:join-thread gc-thread))
  (format t "~&loaded-crypto: ~{~a~^, ~}~%gc-runs: ~d~%"
          (remove-if-not (lambda (s) (search "libcrypto" s)) loaded)
          gc-runs)
  (if (and (= (car done) nthreads)
           (> gc-runs 0)
           (some (lambda (s) (search "lib/libcrypto.3.dylib" s)) loaded)
           (notany (lambda (s) (search "/opt/homebrew/" s)) loaded))
      1 0))
LISP
  out="$(python3 -c '
import os, subprocess, sys
bin_path, lisp_path, home = sys.argv[1], sys.argv[2], sys.argv[3]
env = dict(os.environ, HOME=home, NODECODE_HOME=home)
with open(lisp_path, "rb") as f:
    try:
        r = subprocess.run([bin_path, "trial"], stdin=f, stdout=subprocess.PIPE,
                           stderr=subprocess.STDOUT, env=env, timeout=60)
    except subprocess.TimeoutExpired as e:
        if e.output:
            sys.stdout.buffer.write(e.output)
        sys.stderr.write("rwlock-signal-check: FAIL (nodecode trial wedged past 60s)\n")
        sys.exit(124)
sys.stdout.buffer.write(r.stdout)
sys.exit(r.returncode)
' "$nodecode_bin" "$tmp/trial.lisp" "$home" 2>&1)" || {
    printf '%s\n' "$out" >&2
    echo "rwlock-signal-check: FAIL (nodecode trial failed or timed out)" >&2
    exit 1
  }
  printf '%s\n' "$out"
  printf '%s\n' "$out" | grep -q 'nodecode-trial-score 1' || {
    echo "rwlock-signal-check: FAIL (nodecode trial did not score 1)" >&2
    exit 1
  }
  echo "rwlock-signal-check: pass (nodecode trial 8 threads x 220 rounds under continuous GC)"
fi
