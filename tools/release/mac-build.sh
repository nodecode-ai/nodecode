#!/bin/bash
# mac-build.sh LABEL B --- the Mac half of the release (pack-macos.sh ships
# it as run/mac.sh) and of the Mac CI jobs (ci-macos.sh, ci-macos-intel.sh):
# the toolchain, the stack scrub, quicklisp on the pinned dist, `just
# tarball' of the tree at B/run/repo, the trial seams, a headless serve and
# the feed proof, ending in one line, `macos-release-ok LABEL minos M sha256
# S'. Once the tarball is unpacked and checked it says `macos-tarball-ready
# LABEL sha256 S', and pack-macos.sh brings the tarball home while the proofs
# after it still run.
#
# SPDX-License-Identifier: MIT
#
# One script for both Macs: the CPU it runs on names the build and what the
# build stands on. An Apple Silicon Mac builds nodecode-LABEL-arm64-darwin
# for macOS 11 and later; an Intel Mac builds nodecode-LABEL-x86_64-darwin
# for macOS 10.15 and later. Each builds the OpenSSL 3 its release carries in
# lib/ (tools/build/openssl/build.sh), so the release needs nothing from
# Homebrew; Homebrew, when the Mac has it (/opt/homebrew, or /usr/local on
# Intel), only lends the bootstrap SBCL.
#
# macOS's own bash (3.2): no mapfile, no associative arrays. Every path it
# writes is under B.
set -euo pipefail
label="$1"
B="$2"
run="$B/run"
repo="$run/repo"
# prefix: where Homebrew is, if it is there (its SBCL bottle hosts the SBCL
# build); floor:
# the oldest macOS the release starts on (minos, major.minor); cpu: what
# nlk:architecture answers on this Mac.
arch="$(uname -m)"
case "$arch" in
  arm64)
    prefix=/opt/homebrew
    just_target=aarch64-apple-darwin
    just_sha=6574cea774ed4cae12e24b6aa11857de33e80dab4667cf628fd5840df96a2a9d
    floor=11
    cpu=:arm64
    ;;
  x86_64)
    prefix=/usr/local
    just_target=x86_64-apple-darwin
    just_sha=036ead9df9bc31dbae9934ae3b4236ed124d0bafcffd33439460ae084d5c9cb7
    floor=10.15
    cpu=:x64
    ;;
  *) echo "mac: no release arm for a $arch Mac (arm64 and x86_64 build here)" >&2; exit 1 ;;
esac
name="nodecode-$label-$arch-darwin"
# minos_within MINOS FLOOR: whether a Mach-O's minos (vtool's LC_BUILD_VERSION,
# 10.15 or 11.0) is at or below FLOOR, read as major.minor: 10.15 within 10.15
# and 11.0 within 11, 11.0 above 10.15 and 12.0 above 11. Anything that is not
# a version, an empty read included, is not within. pack.sh holds the same
# text (release-test.sh compares the two).
minos_within() {
  awk -v m="$1" -v f="$2" 'BEGIN {
    if (m !~ /^[0-9]+(\.[0-9]+)*$/ || f !~ /^[0-9]+(\.[0-9]+)*$/) exit 1
    split(m, a, "."); split(f, b, ".")
    if (a[1] + 0 < b[1] + 0) exit 0
    if (a[1] + 0 > b[1] + 0) exit 1
    if (a[2] + 0 <= b[2] + 0) exit 0
    exit 1
  }'
}

# This run lives as long as the ssh session that started it. A driver that is
# gone -- a cancelled CI job's is killed with its whole tree, no trap of its
# own runs -- takes that session with it, and nothing reads this run any more:
# its process group is stopped, not left building unseen until a write fails.
# The lock names the group, so a driver that takes the lock over from a gone
# one stops what that one left (pack-macos.sh).
session=$PPID
pg="$(ps -o pgid= -p $$ | tr -d ' ')"
if [ -d "$B/.lock" ]; then
  printf '%s %s\n' "$pg" "$(ps -o lstart= -p "$pg" | tr -s ' ' | sed 's/^ //; s/ $//')" > "$B/.lock/build"
fi
case "$(ps -o command= -p "$session")" in
  sshd*)
    ( set +e
      exec </dev/null >/dev/null 2>&1
      while :; do
        parent="$(ps -o ppid= -p $$ | tr -d ' ')"
        [ -n "$parent" ] || exit 0
        [ "$parent" = "$session" ] || break
        sleep 2
      done
      kill -TERM -- "-$pg" ) &
    ;;
esac

export HOME="$B/env"
export XDG_CACHE_HOME="$HOME/.cache"
export PATH="$B/bin:/usr/bin:/bin:/usr/sbin:/sbin"
unset NODECODE_HOME SBCL_HOME CPATH LIBRARY_PATH || true
mkdir -p "$HOME" "$B/bin" "$run/dl"
step() { printf '\n== %s (%ss)\n' "$1" "$SECONDS"; }
cd "$repo"
# The system folder: src/ before the move, the root after (layout.sh).
if [ -f src/nodecode.asd ]; then sys=src; else sys=.; fi
[ "$(git rev-parse --short=9 HEAD)" = "$label" ] || { echo "mac: the tree is not $label" >&2; exit 1; }

# The OpenSSL 3 the release carries in lib/ and opens there on every Mac
# (src/lib/openssl.lisp, pack.sh), built for the floor from OpenSSL's own
# tarball and kept under $B until its build script changes.
step 'the OpenSSL the release carries'
openssl_key="$(shasum -a 256 "$sys"/tools/build/openssl/build.sh | cut -d' ' -f1)"
if [ "$(cat "$B/openssl/.key" 2>/dev/null || true)" != "$openssl_key" ] || [ ! -x "$B/openssl/bin/openssl" ]; then
  rm -rf "$B/openssl"
  sh "$sys"/tools/build/openssl/build.sh "$B/openssl" "$run/openssl-build"
  printf '%s\n' "$openssl_key" > "$B/openssl/.key"
fi
"$B/openssl/bin/openssl" version
export NODECODE_BUILD_MAC_OPENSSL="$B/openssl"

step 'the bundled libwebp the release carries'
webp_key="$(cat "$sys"/tools/build/webp/build.sh "$sys"/tools/build/webp/webp.c | shasum -a 256 | cut -d' ' -f1)"
if [ "$(cat "$B/webp/.key" 2>/dev/null || true)" != "$webp_key" ] || [ ! -s "$B/webp/lib/libnodecode-webp.dylib" ]; then
  rm -rf "$B/webp"
  sh "$sys"/tools/build/webp/build.sh "$B/webp" "$run/webp-build"
  printf '%s\n' "$webp_key" > "$B/webp/.key"
fi
export NODECODE_BUILD_MAC_WEBP="$B/webp"

step 'just'
just_version=1.59.0
if ! "$B/bin/just" --version 2>/dev/null | grep -qx "just $just_version"; then
  curl -fsSL --retry 3 -o "$run/dl/just.tar.gz" \
    "https://github.com/casey/just/releases/download/$just_version/just-$just_version-$just_target.tar.gz"
  echo "$just_sha  $run/dl/just.tar.gz" | shasum -a 256 -c -
  tar -xzf "$run/dl/just.tar.gz" -C "$run/dl" just
  mv "$run/dl/just" "$B/bin/just"
fi
just --version

# The release is dumped on SBCL 2.6.8 plus tools/build/sbcl/patches (build.sh),
# rebuilt when those change, and SBCL's own tests for what the patches touch
# run on every fresh build. Its host is Homebrew's SBCL bottle, unpacked here
# and pointed at the zstd that is present: fetched, never installed. An Intel
# Mac takes the bottle only when Homebrew is there, fetches it and the SBCL in
# it runs on this macOS; otherwise -- a macOS Homebrew no longer supports, as
# 10.15 is -- SBCL's own x86-64 binary release, 2.2.9, built for far older
# macOS and linking nothing but libSystem, unpacked here the same way.
step 'the patched SBCL'
# The release starts on its floor and later: build.sh sets that floor (for
# clang too); a cached runtime above it is rebuilt below.
minos_of() { vtool -show-build "$1" 2>/dev/null | awk '$1 == "minos" { print $2; exit }'; }
sf_version=2.2.9
sf_sha=6f504b9282c83842c0601600f5e0663209b53b133125ec3334ff7a0bd0037ca6
sf_dir="sbcl-$sf_version-x86-64-darwin"
# host_wrapper: $run/hostbin/sbcl for the host SBCL laid out under $B/host,
# Homebrew's bottle (sbcl/VERSION/libexec/bin/sbcl) or SBCL's binary release
# (src/runtime/sbcl beside output/sbcl.core); fails when neither is whole.
host_wrapper() {
  local host
  host="$(ls -d "$B"/host/sbcl/*/ 2>/dev/null | head -n 1 || true)"
  mkdir -p "$run/hostbin" || return 1
  if [ -n "$host" ] && [ -x "${host}libexec/bin/sbcl" ]; then
    printf '#!/bin/sh\nSBCL_HOME="%slib/sbcl" exec "%slibexec/bin/sbcl" "$@"\n' "$host" "$host" > "$run/hostbin/sbcl" || return 1
  elif [ -x "$B/host/$sf_dir/src/runtime/sbcl" ] && [ -f "$B/host/$sf_dir/output/sbcl.core" ]; then
    host="$B/host/$sf_dir"
    printf '#!/bin/sh\nSBCL_HOME="%s/output" exec "%s/src/runtime/sbcl" --core "%s/output/sbcl.core" "$@"\n' \
      "$host" "$host" "$host" > "$run/hostbin/sbcl" || return 1
  else
    return 1
  fi
  chmod 0755 "$run/hostbin/sbcl"
}
# brew_host: Homebrew's SBCL bottle, fetched into this run's cache and
# unpacked under $B/host, its runtime pointed at the zstd under $prefix.
brew_host() {
  local brewenv bottle host
  # The bottle's runtime is Homebrew's, built with core compression: it opens
  # Homebrew's zstd (the release's own runtime links no zstd, build.sh).
  [ -e "$prefix/opt/zstd/lib/libzstd.1.dylib" ] || {
    echo "mac: Homebrew's SBCL bottle, the bootstrap host, needs Homebrew's zstd: brew install zstd" >&2
    return 1
  }
  brewenv="HOMEBREW_CACHE=$run/brew-cache HOMEBREW_NO_AUTO_UPDATE=1 HOMEBREW_NO_ANALYTICS=1 HOMEBREW_NO_INSTALL_CLEANUP=1 HOMEBREW_NO_ENV_HINTS=1"
  env $brewenv "$prefix/bin/brew" fetch --formula sbcl || return 1
  bottle="$(env $brewenv "$prefix/bin/brew" --cache --formula sbcl)" || return 1
  rm -rf "$B/host"
  mkdir -p "$B/host"
  tar -xzf "$bottle" -C "$B/host" || return 1
  host="$(ls -d "$B"/host/sbcl/*/ | head -n 1)" || return 1
  install_name_tool -change @@HOMEBREW_PREFIX@@/opt/zstd/lib/libzstd.1.dylib \
    "$prefix/opt/zstd/lib/libzstd.1.dylib" "${host}libexec/bin/sbcl" 2>/dev/null || return 1
  codesign -f -s - "${host}libexec/bin/sbcl" || return 1
}
# sourceforge_host: SBCL's own x86-64 Darwin binary release, held to its
# sha256 and unpacked under $B/host.
sourceforge_host() {
  curl -fsSL --retry 3 -o "$run/dl/$sf_dir-binary.tar.bz2" \
    "https://downloads.sourceforge.net/project/sbcl/sbcl/$sf_version/$sf_dir-binary.tar.bz2" || return 1
  echo "$sf_sha  $run/dl/$sf_dir-binary.tar.bz2" | shasum -a 256 -c - || return 1
  rm -rf "$B/host"
  mkdir -p "$B/host"
  tar -xjf "$run/dl/$sf_dir-binary.tar.bz2" -C "$B/host" || return 1
}
key="$(cat "$sys"/tools/build/sbcl/build.sh "$sys"/tools/build/sbcl/patches/* | shasum -a 256 | cut -d' ' -f1)"
runtime_minos="$(minos_of "$B/sbcl/bin/sbcl" || true)"
if [ ! -x "$B/sbcl/bin/sbcl" ] || [ "$(cat "$B/sbcl/.key" 2>/dev/null || true)" != "$key" ] \
   || ! minos_within "$runtime_minos" "$floor"; then
  if ! host_wrapper; then
    if [ "$arch" = arm64 ]; then
      brew_host || exit 1
    elif ! { [ -x "$prefix/bin/brew" ] && brew_host && host_wrapper && "$run/hostbin/sbcl" --version >/dev/null 2>&1; }; then
      echo "mac: no Homebrew SBCL bottle runs on this Mac; the host is SBCL $sf_version's own x86-64 binary release"
      sourceforge_host || { echo "mac: SBCL $sf_version's binary release did not download and unpack under $B/host" >&2; exit 1; }
    fi
    host_wrapper || { echo "mac: no host SBCL is laid out under $B/host" >&2; exit 1; }
  fi
  "$run/hostbin/sbcl" --version
  rm -rf "$B/sbcl"
  PATH="$run/hostbin:$PATH" sh "$sys"/tools/build/sbcl/build.sh "$B/sbcl" "$run/sbcl-build"
  runtime_minos="$(minos_of "$B/sbcl/bin/sbcl")"
  echo "minos sbcl runtime $runtime_minos"
  minos_within "$runtime_minos" "$floor" || {
    echo "mac: the SBCL runtime needs macOS ${runtime_minos:-unknown}; the floor is $floor" >&2
    exit 1
  }
  ( cd "$run"/sbcl-build/sbcl-*/tests && sh run-tests.sh exhaust.impure.lisp gc.impure.lisp gc-threads.impure.lisp \
      fcb-threads.impure.lisp dynamic-extent.pure.lisp make-thread.pure.lisp interrupt-consing.impure.lisp )
  printf '%s\n' "$key" > "$B/sbcl/.key"
fi
export PATH="$B/sbcl/bin:$PATH" SBCL_HOME="$B/sbcl/lib/sbcl"
sbcl --version

# patches/0002 remaps unused pages on upward-growing control stacks (arm64);
# x86_64 stacks grow downward and use SBCL's standard scrub branch.
if [ "$arch" = arm64 ]; then
  step 'the stack scrub'
  sbcl --control-stack-size 8MB --non-interactive --no-sysinit --no-userinit --load "$sys"/tools/build/sbcl/stack-check.lisp
fi

step 'code loads under signals'
sbcl --non-interactive --no-sysinit --no-userinit --load "$sys"/tools/build/sbcl/load-signal-check.lisp

step 'inherited Mach exception ports'
cc -O2 -Wall -o "$run"/exception-port-check "$sys"/tools/build/sbcl/exception-port-check.c
"$run"/exception-port-check "$B/sbcl/bin/sbcl"

step 'quicklisp on the pinned dist'
dist=2026-01-01
if [ ! -f "$HOME/quicklisp/setup.lisp" ]; then
  curl -fsSLo "$run/dl/quicklisp.lisp" https://beta.quicklisp.org/quicklisp.lisp
  sbcl --noinform --non-interactive --no-userinit --load "$run/dl/quicklisp.lisp" --eval '(quicklisp-quickstart:install)'
fi
cat > "$HOME/.sbclrc" <<'RC'
(let ((quicklisp-init (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname))))
  (when (probe-file quicklisp-init)
    (load quicklisp-init)))
RC
sbcl --noinform --non-interactive \
  --eval "(unless (equal (ql-dist:version (ql-dist:find-dist \"quicklisp\")) \"$dist\") (ql-dist:install-dist \"http://beta.quicklisp.org/dist/quicklisp/$dist/distinfo.txt\" :replace t :prompt nil))" \
  --eval '(format t "~&dist ~a~%" (ql-dist:version (ql-dist:find-dist "quicklisp")))'
( cd "$sys" && sbcl --dynamic-space-size 4096 --control-stack-size 8MB --noinform --non-interactive \
    --eval '(push (truename ".") asdf:*central-registry*)' \
    --eval '(ql:quickload "nodecode/openssl" :silent t)' \
    --eval '(ql:quickload "nodecode" :silent t)' \
    --eval '(format t "~&dependencies present~%")' )

step 'pack the tarball'
rm -rf dist
just tarball HEAD dist
ls -ln dist

step 'unpack it where it never was'
mkdir -p "$run/unpacked" "$run/bin"
tar -xzf "dist/$name.tar.gz" -C "$run/unpacked"
dir="$run/unpacked/$name"
ln -sfn "$dir/nodecode" "$run/bin/nodecode"
minos=''
for bin in nodecode nodecode-launcher lib/libcrypto.3.dylib lib/libssl.3.dylib; do
  m="$(vtool -show-build "$dir/$bin" | awk '$1 == "minos" { print $2; exit }')"
  echo "minos $bin $m"
  minos_within "$m" "$floor" || { echo "mac: $bin needs macOS ${m:-unknown}; the floor is $floor" >&2; exit 1; }
  [ -n "$minos" ] || minos="$m"
done
version="$("$dir/nodecode" --version 2>&1 | tail -n 1)"
echo "version: $version"
case "$version" in *"+$label"*) ;; *) echo "mac: the binary says '$version', not $label" >&2; exit 1 ;; esac

# The release feed over real TLS against a host that goes silent and never
# closes: the gateway must leave it and act on the next label. Its seventy
# seconds are the gateway's own idle limit and reconnect, real ones, so it
# starts here and the trial seams and the serve run while it waits; its log is
# printed, and its verdict taken, at the end. A step that fails beside it
# stops it on the way out.
step 'the release feed leaves a silent connection (beside the steps below)'
feed_log="$run/feed-proof.log"
OPENSSL="$B/openssl/bin/openssl" python3 "$sys"/tools/check/feed-proof.py "$dir/nodecode" >"$feed_log" 2>&1 &
feed_pid=$!
stop_feed() {
  if [ -n "$feed_pid" ] && kill -0 "$feed_pid" 2>/dev/null; then
    kill -TERM "$feed_pid" 2>/dev/null || true
    wait "$feed_pid" 2>/dev/null || true
  fi
}
trap stop_feed EXIT

# The tarball is final from here: nothing below writes dist.
printf 'macos-tarball-ready %s sha256 %s\n' "$label" "$(shasum -a 256 "dist/$name.tar.gz" | cut -d' ' -f1)"

# The trial seams, as the lane ran them. A scratch home that is not
# $HOME/.nodecode: no step here may stand for the account's own home.
step 'the platform seams through the trial verb'
HOME_SCRATCH="$run/trial-home"
mkdir -p "$HOME_SCRATCH"
trial() {
  local out
  out="$(printf '%s\n' "$1" | NODECODE_HOME="$HOME_SCRATCH" "$dir/nodecode" trial 2>&1 || true)"
  { echo "trial: $1"; echo "$out"; } >&2
  local score
  score="$(printf '%s\n' "$out" | sed -n 's/.*nodecode-trial-score \([^ ]*\).*/\1/p' | tail -n 1)"
  [ -n "$score" ] || { echo "no score line for: $1" >&2; exit 1; }
  printf '%s' "$score"
}
expect() { local got; got="$(trial "$2")"; [ "$got" = "$1" ] || { echo "FAIL ($3): expected $1, got $got" >&2; exit 1; }; echo "ok: $3"; }
expect 3 '(+ 1 2)' arithmetic
expect 1 '(if (eq :darwin (nlk:platform)) 1 0)' platform
expect 1 "(if (eq $cpu (nlk:architecture)) 1 0)" "the architecture is $arch"
expect 1 '(if (= 2 (length (multiple-value-list (nlt:terminal-size)))) 1 0)' 'terminal-size without a terminal'
expect 1 '(if (equal "/bin/bash" nlk:*shell*) 1 0)' 'the shell is /bin/bash'
expect 1 '(if (equal "/usr/bin/perl" (first nlk:*session-wrapper*)) 1 0)' 'perl leads the session'
expect 1 '(multiple-value-bind (out err status) (nlk:run-bounded (nlk:shell-argv "echo hi; echo bad 1>&2; exit 4") :seconds 20) (if (and (search "hi" out) (search "bad" err) (eql status 4)) 1 0))' run-bounded
expect 1 '(if (eq :timeout (nth-value 2 (nlk:run-bounded (nlk:shell-argv "sleep 30") :seconds 1))) 1 0)' 'run-bounded timeout'
expect 1 '(multiple-value-bind (out err status) (nlk:run-bounded (nlk:session-argv (nlk:shell-argv "echo led; exit 4")) :seconds 20) (declare (ignore err)) (if (and (search "led" out) (eql status 4)) 1 0))' 'a session of its own answers its status'
expect 1 '(labels ((deep (n) (if (zerop n) (list (nle::control-stack-usage)) (cons n (deep (1- n)))))) (multiple-value-bind (used span) (nle::control-stack-usage) (if (< 0 used (car (last (deep 2000))) (floor span 2)) 1 0)))' 'control stack usage grows with depth'
expect 0 '(handler-case (progn (nle::eval-runaway-thread-probe) 0) (nle::eval-runaway () 1))' 'a shallow evaluation takes no runaway verdict'
expect 0 '(multiple-value-bind (out err status) (nlk:run-bounded (nlk:session-argv (nlk:shell-argv "python3 -c '"'"'import os,sys; sys.exit(0 if os.getsid(0) == int(sys.argv[1]) else 3)'"'"' $$")) :seconds 20) (declare (ignore out err)) (if (integerp status) status 99))' 'the shell leads a session of its own'
expect 1 '(if (nlk:pid-live-p (sb-posix:getpid)) 1 0)' 'pid-live-p self'
expect 1 '(if (nlk:pid-live-p 4000000) 0 1)' 'pid-live-p dead'
lock="$run/probe.lock"
expect 1 "(let ((lock (nlk:lock-file \"$lock\"))) (if (and lock (nlk:file-locked-p \"$lock\") (progn (nlk:unlock-file lock) (not (nlk:file-locked-p \"$lock\")))) 1 0))" lock-file
log="$run/detached.log"
expect 1 "(progn (nlk:spawn-detached (list \"/bin/sh\" \"-c\" \"sleep 1; echo detached-marker\") \"$log\") (sleep 4) (if (search \"detached-marker\" (uiop:read-file-string \"$log\")) 1 0))" spawn-detached
from="$run/from.txt"; to="$run/to.txt"
echo new > "$from"; echo old > "$to"
expect 1 "(progn (nlk:replace-file \"$from\" \"$to\") (if (and (search \"new\" (uiop:read-file-string \"$to\")) (not (probe-file \"$from\"))) 1 0))" replace-file
expect 1 '(if nlk:*source-root* 1 0)' 'the source beside the binary is found'
linked="$(printf '%s\n' '(if (and nlk:*source-root* (nlk:runtime-directory)) 1 0)' | NODECODE_HOME="$HOME_SCRATCH" "$run/bin/nodecode" trial 2>&1 || true)"
printf '%s\n' "$linked" | grep -q 'nodecode-trial-score 1' || { echo "$linked"; echo 'FAIL: the source is not found through the link' >&2; exit 1; }
echo 'ok: the source is found through the link'
expect 1 '(if (plusp (length (nlk::shipped-cells))) 1 0)' 'shipped cells travel'

# A Mac without Homebrew, as every fresh Intel Mac is now: the release starts
# and speaks TLS with Homebrew's prefixes and this build's OpenSSL hidden from
# it, on the OpenSSL and the roots it carries. Releases through 0.1.18 linked
# Homebrew's zstd and opened Homebrew's openssl@3, and dyld refused to start
# them on such a Mac.
step 'the release on a Mac without Homebrew (its prefixes hidden)'
bare_mac="(version 1)(allow default)(deny file-read* (subpath \"/opt/homebrew\") (subpath \"/usr/local\") (subpath \"$B/openssl\") (subpath \"$B/webp\"))"
bare_version="$(sandbox-exec -p "$bare_mac" "$dir/nodecode" --version 2>&1 | tail -n 1)"
[ "$bare_version" = "$version" ] || { echo "mac: with Homebrew hidden the binary says '$bare_version'" >&2; exit 1; }
echo "ok: --version with Homebrew hidden: $bare_version"
bare_tls="(if (and (nlk::carried-roots) (find-if (lambda (o) (search \"$name/lib/libssl.3.dylib\" (sb-alien::shared-object-namestring o))) sb-sys:*shared-objects*) (eql 200 (nth-value 1 (dex:get \"https://github.com/\"))) (multiple-value-bind (pix w h c) (nle::webp-decode (cl-base64:base64-string-to-usb8-array \"UklGRigAAABXRUJQVlA4TBsAAAAvX8kDAAdQraIUtP8BBWkbMPUvfzei/8n91y8A\")) (and (= w 2400) (= h 16) (= c 3) (= (length pix) (* w h c)) (find-if (lambda (o) (search \"$name/lib/libnodecode-webp.dylib\" (sb-alien::shared-object-namestring o))) sb-sys:*shared-objects*)))) 1 0)"
bare_out="$(printf '%s\n' "$bare_tls" | NODECODE_HOME="$HOME_SCRATCH" sandbox-exec -p "$bare_mac" "$dir/nodecode" trial 2>&1 || true)"
printf '%s\n' "$bare_out" | grep -q 'nodecode-trial-score 1' || { echo "$bare_out"; echo 'FAIL: with Homebrew hidden, the carried OpenSSL and roots do not verify https://github.com/' >&2; exit 1; }
echo 'ok: the carried OpenSSL and roots verify https://github.com/ with Homebrew hidden'

# Clean-room customer install gate: run install.sh itself against a local mirror
# of the just-built tarball with Homebrew prefixes hidden and a stock macOS PATH,
# then prove the installed binary reports --version, writes SQLite, and verifies
# HTTPS using the carried OpenSSL and roots.
bare_mirror="$run/bare-mirror"
bare_home="$run/bare-home"
bare_install="$run/bare-install"
bare_state="$run/bare-state"
mkdir -p "$bare_mirror" "$bare_home" "$bare_state"
printf '%s\n' "$label" > "$bare_mirror/stable-$arch-darwin"
cp "dist/$name.tar.gz" "dist/$name.tar.gz.sha256" "$bare_mirror/"
PATH=/usr/bin:/bin:/usr/sbin:/sbin HOME="$bare_home" NODECODE_HOME="$bare_install" \
  NODECODE_BASE_URL="file://$bare_mirror" \
  sandbox-exec -p "$bare_mac" /bin/sh "$sys/tools/install/install.sh" --no-modify-path \
  || { echo 'FAIL: install.sh failed with Homebrew hidden' >&2; exit 1; }
bare_installed="$bare_install/current/nodecode"
bare_installed_version="$(PATH=/usr/bin:/bin:/usr/sbin:/sbin HOME="$bare_home" sandbox-exec -p "$bare_mac" "$bare_installed" --version 2>&1 | tail -n 1)"
[ "$bare_installed_version" = "$version" ] || { echo "mac: installed binary with Homebrew hidden says '$bare_installed_version'" >&2; exit 1; }
echo "ok: install.sh laid out and ran $bare_installed_version with Homebrew hidden"
bare_db="$bare_state/bare.db"
bare_e2e="(let ((db (sqlite:connect \"$bare_db\"))) (unwind-protect (progn (sqlite:execute-non-query db \"create table t(x int)\") (sqlite:execute-non-query db \"insert into t values (42)\") (if (and (eql 42 (sqlite:execute-single db \"select x from t\")) (nlk::carried-roots) (find-if (lambda (o) (search \"$label/lib/libssl.3.dylib\" (sb-alien::shared-object-namestring o))) sb-sys:*shared-objects*) (eql 200 (nth-value 1 (dex:get \"https://github.com/\"))) (multiple-value-bind (pix w h c) (nle::webp-decode (cl-base64:base64-string-to-usb8-array \"UklGRigAAABXRUJQVlA4TBsAAAAvX8kDAAdQraIUtP8BBWkbMPUvfzei/8n91y8A\")) (and (= w 2400) (= h 16) (= c 3) (= (length pix) (* w h c)) (find-if (lambda (o) (search \"$label/lib/libnodecode-webp.dylib\" (sb-alien::shared-object-namestring o))) sb-sys:*shared-objects*)))) 1 0)) (sqlite:disconnect db)))"
bare_e2e_out="$(printf '%s\n' "$bare_e2e" | PATH=/usr/bin:/bin:/usr/sbin:/sbin HOME="$bare_home" NODECODE_HOME="$bare_state" sandbox-exec -p "$bare_mac" "$bare_installed" trial 2>&1 || true)"
printf '%s\n' "$bare_e2e_out" | grep -q 'nodecode-trial-score 1' || { echo "$bare_e2e_out"; echo 'FAIL: installed binary with Homebrew hidden failed SQLite + carried TLS check' >&2; exit 1; }
echo 'ok: install.sh binary writes SQLite and verifies https://github.com/ with Homebrew hidden'

step 'a headless serve'
store="$run/smoke/history.db"
mkdir -p "$(dirname "$store")"
slog="$run/serve.log"
NODECODE_HOME="$run/serve-home" "$dir/nodecode" serve --store "$store" >"$slog" 2>&1 &
pid=$!
port=''
for _ in $(seq 1 120); do
  sleep 0.5
  kill -0 "$pid" 2>/dev/null || break
  if [ -f "$store.owner" ]; then
    port="$(python3 -c 'import json,sys; print(json.load(open(sys.argv[1])).get("port") or "")' "$store.owner" 2>/dev/null || true)"
    [ -n "$port" ] && break
  fi
done
kill -0 "$pid" 2>/dev/null || { tail -n 40 "$slog"; echo 'mac: serve exited before publishing a port' >&2; exit 1; }
[ -n "$port" ] || { tail -n 40 "$slog"; kill "$pid"; echo 'mac: serve never published its port' >&2; exit 1; }
echo "serve published port $port"
kill "$pid"
sleep 2
if kill -0 "$pid" 2>/dev/null; then kill -9 "$pid"; echo 'mac: serve did not stop on SIGTERM' >&2; exit 1; fi
echo 'serve stopped'

step 'the release feed proof, awaited'
feed_rc=0
wait "$feed_pid" || feed_rc=$?
feed_pid=''
cat "$feed_log"
[ "$feed_rc" = 0 ] || { echo "mac: the feed proof failed (rc $feed_rc)" >&2; exit 1; }

sha="$(shasum -a 256 "dist/$name.tar.gz" | cut -d' ' -f1)"
printf '\nmacos-release-ok %s minos %s sha256 %s (%ss)\n' "$label" "$minos" "$sha" "$SECONDS"
