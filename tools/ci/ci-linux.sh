#!/usr/bin/env bash
# ci-linux.sh --- the Linux CI job: lint, the release build, the core suite.
#
# SPDX-License-Identifier: MIT
#
# Run from a checkout's root (the CI workflow runs it on the Linux runner; any
# Linux box with sbcl, just, git, curl, gcc and make does). Three steps, each
# timed; a red one fails the run. Once this revision's SBCL is built, the
# release build runs beside the suite rather than before it:
#
#   lint     `just lint': every .lisp and .asd of the organism's own code.
#   docs     docs-check.py: the pages nodecode.ai/docs renders from docs/ --
#            the nav, frontmatter, links and anchors, pictures, and every
#            source path a page names, so a code move that strands a page
#            fails here and not on the site. Seconds, once the cells are
#            pulled (the suite pulls them anyway).
#   install  install-test.sh: the installer against fake releases in scratch
#            homes -- the unit refresh, the pointer, the lock, a kept or
#            broken lay-out, the glibc floor, what it refuses, and the older
#            releases a link removes. Seconds, and nothing else runs it.
#   release  `just tarball HEAD OUT': pack.sh builds the committed revision the
#            way a release does -- the patched SBCL, quicklisp on the pinned
#            dist, the shipped cells, the gate that refuses an account's home
#            in the tree -- under NODECODE_BUILD_HOME, a root of CI's own that
#            keeps the SBCL build and quicklisp between runs. Never the release
#            root (/var/tmp/nodecode-build): a publish on the same box must not
#            share its caches with a CI run.
#   upgrade  upgrade-discord-proof.py on that tarball: a gateway of the stable
#            release, its Discord bot answering a loopback Discord, takes this
#            build while it serves, then a gateway of this build takes the
#            store over from an old one while an old process points the home's
#            cell links back into its release; the bot must answer after each.
#   suite    the core suite on that same SBCL and quicklisp, the shipped cells
#            pulled into the checkout: compiled once, then run as CI_SHARDS
#            (default 12) processes at once, shard I taking every test whose
#            place in the suite is I modulo the count (nodecode.test::run-shard),
#            each with its own NODECODE_HOME and a hard-linked copy of the
#            compiled cache. Every FAIL line is named, with its reasons, and
#            any one fails the run.
#
# CI_OUT, when set, keeps the tarball and suite.log there (the workflow uploads
# them); otherwise they go with the scratch directory.
set -euo pipefail
repo="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
cd "$repo"

build_home="${NODECODE_BUILD_HOME:-/var/tmp/nodecode-ci-build}"
case "$build_home" in
  /var/tmp/nodecode-build|/var/tmp/nodecode-build/*)
    echo "ci-linux: $build_home is the release build root; CI keeps its own" >&2; exit 1 ;;
esac
scratch="$(mktemp -d "${TMPDIR:-/tmp}/nodecode-ci.XXXXXX")"
trap 'rm -rf "$scratch"' EXIT
out="${CI_OUT:-$scratch/out}"
mkdir -p "$out"
out="$(cd "$out" && pwd)"

gh_actions="${GITHUB_ACTIONS:-}"
started=$SECONDS
step_start=$SECONDS
in_group=''
end_group() { if [ -n "$in_group" ]; then echo '::endgroup::'; in_group=''; fi; }
step() {
  end_group
  step_start=$SECONDS
  if [ -n "$gh_actions" ]; then echo "::group::$1"; in_group=1; else printf '\n== %s\n' "$1"; fi
}
times=()
done_step() { times+=("$1 $((SECONDS - step_start))s"); }

step lint
# The commit's own files, where `just lint' looks: cells a previous run
# pulled into cells/ are no revision of this repository.
# shellcheck disable=SC2046
just lint $(git ls-files -- nodecode.asd nodecode-perf.asd src test tools perf | grep -E '\.(lisp|asd)$' | LC_ALL=C sort)
done_step lint

step docs
tools/build/pull-cells.sh
python3 tools/check/docs-check.py
done_step docs

step install
sh tools/install/install-test.sh
done_step install

# The publisher's own checks, hermetic (no host, no network): which commit a
# release or a nightly builds, and what each publish moves and leaves alone.
# The perf gate's own handling of a run that hangs: killed whole, said, and
# measured again once (no SBCL, no perf).
step perf-gate
python3 tools/check/perf-gate-test.py
done_step perf-gate

step release
bash tools/release/release-test.sh
bash tools/build/compile-cells-test.sh
bash tools/build/pull-cells-test.sh
bash tools/release/pack-stage-test.sh
bash tools/release/pack-toolchain-test.sh
bash tools/release/pack-env-test.sh
bash tools/release/pack-cache-test.sh
bash tools/release/publish-test.sh
bash tools/release/publish-hub-test.sh
done_step release

# The release build and the suite run on one SBCL and quicklisp, whose cache
# key is this revision's build.sh and patches. When that SBCL is already built
# (every run but the first after a patch changes it) the release build runs
# beside the suite; when it is not, the release build runs first and builds it.
# Ensure the bundled libwebp sidecar is cached once before parallel release/suite runs.
webp_key="$(cat tools/build/webp/build.sh tools/build/webp/webp.c | sha256sum | cut -d' ' -f1)"
webp_root="$build_home/env/.cache/nodecode-webp/$webp_key"
if [ ! -s "$webp_root/lib/libnodecode-webp.so" ]; then
  step 'bundled libwebp sidecar'
  mkdir -p "$(dirname "$webp_root")"
  rm -rf "$webp_root.new"
  sh tools/build/webp/build.sh "$webp_root.new" "$scratch/webp-build"
  rm -rf "$webp_root"
  mv "$webp_root.new" "$webp_root"
  done_step webp
fi
export NODECODE_WEBP_LIBRARY="$webp_root/lib/libnodecode-webp.so"

key="$(cat tools/build/sbcl/build.sh tools/build/sbcl/patches/* | sha256sum | cut -d' ' -f1)"
sbcl_root="$build_home/env/.cache/nodecode-sbcl/$key"
ql_setup="$build_home/env/quicklisp/setup.lisp"
release_log="$out/release.log"
release_pid=''
if [ -x "$sbcl_root/bin/sbcl" ] && [ -f "$ql_setup" ]; then
  release_start=$SECONDS
  ( unset NODECODE_WEBP_LIBRARY; NODECODE_BUILD_HOME="$build_home" just tarball HEAD "$out"; r=$?
    echo "$((SECONDS - release_start))" > "$scratch/release.secs"; exit "$r" ) > "$release_log" 2>&1 &
  release_pid=$!
else
  step 'release build (pack.sh)'
  ( unset NODECODE_WEBP_LIBRARY; NODECODE_BUILD_HOME="$build_home" just tarball HEAD "$out" )
  done_step release
  [ -x "$sbcl_root/bin/sbcl" ] || { echo "ci-linux: no SBCL at $sbcl_root after the release build" >&2; exit 1; }
  [ -f "$ql_setup" ] || { echo "ci-linux: no quicklisp at $ql_setup after the release build" >&2; exit 1; }
fi

step 'core suite'
tools/build/pull-cells.sh
# The suite runs under the account's own HOME, and each shard's NODECODE_HOME
# sits inside it: the startup tests resolve the store from $HOME and expect
# the home under it, as on a person's box.
suite_home="$(mktemp -d "$HOME/.nodecode-ci-suite.XXXXXX")"
trap 'rm -rf "$scratch" "$suite_home"; [ -n "$release_pid" ] && kill "$release_pid" 2>/dev/null' EXIT
mkdir -p "$scratch/cache"
# Quicklisp comes in through an init file of the run's own, never the account's
# ~/.sbclrc; the worker tests' child SBCL loads the same quicklisp as its suite.
printf '(load "%s")\n' "$ql_setup" > "$scratch/sbclrc"
# The layer tests commit and merge with git: an account with no identity of its
# own (a CI account) gets one for this run only.
if ! git config user.email >/dev/null 2>&1; then
  export GIT_AUTHOR_NAME='nodecode CI' GIT_AUTHOR_EMAIL='ci@nodecode.invalid'
  export GIT_COMMITTER_NAME="$GIT_AUTHOR_NAME" GIT_COMMITTER_EMAIL="$GIT_AUTHOR_EMAIL"
fi
sbcl_run() {
  # sbcl_run XDG_CACHE_HOME FORM: one SBCL on the suite's SBCL
  # and quicklisp, from the root, with the system loaded and FORM evaluated.
  ( XDG_CACHE_HOME="$1" \
      PATH="$sbcl_root/bin:$PATH" SBCL_HOME="$sbcl_root/lib/sbcl" \
      timeout 5400 sbcl --dynamic-space-size 4096 --control-stack-size 64MB --noinform --non-interactive \
      --userinit "$scratch/sbclrc" --eval '(require :asdf)' --eval '(push (truename ".") asdf:*central-registry*)' \
      --eval '(asdf:load-system :nodecode/test)' --eval "$2" )
}
# One compile, then the shards: each loads the compiled suite from a cache of
# its own (hard links to the one compile), so no two processes share a cache
# or a home. Shard I of N runs every test whose place in the suite is I
# modulo N (nodecode.test::run-shard), the same split for a revision every
# time, so a red shard reruns alone with its two numbers.
shards="${CI_SHARDS:-12}"
log="$out/suite.log"
# No later component has been loaded to supply STICKY-PROFILE's helpers at
# first load. The explicit shard homes would skip that path entirely.
mkdir -p "$suite_home/compile/.nodecode/profiles/coder"
printf 'coder\n' > "$suite_home/compile/.nodecode/active-profile"
if ! (unset NODECODE_HOME; HOME="$suite_home/compile" sbcl_run "$scratch/cache" \
    '(assert (equal (nlk:home) (merge-pathnames ".nodecode/profiles/coder/" (user-homedir-pathname))))') > "$out/compile.log" 2>&1; then
  tail -40 "$out/compile.log"
  echo 'ci-linux: the suite did not compile' >&2
  exit 1
fi
done_step compile
step_start=$SECONDS
set +e
pids=()
for i in $(seq 0 $((shards - 1))); do
  mkdir -p "$suite_home/s$i/nodecode-home" "$scratch/cache-$i"
  cp -al "$scratch/cache/." "$scratch/cache-$i/"
  NODECODE_HOME="$suite_home/s$i/nodecode-home" sbcl_run "$scratch/cache-$i" \
    "(nodecode.test::run-shard $i $shards)" > "$out/shard-$i.log" 2>&1 &
  pids+=($!)
done
rc=0
for i in "${!pids[@]}"; do
  wait "${pids[$i]}"; r=$?
  [ "$r" != 0 ] && rc=$r && echo "ci-linux: shard $i of $shards exited $r"
done
set -e
cat "$out"/shard-*.log > "$log"
passed="$(grep -c '^pass ' "$log" || true)"
failed="$(grep -c '^FAIL ' "$log" || true)"
grep -h ' tests, [0-9]* failed$' "$out"/shard-*.log || true
done_step "suite ($shards shards)"
end_group

if [ -n "$release_pid" ]; then
  step 'release build (pack.sh, beside the suite)'
  set +e
  wait "$release_pid"; release_rc=$?
  release_pid=''
  set -e
  cat "$release_log"
  times+=("release $(cat "$scratch/release.secs" 2>/dev/null || echo '?')s (beside the suite)")
  end_group
  if [ "$release_rc" != 0 ]; then
    echo "ci-linux: the release build failed ($release_rc)" >&2
    exit "$release_rc"
  fi
fi

# What a person's bot meets at an update. It needs this revision's tarball,
# so it runs once the release build is done. A proof that cannot run (exit 2:
# the stable release could not be fetched, say) is a warning, never a pass.
step 'upgrade with a Discord bot (upgrade-discord-proof.py)'
proof_rc=0
tarball="$(ls "$out"/nodecode-"$(git rev-parse --short=9 HEAD)"-*-linux.tar.gz 2>/dev/null | head -1)"
if [ -z "$tarball" ]; then
  echo "ci-linux: no tarball of HEAD in $out for the upgrade proof" >&2
  proof_rc=1
else
  set +e
  python3 tools/qa/upgrade-discord-proof.py "$tarball"
  proof_rc=$?
  set -e
fi
done_step upgrade
end_group
if [ "$proof_rc" = 2 ]; then
  msg='the Discord upgrade proof could not run (exit 2); see its output above'
  if [ -n "$gh_actions" ]; then echo "::warning title=upgrade proof::$msg"; else echo "ci-linux: $msg" >&2; fi
fi

printf '\nsuite: %s passed, %s failed (worst shard exit %s); log %s\n' "$passed" "$failed" "$rc" "$log"
if [ "$failed" != 0 ]; then
  # Each FAIL line and the reasons indented under it.
  awk '/^FAIL /{p=1; print; next} p && /^       /{print; next} {p=0}' "$log"
  if [ -n "$gh_actions" ]; then
    grep '^FAIL ' "$log" | sed 's/^FAIL /::error title=test failed::/'
  fi
fi
printf 'time: %s, total %ss\n' "${times[*]}" "$((SECONDS - started))"
if [ "$rc" != 0 ] || [ "$failed" != 0 ] || [ "$passed" = 0 ]; then
  [ "$passed" = 0 ] && tail -40 "$log"
  exit 1
fi
if [ "$proof_rc" = 1 ]; then
  echo 'ci-linux: the Discord bot did not keep answering through the upgrade (upgrade-discord-proof.py)' >&2
  exit 1
fi
echo 'ci-linux: green'
