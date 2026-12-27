#!/usr/bin/env bash
# release-test.sh --- hermetic checks of the Release workflow's scripts.
#
# release-check.sh releases a tag only when nodecode.asd declares its
# version and main carries its commit. release-publish.sh's rehearsal takes
# the four archives only with their sidecars and nothing else beside them,
# packs the Windows tar.zst, reaches the publish host only through a config of
# its own run, and leaves no credential behind. No network and no real host:
# ssh and gh are fakes, the site repository a local one.
set -euo pipefail

here="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
repo="$(cd "$here/../.." && pwd)"
root="$(mktemp -d)"
trap 'rm -rf "$root"' EXIT
fail() { echo "release-test: $1" >&2; exit 1; }
say() { printf 'release-test: %s\n' "$1"; }
git_c() { git -c user.name=release-test -c user.email=release-test@invalid "$@"; }

# --- a repository with an origin, as a runner's checkout has ------------------
origin="$root/origin.git"
work="$root/work"
git init -q --bare "$origin"
git init -q -b main "$work"
mkdir -p "$work/tools/release"
printf '%s\n' '(defsystem "nodecode"' '  :version "1.2.3")' > "$work/nodecode.asd"
git_c -C "$work" add -A
git_c -C "$work" commit -qm one
git -C "$work" remote add origin "$origin"
git -C "$work" push -q origin main
for f in layout.sh platforms.sh release-check.sh release-publish.sh publish-config.sh pack-windows-zst.sh; do
  cp "$repo/tools/release/$f" "$work/tools/release/$f"
done
label="$(git -C "$work" rev-parse --short=9 HEAD)"

# --- the tarball's README names the glibc floor the build is held to -----------
# pack.sh refuses a Linux image importing glibc above its floor and install.sh
# refuses a box below it, so README.txt, the first thing a tarball's reader
# meets, has to say the same number. 0.1.14's said 2.38 while its binary
# needed 2.34: Ubuntu 22.04 and Debian 12 were told the build would not run
# there at all, and it does.
pack_floor="$(sed -n 's/^glibc_floor=\([0-9][0-9.]*\)$/\1/p' "$repo/tools/release/pack.sh")"
[ -n "$pack_floor" ] || fail 'pack.sh names no glibc_floor'
readme_floor="$(sed -n 's/.*glibc must be \([0-9][0-9.]*\) or newer.*/\1/p' "$repo/tools/release/README.alpha.txt")"
[ "$readme_floor" = "$pack_floor" ] \
  || fail "README.alpha.txt names glibc ${readme_floor:-no floor}, but pack.sh holds the build to $pack_floor"
install_floor="$(sed -n 's/.*nodecode needs \([0-9][0-9.]*\) or newer.*/\1/p' "$repo/tools/install/install.sh")"
[ "$install_floor" = "$pack_floor" ] \
  || fail "install.sh names glibc ${install_floor:-no floor}, but pack.sh holds the build to $pack_floor"
grep -qF "[ \"\$minor\" -lt ${pack_floor#*.} ]" "$repo/tools/install/install.sh" \
  || fail "install.sh's gate compares against another minor than ${pack_floor#*.}"
say "README.txt, install.sh and pack.sh name one glibc floor, $pack_floor"

# --- one macOS floor per Mac -----------------------------------------------------
# A Mac build starts on its floor and later -- macOS 11 on Apple Silicon, 10.15
# on Intel. sbcl/build.sh builds the SBCL runtime and openssl/build.sh the
# OpenSSL the release carries for that floor, pack.sh and mac-build.sh refuse
# a binary needing more, install.sh refuses a Mac below it, and README.txt
# tells the reader: every one of them names the same two numbers.
# floor_in FILE ARM VAR: what VAR is set to in FILE's `case' arm ARM.
floor_in() {
  awk -v arm="$2)" -v var="$3" '$1 == arm { on = 1 }
    on { for (i = 1; i <= NF; i++) if (index($i, var "=") == 1) { print substr($i, length(var) + 2); exit } }
    on && /;;/ { on = 0 }' "$1"
}
major_minor() { case "$1" in *.*) echo "$1" ;; ?*) echo "$1.0" ;; esac; }
for cpu in arm64 x86_64; do
  case "$cpu" in arm64) build_arm='*' ;; *) build_arm=x86_64 ;; esac
  floors=''
  for spec in "tools/release/pack.sh $cpu floor" "tools/release/mac-build.sh $cpu floor" \
              "tools/build/sbcl/build.sh $build_arm floor" "tools/build/openssl/build.sh $cpu floor" \
              "tools/install/install.sh $cpu macos_floor"; do
    read -r file arm var <<<"$spec"
    value="$(floor_in "$repo/$file" "$arm" "$var")"
    [ -n "$value" ] || fail "$file names no macOS floor for $cpu"
    floors="$floors $(major_minor "$value")"
  done
  # shellcheck disable=SC2086 # one word per file
  set -- $floors
  for f; do [ "$f" = "$1" ] || fail "the $cpu macOS floor is not one number:$floors (pack.sh, mac-build.sh, sbcl/build.sh, openssl/build.sh, install.sh)"; done
  floor="$1"
  readme_floor="${floor%.0}"
  case "$cpu" in
    arm64) grep -qF "Apple Silicon, macOS $readme_floor or newer" "$repo/tools/release/README.alpha.txt" ;;
    x86_64) grep -qF "Intel, macOS $readme_floor or newer" "$repo/tools/release/README.alpha.txt" ;;
  esac || fail "README.alpha.txt does not name the $cpu floor, macOS $readme_floor"
  say "the $cpu Mac build starts on macOS $floor, in every file that says so"
done

# The OpenSSL a Mac release carries: the image is built against the prefix
# mac-build.sh exports, pack.sh refuses a Mac build without it and copies what
# tools/build/openssl/build.sh installs into lib/, and install.sh asks a Mac
# for no Homebrew library.
setting=NODECODE_BUILD_MAC_OPENSSL
grep -qF "\"$setting\"" "$repo/src/lib/openssl.lisp" || fail "src/lib/openssl.lisp does not read $setting"
grep -q "^export $setting=" "$repo/tools/release/mac-build.sh" || fail "mac-build.sh does not export $setting"
grep -qF "\${$setting:-}" "$repo/tools/release/pack.sh" || fail "pack.sh does not read $setting"
for file in lib/libcrypto.3.dylib lib/libssl.3.dylib cert.pem; do
  grep -qF "$file" "$repo/tools/release/pack.sh" || fail "pack.sh does not carry $file"
done
if grep -n -E '(^|[^[:alnum:]])brew (re)?install|opt/(openssl@3|zstd)' "$repo/tools/install/install.sh"; then
  fail 'install.sh still asks a Mac for a Homebrew library'
fi
# shellcheck disable=SC2016 # literal text in mac-build.sh
grep -qF 'sandbox-exec -p "$bare_mac" /bin/sh "$sys/tools/install/install.sh"' "$repo/tools/release/mac-build.sh" \
  || fail 'mac-build.sh does not run install.sh inside the Homebrew-hidden sandbox'
say "a Mac release carries the OpenSSL the image was built against, install.sh asks for no Homebrew library, and mac-build.sh gates install.sh with Homebrew hidden"

# The deployment target clang is handed is that floor as major.minor: 11.0 on
# Apple Silicon, 10.15 on Intel (a floor that names its minor is one already;
# a bare major gains .0). build.sh's and pack.sh's own Darwin blocks, run with
# a fake uname. (Their text is matched and run as it is written: its $ is
# meant literally, so the quotes below are single.)
# shellcheck disable=SC2016
darwin_block() { awk -v start="$2" '$0 == start { on = 1 } on { print } on && /^fi$/ { exit }' "$1"; }
# shellcheck disable=SC2016
sbcl_block="$(darwin_block "$repo/tools/build/sbcl/build.sh" 'if [ "$(uname -s)" = Darwin ]; then')"
# shellcheck disable=SC2016
pack_block="$(darwin_block "$repo/tools/release/pack.sh" 'if [ "$os" = darwin ]; then')"
[ -n "$sbcl_block" ] && [ -n "$pack_block" ] || fail 'build.sh or pack.sh has no Darwin block that sets the floor'
mkdir -p "$root/uname-bin"
# shellcheck disable=SC2016
printf '#!/bin/sh\ncase "$1" in -s) echo Darwin ;; -m) echo "$RELEASE_TEST_CPU" ;; esac\n' > "$root/uname-bin/uname"
chmod 0755 "$root/uname-bin/uname"
# shellcheck disable=SC2016
for want in 'sbcl arm64 - 11 11.0' 'sbcl x86_64 - 10.15 10.15' 'sbcl arm64 14 14 14.0' 'sbcl x86_64 10.13 10.13 10.13' \
            'pack arm64 - 11 11.0' 'pack x86_64 - 10.15 10.15'; do
  read -r script cpu preset min target <<<"$want"
  if [ "$script" = sbcl ]; then
    got="$(env -i PATH="$root/uname-bin:/usr/bin:/bin" RELEASE_TEST_CPU="$cpu" \
      sh -c "[ -z \"\$1\" ] || SBCL_MACOSX_VERSION_MIN=\$1; $sbcl_block"'
      printf "%s %s\n" "$SBCL_MACOSX_VERSION_MIN" "$MACOSX_DEPLOYMENT_TARGET"' sh "${preset#-}")"
  else
    got="$(env -i PATH="$root/uname-bin:/usr/bin:/bin" bash -c "os=darwin arch=$cpu; $pack_block"'
      printf "%s %s\n" "$floor" "$MACOSX_DEPLOYMENT_TARGET"')"
  fi
  [ "$got" = "$min $target" ] || fail "$script on $cpu (SBCL_MACOSX_VERSION_MIN $preset): floor and target are '$got', not '$min $target'"
done
say 'build.sh and pack.sh hand clang 11.0 on Apple Silicon and 10.15 on Intel'

# minos is read as major.minor: the major alone took an Intel floor of 10.15
# for 10, and would pass a binary that needs 10.16 or refuse 10.15 itself.
# pack.sh and mac-build.sh hold the same reading, word for word.
minos_fn="$(sed -n '/^minos_within() {$/,/^}$/p' "$repo/tools/release/pack.sh")"
[ -n "$minos_fn" ] || fail 'pack.sh defines no minos_within'
[ "$minos_fn" = "$(sed -n '/^minos_within() {$/,/^}$/p' "$repo/tools/release/mac-build.sh")" ] \
  || fail 'pack.sh and mac-build.sh read a minos two ways'
eval "$minos_fn"
for pair in '10.15 10.15' '11.0 11' '11 11' '10.14 10.15' '10.15.7 10.15' '10.15 11' '9.0 10.15'; do
  read -r m f <<<"$pair"
  minos_within "$m" "$f" || fail "minos $m is refused under a floor of $f"
done
for pair in '11.0 10.15' '10.16 10.15' '12.0 11' '15.0 11' '26.0 11' 'x 11' '11.x 11'; do
  read -r m f <<<"$pair"
  if minos_within "$m" "$f"; then fail "minos $m passes a floor of $f"; fi
done
if minos_within '' 11; then fail 'a minos vtool never printed passes the floor'; fi
say 'a minos is held to its floor as major.minor: 10.15 within 10.15 and 11.0 within 11, 11.0 on Intel and 12.0 on arm64 not'

# --- pack-macos.sh: which Mac an arm asks, and what that Mac must be -------------
# A call with REV and OUT alone is the Apple Silicon arm it always was; --arch
# x86_64 (or NODECODE_MACOS_ARCH) is the Intel Mac's, its host the setting of
# its own. A Mac that answers as the other kind is refused before anything is
# sent. The fake ssh answers uname as told and refuses everything after it,
# so a Mac that passes stops at the lock.
mkdir -p "$root/mac-bin" "$root/mac-out"
cat > "$root/mac-bin/ssh" <<'EOF'
#!/bin/sh
while [ "$#" -gt 0 ]; do
  case "$1" in -o) shift 2 ;; -*) shift ;; *) break ;; esac
done
printf '%s | %s\n' "$1" "$2" >> "$RELEASE_TEST_MAC_SSH"
[ "$2" = 'uname -sm' ] || exit 1
printf '%s\n' "$RELEASE_TEST_UNAME"
EOF
chmod 0755 "$root/mac-bin/ssh"
: > "$root/no-publish-config"
mac_pack() { # NAME VAR=VALUE... -- ARG...
  local name="$1"; shift
  local vars=()
  while [ "$1" != -- ]; do vars+=("$1"); shift; done
  shift
  : > "$root/mac-ssh-$name"
  env -u NODECODE_MACOS_HOST -u NODECODE_MACOS_INTEL_HOST -u NODECODE_MACOS_ARCH -u NODECODE_MACOS_BUILD_DIR PATH="$root/mac-bin:$PATH" \
    NODECODE_PUBLISH_CONFIG="$root/no-publish-config" RELEASE_TEST_MAC_SSH="$root/mac-ssh-$name" "${vars[@]}" \
    bash "$repo/tools/release/pack-macos.sh" "$@" > "$root/mac-out-$name" 2>&1
}
if mac_pack arm NODECODE_MACOS_HOST=arm-mac NODECODE_MACOS_INTEL_HOST=intel-mac RELEASE_TEST_UNAME='Darwin x86_64' -- HEAD "$root/mac-out"; then
  fail 'the Apple Silicon arm took an Intel Mac'
fi
grep -q 'pack-macos: arm-mac is Darwin x86_64, not an Apple Silicon Mac' "$root/mac-out-arm" || fail "the Intel Mac was not refused by name: $(cat "$root/mac-out-arm")"
[ "$(cat "$root/mac-ssh-arm")" = 'arm-mac | uname -sm' ] || fail "the Apple Silicon arm asked more than its Mac's uname: $(cat "$root/mac-ssh-arm")"
for how in '--arch x86_64' '--arch=x86_64' 'NODECODE_MACOS_ARCH=x86_64 --'; do
  # shellcheck disable=SC2086 # HOW is its words
  case "$how" in
    --arch*) set -- NODECODE_MACOS_HOST=arm-mac NODECODE_MACOS_INTEL_HOST=intel-mac -- $how ;;
    *) set -- NODECODE_MACOS_HOST=arm-mac NODECODE_MACOS_INTEL_HOST=intel-mac $how ;;
  esac
  if mac_pack intel-wrong RELEASE_TEST_UNAME='Darwin arm64' "$@" HEAD "$root/mac-out"; then fail "the Intel arm ($how) took an Apple Silicon Mac"; fi
  grep -q 'pack-macos: intel-mac is Darwin arm64, not an Intel Mac' "$root/mac-out-intel-wrong" \
    || fail "the Apple Silicon Mac was not refused by name ($how): $(cat "$root/mac-out-intel-wrong")"
  if mac_pack intel RELEASE_TEST_UNAME='Darwin x86_64' "$@" HEAD "$root/mac-out"; then fail "the Intel arm ($how) went past a lock it never took"; fi
  grep -q 'pack-macos: taking /Users/Shared/nodecode-build/.lock on intel-mac failed' "$root/mac-out-intel" \
    || fail "the Intel arm ($how) did not reach the Intel Mac's lock: $(cat "$root/mac-out-intel")"
  ! grep -q arm-mac "$root/mac-ssh-intel" || fail "the Intel arm ($how) asked the Apple Silicon Mac: $(cat "$root/mac-ssh-intel")"
done
if mac_pack intel-unset NODECODE_MACOS_HOST=arm-mac RELEASE_TEST_UNAME='Darwin x86_64' -- --arch x86_64 HEAD "$root/mac-out"; then
  fail 'the Intel arm ran with no NODECODE_MACOS_INTEL_HOST'
fi
grep -q 'NODECODE_MACOS_INTEL_HOST is not set' "$root/mac-out-intel-unset" || fail "the missing Intel host was not named: $(cat "$root/mac-out-intel-unset")"
[ ! -s "$root/mac-ssh-intel-unset" ] || fail "the Intel arm with no host reached one: $(cat "$root/mac-ssh-intel-unset")"
rc=0; mac_pack ppc NODECODE_MACOS_HOST=arm-mac -- --arch ppc HEAD "$root/mac-out" || rc=$?
{ [ "$rc" = 2 ] && grep -q "the arch is arm64 or x86_64, not 'ppc'" "$root/mac-out-ppc"; } || fail "an unknown arch was not refused (rc $rc): $(cat "$root/mac-out-ppc")"
[ -z "$(ls -A "$root/mac-out")" ] || fail "a refused Mac arm left files behind: $(ls -A "$root/mac-out")"
say 'pack-macos.sh asks NODECODE_MACOS_HOST for Apple Silicon by default and NODECODE_MACOS_INTEL_HOST for --arch x86_64, and refuses the other kind of Mac'

# --- every script a workflow runs by path is executable in git -----------------
# 2522703 rewrote release-publish.sh 0644 and the next run's Publish answered
# `Permission denied' (exit 126) before a line of it ran. CI's jobs run theirs
# the same way (tools/ci/ci-macos-intel.sh among them), and so do the scripts
# that run one another by path: ci-macos-intel.sh runs ci-macos.sh, which runs
# pack-macos.sh; `just tarball' runs pack.sh; release-publish.sh runs
# publish.sh and pack-windows-zst.sh.
for workflow in release.yml ci.yml; do
  scripts="$(grep -o -E '(^|[ "])tools/[a-z0-9/-]+\.sh' "$repo/.github/workflows/$workflow" | tr -d ' "' | sort -u)"
  [ -n "$scripts" ] || fail "$workflow runs no script by path, which this check no longer reads"
  for script in $scripts; do
    script_mode="$(git -C "$repo" ls-files -s -- "$script" | cut -d' ' -f1)"
    [ "$script_mode" = 100755 ] || fail "$script is ${script_mode:-not} in git; $workflow runs it by path"
  done
done
for script in tools/ci/ci-macos.sh tools/ci/ci-macos-intel.sh tools/release/pack-macos.sh \
              tools/release/pack.sh tools/release/publish.sh tools/release/pack-windows-zst.sh; do
  script_mode="$(git -C "$repo" ls-files -s -- "$script" | cut -d' ' -f1)"
  [ "$script_mode" = 100755 ] || fail "$script is ${script_mode:-not} in git; it is run by path"
done
say 'every script a workflow or another script runs by path is executable in git'

# --- snap: one Linux archive, and no channel for a rehearsal -------------------
(
  mkdir "$root/snap"
  cd "$root/snap"
  name="nodecode-$label-x86_64-linux"
  mkdir -p "$name/src/cells"
  touch "$name/src/nodecode.asd" "$name/README.txt" "$name/install.sh"
  printf 'binary with appended core\n' > "$name/nodecode"
  chmod +x "$name/nodecode"
  tar -czf "$name.tar.gz" "$name"
  sha256sum "$name.tar.gz" > "$name.tar.gz.sha256"
  stage() { "$here/snap-stage.sh" "$1" 1.2.3 "$label" . "$1"; }
  for snap_mode in publish nightly rehearse; do
    case $snap_mode in
      publish)  channel=stable; version=1.2.3 ;;
      nightly)  channel=edge;   version=1.2.3+$label ;;
      rehearse) channel='';     version=1.2.3 ;;
    esac
    stage "$snap_mode" > actual
    printf 'channel=%s\nversion=%s\n' "$channel" "$version" | cmp - actual
    grep -Fxq "version: \"$version\"" "$snap_mode/snap/snapcraft.yaml"
    grep -Fxq 'confinement: strict' "$snap_mode/snap/snapcraft.yaml"
    test -x "$snap_mode/snap/local/nodecode-wrapper"
    cmp "$name/nodecode" "$snap_mode/payload/nodecode"
    test ! -e "$snap_mode/payload/install.sh"
  done
  if stage unknown 2>/dev/null; then fail 'unknown snap mode accepted'; fi
  echo changed >> "$name.tar.gz"
  if "$here/snap-stage.sh" publish 1.2.3 "$label" . corrupt >/dev/null 2>&1; then
    fail 'snap staged from a corrupt archive'
  fi
)
say 'snap uses the checked Linux tarball, stable for tags, edge for nightlies and no upload for rehearsals'

# --- release-check.sh -----------------------------------------------------------
# No real host is ever read: a pointer read goes to the .invalid host, or to
# the stub curl the later checks put on PATH.
check() { (cd "$work" && env NODECODE_RELEASE_BASE_URL=https://release-test.invalid "$@" bash tools/release/release-check.sh) > "$root/check-out" 2>&1; }
check GITHUB_REF_TYPE=tag GITHUB_REF_NAME=v1.2.3 GITHUB_OUTPUT="$root/gh-output" \
  || fail "a matching tag on main was refused: $(cat "$root/check-out")"
grep -qx 'version=1.2.3' "$root/gh-output" || fail 'the version was not written for the workflow'
grep -qx "label=$label" "$root/gh-output" || fail 'the nine-digit label was not written for the workflow'
say 'a tag that matches the asd, on main, is released'

if check GITHUB_REF_TYPE=tag GITHUB_REF_NAME=v1.2.4; then fail 'a tag the asd does not declare was released'; fi
grep -q 'v1.2.4 names .*whose nodecode.asd declares 1.2.3' "$root/check-out" \
  || fail "the disagreeing tag was not named: $(cat "$root/check-out")"
say 'a tag the asd does not declare is refused'

git -C "$work" checkout -q -b side
echo side > "$work/side"
git_c -C "$work" add side
git_c -C "$work" commit -qm side
if check GITHUB_REF_TYPE=tag GITHUB_REF_NAME=v1.2.3; then fail 'a commit main does not carry was released'; fi
grep -q 'is not on main' "$root/check-out" || fail "the off-main commit was not named: $(cat "$root/check-out")"
git -C "$work" checkout -q main
say 'a commit main does not carry is refused'

check || fail "a run by hand on main was refused: $(cat "$root/check-out")"
say 'a run by hand needs no tag'

# --- pack-windows-zst.sh: one zip, one tar.zst ----------------------------------------
# A publish that uploads and then fails is re-run, and the re-run packs the
# Windows tar.zst again: the host already holds the first pack under that name,
# and a published name keeps its bytes, so the second pack must be the first.
packdir="$root/pack"
mkdir -p "$packdir/one" "$packdir/two"
python3 - "$packdir/one/nodecode-$label-x86_64-windows.zip" <<'PY'
import sys, zipfile
with zipfile.ZipFile(sys.argv[1], 'w') as z:
    z.writestr('nodecode/nodecode.exe', b'MZ' + bytes(range(256)) * 64)
    z.writestr('nodecode\\lib\\zstd.dll', b'dll' * 1000)
    z.writestr('nodecode/README.txt', b'read me\n')
PY
cp "$packdir/one/nodecode-$label-x86_64-windows.zip" "$packdir/two/"
bash "$work/tools/release/pack-windows-zst.sh" --here "$packdir/one/nodecode-$label-x86_64-windows.zip" > "$root/pack-out" 2>&1 \
  || fail "the first pack failed: $(cat "$root/pack-out")"
sleep 1.1
(umask 0077 && bash "$work/tools/release/pack-windows-zst.sh" --here "$packdir/two/nodecode-$label-x86_64-windows.zip") > "$root/pack-out" 2>&1 \
  || fail "the second pack failed: $(cat "$root/pack-out")"
[ "$(cut -d' ' -f1 < "$packdir/one/nodecode-$label-x86_64-windows.tar.zst.sha256")" = \
  "$(cut -d' ' -f1 < "$packdir/two/nodecode-$label-x86_64-windows.tar.zst.sha256")" ] \
  || fail 'the same zip packed twice gave two tar.zst bodies'
say 'the same zip packs to the same tar.zst, a second later and under another umask'

# --- release-publish.sh rehearse ---------------------------------------------------
site="$root/site.git"
git init -q --bare "$site"
git -C "$work" push -q "$site" main
mkdir -p "$root/bin" "$root/runner-temp"
cat > "$root/bin/gh" <<'EOF'
#!/bin/sh
case "$*" in
  'api meta '*) echo 'github.com ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAItest' ;;
  'api repos/test/nodecode/releases '*) echo 0 ;;
  *) echo "gh: unexpected $*" >&2; exit 1 ;;
esac
EOF
# The fake ssh keeps what it was given: the config it was pointed at, and the
# mode of every key that config names.
cat > "$root/bin/ssh" <<'EOF'
#!/bin/sh
printf '%s\n' "$*" >> "$RELEASE_TEST_SSH"
[ "$1" = -F ] || { echo 'ssh: no -F' >&2; exit 1; }
cp "$2" "$RELEASE_TEST_SSH.config"
for key in $(sed -n 's/^ *IdentityFile //p' "$2"); do stat -c '%a %n' "$key" >> "$RELEASE_TEST_SSH.modes"; done
exit "${RELEASE_TEST_SSH_EXIT:-0}"
EOF
chmod 0755 "$root/bin"/*

dist="$root/dist"
make_dist() {
  rm -rf "$dist"
  mkdir -p "$dist"
  printf 'linux tarball\n' > "$dist/nodecode-$label-x86_64-linux.tar.gz"
  printf 'mac tarball\n' > "$dist/nodecode-$label-arm64-darwin.tar.gz"
  printf 'intel mac tarball\n' > "$dist/nodecode-$label-x86_64-darwin.tar.gz"
  python3 - "$dist/nodecode-$label-x86_64-windows.zip" <<'PY'
import sys, zipfile
with zipfile.ZipFile(sys.argv[1], 'w') as z:
    z.writestr('nodecode\\nodecode.exe', b'MZ' + b'\0' * 64)
    z.writestr('nodecode/README.txt', b'hello\n')
PY
  for f in "$dist"/nodecode-*; do (cd "$dist" && sha256sum "$(basename "$f")" > "$(basename "$f").sha256"); done
}
rehearse() {
  : > "$root/ssh"
  rm -f "$root/ssh.config" "$root/ssh.modes"
  (cd "$work" && env PATH="$root/bin:$PATH" RUNNER_TEMP="$root/runner-temp" RELEASE_TEST_SSH="$root/ssh" \
    PUBLISH_ENV="$(printf '%s\n' NODECODE_PUBLISH_HOST=pubhost NODECODE_PUBLISH_REMOTE_DIR=dl \
      NODECODE_PUBLISH_WEB_CONTAINER=web NODECODE_PUBLISH_SITE_REMOTE="$site" NODECODE_PUBLISH_GITHUB_REPO=test/nodecode)" \
    PUBLISH_SSH_CONFIG="$(printf '%s\n' 'Host pubhost' '  HostName pub.invalid' '  User pub')" \
    PUBLISH_SSH_KEY='host key' PUBLISH_KNOWN_HOSTS='pub.invalid ssh-ed25519 AAAAtest' \
    SITE_DEPLOY_KEY='site key' GH_TOKEN=token "$@" \
    bash tools/release/release-publish.sh "${mode:-rehearse}" "$dist") > "$root/rehearse-out" 2>&1
}

make_dist
rehearse || fail "the rehearsal failed: $(cat "$root/rehearse-out")"
grep -q "^release-rehearsal-ok $label: all four archives" "$root/rehearse-out" || fail "the rehearsal did not say it passed: $(cat "$root/rehearse-out")"
grep -q "^release: nodecode-$label-x86_64-darwin.tar.gz " "$root/rehearse-out" || fail 'the rehearsal did not check the Intel Mac tarball'
[ -s "$dist/nodecode-$label-x86_64-windows.tar.zst" ] && [ -s "$dist/nodecode-$label-x86_64-windows.tar.zst.sha256" ] \
  || fail 'the Windows tar.zst and its sidecar were not packed beside the zip'
grep -q "^-F .*/ssh_config pubhost test -d 'dl'" "$root/ssh" || fail "the host was not reached through the run's config: $(cat "$root/ssh")"
grep -qx 'Host pubhost' "$root/ssh.config" || fail 'the host block was not in the config'
grep -q '^  StrictHostKeyChecking yes' "$root/ssh.config" || fail 'the config does not pin host keys'
[ "$(grep -c '^600 ' "$root/ssh.modes")" = 2 ] || fail "a key was not owner-only: $(cat "$root/ssh.modes")"
[ -z "$(ls -A "$root/runner-temp")" ] || fail "the credentials outlived the run: $(ls -A "$root/runner-temp")"
say 'the rehearsal checks the archives, packs the tar.zst, reaches the host by its own config, and clears its keys'

make_dist
rm "$dist/nodecode-$label-arm64-darwin.tar.gz.sha256"
if rehearse; then fail 'an archive without its sidecar was taken'; fi
grep -q "nodecode-$label-arm64-darwin.tar.gz or its sidecar did not arrive" "$root/rehearse-out" || fail "the missing sidecar was not named: $(cat "$root/rehearse-out")"
# The Intel Mac's tarball arrives like every other, held or not: a held
# platform's job still builds it, and only publish.sh leaves it out.
make_dist
rm "$dist/nodecode-$label-x86_64-darwin.tar.gz.sha256"
if rehearse; then fail 'an Intel Mac archive without its sidecar was taken'; fi
grep -q "nodecode-$label-x86_64-darwin.tar.gz or its sidecar did not arrive" "$root/rehearse-out" || fail "the missing Intel sidecar was not named: $(cat "$root/rehearse-out")"
make_dist
rm "$dist/nodecode-$label-x86_64-darwin.tar.gz" "$dist/nodecode-$label-x86_64-darwin.tar.gz.sha256"
if rehearse NODECODE_PUBLISH_SKIP_MACOS_INTEL=1; then fail 'a held Intel Mac stood in for its archive'; fi
grep -q "nodecode-$label-x86_64-darwin.tar.gz or its sidecar did not arrive" "$root/rehearse-out" || fail "the missing Intel archive was not named: $(cat "$root/rehearse-out")"
make_dist
printf 'other\n' > "$dist/nodecode-$label-x86_64-linux.tar.gz"
if rehearse; then fail 'an archive that disagrees with its sidecar was taken'; fi
grep -q 'does not match its sidecar' "$root/rehearse-out" || fail "the mismatch was not named: $(cat "$root/rehearse-out")"
make_dist
printf 'x\n' > "$dist/nodecode-aaaaaaaaa-x86_64-linux.tar.gz"
if rehearse; then fail 'an archive of another label was taken'; fi
grep -q 'holds what no build job of' "$root/rehearse-out" || fail "the stray archive was not named: $(cat "$root/rehearse-out")"
make_dist
if rehearse SITE_DEPLOY_KEY=; then fail 'a rehearsal ran without a secret'; fi
grep -q 'SITE_DEPLOY_KEY is empty' "$root/rehearse-out" || fail "the missing secret was not named: $(cat "$root/rehearse-out")"
make_dist
if rehearse RELEASE_TEST_SSH_EXIT=1; then fail 'a host that does not answer passed the rehearsal'; fi
[ -z "$(ls -A "$root/runner-temp")" ] || fail 'a failed rehearsal left its credentials behind'

# --- release-publish.sh publish: the installer mirror commits in the run --------
# v0.1.3 (2026-10-28) was the first tag whose installers changed, and its
# publish died at the mirror: no NODECODE_GIT_COMMIT_HELPER in the run. The
# publish here is the real mirror-installers.sh against the local site.
cp "$repo/tools/release/mirror-installers.sh" "$work/tools/release/mirror-installers.sh"
cat > "$work/tools/release/publish.sh" <<'EOF'
#!/usr/bin/env bash
# A publish.sh of nothing but the installer mirror, the step the helper serves.
set -euo pipefail
. tools/release/publish-config.sh
d="$(mktemp -d)"
printf 'echo sh installer\n' > "$d/install.sh"
printf 'Write-Host ps1 installer\n' > "$d/install.ps1"
bash tools/release/mirror-installers.sh "$(publish_setting NODECODE_PUBLISH_SITE_REMOTE)" main \
  "$d/install.sh" "$d/install.ps1" 'release: test installers'
EOF
chmod 0755 "$work/tools/release/publish.sh"
make_dist
mode=publish rehearse || fail "a publish whose installers changed did not mirror them: $(cat "$root/rehearse-out")"
[ "$(git -C "$site" show main:web/public/install.ps1)" = 'Write-Host ps1 installer' ] \
  || fail 'the site main does not carry the new install.ps1'
[ "$(git -C "$site" log -1 --format=%s main)" = 'release: test installers' ] \
  || fail "the site's commit is not the mirror's: $(git -C "$site" log -1 --format=%s main)"
[ "$(git -C "$site" show --name-only --format= main | sort | tr '\n' ' ')" = 'web/public/install.ps1 web/public/install.sh ' ] \
  || fail 'the mirror commit carries more than the two installers'
[ -z "$(ls -A "$root/runner-temp")" ] || fail 'a publish left its credentials behind'
say 'a publish commits the changed installers to the site through the run helper'
say 'a missing or wrong archive, a missing secret, or a silent host stops it, and no key is left'

# --- release-publish.sh nightly: publish.sh on the nightly channel ------------------
# A nightly is a publish whose channel is nightly, of the commit the check
# named -- which may be older than the checkout running the job.
cat > "$work/tools/release/publish.sh" <<'EOF'
#!/usr/bin/env bash
printf 'channel=%s args=%s\n' "${NODECODE_PUBLISH_CHANNEL:-}" "$*" > "$RELEASE_TEST_PUBLISHED"
EOF
chmod 0755 "$work/tools/release/publish.sh"
head_commit="$(git -C "$work" rev-parse HEAD)"
make_dist
mode=nightly rehearse RELEASE_TEST_PUBLISHED="$root/published" || fail "the nightly publish failed: $(cat "$root/rehearse-out")"
grep -qx "channel=nightly args=$head_commit $dist" "$root/published" || fail "the nightly did not publish to nightly: $(cat "$root/published")"
make_dist
mode=publish rehearse RELEASE_TEST_PUBLISHED="$root/published" || fail "the tag publish failed: $(cat "$root/rehearse-out")"
grep -qx "channel=stable args=$head_commit $dist" "$root/published" || fail "a tag did not publish to stable: $(cat "$root/published")"
[ -z "$(ls -A "$root/runner-temp")" ] || fail 'a nightly left its credentials behind'
say 'a nightly publishes its commit to the nightly channel, a tag to stable'

# --- release-check.sh nightly: main's newest green commit -------------------------
# A nightly builds main's newest commit a CI run went green on -- by tree, so
# the squash of a green pull request counts -- and a night whose pick every
# nightly pointer already names builds nothing.
echo two > "$work/two"
git_c -C "$work" add two
git_c -C "$work" commit -qm two
git -C "$work" push -q origin main
first="$(git -C "$work" rev-parse HEAD~1)"
second="$(git -C "$work" rev-parse HEAD)"
mkdir -p "$root/curl-bin" "$root/pointers"
cat > "$root/curl-bin/curl" <<'EOF'
#!/bin/sh
for url; do :; done
name="${url##*/}"
name="${name%%\?*}"
[ -f "$RELEASE_TEST_POINTERS/$name" ] || exit 22
cat "$RELEASE_TEST_POINTERS/$name"
EOF
chmod 0755 "$root/curl-bin/curl"
nightly() {
  : > "$root/gh-output"
  check PATH="$root/curl-bin:$PATH" RELEASE_TEST_POINTERS="$root/pointers" NODECODE_RELEASE_MODE=nightly \
    GITHUB_OUTPUT="$root/gh-output" "$@"
}
tree_of() { git -C "$work" rev-parse "$1^{tree}"; }
nightly NODECODE_RELEASE_GREEN_TREES="$(tree_of "$first")" || fail "the nightly check failed: $(cat "$root/check-out")"
grep -qx "commit=$first" "$root/gh-output" || fail "the nightly did not pick the newest green commit: $(cat "$root/gh-output")"
if ! grep -qx 'mode=nightly' "$root/gh-output" || ! grep -qx 'skip=false' "$root/gh-output"; then
  fail "a green commit was skipped: $(cat "$root/gh-output")"
fi
nightly NODECODE_RELEASE_GREEN_TREES="$(printf '%s\n' "$(tree_of "$first")" "$(tree_of "$second")")" || fail 'the nightly check failed'
grep -qx "commit=$second" "$root/gh-output" || fail "the nightly did not take main's head when it is green: $(cat "$root/gh-output")"
say "a nightly builds main's newest green commit"

nightly NODECODE_RELEASE_GREEN_TREES= || fail "a night with no green commit failed: $(cat "$root/check-out")"
grep -qx 'skip=true' "$root/gh-output" || fail 'a night with no green commit was not skipped'
grep -q "none of main's newest 50 commits has a green CI run" "$root/check-out" || fail "the red night was not said: $(cat "$root/check-out")"
for platform in x86_64-linux arm64-darwin x86_64-darwin x86_64-windows; do
  git -C "$work" rev-parse --short=9 "$second" > "$root/pointers/nightly-$platform"
done
nightly NODECODE_RELEASE_GREEN_TREES="$(tree_of "$second")" || fail 'the nightly check failed'
grep -qx 'skip=true' "$root/gh-output" || fail 'a night with nothing new was not skipped'
grep -q 'every nightly pointer already names' "$root/check-out" || fail "the night with nothing new was not said: $(cat "$root/check-out")"
rm "$root/pointers/nightly-arm64-darwin"
nightly NODECODE_RELEASE_GREEN_TREES="$(tree_of "$second")" || fail 'the nightly check failed'
grep -qx 'skip=false' "$root/gh-output" || fail 'a nightly one platform never got was skipped'
# A platform held back is not asked: its nightly pointer stays where it is, so
# counting it would make every night a night to build.
git -C "$work" rev-parse --short=9 "$second" > "$root/pointers/nightly-arm64-darwin"
printf 'heldwin01\n' > "$root/pointers/nightly-x86_64-windows"
nightly NODECODE_RELEASE_GREEN_TREES="$(tree_of "$second")" || fail 'the nightly check failed'
grep -qx 'skip=false' "$root/gh-output" || fail 'a nightly Windows never got was skipped'
nightly NODECODE_PUBLISH_SKIP_WINDOWS=1 NODECODE_RELEASE_GREEN_TREES="$(tree_of "$second")" || fail 'the nightly check holding Windows failed'
grep -qx 'skip=true' "$root/gh-output" || fail "a night with nothing new but a held Windows was built: $(cat "$root/check-out")"
grep -q 'NODECODE_PUBLISH_SKIP_WINDOWS is set: nightly-x86_64-windows is held where it is, and not asked' "$root/check-out" \
  || fail "the held Windows was not said: $(cat "$root/check-out")"
# The Intel Mac is asked like any platform, and held back it is not.
printf 'heldmac01\n' > "$root/pointers/nightly-x86_64-darwin"
nightly NODECODE_PUBLISH_SKIP_WINDOWS=1 NODECODE_RELEASE_GREEN_TREES="$(tree_of "$second")" || fail 'the nightly check holding Windows failed'
grep -qx 'skip=false' "$root/gh-output" || fail 'a nightly the Intel Mac never got was skipped'
nightly NODECODE_PUBLISH_SKIP_WINDOWS=1 NODECODE_PUBLISH_SKIP_MACOS_INTEL=1 NODECODE_RELEASE_GREEN_TREES="$(tree_of "$second")" \
  || fail 'the nightly check holding Windows and the Intel Mac failed'
grep -qx 'skip=true' "$root/gh-output" || fail "a night with nothing new but a held Intel Mac was built: $(cat "$root/check-out")"
grep -q 'NODECODE_PUBLISH_SKIP_MACOS_INTEL is set: nightly-x86_64-darwin is held where it is, and not asked' "$root/check-out" \
  || fail "the held Intel Mac was not said: $(cat "$root/check-out")"
if check NODECODE_RELEASE_MODE=weekly; then fail 'an unknown mode was taken'; fi
say 'a night with no green commit, or nothing new on every platform it ships, builds nothing'

# --- release-check.sh publish: whether the nightly follows the tag ----------------
# A tag past the nightly carries the nightly homes with it (publish.sh), and the
# Linux job proves that upgrade too: nightly_follows=true only when the Linux
# nightly pointer names a commit the tag carries and is not the tag itself.
release() {
  : > "$root/gh-output"
  check PATH="$root/curl-bin:$PATH" RELEASE_TEST_POINTERS="$root/pointers" GITHUB_REF_TYPE=tag \
    GITHUB_REF_NAME=v1.2.3 GITHUB_OUTPUT="$root/gh-output"
}
git -C "$work" rev-parse --short=9 "$first" > "$root/pointers/nightly-x86_64-linux"
release || fail "the tag past the nightly was refused: $(cat "$root/check-out")"
grep -qx 'nightly_follows=true' "$root/gh-output" || fail "a tag past the nightly does not carry it: $(cat "$root/gh-output")"
grep -q "the nightly names $(git -C "$work" rev-parse --short=9 "$first"), which .* carries" "$root/check-out" \
  || fail "the nightly the tag carries was not said: $(cat "$root/check-out")"
git -C "$work" rev-parse --short=9 "$second" > "$root/pointers/nightly-x86_64-linux"
release || fail 'the tag the nightly names was refused'
grep -qx 'nightly_follows=false' "$root/gh-output" || fail 'a nightly already on the tag was proved again'
rm "$root/pointers/nightly-x86_64-linux"
release || fail 'the tag with no nightly was refused'
grep -qx 'nightly_follows=false' "$root/gh-output" || fail 'a tag with no nightly to follow it says one follows'
git -C "$work" rev-parse --short=9 "$second" > "$root/pointers/nightly-x86_64-linux"
git -C "$work" checkout -q --detach "$first"
release || fail "a tag behind the nightly was refused: $(cat "$root/check-out")"
grep -qx 'nightly_follows=false' "$root/gh-output" || fail 'a tag behind the nightly would move it back'
git -C "$work" checkout -q main
say 'a tag carries the nightly only when the nightly is behind it'

# --- the tarball's README says how to install and update ----------------------
# pack.sh ships install.sh beside the binary, an installed build updates
# itself, and `nodecode update' moves it on. 0.1.14's README.txt, the first
# thing a tarball's reader meets, still said "There is no installer and no
# update path yet: a new build arrives as a new tarball."
readme="$repo/tools/release/README.alpha.txt"
# shellcheck disable=SC2016 # pack.sh's own text, its $ meant literally
grep -q '"\$stage/install.sh"' "$repo/tools/release/pack.sh" \
  || fail 'pack.sh no longer ships install.sh beside the binary'
if grep -qiE 'no installer|no update path' "$readme"; then
  fail 'README.alpha.txt says the tarball has no installer or update path'
fi
grep -qF 'sh install.sh' "$readme" || fail 'README.alpha.txt does not name the install.sh the tarball carries'
grep -qF 'nodecode update' "$readme" || fail 'README.alpha.txt does not say how an installed build updates'
say 'README.txt names the installer the tarball carries and how a build updates'
