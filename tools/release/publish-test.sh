#!/usr/bin/env bash
# publish-test.sh --- hermetic regression for the nodecode.ai/dl publisher.
set -eu

here="$(cd "$(dirname "$0")" && pwd)"
repo="$(cd "$here/../.." && pwd)"
cd "$repo"
[ -x "$repo/tools/release/publish.sh" ] || {
  echo 'publish-test: tools/release/publish.sh is not executable' >&2
  exit 1
}
root="$(mktemp -d)"
trap 'rm -rf "$root"' EXIT INT TERM
fake_bin="$root/bin"
mkdir -p "$fake_bin"

# The four arms the publisher packs: `just tarball' on this host, `just
# macos' on the Apple Silicon Mac and `just macos-intel' on the Intel Mac it
# reaches over ssh, `just windows' in the sandbox. Each writes the archive and
# sidecar its own arm produces, named for the label the publisher pinned.
cat > "$fake_bin/just" <<'EOF'
#!/bin/sh
set -eu
[ -z "${PUBLISH_TEST_NO_BUILD:-}" ] || { echo "just: built again: $*" >&2; exit 1; }
recipe="${1:-}"
out="${3:-dist}"
label="$(git rev-parse --short "${2:-HEAD}")"
mkdir -p "$out"
case "$recipe" in
  tarball) name="nodecode-${label}-x86_64-linux"; suffix=tar.gz ;;
  windows)
    [ -z "${PUBLISH_TEST_WINDOWS_FAIL:-}" ] || { echo 'just: the sandbox build failed' >&2; exit 1; }
    name="nodecode-${label}-x86_64-windows"; suffix=zip ;;
  macos)
    [ -z "${PUBLISH_TEST_MACOS_FAIL:-}" ] || { echo 'just: the Mac does not answer ssh' >&2; exit 1; }
    name="nodecode-${label}-arm64-darwin"; suffix=tar.gz ;;
  macos-intel)
    [ -z "${PUBLISH_TEST_MACOS_INTEL_FAIL:-}" ] || { echo 'just: the Intel Mac does not answer ssh' >&2; exit 1; }
    name="nodecode-${label}-x86_64-darwin"; suffix=tar.gz ;;
  *) echo "just: no such arm: $*" >&2; exit 1 ;;
esac
printf 'hermetic %s release\n' "$recipe" > "$out/$name.$suffix"
(cd "$out" && sha256sum "$name.$suffix" > "$name.$suffix.sha256")
# The Windows arm stages the same tree twice: the zip an installer older
# than the tar.zst prefers, and the tar.zst the current one asks for first.
if [ "$recipe" = windows ]; then
  printf 'hermetic %s release, zstd transport\n' "$recipe" > "$out/$name.tar.zst"
  (cd "$out" && sha256sum "$name.tar.zst" > "$name.tar.zst.sha256")
fi
EOF

# No CI: every arm the publisher needs is packed on this host or in the
# sandbox it drives, so gh is for the releases page alone: the repository, a
# tag's commit, the release list, and one release made or updated. Anything
# else (a workflow, a run) is a reach for a runner. Every call is recorded,
# and the release lives in PUBLISH_TEST_GH_STATE across publishes.
cat > "$fake_bin/gh" <<'EOF'
#!/bin/sh
set -eu
printf '%s\n' "$*" >> "$PUBLISH_TEST_GH"
state="$PUBLISH_TEST_GH_STATE"
mkdir -p "$state"
assets() { n=0; for a in "$@"; do case "$a" in */nodecode-*) n=$((n + 1)) ;; esac; done; echo "$n"; }
notes() { while [ $# -gt 0 ]; do [ "$1" = --notes-file ] && cp "$2" "$state/notes"; shift; done; }
case "$1 ${2:-}" in
  'api repos/test/nodecode') printf '%s\n' test/nodecode ;;
  'api repos/test/nodecode/commits/'*)
    # As GitHub answers a tag it does not have: the error body on stdout, and
    # a nonzero exit.
    [ -n "${PUBLISH_TEST_TAGGED:-}" ] || { printf '%s\n' '{"message":"No commit found for SHA: v9.9.9","status":"422"}'; exit 1; }
    printf '%s\n' "$PUBLISH_TEST_TAGGED" ;;
  'release list') printf '%s\n' v9.9.8 ;;
  'release view')
    [ -f "$state/assets" ] || exit 1
    case "$*" in
      *assets*) cat "$state/assets" ;;
      *url*) printf '%s\n' "https://github.invalid/test/nodecode/releases/tag/$3" ;;
    esac ;;
  'release create') assets "$@" > "$state/assets"; notes "$@" ;;
  'release upload') assets "$@" > "$state/assets" ;;
  'release edit') notes "$@" ;;
  *) printf '%s\n' "gh: the publish path called CI: $*" >&2; exit 1 ;;
esac
EOF

# A source on the host is read out of PUBLISH_TEST_HOST, the host's side of
# remote_dir, when a test gives the host one.
cat > "$fake_bin/scp" <<'EOF'
#!/bin/sh
set -eu
[ "${1:-}" = -q ]
shift
for dest; do :; done
while [ "$#" -gt 1 ]; do
  case "$1" in
    *:*) cp "$PUBLISH_TEST_HOST/${1#*:}" "$dest"
         printf 'from-host %s\n' "$(basename "$1")" >> "$PUBLISH_TEST_SCP" ;;
    *) [ -f "$1" ]
       basename "$1" >> "$PUBLISH_TEST_SCP" ;;
  esac
  shift
done
EOF

# The one host read a test can give an answer: what the host already holds
# under the names a publish ships, run against PUBLISH_TEST_HOST.
cat > "$fake_bin/ssh" <<'EOF'
#!/bin/sh
set -eu
for last; do :; done
case "$last" in
  *"restart web"*|*"docker compose"*)
    printf '%s\n' "ssh: publish.sh must not restart the web container: $last" >&2
    exit 1 ;;
  "cd 'dl' && for n in"*)
    if [ -n "${PUBLISH_TEST_HOST:-}" ]; then cd "$PUBLISH_TEST_HOST" && exec sh -c "$last"; fi ;;
esac
exit 0
EOF

# The edge serves what scp would have put in /dl: the archives out of OUT by
# name, the pointer as the label. Like preview, it keeps /install.sh and sends
# install.ps1 to the apex with a 301, so a read that does not follow it gets
# the redirect's empty body.
cat > "$fake_bin/curl" <<'EOF'
#!/bin/sh
set -eu
output=''
headers=''
url=''
follow=''
method='GET'
checksum=''
hdr_file=''
data_file=''
urlencode=''
while [ "$#" -gt 0 ]; do
  case "$1" in
    -o) output="$2"; shift 2 ;;
    -D) headers="$2"; shift 2 ;;
    -X) method="$2"; shift 2 ;;
    -H)
      case "$2" in
        @*) hdr_file="${2#@}" ;;
        Checksum:*) checksum="${2#Checksum: }" ;;
      esac
      shift 2 ;;
    --data-binary) data_file="${2#@}"; shift 2 ;;
    --data-urlencode) urlencode="$2"; shift 2 ;;
    -L) follow=1; shift ;;
    -*) shift ;;
    *) url="$1"; shift ;;
  esac
done
if [ "$method" = PUT ]; then
  [ -n "$hdr_file" ] && grep -q '^AccessKey: ' "$hdr_file"
  [ -n "$checksum" ] && [ -f "$data_file" ]
  if [ -n "${PUBLISH_TEST_BUNNY_PUT:-}" ]; then
    printf '%s %s\n' "$url" "$checksum" >> "$PUBLISH_TEST_BUNNY_PUT"
  fi
  exit 0
fi
if [ "$method" = POST ]; then
  [ -n "$hdr_file" ] && grep -q '^AccessKey: ' "$hdr_file"
  if [ -n "${PUBLISH_TEST_BUNNY_PURGE:-}" ]; then
    printf '%s %s\n' "$url" "$urlencode" >> "$PUBLISH_TEST_BUNNY_PURGE"
  fi
  exit 0
fi
[ -n "$output" ]
case "$url" in
  */install.sh*)
    if [ -n "${PUBLISH_TEST_FLAKY:-}" ] && [ ! -f "$PUBLISH_TEST_FLAKY" ]; then
      : > "$PUBLISH_TEST_FLAKY"
      printf '%s\n' 'curl: (22) The requested URL returned error: 502' >&2
      exit 22
    fi
    cp "$PUBLISH_TEST_INSTALLER" "$output" ;;
  */install.ps1*)
    if [ -z "$follow" ]; then
      : > "$output"
    elif [ -n "${PUBLISH_TEST_STALE_PS1:-}" ]; then
      printf '%s\n' '# a copy the edge never let go of' > "$output"
    else
      cp "$PUBLISH_TEST_PS1" "$output"
    fi ;;
  *.sha256|*.tar.gz|*.tar.zst|*.zip|*/changes-*) cp "$PUBLISH_TEST_DL/${url##*/}" "$output" ;;
  *) printf '%s\n' "$PUBLISH_TEST_LABEL" > "$output" ;;
esac
if [ -n "$headers" ]; then
  printf '%s\n' 'HTTP/2 200' 'cf-cache-status: MISS' > "$headers"
fi
EOF

# Retries wait on nothing here, and a retry loop that never gives up fails the
# run instead of hanging it.
cat > "$fake_bin/sleep" <<'EOF'
#!/bin/sh
set -eu
n="$(cat "$PUBLISH_TEST_SLEEPS" 2>/dev/null || echo 0)"
n=$((n + 1))
printf '%s\n' "$n" > "$PUBLISH_TEST_SLEEPS"
[ "$n" -le 100 ] || { echo 'sleep: the publisher never stopped retrying' >&2; exit 1; }
EOF

cat > "$fake_bin/git" <<'EOF'
#!/bin/sh
set -eu
dir=.
if [ "${1:-}" = -C ]; then
  dir="$2"
  shift 2
fi
case "${1:-}" in
  # The stable release before the commit, when a test names one: its tag, its
  # commit and how many commits since.
  describe) [ -n "${PUBLISH_TEST_PREVIOUS:-}" ] || exit 128
            printf '%s\n' "$PUBLISH_TEST_PREVIOUS" ;;
  rev-list) printf '%s\n' "${PUBLISH_TEST_SINCE:-0}" ;;
  rev-parse) case "$*" in
               *"${PUBLISH_TEST_PREVIOUS:-no previous}^{commit}"*)
                 printf '%s\n' "${PUBLISH_TEST_PREVIOUS_HASH:-bbbbbbbbb2222222222222222222222222222222}" ;;
               *) printf '%s\n' "$PUBLISH_TEST_LABEL" ;;
             esac ;;
  # The system definition at the commit declares the version the release is.
  show) printf '%s\n' '(defsystem "nodecode"' '  :version "9.9.9"' ;;
  # A push lands the clone's installers on the site's remote, as GitHub would.
  push) printf '%s\n' "$*" >> "$PUBLISH_TEST_PUSHES"
        if [ -d "$dir/web/public" ]; then cp "$dir"/web/public/install.* "$PUBLISH_TEST_SITE/web/public/"; fi ;;
  # The site repository: its origin, and a clone of its branch is the
  # sandbox's copy of it.
  remote) printf '%s\n' 'git@site.invalid:nodecode-website.git' ;;
  clone) printf '%s\n' "$*" >> "${PUBLISH_TEST_CLONES:-/dev/null}"
         for arg in "$@"; do dest="$arg"; done
         mkdir -p "$dest"; cp -R "$PUBLISH_TEST_SITE/." "$dest/" ;;
  # Two commits, the newer touching what ships; asked by path, only it.
  log) printf '%s\n' "$*" >> "${PUBLISH_TEST_GITLOG:-/dev/null}"
       case "$*" in
         *' -- '*) printf '%s\n' aaaaaaaaa1111111111111111111111111111111 ;;
         *) printf '%s\n' 'aaaaaaaaa1111111111111111111111111111111 channels: a card -- the why' \
                           'bbbbbbbbb2222222222222222222222222222222 docs: a page' ;;
       esac ;;
  # The sandbox is the moved layout: the system definition sits at the root.
  cat-file) case "$*" in *:src/nodecode.asd) exit 1 ;; esac ;;
  # Every commit is in the release's history but the one a test names newer.
  merge-base) case " $* " in *" ${PUBLISH_TEST_NEWER:-no newer} "*) exit 1 ;; esac ;;
  *) exit 0 ;;
esac
EOF

cat > "$fake_bin/commit-owned" <<'EOF'
#!/bin/sh
set -eu
printf '%s\n' "$*" >> "$PUBLISH_TEST_COMMITS"
EOF

chmod 0755 "$fake_bin"/*
sandbox="$root/repo"
# marketplace/ is the operator's local clone of the site; site-remote/ is its
# origin, the branch the site builds its image from.
mkdir -p "$sandbox/tools/release" "$sandbox/tools/install" "$sandbox/marketplace/web/public" "$sandbox/site-remote/web/public"
cp "$repo/tools/release/publish.sh" "$sandbox/tools/release/publish.sh"
cp "$repo/tools/release/publish-config.sh" "$sandbox/tools/release/publish-config.sh"
cp "$repo/tools/release/layout.sh" "$sandbox/tools/release/layout.sh"
cp "$repo/tools/release/platforms.sh" "$sandbox/tools/release/platforms.sh"
cp "$repo/tools/release/mirror-installers.sh" "$sandbox/tools/release/mirror-installers.sh"
printf '%s\n' '#!/bin/sh' '# reads the channel pointer' > "$sandbox/tools/install/install.sh"
printf '%s\n' '#!/bin/sh' '# an older copy of the installer' > "$sandbox/marketplace/web/public/install.sh"
printf '%s\n' '# reads the channel pointer' > "$sandbox/tools/install/install.ps1"
printf '%s\n' '# an older copy of the installer' > "$sandbox/marketplace/web/public/install.ps1"
cp "$sandbox/marketplace/web/public/install.sh" "$sandbox/marketplace/web/public/install.ps1" "$sandbox/site-remote/web/public/"

# publish OUT RUN: one publish of HEAD into the sandbox's OUT, its output and
# every file it shipped under $root/RUN-*. A relative OUT resolves under the
# sandbox repo the publisher cd's into.
publish() {
  PATH="$fake_bin:$PATH" \
  PUBLISH_TEST_LABEL=latest999 \
  PUBLISH_TEST_DL="$sandbox/$1" \
  PUBLISH_TEST_FLAKY="$root/flaky-502" \
  PUBLISH_TEST_COMMITS="$root/$2-commits" \
  PUBLISH_TEST_PUSHES="$root/$2-pushes" \
  PUBLISH_TEST_CLONES="$root/$2-clones" \
  PUBLISH_TEST_SCP="$root/$2-scp" \
  PUBLISH_TEST_SLEEPS="$root/$2-sleeps" \
  PUBLISH_TEST_SITE="$sandbox/site-remote" \
  PUBLISH_TEST_GH="$root/$2-gh" \
  PUBLISH_TEST_GH_STATE="$root/gh-state" \
  NODECODE_PUBLISH_GITHUB_REPO=test/nodecode \
  PUBLISH_TEST_INSTALLER="$sandbox/tools/install/install.sh" \
  PUBLISH_TEST_PS1="$sandbox/tools/install/install.ps1" \
  NODECODE_PUBLISH_INSTALLER_PATH="$sandbox/tools/install/install.sh" \
  NODECODE_PUBLISH_PS1_PATH="$sandbox/tools/install/install.ps1" \
  NODECODE_PUBLISH_MARKETPLACE_DIR="${PUBLISH_TEST_MARKETPLACE:-$sandbox/marketplace}" \
  NODECODE_GIT_COMMIT_HELPER="$fake_bin/commit-owned" \
  NODECODE_PUBLISH_CONFIG="$root/no-publish-config" \
  NODECODE_PUBLISH_HOST=publish-test.invalid NODECODE_PUBLISH_REMOTE_DIR=dl \
  NODECODE_PUBLISH_APP_DIR=app NODECODE_PUBLISH_COMPOSE_FILE=compose.yml \
  NODECODE_PUBLISH_ENV_FILE=.env NODECODE_PUBLISH_WEB_CONTAINER=web \
  NODECODE_PUBLISH_BASE_URL=https://test.invalid \
    bash "$sandbox/tools/release/publish.sh" HEAD "$1" > "$root/$2-output" 2> "$root/$2-errors"
}

fail() {
  echo "publish-test: $1" >&2
  exit 1
}

# --- one publish, every platform, one label ----------------------------------
publish dist full || { cat "$root/full-errors" >&2; fail 'the publish failed'; }
for platform in x86_64-linux arm64-darwin x86_64-darwin x86_64-windows; do
  grep -q "$platform local sha256" "$root/full-output" || fail "no local proof for $platform"
  grep -q "nodecode-latest999-$platform\..* edge sha256" "$root/full-output" || fail "no edge proof for $platform"
  grep -q "stable-$platform points at latest999" "$root/full-output" \
    || fail "stable-$platform does not name latest999"
  grep -qx "stable-$platform" "$root/full-scp" || fail "stable-$platform was never shipped"
done
grep -qx 'nodecode-latest999-x86_64-windows.zip' "$root/full-scp" || fail 'the Windows zip was never shipped'
# Both containers ship and are proved at the edge; the installer asks for the
# tar.zst first and reads the zip only for a release that predates it.
grep -qx 'nodecode-latest999-x86_64-windows.tar.zst' "$root/full-scp" || fail 'the Windows tar.zst was never shipped'
grep -qx 'nodecode-latest999-x86_64-windows.tar.zst.sha256' "$root/full-scp" || fail 'the Windows tar.zst sidecar was never shipped'
grep -q 'nodecode-latest999-x86_64-windows.tar.zst edge sha256' "$root/full-output" || fail 'the Windows tar.zst was never proved at the edge'
# The Mac rides every release: its tarball and sidecar ship with the others,
# and nothing says it was skipped.
grep -qx 'nodecode-latest999-arm64-darwin.tar.gz' "$root/full-scp" || fail 'the Mac tarball was never shipped'
grep -qx 'nodecode-latest999-arm64-darwin.tar.gz.sha256' "$root/full-scp" || fail 'the Mac sidecar was never shipped'
# So does the Intel Mac's, under its own name.
grep -qx 'nodecode-latest999-x86_64-darwin.tar.gz' "$root/full-scp" || fail 'the Intel Mac tarball was never shipped'
grep -qx 'nodecode-latest999-x86_64-darwin.tar.gz.sha256' "$root/full-scp" || fail 'the Intel Mac sidecar was never shipped'
if grep -q SKIP_MACOS "$root/full-errors"; then
  fail 'a full publish says it skipped a Mac'
fi
# No CI: no runner branch is pushed, and gh only ever touched the releases page.
# The one push is the installers' mirror, to the branch the site builds its
# image from: a copy only in the container is reverted by the next image.
grep -qx 'push -q origin HEAD:main' "$root/full-pushes" || fail 'the installers were never pushed to the site main'
! grep -vx 'push -q origin HEAD:main' "$root/full-pushes" >/dev/null || fail "the publisher pushed elsewhere: $(tr '\n' ' ' < "$root/full-pushes")"
# The site's own clone is never written: the mirror is made in a scratch one.
grep -qx '# an older copy of the installer' "$sandbox/marketplace/web/public/install.ps1" || fail 'publish wrote into the local site clone'
# The pointers move after every archive: the last archive shipped comes before
# the first pointer.
last_archive="$(grep -n '^nodecode-' "$root/full-scp" | tail -n 1 | cut -d: -f1)"
first_pointer="$(grep -n '^stable-' "$root/full-scp" | head -n 1 | cut -d: -f1)"
[ "$last_archive" -lt "$first_pointer" ] || fail 'a pointer shipped before an archive it names'
# The release's changes ship before any pointer names it: the head of each
# commit that touched what ships, the label alone of one that did not.
grep -q 'changes-latest999 edge sha256' "$root/full-output" || fail 'no edge proof for the changes list'
changes_line="$(grep -n '^changes-latest999$' "$root/full-scp" | head -n 1 | cut -d: -f1)"
[ -n "$changes_line" ] && [ "$changes_line" -lt "$first_pointer" ] || fail 'the changes list did not ship before the pointers'
[ "$(cat "$sandbox/dist/changes-latest999")" = "$(printf '%s\n' 'aaaaaaaaa channels: a card' bbbbbbbbb)" ] \
  || fail "the changes list reads: $(cat "$sandbox/dist/changes-latest999")"
grep -q 'install.sh is live at https://test.invalid/install.sh, reading the stable pointer' "$root/full-output"
grep -q 'install.ps1 is live at https://test.invalid/install.ps1' "$root/full-output"
# The installer is a mirror of authority, not a carrier of a pin: the only
# commit a publish makes to it is the mirror itself.
grep -q 'release: public installer follows authority' "$root/full-commits"
grep -q -- '--path web/public/install.sh' "$root/full-commits"
grep -q -- '--path web/public/install.ps1' "$root/full-commits"
if grep -q -- '--path tools/install/install.sh' "$root/full-commits"; then
  fail 'publish still commits to the authority installer'
fi
! grep -q '^nightly-' "$root/full-scp" || fail "a host with no nightly was given one: $(grep '^nightly-' "$root/full-scp" | tr '\n' ' ')"
[ -f "$root/flaky-502" ] || fail 'the 502 retry path was not exercised'
printf '%s\n' 'publish-test: one label on every platform, pointers last, 502 retry, edge hash verification pass'

# The release is a version on GitHub's releases page: the asd's base, tagged at
# the commit, made after every pointer and installer is proved, with the notes
# since the release before and all ten archives and sidecars.
grep -q 'latest999 is nodecode 9.9.9, tagged v9.9.9' "$root/full-output" || fail 'the publish did not name its version'
grep -q '^release create v9.9.9 -R test/nodecode --target latest999 --title nodecode 9.9.9 ' "$root/full-gh" \
  || fail "no release v9.9.9 at the commit: $(tr '\n' ' ' < "$root/full-gh")"
[ "$(cat "$root/gh-state/assets")" = 10 ] || fail "the release carries $(cat "$root/gh-state/assets") assets, not 10"
grep -q 'v9.9.9 is on the releases page with 10 assets' "$root/full-output" || fail 'the release page was not read back'
! grep -vE '^(api|release) ' "$root/full-gh" > /dev/null || fail "gh was asked for more than the releases page: $(tr '\n' ' ' < "$root/full-gh")"
last_pointer_said="$(grep -n 'install.ps1 is live at' "$root/full-output" | cut -d: -f1)"
release_said="$(grep -n 'is on the releases page' "$root/full-output" | cut -d: -f1)"
[ "$last_pointer_said" -lt "$release_said" ] || fail 'the release page was made before the installers were proved'
grep -qx '## Changes since v9.9.8' "$root/gh-state/notes" || fail "the notes do not start from the release before: $(cat "$root/gh-state/notes")"
grep -qx -- '- channels: a card (aaaaaaaaa)' "$root/gh-state/notes" || fail 'the notes do not carry the commit heads'
grep -q 'prints 9.9.9+latest999' "$root/gh-state/notes" || fail 'the notes do not name the version the build prints'
printf '%s\n' 'publish-test: the release is v9.9.9 on the releases page, after the pointers, with its notes and every archive'

# --- an archive already built is the release ----------------------------------
# A second publish of the same commit ships what OUT holds: no arm packs again
# and no sandbox boots, so no second body goes out under a name the edge
# cached.
PUBLISH_TEST_NO_BUILD=1 publish dist again || { cat "$root/again-errors" >&2; fail 'the republish failed'; }
[ ! -s "$root/again-pushes" ] || fail 'the republish pushed the installers again, though the site already carried them'
grep -q 'stable-x86_64-windows points at latest999' "$root/again-output" || fail 'the republish moved no pointer'
grep -q '^release upload v9.9.9 -R test/nodecode --clobber ' "$root/again-gh" || fail 'the republish did not update its own release'
! grep -q '^release create' "$root/again-gh" || fail 'the republish made a second release'
printf '%s\n' 'publish-test: a republish ships the archives already built and updates its own release'

# --- a publisher with no clone of the site names it ---------------------------
# The Release workflow holds no clone of the site: NODECODE_PUBLISH_SITE_REMOTE
# names the repository the installers are mirrored to, and wins over a clone.
PUBLISH_TEST_NO_BUILD=1 PUBLISH_TEST_MARKETPLACE="$root/no-site-clone" \
  NODECODE_PUBLISH_SITE_REMOTE=git@site-env.invalid:site.git publish dist siteenv \
  || { cat "$root/siteenv-errors" >&2; fail 'a publish naming the site repository failed'; }
grep -q 'git@site-env.invalid:site.git' "$root/siteenv-clones" \
  || fail "the installers' mirror did not clone the named site: $(cat "$root/siteenv-clones" 2>/dev/null)"
printf '%s\n' 'publish-test: NODECODE_PUBLISH_SITE_REMOTE stands in for a clone of the site'

# --- a version already released elsewhere moves nothing ----------------------
# A version is released once: when its tag names another commit, the publish
# stops before any arm packs, and says to bump the asd.
if PUBLISH_TEST_TAGGED=ccccccccc3333333333333333333333333333333 publish fresh-tagged tagged; then
  fail 'a version tagged at another commit still published'
fi
grep -q 'v9.9.9 is already released at ccccccccc; bump :version in nodecode.asd' "$root/tagged-errors" \
  || fail "the released version was not named: $(cat "$root/tagged-errors")"
[ ! -s "$root/tagged-scp" ] || fail "a released version still shipped: $(tr '\n' ' ' < "$root/tagged-scp")"
[ ! -e "$sandbox/fresh-tagged/nodecode-latest999-x86_64-linux.tar.gz" ] || fail 'an arm packed a version already released'
printf '%s\n' 'publish-test: a version already released at another commit packs nothing'

# --- an installer the edge never converges on gives up ------------------------
# The installer's retries are counted apart from each read's own: a shared
# counter was reset by every read, and the publish slept forever.
if PUBLISH_TEST_NO_BUILD=1 PUBLISH_TEST_STALE_PS1=1 publish dist stale; then
  fail 'a stale install.ps1 still published'
fi
grep -q 'the edge still serves an older install.ps1 after 200s' "$root/stale-errors" \
  || fail "the stale installer was not named: $(cat "$root/stale-errors")"
printf '%s\n' 'publish-test: an installer the edge never serves gives up after its cap'

# --- an arm that fails moves nothing ------------------------------------------
# The tarball is packed first and the sandbox zip second: a commit the sandbox
# cannot build fails the publish before either archive leaves OUT.
if PUBLISH_TEST_WINDOWS_FAIL=1 publish fresh failed; then
  fail 'a failed Windows arm still published'
fi
grep -q 'the Windows arm did not pack latest999' "$root/failed-errors" \
  || fail 'the failed arm was not named'
[ ! -s "$root/failed-scp" ] || fail "a failed arm still shipped: $(tr '\n' ' ' < "$root/failed-scp")"
printf '%s\n' 'publish-test: an arm that fails ships no archive and moves no pointer'

# --- a Mac that does not answer moves nothing --------------------------------
# The Mac arm runs before the sandbox's: a Mac asleep or away fails the
# publish by name, and no archive leaves OUT, no pointer moves.
if PUBLISH_TEST_MACOS_FAIL=1 publish fresh-mac macfail; then
  fail 'a failed macOS arm still published'
fi
grep -q 'the macOS arm did not pack latest999' "$root/macfail-errors" \
  || fail "the failed macOS arm was not named: $(cat "$root/macfail-errors")"
grep -q 'NODECODE_PUBLISH_SKIP_MACOS=1 publishes without it' "$root/macfail-errors" \
  || fail 'the failed macOS arm does not say how to publish without it'
[ ! -s "$root/macfail-scp" ] || fail "a failed macOS arm still shipped: $(tr '\n' ' ' < "$root/macfail-scp")"
[ ! -e "$sandbox/fresh-mac/nodecode-latest999-x86_64-windows.zip" ] \
  || fail 'the sandbox was booted after the Mac had already failed'
printf '%s\n' 'publish-test: a macOS arm that fails ships no archive and moves no pointer'

# --- leaving the Mac out is said ---------------------------------------------
# NODECODE_PUBLISH_SKIP_MACOS is the one way to publish without the Apple
# Silicon Mac: the publish says so, packs no Apple Silicon arm, and ships no
# arm64-darwin archive or pointer. The Intel Mac is a machine of its own and
# ships as ever.
NODECODE_PUBLISH_SKIP_MACOS=1 PUBLISH_TEST_MACOS_FAIL=1 publish fresh-skip skip \
  || { cat "$root/skip-errors" >&2; fail 'the publish without the Mac failed'; }
grep -q 'NODECODE_PUBLISH_SKIP_MACOS is set: no macOS (Apple Silicon) arm, and every arm64-darwin pointer keeps the label it names' "$root/skip-errors" \
  || fail "the skipped Mac was not said: $(cat "$root/skip-errors")"
if grep -q arm64-darwin "$root/skip-scp"; then
  fail "a publish without the Mac shipped: $(grep arm64-darwin "$root/skip-scp" | tr '\n' ' ')"
fi
for platform in x86_64-linux x86_64-darwin x86_64-windows; do
  grep -q "stable-$platform points at latest999" "$root/skip-output" \
    || fail "stable-$platform does not name latest999 without the Mac"
done
grep -qx 'nodecode-latest999-x86_64-darwin.tar.gz' "$root/skip-scp" || fail 'a publish without the Apple Silicon Mac left the Intel Mac out too'
printf '%s\n' 'publish-test: leaving the Mac out is said, and ships no arm64-darwin archive or pointer'

# --- an Intel Mac that does not answer moves nothing ---------------------------
# The Intel Mac's arm runs after the Apple Silicon Mac's and before the
# sandbox's: an Intel Mac asleep or away fails the publish by name, its own
# log and its own setting named, and no archive leaves OUT.
if PUBLISH_TEST_MACOS_INTEL_FAIL=1 publish fresh-intel intelfail; then
  fail 'a failed macOS Intel arm still published'
fi
grep -q 'the macOS Intel arm did not pack latest999; .*/macos-intel-latest999.log names the step' "$root/intelfail-errors" \
  || fail "the failed macOS Intel arm was not named: $(cat "$root/intelfail-errors")"
grep -q 'NODECODE_PUBLISH_SKIP_MACOS_INTEL=1 publishes without it, leaving stable-x86_64-darwin where it is' "$root/intelfail-errors" \
  || fail 'the failed macOS Intel arm does not say how to publish without it'
[ ! -s "$root/intelfail-scp" ] || fail "a failed macOS Intel arm still shipped: $(tr '\n' ' ' < "$root/intelfail-scp")"
[ -e "$sandbox/fresh-intel/nodecode-latest999-arm64-darwin.tar.gz" ] \
  || fail 'the Intel Mac was asked before the Apple Silicon Mac'
[ ! -e "$sandbox/fresh-intel/nodecode-latest999-x86_64-windows.zip" ] \
  || fail 'the sandbox was booted after the Intel Mac had already failed'
printf '%s\n' 'publish-test: a macOS Intel arm that fails ships no archive and moves no pointer'

# --- holding the Intel Mac back -----------------------------------------------
# NODECODE_PUBLISH_SKIP_MACOS_INTEL holds the Intel Mac on the release it
# runs: the publish says so, packs no Intel arm, and ships no x86_64-darwin
# archive or pointer, stable or nightly, while every other platform moves.
# install.sh is mirrored as ever (Linux's and the Apple Silicon Mac's too),
# the releases page carries no Intel asset, and its notes name the release
# the Intel Mac keeps.
intel_host="$root/intel-host"
mkdir -p "$intel_host/dl"
printf 'heldmac01\n' > "$intel_host/dl/stable-x86_64-darwin"
printf 'oldermac2\n' > "$intel_host/dl/nightly-x86_64-darwin"
printf 'olderlnx3\n' > "$intel_host/dl/nightly-x86_64-linux"
printf '%s\n' '#!/bin/sh' '# an installer from before' > "$sandbox/site-remote/web/public/install.sh"
NODECODE_PUBLISH_SKIP_MACOS_INTEL=1 PUBLISH_TEST_MACOS_INTEL_FAIL=1 PUBLISH_TEST_HOST="$intel_host" publish fresh-intel-hold intel-hold \
  || { cat "$root/intel-hold-errors" >&2; fail 'the publish holding the Intel Mac back failed'; }
grep -q 'NODECODE_PUBLISH_SKIP_MACOS_INTEL is set: no macOS Intel arm, and every x86_64-darwin pointer keeps the label it names' "$root/intel-hold-errors" \
  || fail "the held Intel Mac was not said: $(cat "$root/intel-hold-errors")"
if grep -q x86_64-darwin "$root/intel-hold-scp"; then
  fail "a publish holding the Intel Mac shipped: $(grep x86_64-darwin "$root/intel-hold-scp" | tr '\n' ' ')"
fi
[ ! -e "$sandbox/fresh-intel-hold/nodecode-latest999-x86_64-darwin.tar.gz" ] || fail 'a publish holding the Intel Mac packed its arm'
for platform in x86_64-linux arm64-darwin x86_64-windows; do
  grep -q "stable-$platform points at latest999" "$root/intel-hold-output" \
    || fail "stable-$platform does not name latest999 while the Intel Mac is held"
done
grep -qx 'nightly-x86_64-linux' "$root/intel-hold-scp" || fail 'the Linux nightly the release carries did not move'
grep -q -- '--path web/public/install.sh' "$root/intel-hold-commits" || fail 'install.sh was not mirrored while the Intel Mac is held'
grep -q 'v9.9.9 is on the releases page with 8 assets' "$root/intel-hold-output" \
  || fail "the release does not carry every platform but the Intel Mac: $(grep 'releases page' "$root/intel-hold-output")"
grep -qx 'macOS Intel is held back: this release ships no macOS Intel build, so macOS Intel installs and updates stay on nodecode 9.9.9 (heldmac01).' "$root/gh-state/notes" \
  || fail "the notes do not name the release the Intel Mac keeps: $(cat "$root/gh-state/notes")"
NODECODE_PUBLISH_SKIP_MACOS_INTEL=1 PUBLISH_TEST_MACOS_INTEL_FAIL=1 NODECODE_PUBLISH_CHANNEL=nightly publish fresh-intel-hold-nightly intel-hold-nightly \
  || { cat "$root/intel-hold-nightly-errors" >&2; fail 'the nightly holding the Intel Mac back failed'; }
for platform in x86_64-linux arm64-darwin x86_64-windows; do
  grep -qx "nightly-$platform" "$root/intel-hold-nightly-scp" || fail "nightly-$platform did not move while the Intel Mac is held"
done
! grep -q x86_64-darwin "$root/intel-hold-nightly-scp" || fail "a nightly holding the Intel Mac shipped: $(grep x86_64-darwin "$root/intel-hold-nightly-scp" | tr '\n' ' ')"
# Both Macs held at once are two platforms, each named for what it is.
printf 'heldarm01\n' > "$intel_host/dl/stable-arm64-darwin"
NODECODE_PUBLISH_SKIP_MACOS=1 NODECODE_PUBLISH_SKIP_MACOS_INTEL=1 PUBLISH_TEST_MACOS_FAIL=1 PUBLISH_TEST_MACOS_INTEL_FAIL=1 \
  PUBLISH_TEST_HOST="$intel_host" publish fresh-macs-hold macs-hold \
  || { cat "$root/macs-hold-errors" >&2; fail 'the publish holding both Macs back failed'; }
! grep -q darwin "$root/macs-hold-scp" || fail "a publish holding both Macs shipped: $(grep darwin "$root/macs-hold-scp" | tr '\n' ' ')"
grep -qx 'macOS (Apple Silicon) is held back: this release ships no macOS (Apple Silicon) build, so macOS (Apple Silicon) installs and updates stay on nodecode 9.9.9 (heldarm01).' "$root/gh-state/notes" \
  || fail "the notes do not name the release the Apple Silicon Mac keeps: $(cat "$root/gh-state/notes")"
grep -qx 'macOS Intel is held back: this release ships no macOS Intel build, so macOS Intel installs and updates stay on nodecode 9.9.9 (heldmac01).' "$root/gh-state/notes" \
  || fail "the notes do not name the release the Intel Mac keeps beside the Apple Silicon one: $(cat "$root/gh-state/notes")"
grep -q 'v9.9.9 is on the releases page with 6 assets' "$root/macs-hold-output" \
  || fail "the release does not carry Linux and Windows alone: $(grep 'releases page' "$root/macs-hold-output")"
cp "$sandbox/tools/install/install.sh" "$sandbox/tools/install/install.ps1" "$sandbox/site-remote/web/public/"
printf '%s\n' 'publish-test: holding the Intel Mac back ships no x86_64-darwin archive or pointer, and the notes name what it keeps'

# --- holding Windows back -----------------------------------------------------
# NODECODE_PUBLISH_SKIP_WINDOWS holds Windows on the release it runs, until its
# builds are signed: the publish says so, boots no sandbox, and ships no
# Windows archive or pointer -- stable or nightly, a nightly the release
# carries included -- while Linux and both Macs move as ever. install.ps1 stays
# the one the site serves, install.sh is mirrored alone, the releases page
# carries no Windows asset, and its notes name the release Windows keeps.
hold_host="$root/hold-host"
mkdir -p "$hold_host/dl"
printf 'heldwin01\n' > "$hold_host/dl/stable-x86_64-windows"
printf 'olderwin2\n' > "$hold_host/dl/nightly-x86_64-windows"
printf 'olderlnx3\n' > "$hold_host/dl/nightly-x86_64-linux"
printf '%s\n' '# the installer Windows runs now' > "$sandbox/site-remote/web/public/install.ps1"
printf '%s\n' '#!/bin/sh' '# an installer from before' > "$sandbox/site-remote/web/public/install.sh"
NODECODE_PUBLISH_SKIP_WINDOWS=1 PUBLISH_TEST_WINDOWS_FAIL=1 PUBLISH_TEST_HOST="$hold_host" publish fresh-hold hold \
  || { cat "$root/hold-errors" >&2; fail 'the publish holding Windows back failed'; }
grep -q 'NODECODE_PUBLISH_SKIP_WINDOWS is set: no Windows arm, and every x86_64-windows pointer keeps the label it names' "$root/hold-errors" \
  || fail "the held Windows was not said: $(cat "$root/hold-errors")"
if grep -qiE 'windows|\.ps1' "$root/hold-scp"; then
  fail "a publish holding Windows shipped: $(grep -iE 'windows|\.ps1' "$root/hold-scp" | tr '\n' ' ')"
fi
[ ! -e "$sandbox/fresh-hold/nodecode-latest999-x86_64-windows.zip" ] || fail 'a publish holding Windows booted the sandbox'
for platform in x86_64-linux arm64-darwin x86_64-darwin; do
  grep -q "stable-$platform points at latest999" "$root/hold-output" \
    || fail "stable-$platform does not name latest999 while Windows is held"
done
grep -qx 'nightly-x86_64-linux' "$root/hold-scp" || fail 'the Linux nightly the release carries did not move'
grep -qx '# the installer Windows runs now' "$sandbox/site-remote/web/public/install.ps1" \
  || fail 'a publish holding Windows replaced the site install.ps1'
grep -q -- '--path web/public/install.sh' "$root/hold-commits" || fail 'install.sh was not mirrored while Windows is held'
! grep -q 'install.ps1' "$root/hold-commits" || fail "install.ps1 was committed while Windows is held: $(cat "$root/hold-commits")"
grep -q 'install.sh is live at' "$root/hold-output" || fail 'install.sh was not proved while Windows is held'
! grep -q 'install.ps1 is live at' "$root/hold-output" || fail 'install.ps1 was proved as if it moved'
grep -q 'install.ps1 stays as it was' "$root/hold-output" || fail 'the kept install.ps1 was not said'
grep -q 'v9.9.9 is on the releases page with 6 assets' "$root/hold-output" \
  || fail "the release does not carry Linux and the Macs alone: $(grep 'releases page' "$root/hold-output")"
grep -qx 'Windows is held back: this release ships no Windows build, so Windows installs and updates stay on nodecode 9.9.9 (heldwin01).' "$root/gh-state/notes" \
  || fail "the notes do not name the release Windows keeps: $(cat "$root/gh-state/notes")"
NODECODE_PUBLISH_SKIP_WINDOWS=1 PUBLISH_TEST_WINDOWS_FAIL=1 NODECODE_PUBLISH_CHANNEL=nightly publish fresh-hold-nightly hold-nightly \
  || { cat "$root/hold-nightly-errors" >&2; fail 'the nightly holding Windows back failed'; }
for platform in x86_64-linux arm64-darwin x86_64-darwin; do
  grep -qx "nightly-$platform" "$root/hold-nightly-scp" || fail "nightly-$platform did not move while Windows is held"
done
! grep -qi windows "$root/hold-nightly-scp" || fail "a nightly holding Windows shipped: $(grep -i windows "$root/hold-nightly-scp" | tr '\n' ' ')"
cp "$sandbox/tools/install/install.sh" "$sandbox/tools/install/install.ps1" "$sandbox/site-remote/web/public/"
printf '%s\n' 'publish-test: holding Windows back ships no Windows archive, pointer or installer, and the notes name what it keeps'

# --- a nightly moves the nightly pointers alone --------------------------------
# main's newest green build, for the homes whose config follows nightly: its
# archives and changes ship and are proved like any release's, and only the
# nightly pointers move. No tag is looked up and no release listed, and the
# installers are not touched: whoever installs or follows stable meets none of
# it.
NODECODE_PUBLISH_CHANNEL=nightly publish fresh-nightly nightly \
  || { cat "$root/nightly-errors" >&2; fail 'the nightly failed'; }
for platform in x86_64-linux arm64-darwin x86_64-darwin x86_64-windows; do
  grep -qx "nightly-$platform" "$root/nightly-scp" || fail "nightly-$platform was never shipped"
  grep -q "nightly-$platform points at latest999" "$root/nightly-output" || fail "nightly-$platform does not name latest999"
  grep -q "nodecode-latest999-$platform\..* edge sha256" "$root/nightly-output" || fail "no edge proof for the nightly $platform"
done
grep -qx 'changes-latest999' "$root/nightly-scp" || fail 'the nightly shipped no changes list'
! grep -q '^stable-' "$root/nightly-scp" || fail "a nightly moved a stable pointer: $(grep '^stable-' "$root/nightly-scp" | tr '\n' ' ')"
! grep -q 'install' "$root/nightly-scp" || fail 'a nightly shipped an installer'
[ ! -s "$root/nightly-pushes" ] || fail "a nightly pushed the installers: $(cat "$root/nightly-pushes")"
[ ! -s "$root/nightly-gh" ] || fail "a nightly asked GitHub: $(tr '\n' ' ' < "$root/nightly-gh")"
grep -q "latest999 is the nightly channel's build; stable, the installers and the releases page are as they were" "$root/nightly-output" \
  || fail 'the nightly did not say what it left alone'
if NODECODE_PUBLISH_CHANNEL=beta publish fresh-beta beta; then fail 'a channel no one reads was published'; fi
grep -q "the channel is stable or nightly, not 'beta'" "$root/beta-errors" || fail "the unknown channel was not named: $(cat "$root/beta-errors")"
printf '%s\n' 'publish-test: a nightly moves the nightly pointers alone: no stable pointer, installer, tag or release'

# --- the changes list reaches the stable release before it ----------------------
# A home switched from nightly back to stable knows stable is a step back only
# when stable's label is on the nightly's list, however many commits since.
PUBLISH_TEST_PREVIOUS=v9.9.8 PUBLISH_TEST_SINCE=250 PUBLISH_TEST_GITLOG="$root/deep-gitlog" \
  NODECODE_PUBLISH_CHANNEL=nightly publish fresh-deep deep \
  || { cat "$root/deep-errors" >&2; fail 'a nightly 250 commits past stable failed'; }
grep -q -- '-n 251 latest999' "$root/deep-gitlog" || fail "the list does not reach back 251 commits: $(tr '\n' ' ' < "$root/deep-gitlog")"
grep -qx 'bbbbbbbbb' "$sandbox/fresh-deep/changes-latest999" || fail "stable's label is not on the list: $(cat "$sandbox/fresh-deep/changes-latest999")"
if PUBLISH_TEST_PREVIOUS=v9.9.8 PUBLISH_TEST_PREVIOUS_HASH=ddddddddd4444444444444444444444444444444 \
   NODECODE_PUBLISH_CHANNEL=nightly publish fresh-short short; then
  fail 'a list that never reaches stable was published'
fi
grep -q 'changes-latest999 never reaches v9.9.8 (ddddddddd)' "$root/short-errors" || fail "the short list was not named: $(cat "$root/short-errors")"
[ ! -s "$root/short-scp" ] || fail "a list that never reaches stable still shipped: $(tr '\n' ' ' < "$root/short-scp")"
printf '%s\n' 'publish-test: the changes list reaches back to the stable release before it, or nothing ships'

# --- a name already published ships the published bytes -------------------------
# A stable release of a commit the nightly already carries: the host holds
# its archives under the same names, and the edge caches those for 30 days. The
# release ships the host's bytes -- built from the same commit -- not a second
# body; a host body its own sidecar does not name is refused.
host_dir="$root/host"
mkdir -p "$host_dir/dl"
printf 'the nightly of this commit\n' > "$host_dir/dl/nodecode-latest999-x86_64-linux.tar.gz"
(cd "$host_dir/dl" && sha256sum nodecode-latest999-x86_64-linux.tar.gz > nodecode-latest999-x86_64-linux.tar.gz.sha256)
PUBLISH_TEST_HOST="$host_dir" publish fresh-adopt adopt || { cat "$root/adopt-errors" >&2; fail 'a release over a nightly of its commit failed'; }
grep -q 'nodecode-latest999-x86_64-linux.tar.gz is already published' "$root/adopt-output" || fail 'the published bytes were not said'
cmp -s "$host_dir/dl/nodecode-latest999-x86_64-linux.tar.gz" "$sandbox/fresh-adopt/nodecode-latest999-x86_64-linux.tar.gz" \
  || fail 'the release does not carry the bytes the host published'
grep -q 'stable-x86_64-linux points at latest999' "$root/adopt-output" || fail 'the release over a nightly moved no pointer'
printf '0000000000000000000000000000000000000000000000000000000000000000  nodecode-latest999-x86_64-linux.tar.gz\n' \
  > "$host_dir/dl/nodecode-latest999-x86_64-linux.tar.gz.sha256"
if PUBLISH_TEST_HOST="$host_dir" publish fresh-torn torn; then fail 'a host body its sidecar does not name was taken'; fi
grep -q 'which its sidecar there (0000000000000000000000000000000000000000000000000000000000000000) does not name' "$root/torn-errors" \
  || fail "the torn host copy was not named: $(cat "$root/torn-errors")"
[ ! -s "$root/torn-scp" ] || fail "a torn host copy still shipped: $(tr '\n' ' ' < "$root/torn-scp")"
printf '%s\n' 'publish-test: a name the host already holds ships its published bytes, and a torn one moves nothing'

# --- a stable release carries the nightly it is past ----------------------------
# A home on the nightly channel reads the nightly pointers alone: a stable
# release of a commit past the nightly moves each nightly pointer naming a
# commit it carries, in the same write as stable's. One naming a newer commit
# stays, and one already naming the release is not written again.
nightly_host="$root/nightly-host"
mkdir -p "$nightly_host/dl"
printf 'olderaaaa\n' > "$nightly_host/dl/nightly-x86_64-linux"
printf 'newerbbbb\n' > "$nightly_host/dl/nightly-x86_64-windows"
printf 'latest999\n' > "$nightly_host/dl/nightly-arm64-darwin"
PUBLISH_TEST_NO_BUILD=1 PUBLISH_TEST_HOST="$nightly_host" PUBLISH_TEST_NEWER=newerbbbb publish dist follow \
  || { cat "$root/follow-errors" >&2; fail 'a stable release past the nightly failed'; }
grep -qx 'nightly-x86_64-linux' "$root/follow-scp" || fail "the nightly it carries did not move: $(tr '\n' ' ' < "$root/follow-scp")"
grep -q 'nightly-x86_64-linux names olderaaaa, which latest999 carries: it moves with stable' "$root/follow-output" \
  || fail "the nightly's move was not said: $(cat "$root/follow-output")"
grep -q 'nightly-x86_64-linux points at latest999' "$root/follow-output" || fail 'the moved nightly was not read back at the edge'
! grep -qx 'nightly-x86_64-windows' "$root/follow-scp" || fail 'a nightly past the release was moved back'
grep -q 'nightly-x86_64-windows names newerbbbb, which latest999 does not carry: it stays' "$root/follow-output" \
  || fail "the nightly that stays was not said: $(cat "$root/follow-output")"
! grep -qx 'nightly-arm64-darwin' "$root/follow-scp" || fail 'a nightly already naming the release was written again'
for platform in x86_64-linux arm64-darwin x86_64-darwin x86_64-windows; do
  grep -qx "stable-$platform" "$root/follow-scp" || fail "stable-$platform was never shipped beside the nightly"
done
[ "$(grep -n '^nightly-x86_64-linux$' "$root/follow-scp" | cut -d: -f1)" -gt "$(grep -n '^nodecode-' "$root/follow-scp" | tail -n 1 | cut -d: -f1)" ] \
  || fail 'the nightly pointer shipped before an archive it names'
PUBLISH_TEST_NO_BUILD=1 PUBLISH_TEST_HOST="$nightly_host" NODECODE_PUBLISH_CHANNEL=nightly publish dist nightly-only \
  || { cat "$root/nightly-only-errors" >&2; fail 'a nightly over a host with nightly pointers failed'; }
! grep -q 'moves with stable' "$root/nightly-only-output" || fail 'a nightly publish read the nightly as a stable one would'
printf '%s\n' 'publish-test: a stable release moves the nightly pointers it carries, and leaves a newer one'

# --- the Windows arm runs on the build host -----------------------------------
# A Windows guest is a whole VM: pack-windows.sh starts it on the host that
# NODECODE_WINBOX_HOST names and never on the publishing machine, so without
# that setting it stops before any podman, and with it every container call
# goes over ssh to that host.
pw_bin="$root/pw-bin"
mkdir -p "$pw_bin" "$root/pw-out"
: > "$root/pw-empty.env"
cat > "$pw_bin/podman" <<'EOF'
#!/bin/sh
printf '%s\n' "$*" >> "$PW_TEST_PODMAN"
exit 1
EOF
cat > "$pw_bin/ssh" <<'EOF'
#!/bin/sh
while [ "$#" -gt 0 ]; do
  case "$1" in -o|-i|-p) shift 2 ;; -*) shift ;; *) break ;; esac
done
printf '%s | %s\n' "$1" "$*" >> "$PW_TEST_SSH"
exit 1
EOF
chmod +x "$pw_bin/podman" "$pw_bin/ssh"
pack_windows() {
  env -u NODECODE_WINBOX_HOST PATH="$pw_bin:$PATH" NODECODE_PUBLISH_CONFIG="$root/pw-empty.env" \
    PW_TEST_PODMAN="$root/pw-podman" PW_TEST_SSH="$root/pw-ssh" "$@" \
    bash "$repo/tools/release/pack-windows.sh" HEAD "$root/pw-out" 2> "$root/pw-errors"
}
: > "$root/pw-podman"; : > "$root/pw-ssh"
if pack_windows; then fail 'pack-windows ran without NODECODE_WINBOX_HOST'; fi
grep -q 'NODECODE_WINBOX_HOST is not set' "$root/pw-errors" \
  || fail "the missing build host was not named: $(cat "$root/pw-errors")"
[ ! -s "$root/pw-podman" ] || fail "pack-windows ran podman here: $(cat "$root/pw-podman")"
[ ! -s "$root/pw-ssh" ] || fail "pack-windows reached a host it was never given: $(cat "$root/pw-ssh")"
: > "$root/pw-podman"; : > "$root/pw-ssh"
if pack_windows NODECODE_WINBOX_HOST=buildbox; then fail 'pack-windows ran against a host with no rig'; fi
grep -q 'buildbox holds no rig at ~/nodecode-winbox' "$root/pw-errors" \
  || fail "the rigless build host was not named: $(cat "$root/pw-errors")"
grep -q '^buildbox | .*podman' "$root/pw-ssh" \
  || fail "the rig check did not ask buildbox: $(cat "$root/pw-ssh")"
[ ! -s "$root/pw-podman" ] || fail "pack-windows ran podman here: $(cat "$root/pw-podman")"
[ ! -e "$root/pw-out/nodecode-$(git rev-parse --short=9 HEAD)-x86_64-windows.zip" ] \
  || fail 'a rigless build host still left a zip'
printf '%s\n' 'publish-test: the Windows arm needs its build host and never runs podman here'

# --- Bunny Storage upload + pointer purge without web restart -----------------
: > "$root/bunny-put"
: > "$root/bunny-purge"
PUBLISH_TEST_NO_BUILD=1   BUNNY_DL_STORAGE_KEY=test-storage-key   BUNNY_API_KEY=test-api-key   PUBLISH_TEST_BUNNY_PUT="$root/bunny-put"   PUBLISH_TEST_BUNNY_PURGE="$root/bunny-purge"   publish dist bunny   || { cat "$root/bunny-errors" >&2; fail 'Bunny Storage publish failed'; }
grep -q 'https://storage.bunnycdn.com/nodecode-dl/dl/nodecode-latest999-x86_64-linux.tar.gz ' "$root/bunny-put"   || fail 'Linux tarball was not uploaded to Bunny Storage'
grep -q 'https://storage.bunnycdn.com/nodecode-dl/dl/nodecode-latest999-x86_64-linux.tar.gz.sha256 ' "$root/bunny-put"   || fail 'Linux sidecar was not uploaded to Bunny Storage'
! grep -q 'changes-' "$root/bunny-put"   || fail 'changes list should stay on origin, not Bunny Storage'
grep -q 'url=https://test.invalid/dl/stable-x86_64-linux' "$root/bunny-purge"   || fail 'stable pointer was not purged at Bunny'
grep -q 'url=https://test.invalid/install.sh' "$root/bunny-purge"   || fail 'install.sh was not purged at Bunny'
printf '%s\n' 'publish-test: archives upload to Bunny Storage with checksums, pointers purge, and web never restarts'
