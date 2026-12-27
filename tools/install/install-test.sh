#!/bin/sh
# install-test.sh --- focused regression for the active-unit installer refresh.
#
# The release download and executable are fake, but the unit discovery and
# environment handoff are real. This keeps the test independent of a running
# user manager and of the release host.
set -eu

# The installer finds the active units under $XDG_CONFIG_HOME, else $HOME/.config.
# A caller's XDG_CONFIG_HOME would point it at the caller's own units instead
# of the fake home below: the refresh then hands their gateway's home to the
# fake binary and the check on NODECODE_HOME fails.
unset XDG_CONFIG_HOME
here="$(cd "$(dirname "$0")" && pwd)"

root="$(mktemp -d)"
trap 'rm -rf "$root"' EXIT INT TERM

release="$root/release"
mkdir -p "$release/nodecode-test-x86_64-linux"
printf '%s\n' '#!/bin/sh' 'case "${1:-}" in' '  --help) printf "%s\\n" "usage: nodecode" ;;' '  gateway) [ "${2:-}" = restart ] || exit 1; if [ -n "${NODECODE_INSTALL_TEST_OLD:-}" ] && [ "${3:-}" = --force ]; then exit 2; fi; printf "NODECODE_HOME=%s\\nHOME=%s\\nPWD=%s\\nXDG_CONFIG_HOME=%s\\nARGS=%s\\n" "${NODECODE_HOME:-}" "${HOME:-}" "$(pwd -P)" "${XDG_CONFIG_HOME:-}" "$*" >> "$NODECODE_INSTALL_TEST_TRACE" ;;' '  *) exit 1 ;;' 'esac' > "$release/nodecode-test-x86_64-linux/nodecode"
chmod +x "$release/nodecode-test-x86_64-linux/nodecode"
tar -czf "$release/nodecode-test-x86_64-linux.tar.gz" -C "$release" nodecode-test-x86_64-linux
sha256sum "$release/nodecode-test-x86_64-linux.tar.gz" > "$release/nodecode-test-x86_64-linux.tar.gz.sha256"

fake_bin="$root/bin"
mkdir -p "$fake_bin"
cat > "$fake_bin/systemctl" <<'EOF'
#!/bin/sh
if [ "${2:-}" = is-active ] && [ "${3:-}" = --quiet ]; then
  case " ${NODECODE_INSTALL_TEST_ACTIVE:-nodecode-gateway.service} " in
    *" ${4:-} "*) exit 0 ;;
  esac
fi
exit 1
EOF
chmod +x "$fake_bin/systemctl"

home="$root/home"
mkdir -p "$home/.config/systemd/user" "$home/.local/bin"
printf '%s\n' \
  "# nodecode gateway: $root/organism/" \
  '[Unit]' \
  '[Service]' \
  'Type=simple' \
  "ExecStart=\"$root/install/current/nodecode\" gateway run" > "$home/.config/systemd/user/nodecode-gateway.service"

PATH="$fake_bin:$PATH" \
HOME="$home" \
NODECODE_HOME="$root/install" \
NODECODE_VERSION=test \
NODECODE_BASE_URL="file://$release" \
NODECODE_INSTALL_TEST_TRACE="$root/trace" \
  sh "$(dirname "$0")/install.sh" --no-modify-path > "$root/output"

grep -q 'refreshing active gateway nodecode-gateway.service' "$root/output"
grep -q 'refreshed and restarted nodecode-gateway.service on test' "$root/output"
grep -q "NODECODE_HOME=$root/organism" "$root/trace"
grep -q "XDG_CONFIG_HOME=$home/.config" "$root/trace"
printf '%s\n' 'install-test: active gateway refresh carries the systemd config root'

# The installer's restart is forced: it is meant from wherever it runs, a
# gateway's own tool shell included. A build from before --force refuses the
# word with exit 2, and is asked again without it.
grep -qx 'ARGS=gateway restart --force' "$root/trace"
sed -i.bak "s|$root/install/current|$root/install-old/current|" "$home/.config/systemd/user/nodecode-gateway.service"
rm "$home/.config/systemd/user/nodecode-gateway.service.bak"
PATH="$fake_bin:$PATH" \
HOME="$home" \
NODECODE_HOME="$root/install-old" \
NODECODE_VERSION=test \
NODECODE_BASE_URL="file://$release" \
NODECODE_INSTALL_TEST_TRACE="$root/trace-old" \
NODECODE_INSTALL_TEST_OLD=1 \
  sh "$(dirname "$0")/install.sh" --no-modify-path > "$root/output-old"
grep -q 'refreshed and restarted nodecode-gateway.service on test' "$root/output-old"
grep -qx 'ARGS=gateway restart' "$root/trace-old"
printf '%s\n' 'install-test: the refresh forces its restart, and asks a build without --force plainly'

# --- only this install's gateways, each in its own environment ----------------
# An install into a scratch NODECODE_HOME restarted every gateway on the
# machine onto its scratch build, each unit written again with the installer's
# $HOME and its folder. A gateway another install or a build tree runs is left
# as it is; this install's own are restarted with the unit's HOME, else the
# account's, the unit's config root and its own folder.
units="$home/.config/systemd/user"
rm "$units/nodecode-gateway.service"
mkdir -p "$root/own-folder" "$root/elsewhere" "$root/tree"
gw() { # NAME PROGRAM ENVIRONMENT-LINE...
  name=$1 program=$2; shift 2
  { printf '%s\n' "# nodecode gateway: $root/$name/" '[Unit]' '[Service]' 'Type=notify' \
      "ExecStart=\"$program\" gateway run" "WorkingDirectory=$root/own-folder"
    for line; do printf 'Environment="%s"\n' "$line"; done; } > "$units/nodecode-gateway-$name.service"
}
gw own "$root/install-own/current/nodecode" "XDG_CONFIG_HOME=$home/.config"
gw own-home "$root/install-own/current/nodecode" "HOME=$home"
gw other "$root/install/current/nodecode"
gw tree "$root/tree/nodecode"
(cd "$root/elsewhere" &&
  PATH="$fake_bin:$PATH" \
  HOME="$home" \
  NODECODE_HOME="$root/install-own" \
  NODECODE_VERSION=test \
  NODECODE_BASE_URL="file://$release" \
  NODECODE_INSTALL_TEST_TRACE="$root/trace-own" \
  NODECODE_INSTALL_TEST_ACTIVE='nodecode-gateway-own.service nodecode-gateway-own-home.service nodecode-gateway-other.service nodecode-gateway-tree.service' \
    sh "$here/install.sh" --no-modify-path > "$root/output-own")
ofail() { printf 'install-test: %s\n' "$1" >&2; cat "$root/output-own" "$root/trace-own" >&2; exit 1; }
call() { awk -v h="NODECODE_HOME=$root/$1" '$0 == h { p = 1; print; next } /^NODECODE_HOME=/ { p = 0 } p' "$root/trace-own"; }
[ "$(grep -c '^ARGS=' "$root/trace-own")" -eq 2 ] || ofail 'the refresh restarted a gateway this install does not run'
grep -q 'left active gateway nodecode-gateway-other.service as it is' "$root/output-own" || ofail 'a gateway another install runs is not named as left'
grep -q 'left active gateway nodecode-gateway-tree.service as it is' "$root/output-own" || ofail 'a gateway a build tree runs is not named as left'
account="$(getent passwd "$(id -u)" | cut -d: -f6)"
folder="$(cd "$root/own-folder" && pwd -P)"
call own | grep -qx "HOME=$account" || ofail "a unit with no HOME was handed the installer's, not the account's"
call own | grep -qx "PWD=$folder" || ofail "the restart ran in the installer's folder, not the unit's"
call own | grep -qx "XDG_CONFIG_HOME=$home/.config" || ofail "the unit's own config root was not kept"
call own-home | grep -qx "HOME=$home" || ofail "a unit's own HOME was not kept"
call own-home | grep -qx 'XDG_CONFIG_HOME=' || ofail "a unit whose HOME holds its folder was handed a config root it never named"
call own-home | grep -qx "PWD=$folder" || ofail "the restart ran in the installer's folder, not the unit's"
printf '%s\n' "install-test: the refresh restarts only this install's gateways, each with its own HOME, config root and folder"

# --- the channel pointer names the release ----------------------------------
# No release is written into the installer any more: it reads
# <base>/<channel>-<arch>-<os>, the same file a running organism's own update
# check reads. A Mac could not upgrade itself while that pointer was never
# written, so its absence is a named failure here, not a silent one.
release="$root/pointer"; mkdir -p "$release"
cp -r "$root/release/nodecode-test-x86_64-linux" "$release/nodecode-abcdef1-x86_64-linux"
tar -czf "$release/nodecode-abcdef1-x86_64-linux.tar.gz" -C "$release" nodecode-abcdef1-x86_64-linux
sha256sum "$release/nodecode-abcdef1-x86_64-linux.tar.gz" > "$release/nodecode-abcdef1-x86_64-linux.tar.gz.sha256"
printf '%s\n' 'abcdef1' > "$release/stable-x86_64-linux"

PATH="$fake_bin:$PATH" \
HOME="$home" \
NODECODE_HOME="$root/install-pointer" \
NODECODE_BASE_URL="file://$release" \
NODECODE_INSTALL_TEST_TRACE="$root/trace-pointer" \
  sh "$(dirname "$0")/install.sh" --no-modify-path > "$root/output-pointer"

grep -q "reading file://$release/stable-x86_64-linux" "$root/output-pointer"
grep -q 'release abcdef1' "$root/output-pointer"
grep -q 'current is abcdef1' "$root/output-pointer"
grep -q 'sha256 verified' "$root/output-pointer"

# A channel with no pointer published for this platform: the install stops and
# names the URL it asked, instead of fetching a name that is not there.
if PATH="$fake_bin:$PATH" \
   HOME="$home" \
   NODECODE_CHANNEL=beta \
   NODECODE_HOME="$root/install-missing" \
   NODECODE_BASE_URL="file://$release" \
   NODECODE_INSTALL_TEST_TRACE="$root/trace-missing" \
     sh "$(dirname "$0")/install.sh" --no-modify-path > "$root/output-missing" 2>&1; then
  printf '%s\n' 'install-test: an unwritten pointer did not stop the install' >&2
  exit 1
fi
grep -q 'no beta release is published for x86_64-linux yet' "$root/output-missing"
printf '%s\n' 'install-test: the channel pointer names the release, and its absence is named'
# --- installs into one home take turns ---------------------------------------
# Several installs at once into one home (a second curl | sh, or an update
# beside a manual install) each lay out and probe the same folder; without a
# turn, one removed the folder while another probed it and both failed. The
# probe here is slow so the overlap is certain.
release="$root/slow"; mkdir -p "$release/nodecode-slow-x86_64-linux"
printf '%s\n' '#!/bin/sh' 'case "${1:-}" in' '  --help) sleep 0.3; printf "%s\\n" "usage: nodecode" ;;' '  *) exit 1 ;;' 'esac' > "$release/nodecode-slow-x86_64-linux/nodecode"
chmod +x "$release/nodecode-slow-x86_64-linux/nodecode"
tar -czf "$release/nodecode-slow-x86_64-linux.tar.gz" -C "$release" nodecode-slow-x86_64-linux
sha256sum "$release/nodecode-slow-x86_64-linux.tar.gz" > "$release/nodecode-slow-x86_64-linux.tar.gz.sha256"
bare="$root/bare"; mkdir -p "$bare"
slow() {
  PATH="$fake_bin:$PATH" HOME="$bare" NODECODE_HOME="$root/install-slow" NODECODE_VERSION=slow \
  NODECODE_BASE_URL="file://$release" sh "$(dirname "$0")/install.sh" --no-modify-path > "$root/output-slow-$1" 2>&1
}
pids=''
for n in 1 2 3 4; do slow "$n" & pids="$pids $!"; done
failed=0
for pid in $pids; do wait "$pid" || failed=$((failed + 1)); done
if [ "$failed" -ne 0 ]; then
  printf 'install-test: %s of 4 concurrent installs failed\n' "$failed" >&2
  cat "$root"/output-slow-* >&2
  exit 1
fi
[ ! -e "$root/install-slow/.install-lock" ] || { printf '%s\n' 'install-test: the install lock was left behind' >&2; exit 1; }
"$root/install-slow/current/nodecode" --help | grep -q 'usage: nodecode'

# A lock whose owner died is taken over rather than waited on.
mkdir "$root/install-slow/.install-lock"
sh -c 'exit 0' & dead=$!; wait "$dead"
printf '%s\n' "$dead" > "$root/install-slow/.install-lock/pid"
slow stale || { printf '%s\n' 'install-test: a dead owner held the install lock' >&2; cat "$root/output-slow-stale" >&2; exit 1; }
printf '%s\n' 'install-test: installs into one home take turns, and a dead owner releases its turn'

# --- a release already laid out is kept ---------------------------------------
# A label names one build: installing it again re-downloaded the whole tarball
# and replaced the folder (a running organism's own files among them). A copy
# that answers beside its src/ is kept and only the links move; a broken one is
# laid out again; --force or NODECODE_FORCE=1 downloads it regardless.
release="$root/kept"; mkdir -p "$release/nodecode-kept-x86_64-linux/src"
printf '%s\n' '#!/bin/sh' 'case "${1:-}" in' '  --help) sleep 0.2; printf "%s\\n" "usage: nodecode" ;;' '  *) exit 1 ;;' 'esac' > "$release/nodecode-kept-x86_64-linux/nodecode"
chmod +x "$release/nodecode-kept-x86_64-linux/nodecode"
tar -czf "$release/nodecode-kept-x86_64-linux.tar.gz" -C "$release" nodecode-kept-x86_64-linux
sha256sum "$release/nodecode-kept-x86_64-linux.tar.gz" > "$release/nodecode-kept-x86_64-linux.tar.gz.sha256"
kept() {
  out="$root/output-kept-$1"; shift
  PATH="$fake_bin:$PATH" HOME="$bare" NODECODE_HOME="$root/install-kept" NODECODE_VERSION=kept \
  NODECODE_BASE_URL="file://$release" sh "$(dirname "$0")/install.sh" --no-modify-path "$@" > "$out" 2>&1
}
fail() { printf 'install-test: %s\n' "$1" >&2; cat "$root"/output-kept-* >&2; exit 1; }

# Four at once into an empty home: one lays the release out, the rest keep it.
pids=''
for n in 1 2 3 4; do kept "race$n" & pids="$pids $!"; done
failed=0
for pid in $pids; do wait "$pid" || failed=$((failed + 1)); done
[ "$failed" -eq 0 ] || fail "$failed of 4 concurrent installs of one release failed"
laid="$(cat "$root"/output-kept-race* | grep -c 'laid out kept at' || true)"
[ "$laid" -eq 1 ] || fail "4 concurrent installs laid one release out $laid times"

# Again, with the tarball gone: nothing is downloaded, the folder is not replaced.
printf '%s\n' witness > "$root/install-kept/kept/src/witness"
mv "$release/nodecode-kept-x86_64-linux.tar.gz" "$release/away.tar.gz"
kept again || fail 'a reinstall of the laid-out release reached for the download'
grep -q 'kept is already laid out at' "$root/output-kept-again" || fail 'the reinstall did not say it kept the release'
grep -q 'downloading' "$root/output-kept-again" && fail 'the reinstall downloaded the release again'
[ -f "$root/install-kept/kept/src/witness" ] || fail 'the reinstall replaced the laid-out folder'
"$root/install-kept/current/nodecode" --help | grep -q 'usage: nodecode'
mv "$release/away.tar.gz" "$release/nodecode-kept-x86_64-linux.tar.gz"

# --force downloads it again, as NODECODE_FORCE=1 does.
kept force --force || fail '--force did not install'
grep -q 'downloading' "$root/output-kept-force" || fail '--force did not download'
[ ! -f "$root/install-kept/kept/src/witness" ] || fail '--force kept the old folder'
printf '%s\n' witness > "$root/install-kept/kept/src/witness"
NODECODE_FORCE=1 kept forceenv || fail 'NODECODE_FORCE=1 did not install'
grep -q 'downloading' "$root/output-kept-forceenv" || fail 'NODECODE_FORCE=1 did not download'

# A laid-out copy that does not answer is laid out again.
printf '%s\n' '#!/bin/sh' 'exit 1' > "$root/install-kept/kept/nodecode"
kept broken || fail 'a broken laid-out copy stopped the reinstall'
grep -q 'laid out kept at' "$root/output-kept-broken" || fail 'a broken laid-out copy was kept'
"$root/install-kept/current/nodecode" --help | grep -q 'usage: nodecode'
[ ! -e "$root/install-kept/.install-lock" ] || fail 'the install lock was left behind'
printf '%s\n' 'install-test: a release already laid out is kept, a broken one replaced, --force downloads'

# --- the glibc floor ---------------------------------------------------------
# pack.sh refuses a Linux build importing anything above GLIBC_2.34, so 22.04's
# 2.35 installs and 20.04's 2.31 is refused before the download, naming 2.34.
floor() { # NAME LDD-LINE
  mkdir -p "$root/ldd-$1"
  printf '#!/bin/sh\nprintf "%%s\\n" "%s"\n' "$2" > "$root/ldd-$1/ldd"
  chmod +x "$root/ldd-$1/ldd"
  PATH="$root/ldd-$1:$PATH" HOME="$home" NODECODE_HOME="$root/install-glibc-$1" NODECODE_VERSION=test \
  NODECODE_BASE_URL="file://$root/release" NODECODE_INSTALL_TEST_TRACE="$root/trace-glibc" \
    sh "$(dirname "$0")/install.sh" --no-modify-path > "$root/output-glibc-$1" 2>&1
}
floor jammy 'ldd (Ubuntu GLIBC 2.35-0ubuntu3.15) 2.35' || fail 'glibc 2.35 (Ubuntu 22.04) was refused'
grep -q 'sha256 verified' "$root/output-glibc-jammy" || fail 'glibc 2.35 did not reach the download'
if floor focal 'ldd (Ubuntu GLIBC 2.31-0ubuntu9.16) 2.31'; then fail 'glibc 2.31 (Ubuntu 20.04) installed'; fi
grep -q 'glibc 2.31 is too old .* needs 2.34 or newer' "$root/output-glibc-focal" || fail 'the refusal did not name 2.34'
grep -q 'downloading' "$root/output-glibc-focal" && fail 'glibc 2.31 downloaded before the refusal'
printf '%s\n' 'install-test: glibc 2.35 installs, 2.31 is refused before the download'

# --- the macOS floor, Rosetta detection, and no Homebrew ---------------------
# A Mac build runs on its floor and later: macOS 11 (Big Sur) on Apple Silicon,
# 10.15 (Catalina) on Intel, compared as major and minor numbers -- 10.9 is
# older than 10.15, not newer. On Apple Silicon running under Rosetta, uname -m
# says x86_64 while sysctl.proc_translated answers 1; the installer switches to
# the native arm64 build before checking the floor and downloading. Past the
# floor, a Mac without Homebrew goes on to the download: the release carries
# its OpenSSL and roots. uname, sw_vers and sysctl are fakes, and the fake
# release has no Mac tarball, so a Mac that passes stops at the download.
# shellcheck disable=SC2016 # the fakes' own $1
mac() { # NAME ARCH MACOS [TRANSLATED: 0|1|missing]
  translated="${4:-0}"
  mkdir -p "$root/mac-$1"
  printf '#!/bin/sh\ncase "$1" in -s) echo Darwin ;; -m) echo %s ;; *) exit 1 ;; esac\n' "$2" > "$root/mac-$1/uname"
  printf '#!/bin/sh\n[ "$1" = -productVersion ] && echo %s\n' "$3" > "$root/mac-$1/sw_vers"
  if [ "$translated" = missing ]; then
    printf '#!/bin/sh\necho "sysctl: unknown oid" >&2; exit 1\n' > "$root/mac-$1/sysctl"
  else
    printf '#!/bin/sh\n[ "$1" = -n ] && [ "$2" = sysctl.proc_translated ] && echo %s\n' "$translated" > "$root/mac-$1/sysctl"
  fi
  chmod +x "$root/mac-$1/uname" "$root/mac-$1/sw_vers" "$root/mac-$1/sysctl"
  PATH="$root/mac-$1:$PATH" HOME="$bare" NODECODE_HOME="$root/install-mac-$1" NODECODE_VERSION=test \
  NODECODE_BASE_URL="file://$root/release" sh "$(dirname "$0")/install.sh" --no-modify-path > "$root/output-mac-$1" 2>&1
}
mfail() { printf 'install-test: %s\n' "$1" >&2; cat "$root/output-mac-$2" >&2; exit 1; }
# shellcheck disable=SC2086 # CASE is its words
for case in 'intel-mojave x86_64 10.14.6 0' 'intel-mavericks x86_64 10.9.5 0' \
            'arm-catalina arm64 10.15.7 0' 'rosetta-catalina x86_64 10.15.7 1'; do
  set -- $case
  if mac "$1" "$2" "$3" "$4"; then mfail "macOS $3 on $2 (translated=$4) installed" "$1"; fi
  case "$2:$4" in arm64:*|x86_64:1) floor='11 (Big Sur)' ;; *) floor='10.15 (Catalina)' ;; esac
  grep -q "macOS $3 is too old - nodecode needs $floor or newer" "$root/output-mac-$1" \
    || mfail "macOS $3 on $2 (translated=$4) was not refused naming $floor" "$1"
  grep -q 'downloading' "$root/output-mac-$1" && mfail "macOS $3 on $2 downloaded before the refusal" "$1"
done
# shellcheck disable=SC2086 # CASE is its words
for case in 'intel-catalina x86_64 10.15.7 0 x86_64' 'intel-catalina-0 x86_64 10.15 0 x86_64' \
            'intel-no-oid x86_64 10.15.7 missing x86_64' 'intel-bigsur x86_64 11.7.10 0 x86_64' \
            'intel-sequoia x86_64 15.7 0 x86_64' 'arm-bigsur arm64 11.0 0 arm64' \
            'arm-sonoma arm64 14.7.1 0 arm64' 'arm-sequoia arm64 15.0 0 arm64' \
            'arm-tahoe arm64 26.1 0 arm64' 'rosetta-bigsur x86_64 11.0 1 arm64' \
            'rosetta-sequoia x86_64 15.7 1 arm64'; do
  set -- $case
  if mac "$1" "$2" "$3" "$4"; then mfail "macOS $3 on $2 (translated=$4) installed from a release with no Mac tarball" "$1"; fi
  grep -q 'too old' "$root/output-mac-$1" && mfail "macOS $3 on $2 (translated=$4) was refused as too old" "$1"
  grep -q -i 'brew' "$root/output-mac-$1" && mfail "macOS $3 on $2 (translated=$4) was sent to Homebrew" "$1"
  if [ "$4" = 1 ]; then
    grep -q 'Apple Silicon under Rosetta detected' "$root/output-mac-$1" \
      || mfail "Rosetta on macOS $3 did not announce native arm64 selection" "$1"
  fi
  grep -q "nodecode-test-$5-darwin.tar.gz" "$root/output-mac-$1" \
    || mfail "macOS $3 on $2 (translated=$4) did not go on to $5-darwin tarball" "$1"
done
if mac ppc ppc 10.5 0; then mfail 'a PowerPC Mac installed' ppc; fi
grep -q 'no build for ppc' "$root/output-mac-ppc" || mfail 'a PowerPC Mac was not refused by name' ppc
printf '%s\n' 'install-test: a Mac is held to its floor (11 on Apple Silicon, 10.15 on Intel), Rosetta picks arm64, and no Homebrew is needed'

# --- a release is installed only as its host vouches for it ------------------
# The sha256 sidecar was optional: a host that served none had its tarball
# installed after a WARNING, so whoever could serve the tarball needed no
# sidecar to go with it. Its absence now stops the install before anything is
# laid out. Plain http is refused before anything is read, and a label that is
# not one -- `..' made the reinstall's folder the install root's parent --
# never reaches the download.
release="$root/vouch"; mkdir -p "$release"
cp -r "$root/release/nodecode-test-x86_64-linux" "$release/nodecode-bare-x86_64-linux"
tar -czf "$release/nodecode-bare-x86_64-linux.tar.gz" -C "$release" nodecode-bare-x86_64-linux
vouch() { # NAME VERSION BASE
  PATH="$fake_bin:$PATH" HOME="$bare" NODECODE_HOME="$root/install-vouch" NODECODE_VERSION="$2" \
  NODECODE_BASE_URL="$3" sh "$(dirname "$0")/install.sh" --no-modify-path > "$root/output-vouch-$1" 2>&1
}
vfail() { printf 'install-test: %s\n' "$1" >&2; cat "$root"/output-vouch-* >&2; exit 1; }
if vouch nosum bare "file://$release"; then vfail 'a release with no sha256 sidecar installed'; fi
grep -q 'no sha256 is published for' "$root/output-vouch-nosum" || vfail 'the refusal did not name the missing sha256'
[ ! -e "$root/install-vouch/bare" ] || vfail 'a release with no sha256 sidecar was laid out'
if vouch http test "http://127.0.0.1:9/dl"; then vfail 'a plain http release host was taken'; fi
grep -q 'NODECODE_BASE_URL is https:// or file://' "$root/output-vouch-http" || vfail 'the http refusal did not name the rule'
grep -q 'downloading' "$root/output-vouch-http" && vfail 'a plain http release host was read'
for label in .. . ../up a/b; do
  if vouch label "$label" "file://$root/release"; then vfail "the label $label was installed"; fi
  grep -q "NODECODE_VERSION is not a release label: $label" "$root/output-vouch-label" || vfail "the label $label was not refused as one"
  grep -q 'downloading' "$root/output-vouch-label" && vfail "the label $label reached the download"
done
printf '%s\n' 'install-test: no sha256 sidecar, a plain http host or a label like .. is refused before anything is laid out'

# --- older releases are removed ----------------------------------------------
# Every update laid its release out beside the last one and none was ever
# removed: a home that followed the channel held 84 of them, 7.6 GB. A link
# keeps the release it names, the one `current' named before, one laid out
# within the hour and any a process runs from or holds open (a warm launch
# image holds its origin's executable); every other release folder goes, with
# the lay-outs and removals an install that died left behind. A folder that is
# no release label is never touched.
prune="$root/install-prune"; mkdir -p "$prune"
laid() { # LABEL: a release folder that answers, laid out long ago
  mkdir -p "$prune/$1/src"
  printf '%s\n' '#!/bin/sh' 'case "${1:-}" in' '  --help) printf "%s\\n" "usage: nodecode" ;;' '  *) exit 1 ;;' 'esac' > "$prune/$1/nodecode"
  chmod +x "$prune/$1/nodecode"
  touch -t 202001010000 "$prune/$1"
}
for label in 1111111 2222222 3333333 4444444 5555555 6666666 7777777 8888888 notes; do laid "$label"; done
ln -sfn 2222222 "$prune/current"                  # 2222222 is the way back
cp "$(command -v sleep)" "$prune/3333333/nodecode"  # 3333333 runs a process
"$prune/3333333/nodecode" 30 & runs=$!
sh -c 'exec 9< "$1"; exec sleep 30' sh "$prune/4444444/nodecode" & holds=$!  # 4444444 is held open
touch "$prune/5555555"                             # 5555555 was laid out just now
mkdir "$prune/abcdef0.new" "$prune/abcdef1.prune-42" # what a dead install left
sleep 0.2
pfail() { printf 'install-test: %s\n' "$1" >&2; cat "$root/output-prune" >&2; kill "$runs" "$holds" 2>/dev/null; exit 1; }
PATH="$fake_bin:$PATH" HOME="$bare" NODECODE_HOME="$prune" NODECODE_STAGE=link NODECODE_VERSION=7777777 \
  sh "$(dirname "$0")/install.sh" --no-modify-path > "$root/output-prune" 2>&1 || pfail 'the link that prunes failed'
kill "$runs" "$holds" 2>/dev/null || true
[ "$(readlink "$prune/current")" = 7777777 ] || pfail 'current does not name the release linked'
for label in 7777777 2222222 3333333 4444444 5555555 notes; do
  [ -x "$prune/$label/nodecode" ] || pfail "$label was removed"
done
for label in 1111111 6666666 8888888 abcdef0.new abcdef1.prune-42; do
  [ ! -e "$prune/$label" ] || pfail "$label was kept"
done
set -- "$prune"/*.prune-*; [ ! -e "$1" ] || pfail "a removal was left aside: $1"
grep -q 'removed 5 older release folder(s); kept 7777777 and 2222222' "$root/output-prune" || pfail 'the removal was not said'
grep -q 'kept 3333333: something runs from it' "$root/output-prune" || pfail 'the running release was not said'
grep -q 'kept 4444444: something runs from it' "$root/output-prune" || pfail 'the held release was not said'
[ ! -e "$prune/.install-lock" ] || pfail 'the install lock was left behind'
printf '%s\n' 'install-test: a link removes older releases but the way back, a fresh one and any in use'

# --- PATH persistence in shell profiles --------------------------------------
# Default macOS zsh (and Linux profiles that do not add ~/.local/bin) left
# `nodecode' missing in new shells because install.sh only printed an echo line
# without writing to ~/.zprofile. Unless --no-modify-path is passed or a fresh
# login shell already sees ~/.local/bin, install.sh appends the PATH export
# idempotently to the login profile (and ~/.zshrc / ~/.bashrc if present),
# preserving existing files without a trailing newline, and prints an immediate
# command for the open shell.
path_rel="$root/path-release"
mkdir -p "$path_rel/nodecode-test-x86_64-linux/src" "$path_rel/nodecode-test-arm64-darwin/src"
for plat in x86_64-linux arm64-darwin; do
  printf '%s\n' '#!/bin/sh' 'case "${1:-}" in' '  --help) printf "%s\n" "usage: nodecode" ;;' '  *) exit 1 ;;' 'esac' > "$path_rel/nodecode-test-$plat/nodecode"
  chmod +x "$path_rel/nodecode-test-$plat/nodecode"
  tar -czf "$path_rel/nodecode-test-$plat.tar.gz" -C "$path_rel" "nodecode-test-$plat"
  sha256sum "$path_rel/nodecode-test-$plat.tar.gz" > "$path_rel/nodecode-test-$plat.tar.gz.sha256"
done
mac_shim="$root/path-mac-shim"; mkdir -p "$mac_shim"
# shellcheck disable=SC2016 # the fakes' own $1
printf '#!/bin/sh\ncase "$1" in -s) echo Darwin ;; -m) echo arm64 ;; *) exit 1 ;; esac\n' > "$mac_shim/uname"
# shellcheck disable=SC2016 # the fake's own $1
printf '#!/bin/sh\n[ "$1" = -productVersion ] && echo 15.0\n' > "$mac_shim/sw_vers"
chmod +x "$mac_shim/uname" "$mac_shim/sw_vers"
zfail() { printf 'install-test: %s\n' "$1" >&2; cat "$root/output-path-$2" >&2; exit 1; }
zsh_bin="$(command -v zsh 2>/dev/null || printf '/bin/zsh')"
bash_bin="$(command -v bash 2>/dev/null || printf '/bin/bash')"
path_line='export PATH="$HOME/.local/bin:$PATH"'

# 1. Fresh macOS zsh home (no .zprofile, no .zshrc): writes .zprofile, skips .zshrc,
# prints immediate command, and is idempotent on a second run in the same shell.
h_mac="$root/home-mac-fresh"; mkdir -p "$h_mac"
PATH="$mac_shim:$PATH" HOME="$h_mac" SHELL="$zsh_bin" NODECODE_HOME="$h_mac/.local/share/nodecode" \
  NODECODE_VERSION=test NODECODE_BASE_URL="file://$path_rel" \
  sh "$(dirname "$0")/install.sh" > "$root/output-path-mac1" 2>&1 || zfail 'fresh macOS install failed' mac1
grep -qF "added $h_mac/.local/bin to $h_mac/.zprofile" "$root/output-path-mac1" || zfail 'macOS install did not report updating .zprofile' mac1
grep -qF 'open a new shell, then run' "$root/output-path-mac1" || zfail 'macOS install did not tell user to open a new shell' mac1
grep -qF 'export PATH="$HOME/.local/bin:$PATH" && nodecode' "$root/output-path-mac1" || zfail 'macOS install did not print immediate run line' mac1
grep -qxF "$path_line" "$h_mac/.zprofile" || zfail '.zprofile is missing the PATH export' mac1
[ ! -e "$h_mac/.zshrc" ] || zfail 'fresh macOS install unexpectedly created .zshrc' mac1
if [ -x "$zsh_bin" ]; then
  found_zsh="$(env -i HOME="$h_mac" "$zsh_bin" -lc 'command -v nodecode' </dev/null 2>/dev/null || true)"
  [ "$found_zsh" = "$h_mac/.local/bin/nodecode" ] || zfail "fresh login zsh did not resolve nodecode (got: $found_zsh)" mac1
fi
PATH="$mac_shim:$PATH" HOME="$h_mac" SHELL="$zsh_bin" NODECODE_HOME="$h_mac/.local/share/nodecode" \
  NODECODE_VERSION=test NODECODE_BASE_URL="file://$path_rel" \
  sh "$(dirname "$0")/install.sh" > "$root/output-path-mac2" 2>&1 || zfail 'second macOS install failed' mac2
[ "$(grep -cF "$path_line" "$h_mac/.zprofile")" -eq 1 ] || zfail 'second macOS install duplicated .zprofile line' mac2
grep -qF 'added ' "$root/output-path-mac2" && zfail 'second macOS install reported adding PATH again' mac2

# 2. macOS zsh with pre-existing .zshrc lacking trailing newline (and commented-out PATH):
# updates both .zprofile and .zshrc without corrupting the last line, and stays idempotent.
h_mac_rc="$root/home-mac-zshrc"; mkdir -p "$h_mac_rc"
printf '# export PATH="$HOME/.local/bin:$PATH"\nalias ll="ls -la"' > "$h_mac_rc/.zshrc"
PATH="$mac_shim:$PATH" HOME="$h_mac_rc" SHELL="$zsh_bin" NODECODE_HOME="$h_mac_rc/.local/share/nodecode" \
  NODECODE_VERSION=test NODECODE_BASE_URL="file://$path_rel" \
  sh "$(dirname "$0")/install.sh" > "$root/output-path-macrc" 2>&1 || zfail 'macOS .zshrc install failed' macrc
grep -qF "added $h_mac_rc/.local/bin to $h_mac_rc/.zprofile and $h_mac_rc/.zshrc" "$root/output-path-macrc" \
  || zfail 'macOS install did not report updating .zprofile and .zshrc' macrc
[ "$(sed -n '2p' "$h_mac_rc/.zshrc")" = 'alias ll="ls -la"' ] || zfail '.zshrc existing line was corrupted' macrc
[ "$(sed -n '3p' "$h_mac_rc/.zshrc")" = "$path_line" ] || zfail '.zshrc did not get PATH line on its own line' macrc
PATH="$mac_shim:$PATH" HOME="$h_mac_rc" SHELL=/nonexistent/zsh NODECODE_HOME="$h_mac_rc/.local/share/nodecode" \
  NODECODE_VERSION=test NODECODE_BASE_URL="file://$path_rel" \
  sh "$(dirname "$0")/install.sh" > "$root/output-path-macrc2" 2>&1 || zfail 'repeat macOS .zshrc install failed' macrc2
[ "$(grep -cxF "$path_line" "$h_mac_rc/.zprofile")" -eq 1 ] || zfail '.zprofile duplicated without login probe' macrc2
[ "$(grep -cxF "$path_line" "$h_mac_rc/.zshrc")" -eq 1 ] || zfail '.zshrc duplicated without login probe' macrc2

# 3. Linux bash whose ~/.profile already adds ~/.local/bin (Ubuntu/Debian default):
# leaves ~/.profile untouched.
h_ubu="$root/home-ubuntu"; mkdir -p "$h_ubu"
printf 'if [ -d "$HOME/.local/bin" ]; then\n  PATH="$HOME/.local/bin:$PATH"\nfi\n' > "$h_ubu/.profile"
cp "$h_ubu/.profile" "$root/ubuntu-profile.before"
PATH="$fake_bin:$PATH" HOME="$h_ubu" SHELL="$bash_bin" NODECODE_HOME="$h_ubu/.local/share/nodecode" \
  NODECODE_VERSION=test NODECODE_BASE_URL="file://$path_rel" \
  sh "$(dirname "$0")/install.sh" > "$root/output-path-ubu" 2>&1 || zfail 'Ubuntu-style Linux install failed' ubu
cmp -s "$h_ubu/.profile" "$root/ubuntu-profile.before" || zfail 'install modified a ~/.profile that already adds ~/.local/bin' ubu
grep -qF 'added ' "$root/output-path-ubu" && zfail 'Ubuntu-style install claimed to edit a profile' ubu
grep -qF 'export PATH="$HOME/.local/bin:$PATH" && nodecode' "$root/output-path-ubu" || zfail 'Ubuntu-style install missed immediate run line' ubu

# 4. Linux bash with ~/.bash_profile shadowing ~/.profile and existing ~/.bashrc:
# updates ~/.bash_profile and ~/.bashrc, leaves ~/.profile untouched.
h_bp="$root/home-bash-profile"; mkdir -p "$h_bp"
printf '# custom bash_profile\n' > "$h_bp/.bash_profile"
printf '# custom bashrc\n' > "$h_bp/.bashrc"
PATH="$fake_bin:$PATH" HOME="$h_bp" SHELL="$bash_bin" NODECODE_HOME="$h_bp/.local/share/nodecode" \
  NODECODE_VERSION=test NODECODE_BASE_URL="file://$path_rel" \
  sh "$(dirname "$0")/install.sh" > "$root/output-path-bp" 2>&1 || zfail 'bash_profile install failed' bp
grep -qxF "$path_line" "$h_bp/.bash_profile" || zfail '.bash_profile did not get PATH line' bp
grep -qxF "$path_line" "$h_bp/.bashrc" || zfail '.bashrc did not get PATH line' bp
[ ! -e "$h_bp/.profile" ] || zfail 'created ~/.profile even though ~/.bash_profile exists' bp

# 5. Read-only ~/.zprofile: does not fail the install; falls back to manual echo line.
if [ "$(id -u)" -ne 0 ]; then
  h_ro="$root/home-ro"; mkdir -p "$h_ro"
  printf '# managed by nix\n' > "$h_ro/.zprofile"
  chmod 444 "$h_ro/.zprofile"
  PATH="$mac_shim:$PATH" HOME="$h_ro" SHELL="$zsh_bin" NODECODE_HOME="$h_ro/.local/share/nodecode" \
    NODECODE_VERSION=test NODECODE_BASE_URL="file://$path_rel" \
    sh "$(dirname "$0")/install.sh" > "$root/output-path-ro" 2>&1 || { chmod 644 "$h_ro/.zprofile"; zfail 'read-only .zprofile broke install' ro; }
  chmod 644 "$h_ro/.zprofile"
  grep -qF "add $h_ro/.local/bin to your PATH:" "$root/output-path-ro" || zfail 'read-only .zprofile did not fall back to manual instruction' ro
  grep -qF 'export PATH="$HOME/.local/bin:$PATH" && nodecode' "$root/output-path-ro" || zfail 'read-only .zprofile missed immediate run line' ro
fi

# 6. --no-modify-path and already-on-PATH leave shell profiles untouched.
h_nomod="$root/home-nomod"; mkdir -p "$h_nomod"
PATH="$mac_shim:$PATH" HOME="$h_nomod" SHELL="$zsh_bin" NODECODE_HOME="$h_nomod/.local/share/nodecode" \
  NODECODE_VERSION=test NODECODE_BASE_URL="file://$path_rel" \
  sh "$(dirname "$0")/install.sh" --no-modify-path > "$root/output-path-nomod" 2>&1 || zfail '--no-modify-path macOS install failed' nomod
[ ! -e "$h_nomod/.zprofile" ] && [ ! -e "$h_nomod/.local/bin/nodecode" ] || zfail '--no-modify-path touched .zprofile or .local/bin' nomod

h_onpath="$root/home-onpath"; mkdir -p "$h_onpath/.local/bin"
PATH="$mac_shim:$h_onpath/.local/bin:$PATH" HOME="$h_onpath" SHELL="$zsh_bin" NODECODE_HOME="$h_onpath/.local/share/nodecode" \
  NODECODE_VERSION=test NODECODE_BASE_URL="file://$path_rel" \
  sh "$(dirname "$0")/install.sh" > "$root/output-path-onpath" 2>&1 || zfail 'already-on-PATH install failed' onpath
[ ! -e "$h_onpath/.zprofile" ] || zfail 'already-on-PATH install created .zprofile' onpath
grep -qF 'or run it now' "$root/output-path-onpath" && zfail 'already-on-PATH printed immediate run hint' onpath

# 7. Fish shell writes fish_add_path into conf.d/nodecode.fish and prints fish syntax.
h_fish="$root/home-fish"; mkdir -p "$h_fish"
PATH="$fake_bin:$PATH" HOME="$h_fish" SHELL=/nonexistent/fish NODECODE_HOME="$h_fish/.local/share/nodecode" \
  NODECODE_VERSION=test NODECODE_BASE_URL="file://$path_rel" \
  sh "$(dirname "$0")/install.sh" > "$root/output-path-fish" 2>&1 || zfail 'fish install failed' fish
grep -qxF 'fish_add_path "$HOME/.local/bin"' "$h_fish/.config/fish/conf.d/nodecode.fish" || zfail 'fish conf.d file missing fish_add_path' fish
grep -qF 'fish_add_path "$HOME/.local/bin"; and nodecode' "$root/output-path-fish" || zfail 'fish install missed fish immediate run line' fish
printf '%s\n' 'install-test: shell profiles are updated idempotently for zsh, bash and fish, with safe fallbacks'
