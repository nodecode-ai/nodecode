#!/bin/sh
# install.sh --- the Linux and macOS one-liner.
#
# SPDX-License-Identifier: MIT
#
#   curl -fsSL https://nodecode.ai/install.sh | sh
#
# Fetches the release tarball for this machine - x86_64 Linux, Apple Silicon
# or Intel macOS - checks it against the sha256
# the release carries (no sidecar, no install), and lays it out under ~/.local/share/nodecode/<version>/
# — the executable and src/, which must stay together: SOURCE-ROOT resolves
# <runtime-directory>/src/, so that directory is the organism's own view of
# itself, not an install artifact. A stable `current` symlink points at the
# version and ~/.local/bin/nodecode points at that, so an upgrade is one
# symlink move and a running organism keeps the files it started with.
#
# Which release that is is not written into this file. The channel pointer
# <base>/<channel>-<arch>-<os> is the one copy of that fact, written by the
# publisher in the same breath as the bytes it names, and it is the same file
# a running organism's own update check reads (update.lisp) — so an install
# and a self-update can never name different builds. A pin here could only
# ever be moved by hand, and drifted a day behind the release it named.
#
# The preflight is not decoration. Every check here is a failure someone
# actually hit: glibc below 2.34 cannot run the image at all, and a missing CA
# bundle makes the setup wizard's provider list come up EMPTY WITH NO ERROR,
# which reads as a broken build. On a Mac the hard gate is the macOS floor:
# the release carries the OpenSSL and the roots it opens, so no Mac needs
# Homebrew.
#
#   NODECODE_VERSION   install this version instead of the one the channel names
#   NODECODE_CHANNEL   the channel whose pointer to read (default: stable)
#   NODECODE_BASE_URL  fetch from here instead of the release host: https://,
#                      or a folder as file://
#   NODECODE_HOME      install here instead of ~/.local/share/nodecode
#   NODECODE_STAGE     full (the default), stage or link -- see below
#   --no-modify-path   leave ~/.local/bin and shell profiles alone and print what to run
#   --stage            lay the version out beside the others and stop:
#                      `current' does not move, nothing restarts. What a
#                      running organism does before it classifies an
#                      upgrade (`nodecode update').
#   --link             point `current' at a version laid out earlier and
#                      stop: no download, no restart.
#   --force            download and lay the version out again even when it is
#                      already laid out and answers (NODECODE_FORCE=1 too)
set -eu

BASE_URL="${NODECODE_BASE_URL:-https://nodecode.ai/dl}"
HOME_DIR="${NODECODE_HOME:-$HOME/.local/share/nodecode}"
BIN_DIR="$HOME/.local/bin"
MODIFY_PATH=1
STAGE="${NODECODE_STAGE:-full}"
FORCE=0
case "${NODECODE_FORCE:-}" in ''|0) ;; *) FORCE=1 ;; esac

for arg in "$@"; do
  case "$arg" in
    --no-modify-path) MODIFY_PATH=0 ;;
    --stage) STAGE=stage ;;
    --link) STAGE=link ;;
    --force) FORCE=1 ;;
    -h|--help) sed -n '3,25p' "$0" 2>/dev/null || true; exit 0 ;;
    *) echo "install.sh: unknown argument $arg" >&2; exit 2 ;;
  esac
done

say()  { printf 'nodecode: %s\n' "$1"; }
die()  { printf 'nodecode: %s\n' "$1" >&2; exit 1; }
have() { command -v "$1" >/dev/null 2>&1; }

case "$STAGE" in
  full|stage|link) ;;
  *) die "NODECODE_STAGE is full, stage or link (got $STAGE)" ;;
esac

# The release host is https:// or a folder (file://), and nothing else: the
# rule the organism's own update check holds too (update.lisp,
# RELEASE-HOST-P). Over plain http anyone on the path could hand over another
# pointer, another tarball and the sha256 sidecar that matches it.
case "$BASE_URL" in
  https://*|file://*) ;;
  *) die "NODECODE_BASE_URL is https:// or file:// (got $BASE_URL): over plain http anyone on the path could swap the release" ;;
esac

# --- what this machine is ---------------------------------------------------

os="$(uname -s)"
arch="$(uname -m)"
rosetta=0
case "$os" in
  Linux)
    platform=linux
    case "$arch" in
      x86_64|amd64) arch=x86_64 ;;
      *) die "no Linux build for $arch yet — this release is x86_64 only" ;;
    esac
    ;;
  Darwin)
    platform=darwin
    # On Apple Silicon under Rosetta, uname -m reports x86_64 while the kernel
    # answers 1 to sysctl.proc_translated. Switch to arm64 so a Rosetta
    # terminal installs the native Apple Silicon build instead of x86_64.
    if [ "$arch" = x86_64 ]; then
      sysctl_cmd=''
      if have sysctl; then
        sysctl_cmd=sysctl
      elif [ -x /usr/sbin/sysctl ]; then
        sysctl_cmd=/usr/sbin/sysctl
      fi
      if [ -n "$sysctl_cmd" ] && [ "$("$sysctl_cmd" -n sysctl.proc_translated 2>/dev/null || true)" = 1 ]; then
        arch=arm64
        rosetta=1
      fi
    fi
    # The oldest macOS the build starts on, as major.minor: Apple Silicon
    # builds are made for macOS 11, Intel ones for 10.15.
    case "$arch" in
      arm64) macos_floor=11.0 macos_floor_name='11 (Big Sur)' ;;
      x86_64) macos_floor=10.15 macos_floor_name='10.15 (Catalina)' ;;
      *) die "no build for $arch" ;;
    esac
    ;;
  *) die "this build runs on Linux and macOS (found $os)" ;;
esac

if [ "$platform" = linux ]; then
# glibc is the hard gate: the image imports symbols versioned up to
# GLIBC_2.34 (pack.sh refuses a build that needs more), so anything older
# cannot start at all and there is no workaround short of a newer distro.
# The LAST field of ldd's first line is the bare version. Reaching for the
# first number-shaped word instead finds the distro's package version —
# `ldd (Ubuntu GLIBC 2.35-0ubuntu3.11) 2.35' hands back `2.35-0ubuntu3.11)',
# whose minor part is `35-0ubuntu3', which is not an integer, so the -lt test
# errors. Silence that error and the gate reads as PASS: 22.04 downloaded the
# whole tarball and left a broken install before this was caught.
glibc="$(ldd --version 2>/dev/null | head -1 | awk '{print $NF}')"
major="$(printf '%s' "${glibc%%.*}" | tr -cd '0-9')"
minor="$(printf '%s' "${glibc#*.}" | tr -cd '0-9' | cut -c1-2)"
if [ -n "$major" ] && [ -n "$minor" ]; then
  if [ "$major" -lt 2 ] || { [ "$major" -eq 2 ] && [ "$minor" -lt 34 ]; }; then
    die "glibc $glibc is too old — nodecode needs 2.34 or newer.
  Ubuntu 22.04+, Debian 12+, RHEL/Alma/Rocky 9+, Amazon Linux 2023, Fedora 35+
  and Arch are fine; Ubuntu 20.04, Debian 11 and RHEL 8 are not, and no flag
  here can change that."
  fi
else
  say "WARNING: could not read a glibc version from ldd; 2.34 or newer is required"
fi
fi

if [ "$platform" = darwin ]; then
  [ "$rosetta" -eq 1 ] && say "Apple Silicon under Rosetta detected - installing native arm64 build"
  # The executable carries its floor as LC_BUILD_VERSION minos (11.0 on Apple
  # Silicon, 10.15 on Intel): below that the loader refuses it. Major and
  # minor are compared as numbers, so 10.15.7 and 11.0 pass an Intel floor of
  # 10.15 and 10.14.6 does not.
  macos="$(sw_vers -productVersion 2>/dev/null || true)"
  macos_major="$(printf '%s' "${macos%%.*}" | tr -cd '0-9')"
  macos_minor=0
  case "$macos" in *.*) macos_minor="$(printf '%s' "${macos#*.}" | cut -d. -f1 | tr -cd '0-9')" ;; esac
  [ -n "$macos_minor" ] || macos_minor=0
  floor_major="${macos_floor%%.*}" floor_minor="${macos_floor#*.}"
  if [ -n "$macos_major" ]; then
    if [ "$macos_major" -lt "$floor_major" ] ||
       { [ "$macos_major" -eq "$floor_major" ] && [ "$macos_minor" -lt "$floor_minor" ]; }; then
      die "macOS $macos is too old - nodecode needs $macos_floor_name or newer"
    fi
  fi
fi

have curl || have wget || die "need curl or wget to download"
have tar || die "need tar to unpack"

# --- what it will need to actually work -------------------------------------

if [ "$platform" = linux ]; then
missing=''
for lib in libsqlite3.so.0 libssl.so.3 libcrypto.so.3; do
  if have ldconfig; then
    ldconfig -p 2>/dev/null | grep -q "$lib" || missing="$missing $lib"
  fi
done
[ -n "$missing" ] && say "WARNING: not found:$missing — install sqlite3 and openssl 3"

# A missing CA bundle is the quiet one: the provider catalog is fetched over
# HTTPS, and without it the setup wizard shows an empty list and says nothing.
ca=0
for f in /etc/ssl/certs/ca-certificates.crt /etc/pki/tls/certs/ca-bundle.crt \
         /etc/ssl/ca-bundle.pem /etc/ssl/cert.pem; do
  [ -e "$f" ] && ca=1 && break
done
[ "$ca" -eq 0 ] && say "WARNING: no CA bundle found — install ca-certificates, or the
  provider list on first run will be EMPTY with no error on screen."
fi

# A Mac needs no library of its own. The release carries the OpenSSL 3 it
# opens and Mozilla's roots in its lib/ folder (tools/build/openssl/build.sh),
# its runtime links only the system's libraries, and sqlite3 is the system's.
# Releases through 0.1.18 opened Homebrew's openssl@3 and zstd by their
# Homebrew paths, and this installer stopped a Mac without them to have
# Homebrew install them -- which a fresh Intel Mac cannot: Homebrew's installer
# refuses every Intel Mac since
# https://github.com/Homebrew/install/pull/1140, and Homebrew ships no Intel
# macOS bottle of either.

have git || say "WARNING: git is not installed — nodecode commits its layers,
  its memory and its checkpoint history through it.$([ "$platform" = darwin ] && printf '\n  xcode-select --install puts it on a Mac.')"

# --- which release -----------------------------------------------------------

# NODECODE_VERSION is the explicit override: `nodecode update' stages and links
# by label, and a human re-installing a known build says so here. Anything else
# asks the channel.
VERSION="${NODECODE_VERSION:-}"
# A label becomes a folder under $HOME_DIR that a reinstall replaces whole, so
# `.' or `..' would name the install root or its parent: a label is 1 to 63
# of letters, digits and ._+-, never starting with a dot -- update.lisp's
# RELEASE-LABEL-P, the rule a label the organism stages already passed.
if [ -n "$VERSION" ]; then
  case "$VERSION" in
    .*|*[!A-Za-z0-9._+-]*) die "NODECODE_VERSION is not a release label: $VERSION" ;;
  esac
  [ "${#VERSION}" -lt 64 ] || die "NODECODE_VERSION is not a release label: $VERSION"
fi
if [ -z "$VERSION" ]; then
  if [ "$STAGE" = link ]; then
    die "--link needs the version to point at: set NODECODE_VERSION"
  fi
  CHANNEL="${NODECODE_CHANNEL:-stable}"
  pointer_url="$BASE_URL/$CHANNEL-$arch-$platform"
  # Read past any HTTP cache: the release host's edge answers /dl from cache
  # for hours and rewrites the cache-control it was given, so a plain read can
  # be an answer from before this file existed — or a label that has moved.
  # The pointer is a live fact; a stranger's first install must see the build
  # that is current now.
  pointer_read="$pointer_url"
  case "$BASE_URL" in
    https://*) pointer_read="$pointer_url?cb=$(date +%s)" ;;
  esac
  say "reading $pointer_url"
  if have curl; then
    VERSION="$(curl -fsSL "$pointer_read" 2>/dev/null | tr -d '[:space:]')"
  else
    VERSION="$(wget -qO- "$pointer_read" 2>/dev/null | tr -d '[:space:]')"
  fi
  [ -n "$VERSION" ] || die "no $CHANNEL release is published for $arch-$platform yet —
  $pointer_url did not answer"
  # (the read itself carries ?cb= on http(s): a cached answer is the one way
  # this can be wrong about a release that is already published)
  # A label is a short commit id. Without this check a host answering with an
  # error page would be read as a release name.
  case "$VERSION" in
    *[!0-9a-f]*) die "$pointer_url did not name a release: $VERSION" ;;
  esac
  [ "${#VERSION}" -ge 7 ] || die "$pointer_url did not name a release: $VERSION"
fi
say "release $VERSION"

# --- fetch ------------------------------------------------------------------

name="nodecode-${VERSION}-${arch}-${platform}"
url="${BASE_URL}/${name}.tar.gz"
work="$(mktemp -d)"
# Two installs into one home -- a second curl | sh, or `nodecode update'
# beside a manual install -- take turns from the lay-out to the last step:
# one replacing the folder or the links while the other probes them failed
# both. The lock is a directory (mkdir is atomic everywhere) holding its
# owner's pid, so a lock whose owner died is taken over, never waited on.
lock="$HOME_DIR/.install-lock"
locked=0
trap 'rm -rf "$work"; [ "$locked" = 1 ] && rm -rf "$lock"; :' EXIT
trap 'exit 130' INT
trap 'exit 143' TERM
take_lock() {
  mkdir -p "$HOME_DIR"
  waited=0
  until mkdir "$lock" 2>/dev/null; do
    holder="$(cat "$lock/pid" 2>/dev/null || true)"
    if { [ -n "$holder" ] && ! kill -0 "$holder" 2>/dev/null; } ||
       { [ -z "$holder" ] && [ "$waited" -ge 10 ]; }; then
      rm -rf "$lock"; continue
    fi
    [ "$waited" -eq 0 ] && say "waiting for another install into $HOME_DIR (pid ${holder:-starting})"
    waited=$((waited + 1))
    [ "$waited" -le 600 ] || die "another install still holds $lock (pid ${holder:-unknown}); remove it if none runs"
    sleep 1
  done
  locked=1
  printf '%s\n' "$$" > "$lock/pid"
}
target="$HOME_DIR/$VERSION"

# A label names one build, so a release already laid out here -- its
# executable answering beside its src/ -- is that build: installing it again
# re-downloaded 90 MB and replaced the folder a running organism may hold.
# It is kept and only the links move. One that does not answer (a half-removed
# folder, a broken copy) is laid out again; --force asks for that regardless.
answers() {
  case "$("$1" --help 2>&1 || true)" in *'usage: nodecode'*) return 0 ;; esac
  return 1
}
laid_out() { [ -x "$target/nodecode" ] && [ -d "$target/src" ] && answers "$target/nodecode"; }
reuse=0
if [ "$STAGE" != link ] && [ "$FORCE" = 0 ] && laid_out; then
  reuse=1
  say "$VERSION is already laid out at $target; keeping it (--force downloads it again)"
fi

if [ "$STAGE" != link ] && [ "$reuse" = 0 ]; then

# coreutils on Linux, perl's shasum on macOS; both print `<hash>  <name>'.
# A download is installed only against the sha256 its release published, so
# a machine that cannot compute one stops here, before the download.
if have sha256sum; then
  sha256() { sha256sum "$1"; }
elif have shasum; then
  sha256() { shasum -a 256 "$1"; }
else
  die "neither sha256sum nor shasum is installed, so the download cannot be checked"
fi

say "downloading $url"
nosum="no sha256 is published for $url: a release nothing vouches for is not installed"
if have curl; then
  curl -fsSL "$url" -o "$work/$name.tar.gz" || die "download failed: $url"
  curl -fsSL "$url.sha256" -o "$work/$name.tar.gz.sha256" 2>/dev/null || die "$nosum"
else
  wget -q "$url" -O "$work/$name.tar.gz" || die "download failed: $url"
  wget -q "$url.sha256" -O "$work/$name.tar.gz.sha256" 2>/dev/null || die "$nosum"
fi
[ -s "$work/$name.tar.gz.sha256" ] || die "$nosum"
want="$(cut -d' ' -f1 < "$work/$name.tar.gz.sha256")"
got="$(sha256 "$work/$name.tar.gz" | cut -d' ' -f1)" || die "could not compute the sha256 of $name.tar.gz"
[ -n "$got" ] && [ "$want" = "$got" ] || die "sha256 mismatch: expected $want, got $got"
say "sha256 verified"

# --- lay it out -------------------------------------------------------------

take_lock
# An install that held the turn before this one may have laid the same
# release out while this one downloaded it: that folder is kept, not replaced.
if [ "$FORCE" = 0 ] && laid_out; then
  say "$VERSION was laid out at $target meanwhile; keeping it"
else
tar -xzf "$work/$name.tar.gz" -C "$work"
[ -x "$work/$name/nodecode" ] || die "the archive did not carry an executable"

mkdir -p "$HOME_DIR"
# A new version lands beside the old rather than over it, so an organism that
# is running right now keeps every file it started with.
rm -rf "$target.new"
mv "$work/$name" "$target.new"
rm -rf "$target"
mv "$target.new" "$target"
say "laid out $VERSION at $target"
fi

fi
[ "$locked" = 1 ] || take_lock
# Laid out or staged just now: an update between its stage and its link holds
# no lock, and the prune below keeps a folder touched within the hour.
[ -d "$target" ] && touch "$target"

# The probe is an argument the CLI rejects: it answers any unknown one with its
# usage, which is proof the executable and its libraries load. A staged
# version is probed where it lies; nothing points at it yet. One that does not
# answer is reported by its own first line -- dyld's `Library not loaded:
# <path>' names exactly what is missing -- on the one line `nodecode update'
# reads back as the reason.
probe() {
  answer="$("$1" --help 2>&1)" || true
  case "$answer" in *'usage: nodecode'*) return 0 ;; esac
  first="$(printf '%s\n' "$answer" | awk 'NF { print; exit }')"
  die "$2 did not answer: ${first:-no output}"
}
if [ "$STAGE" = stage ]; then
  probe "$target/nodecode" "the staged executable"
  say "staged $VERSION at $target"
  exit 0
fi

[ -x "$target/nodecode" ] || die "$VERSION is not laid out at $target; run without --link first"
# The host a whole install came from is the one its updates read (update.lisp):
# a build from a mirror or a folder otherwise moved itself to the project's
# release. The organism's own stage and link pass the host they read, so only
# a whole install writes it.
if [ "$STAGE" = full ]; then
  if [ -n "${NODECODE_BASE_URL:-}" ]; then printf '%s\n' "$BASE_URL" > "$HOME_DIR/base-url"; else rm -f "$HOME_DIR/base-url"; fi
fi
previous="$(readlink "$HOME_DIR/current" 2>/dev/null || true)"
previous="${previous%/}"; previous="${previous##*/}"
ln -sfn "$VERSION" "$HOME_DIR/current"
say "current is $VERSION"

path_step=''
now_step=''
if [ "$MODIFY_PATH" -eq 1 ]; then
  mkdir -p "$BIN_DIR"
  ln -sfn "$HOME_DIR/current/nodecode" "$BIN_DIR/nodecode"
  say "linked $BIN_DIR/nodecode"
  # One PATH step, said once at the end. When $BIN_DIR is not on the current
  # PATH, first probe a fresh login shell: Debian and Ubuntu's ~/.profile
  # already add ~/.local/bin once the folder exists, so nothing needs writing
  # there. When a login shell still misses it (default macOS zsh, or Linux
  # profiles without ~/.local/bin), append the PATH line to the shell's profile
  # idempotently (and ~/.zshrc / ~/.bashrc when already present, for non-login
  # terminals), falling back to printing the echo line if the file cannot be
  # written. `timeout' keeps a slow profile from holding the probe.
  case ":$PATH:" in
    *":$BIN_DIR:"*) ;;
    *)
      shell_path="${SHELL:-}"
      if [ -z "$shell_path" ] && [ "$platform" = darwin ] && [ -x /bin/zsh ]; then
        shell_path=/bin/zsh
      fi
      shell_name="${shell_path##*/}"
      if [ -z "$shell_name" ]; then
        [ "$platform" = darwin ] && shell_name=zsh || shell_name='sh'
      fi
      login_shell="${shell_path:-/bin/sh}"
      run_with_timeout() {
        if have timeout; then timeout 5 "$@"; else "$@"; fi
      }
      login_path=''
      if [ -x "$login_shell" ]; then
        if [ "$shell_name" = fish ]; then
          if [ -n "${XDG_CONFIG_HOME:-}" ]; then
            login_path="$(run_with_timeout env -i HOME="$HOME" XDG_CONFIG_HOME="$XDG_CONFIG_HOME" "$login_shell" -lc 'printf ":%s:" (string join : $PATH)' </dev/null 2>/dev/null || true)"
          else
            login_path="$(run_with_timeout env -i HOME="$HOME" "$login_shell" -lc 'printf ":%s:" (string join : $PATH)' </dev/null 2>/dev/null || true)"
          fi
        elif [ -n "${ZDOTDIR:-}" ] && [ "$shell_name" = zsh ]; then
          login_path="$(run_with_timeout env -i HOME="$HOME" ZDOTDIR="$ZDOTDIR" "$login_shell" -lc 'printf ":%s:" "$PATH"' </dev/null 2>/dev/null || true)"
        else
          login_path="$(run_with_timeout env -i HOME="$HOME" "$login_shell" -lc 'printf ":%s:" "$PATH"' </dev/null 2>/dev/null || true)"
        fi
      fi
      path_line='export PATH="$HOME/.local/bin:$PATH"'
      now_step='export PATH="$HOME/.local/bin:$PATH" && nodecode'
      if [ "$shell_name" = fish ]; then
        path_line='fish_add_path "$HOME/.local/bin"'
        now_step='fish_add_path "$HOME/.local/bin"; and nodecode'
      fi
      case "$login_path" in
        *":$BIN_DIR:"*)
          path_step='open a new shell, then'
          ;;
        *)
          file_has_bin() {
            [ -f "$1" ] || return 1
            awk -v b="$BIN_DIR" '
              /^[[:space:]]*#/ { next }
              (index($0, "PATH") || index($0, "path")) &&
                (index($0, "$HOME/.local/bin") || index($0, "${HOME}/.local/bin") || index($0, "~/.local/bin") || index($0, b)) {
                  found=1; exit
              }
              END { exit !found }
            ' "$1" 2>/dev/null
          }
          append_path_line() {
            file_has_bin "$1" && return 2
            (
              dir="$(dirname "$1")"
              [ -d "$dir" ] || mkdir -p "$dir"
              if [ -s "$1" ] && [ -n "$(tail -c 1 "$1" 2>/dev/null)" ]; then
                printf '\n' >> "$1"
              fi
              printf '%s\n' "$path_line" >> "$1"
            ) 2>/dev/null
          }
          primary=''
          secondary=''
          case "$shell_name" in
            zsh)
              zdot="${ZDOTDIR:-$HOME}"
              primary="$zdot/.zprofile"
              [ -f "$zdot/.zshrc" ] && secondary="$zdot/.zshrc"
              ;;
            bash)
              if [ -f "$HOME/.bash_profile" ]; then
                primary="$HOME/.bash_profile"
              elif [ -f "$HOME/.bash_login" ]; then
                primary="$HOME/.bash_login"
              elif [ "$platform" = darwin ]; then
                primary="$HOME/.bash_profile"
              else
                primary="$HOME/.profile"
              fi
              [ -f "$HOME/.bashrc" ] && secondary="$HOME/.bashrc"
              ;;
            fish)
              primary="${XDG_CONFIG_HOME:-$HOME/.config}/fish/conf.d/nodecode.fish"
              ;;
            *)
              [ "$platform" = darwin ] && primary="$HOME/.zprofile" || primary="$HOME/.profile"
              ;;
          esac
          updated=''
          primary_ok=0
          rc=0
          append_path_line "$primary" || rc=$?
          if [ "$rc" -eq 0 ]; then
            updated="$primary"
            primary_ok=1
          elif [ "$rc" -eq 2 ]; then
            primary_ok=1
          fi
          if [ -n "$secondary" ]; then
            rc=0
            append_path_line "$secondary" || rc=$?
            if [ "$rc" -eq 0 ]; then
              updated="${updated:+$updated and }$secondary"
            fi
          fi
          if [ -n "$updated" ]; then
            say "added $BIN_DIR to $updated"
          fi
          if [ "$primary_ok" -eq 1 ]; then
            path_step='open a new shell, then'
          else
            path_step="add $BIN_DIR to your PATH:
  echo '$path_line' >> $primary
then open a new shell and"
          fi
          ;;
      esac
      ;;
  esac
else
  say "run it at $HOME_DIR/current/nodecode"
fi

probe "$HOME_DIR/current/nodecode" "the executable"
say "the executable runs"

# --- older releases -----------------------------------------------------------
# Every update lays its release out beside the last one, and nothing ever took
# one away: a home that followed the channel for five weeks held 84 of them,
# 7.6 GB. Once `current' has moved and answers, every release folder goes but
# the one it names, the one it named before (the way back, one link away), one
# laid out or staged within the hour (an update between its stage and its
# link) and any a process runs from or holds open -- install.ps1's rule. A
# warm launch image runs from the cache, not from its release, so it holds its
# origin executable open (launch.lisp, HOLD-ORIGIN). What runs is the kernel's
# word: /proc on Linux, lsof elsewhere; where neither answers, nothing goes.
# A folder is renamed aside before it is removed, so a removal cut short never
# leaves half a release under a release's name. A home's links into a removed
# release are pointed at the running build at its next boot
# (REFRESH-INSTALLED-CELLS), and `nodecode update LABEL' fetches one again.
# Nothing here fails the install: it has already succeeded.
release_name_p() { # NAME: a release's folder, or a lay-out or removal left behind
  label="${1%%.*}"
  case "$1" in "$label"|"$label".new|"$label".prune-*) ;; *) return 1 ;; esac
  case "$label" in ''|*[!0-9a-f]*) return 1 ;; esac
  [ "${#label}" -ge 7 ] && [ "${#label}" -le 40 ]
}
held_releases() { # the folders under ROOT something runs from or holds open
  if [ -e /proc/self/exe ]; then
    ls -l /proc/[0-9]*/exe /proc/[0-9]*/fd 2>/dev/null
  else
    lsof -nP -w -Fn -u "$(id -u)" 2>/dev/null
  fi | awk -v root="$1/" '{ i = index($0, root); if (i) { rest = substr($0, i + length(root)); sub("/.*", "", rest); print rest } }' | sort -u
}
prune_releases() {
  root="$(cd "$HOME_DIR" && pwd -P)" || return 0
  if [ ! -e /proc/self/exe ] && ! have lsof; then
    say "kept the older releases: nothing here lists what runs from them"
    return 0
  fi
  held="$(held_releases "$root")"
  removed=0
  for dir in "$root"/*; do
    [ -d "$dir" ] && [ ! -L "$dir" ] || continue
    name="${dir##*/}"
    release_name_p "$name" || continue
    { [ "$name" = "$VERSION" ] || [ "$name" = "$previous" ]; } && continue
    case "$name" in
      *.*) ;; # a lay-out or a removal whose install died: this one holds the lock
      *) case "
$held
" in *"
$name
"*) say "kept $name: something runs from it"; continue ;; esac
         [ -n "$(find "$dir" -maxdepth 0 -mmin -60 2>/dev/null)" ] && continue
         aside="$dir.prune-$$"
         mv "$dir" "$aside" 2>/dev/null || { say "kept $name: it could not be moved aside"; continue; }
         dir="$aside" ;;
    esac
    rm -rf "$dir" 2>/dev/null || say "could not remove all of $dir"
    removed=$((removed + 1))
  done
  [ "$previous" = "$VERSION" ] && previous=''
  [ "$removed" -eq 0 ] || say "removed $removed older release folder(s); kept $VERSION${previous:+ and $previous}"
}
prune_releases

# A link is the organism's own move (`nodecode update'): it restarts itself
# when it must, at an idle moment, and tells its shells.
[ "$STAGE" = link ] && exit 0

# A background gateway (`nodecode gateway on') runs the build it started with.
# Its unit names the `current' link, so a restart lands on this one. Only a
# unit nodecode wrote — its first line says so — and only one that is running:
# a stopped gateway starts on the new build whenever it next starts. Rewriting
# an active unit also upgrades older Type=simple units to the watchdog contract
# before the restart below.
#
# Only a gateway this install runs: one whose unit names this install's
# `current', or a release folder of it. A gateway another install runs -- the
# account's own, seen from an install into a scratch NODECODE_HOME -- or a
# build tree runs is that one's to move, and is left as it is: such an install
# once restarted every gateway on the machine onto its own scratch build.
#
# The restart writes the unit again from the environment it is handed, so it
# is handed the unit's own and never this installer's: the unit's HOME, else
# the account's -- the one the service manager runs it with, whatever $HOME
# ran this script -- its config root, and its own folder to run from.
true_folder() { (cd "$1" 2>/dev/null && pwd -P) || true; }
install_root="$(true_folder "$HOME_DIR")"
runs_this_install() { # PROGRAM: the executable a unit or an agent runs
  [ -n "$1" ] && [ -n "$install_root" ] &&
    [ "$(true_folder "$(dirname "$(dirname "$1")")")" = "$install_root" ]
}
account_home="$(getent passwd "$(id -u)" 2>/dev/null | cut -d: -f6)" || account_home=''
if [ -z "$account_home" ]; then
  # macOS has no getent: the shell's own ~USER asks the same password database
  account_user="$(id -un 2>/dev/null)" || account_user=''
  case "$account_user" in
    ''|*[!A-Za-z0-9._-]*) ;;
    *) account_home="$(eval "printf '%s' ~$account_user")" ;;
  esac
fi
case "$account_home" in /*) ;; *) account_home="$HOME" ;; esac

units="${XDG_CONFIG_HOME:-$HOME/.config}/systemd/user"
if have systemctl && [ -d "$units" ]; then
  units_true="$(true_folder "$units")"
  for unit in "$units"/nodecode-gateway*.service; do
    [ -f "$unit" ] || continue
    head -n 1 "$unit" | grep -q '^# nodecode gateway: ' || continue
    unit_name="$(basename "$unit")"
    if systemctl --user is-active --quiet "$unit_name" 2>/dev/null; then
      # ExecStart's program, unquoted the way gateway-unit-text quotes it
      unit_program="$(sed -n -e 's/^ExecStart="\(.*\)" gateway run$/\1/p' \
                             -e 's/^ExecStart=\([^" ][^ ]*\) gateway run$/\1/p' "$unit" |
                        head -n 1 | sed -e 's/\\\(.\)/\1/g' -e 's/%%/%/g' -e 's/[$][$]/$/g')"
      if ! runs_this_install "$unit_program"; then
        say "left active gateway $unit_name as it is: it runs ${unit_program:-no program this installer reads}, not this install"
        continue
      fi
      unit_home="$(sed -n 's/^# nodecode gateway: //p' "$unit" | head -n 1)"
      unit_home="${unit_home%/}"
      unit_user_home="$(sed -n 's/^Environment="HOME=\(.*\)"$/\1/p' "$unit" | head -n 1)"
      unit_user_home="${unit_user_home:-$account_home}"
      # The unit's config root -- its own line, else its HOME's .config -- while
      # that holds the folder the unit was found in. Otherwise that folder is
      # authoritative: passing its root makes gateway restart find and rewrite
      # this unit instead of creating a second one.
      unit_config_home="$(sed -n 's/^Environment="XDG_CONFIG_HOME=\(.*\)"$/\1/p' "$unit" | head -n 1)"
      [ "$(true_folder "${unit_config_home:-$unit_user_home/.config}/systemd/user")" = "$units_true" ] ||
        unit_config_home="$(dirname "$(dirname "$units")")"
      # gateway restart writes WorkingDirectory as the folder it runs in
      unit_folder="$(sed -n 's/^WorkingDirectory=-*//p' "$unit" | head -n 1 | sed 's/%%/%/g')"
      [ -n "$unit_folder" ] && [ -d "$unit_folder" ] || unit_folder="$unit_user_home"
      [ -d "$unit_folder" ] || unit_folder=/
      say "refreshing active gateway $unit_name"
      unit_cache_home="$(sed -n 's/^Environment="XDG_CACHE_HOME=\(.*\)"$/\1/p' "$unit" | head -n 1)"
      unit_data_home="$(sed -n 's/^Environment="XDG_DATA_HOME=\(.*\)"$/\1/p' "$unit" | head -n 1)"
      unit_path="$(sed -n 's/^Environment="PATH=\(.*\)"$/\1/p' "$unit" | head -n 1)"
      unit_path="${unit_path:-$PATH}"
      # --force: the installer means this restart from wherever it runs, an
      # agent updating its own gateway from that gateway's shell included. A
      # build from before the flag refuses the word (exit 2): asked plainly.
      restart_gateway() {
        (cd "$unit_folder" &&
          NODECODE_HOME="$unit_home" HOME="$unit_user_home" \
          XDG_CONFIG_HOME="$unit_config_home" \
          XDG_CACHE_HOME="$unit_cache_home" XDG_DATA_HOME="$unit_data_home" \
          PATH="$unit_path" \
          "$install_root/current/nodecode" gateway restart "$@" >/dev/null 2>&1)
      }
      if restart_gateway --force || { [ $? -eq 2 ] && restart_gateway; }; then
        say "refreshed and restarted $unit_name on $VERSION"
      else
        die "could not refresh active gateway $unit_name with the watchdog unit; run '$HOME_DIR/current/nodecode gateway restart'"
      fi
    fi
  done
fi

# The same for a gateway under launchd: an agent nodecode wrote — the marker
# on its second line, after the XML declaration — that launchd reports as
# running, and that runs this install, is restarted on this build through the
# same verb, which rewrites the agent and bootstraps it again.
agents="$HOME/Library/LaunchAgents"
if [ "$platform" = darwin ] && have launchctl && [ -d "$agents" ]; then
  for agent in "$agents"/nodecode-gateway*.plist; do
    [ -f "$agent" ] || continue
    sed -n '2p' "$agent" | grep -q '^<!-- nodecode gateway: ' || continue
    label="$(basename "$agent" .plist)"
    if launchctl print "gui/$(id -u)/$label" 2>/dev/null | grep -q 'state = running'; then
      # the program: ProgramArguments' word before `gateway run', XML unescaped
      unit_program="$(awk '/<key>ProgramArguments<\/key>/ { p = 1; next }
                           p && /<\/array>/ { exit }
                           p && /<string>/ { w = $0; sub(/^[^<]*<string>/, "", w); sub(/<\/string>.*$/, "", w)
                                             if (w == "gateway") { print prev; exit }
                                             prev = w }' "$agent" |
                        sed -e 's/&lt;/</g' -e 's/&gt;/>/g' -e 's/&quot;/"/g' -e 's/&amp;/\&/g')"
      if ! runs_this_install "$unit_program"; then
        say "left running gateway $label as it is: it runs ${unit_program:-no program this installer reads}, not this install"
        continue
      fi
      unit_home="$(sed -n '2s/^<!-- nodecode gateway: \(.*\) -->$/\1/p' "$agent")"
      unit_home="${unit_home%/}"
      unit_user_home="$(sed -n 's/.*<key>HOME<\/key><string>\(.*\)<\/string>.*/\1/p' "$agent" | head -n 1)"
      unit_user_home="${unit_user_home:-$account_home}"
      unit_path="$(sed -n 's/.*<key>PATH<\/key><string>\(.*\)<\/string>.*/\1/p' "$agent" | head -n 1)"
      unit_path="${unit_path:-$PATH}"
      restart_agent() {
        NODECODE_HOME="$unit_home" HOME="$unit_user_home" PATH="$unit_path" \
          "$install_root/current/nodecode" gateway restart "$@" >/dev/null 2>&1
      }
      if restart_agent --force || { [ $? -eq 2 ] && restart_agent; }; then
        say "restarted $label on $VERSION"
      else
        say "WARNING: could not restart $label — 'nodecode gateway restart' moves it to $VERSION"
      fi
    fi
  done
fi
# Proving the absolute path runs proves nothing about the name the operator
# will type. An earlier `nodecode' on PATH — an older install under another
# name, a system copy — shadows the link laid down above, and the install
# reads as a success right up until the first verb the old build never had:
#   $ nodecode import codex
#   nodecode-lisp: unknown argument "import"
# Report it here, where the two paths are still in hand, rather than leaving
# it to be diagnosed from a usage line.
resolved="$(command -v nodecode 2>/dev/null || true)"
if [ -n "$resolved" ]; then
  installed="$HOME_DIR/current/nodecode"
  # Compare what each name actually resolves to, so the symlink chain and any
  # /usr/local copy are judged by their target, not their spelling.
  real_resolved="$(readlink -f "$resolved" 2>/dev/null || printf '%s' "$resolved")"
  real_installed="$(readlink -f "$installed" 2>/dev/null || printf '%s' "$installed")"
  if [ "$real_resolved" != "$real_installed" ]; then
    say "WARNING: 'nodecode' on your PATH is NOT the build just installed.
  it runs:       $resolved
  this installed: $installed
  Remove the other one, or put $BIN_DIR ahead of it in PATH.
  Until then run the full path above."
  fi
fi

# Cell folders written before the rename declare :depends-on ("nodecode-lisp")
# and :class nodecode-lisp.kernel:layer — a system and a package this image does
# not provide. Every one of them fails at boot with
#   cell <name>: FAILED Component "nodecode-lisp" not found
# which names the missing component but not the reason, and an operator whose
# whole layer went dark reads it as the install being broken. The install is
# fine; the folders are older than it. Say so here, by name, once.
cells="$HOME/.nodecode/cells"
if [ -d "$cells" ]; then
  stale=''
  dangling=''
  for entry in "$cells"/*; do
    [ -e "$entry" ] || [ -L "$entry" ] || continue
    name="$(basename "$entry")"
    if [ ! -e "$entry" ]; then
      dangling="$dangling $name"
    elif grep -qs 'nodecode-lisp' "$entry"/*.asd 2>/dev/null; then
      stale="$stale $name"
    fi
  done
  if [ -n "$stale" ]; then
    say "WARNING: these cells predate the rename and will not load —
 $stale
  Their .asd names the system 'nodecode-lisp', which this build does not
  provide. A shipped cell is fixed by relinking it at this install:
    ln -sfn $HOME_DIR/current/cells/<folder> $cells/<name>
  Your OWN layer is fixed in place, and keeps every definition:
    sed -i 's/nodecode-lisp\\./nodecode./g; s/\"nodecode-lisp\"/\"nodecode\"/g' \\
      $cells/<layer>/*.lisp $cells/<layer>/*.asd
  Copy the folder first if you want a way back."
  fi
  [ -n "$dangling" ] && say "WARNING: these cell links point at nothing:$dangling"
fi

say "${path_step:+$path_step }run 'nodecode' to start; the first launch opens the setup wizard"
if [ -n "$now_step" ]; then
  say "or run it now in this shell:
  $now_step"
fi
