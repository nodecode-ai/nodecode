#!/bin/sh
# build.sh --- the SBCL both POSIX releases are dumped on: 2.6.8 as Homebrew
# builds it (the release tarball, Homebrew's one patch, its flags), plus this
# folder's own patches. pack-macos.sh builds it on each Mac (Apple Silicon
# and Intel), pack.sh on the Linux release box.
#
#   tools/build/sbcl/build.sh PREFIX [WORKDIR]
#
# Builds with the `sbcl' on PATH as the host and installs into PREFIX; the
# built tree stays in WORKDIR (a fresh temp directory by default), where
# tests/run-tests.sh runs SBCL's own suite against it. The version stays
# "2.6.8", so fasls compiled by Homebrew's build load here and the reverse.
#
# SPDX-License-Identifier: MIT
set -eu

prefix="$1"
work="${2:-$(mktemp -d)}"
here="$(cd "$(dirname "$0")" && pwd)"
version=2.6.8
sha256=ad5126dfdfba5db27ee77bcc25893020fe522d0b7653d45b4c4795ade3ddc23d

mkdir -p "$work"
tarball="$work/sbcl-$version-source.tar.bz2"
curl -fsSL --retry 3 -o "$tarball" \
  "https://downloads.sourceforge.net/project/sbcl/sbcl/$version/sbcl-$version-source.tar.bz2"
if command -v sha256sum >/dev/null 2>&1; then
  echo "$sha256  $tarball" | sha256sum -c -
else
  echo "$sha256  $tarball" | shasum -a 256 -c -
fi
rm -rf "$work/sbcl-$version"
tar -xjf "$tarball" -C "$work"
cd "$work/sbcl-$version"
for patch in "$here"/patches/*.patch; do
  echo "sbcl: applying $(basename "$patch")"
  patch -p1 < "$patch"
done
# The release runs on its floor and later, whichever Mac builds it: macOS 11
# on Apple Silicon (Big Sur, the first macOS for Apple Silicon), 10.15 on
# Intel. A runtime built for the builder's own macOS refuses to start on any
# older one. SBCL's arm64-darwin Config reads no SBCL_MACOSX_VERSION_MIN (only
# its x86-64 and ppc Configs do), so the floor also goes to clang itself,
# which reads MACOSX_DEPLOYMENT_TARGET: without it an Apple Silicon runtime
# takes the builder's own macOS (minos 26 on rev) and pack.sh refuses it. The
# target is major.minor: a floor that names a minor (10.15) is one already, a
# bare major (11) is 11.0.
if [ "$(uname -s)" = Darwin ]; then
  case "$(uname -m)" in
    x86_64) floor=10.15 ;;
    *) floor=11 ;;
  esac
  SBCL_MACOSX_VERSION_MIN="${SBCL_MACOSX_VERSION_MIN:-$floor}"
  case "$SBCL_MACOSX_VERSION_MIN" in
    *.*) MACOSX_DEPLOYMENT_TARGET="$SBCL_MACOSX_VERSION_MIN" ;;
    *) MACOSX_DEPLOYMENT_TARGET="$SBCL_MACOSX_VERSION_MIN.0" ;;
  esac
  export SBCL_MACOSX_VERSION_MIN MACOSX_DEPLOYMENT_TARGET
fi
# No core compression, on any platform: it links the runtime against libzstd,
# and no image is saved compressed. The Linux runtime links nothing but libc
# and libm, so every box with a new enough glibc runs it without one more
# library to install, and the Mac runtime links only the system's: Mac
# releases through 0.1.18 were built with Homebrew's flag, their runtime
# linked /usr/local/opt/zstd (or /opt/homebrew/opt/zstd), and dyld refused
# to start them on a Mac without it -- every fresh Intel Mac, which
# Homebrew no longer installs on.
sh make.sh --prefix="$prefix" --with-sb-ldb --with-sb-thread
INSTALL_ROOT="$prefix" sh install.sh
echo "sbcl: $version with $(ls "$here"/patches | wc -l | tr -d ' ') patches installed in $prefix"
