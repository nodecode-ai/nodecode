#!/bin/sh
# build.sh --- the OpenSSL 3 a Mac release carries in its lib/ folder, and the
# roots beside it: OpenSSL 3.5.9, the 3.5 long-term release, built from its
# own tarball for the release's macOS floor, and Mozilla's roots as curl.se
# extracts them. mac-build.sh builds it on each Mac (Apple Silicon and Intel);
# pack.sh copies libssl, libcrypto and cert.pem into the tarball's lib/, where
# the image opens them (src/lib/openssl.lisp, src/lib/os.lisp) and its shared
# TLS contexts take the roots (src/lib/dial.lisp).
#
#   tools/build/openssl/build.sh PREFIX [WORKDIR]
#
# Installs into PREFIX: lib/libssl.3.dylib, lib/libcrypto.3.dylib, bin/openssl
# (the feed proof makes its certificate with it), cert.pem, and
# OPENSSL-LICENSE.txt, OpenSSL's Apache 2.0 license, which travels with the
# libraries it covers. The built tree
# stays in WORKDIR (a fresh temp directory by default).
#
# A release that opened Homebrew's openssl@3 and zstd by their Homebrew paths
# could not start on a Mac without them, and a fresh Intel Mac cannot get
# them: Homebrew's installer refuses every Intel Mac since
# https://github.com/Homebrew/install/pull/1140 (2026-09-11), and Homebrew
# ships no Intel macOS bottle of either. So the release carries its own.
#
# OPENSSLDIR is the system's /private/etc/ssl: a context that asks OpenSSL's
# default location (cl+ssl's global one) gets the cert.pem every macOS has,
# and the openssl.cnf there is the system's sample, which sets nothing.
#
# SPDX-License-Identifier: MIT
set -eu

prefix="$1"
work="${2:-$(mktemp -d)}"
version=3.5.9
sha256=603f5602e2eef00d77fbd429d34dcd5822bb301757a1bc9cdb24c670f1eb859a
roots=2026-11-05
roots_sha256=427c064216761a1e72a8b30f0d954d08cb6e4435a82091fb865afd20c8497285

# The release runs on its floor and later, whichever Mac builds it: macOS 11
# on Apple Silicon, 10.15 on Intel (tools/build/sbcl/build.sh holds the same
# numbers; release-test.sh compares them). clang reads the floor from
# MACOSX_DEPLOYMENT_TARGET, as major.minor.
case "$(uname -m)" in
  x86_64) floor=10.15 target=darwin64-x86_64-cc ;;
  arm64) floor=11 target=darwin64-arm64-cc ;;
  *) echo "openssl: no Mac build for a $(uname -m) Mac" >&2; exit 1 ;;
esac
case "$floor" in
  *.*) MACOSX_DEPLOYMENT_TARGET="$floor" ;;
  *) MACOSX_DEPLOYMENT_TARGET="$floor.0" ;;
esac
export MACOSX_DEPLOYMENT_TARGET

mkdir -p "$work"
tarball="$work/openssl-$version.tar.gz"
curl -fsSL --retry 3 -o "$tarball" \
  "https://github.com/openssl/openssl/releases/download/openssl-$version/openssl-$version.tar.gz"
echo "$sha256  $tarball" | shasum -a 256 -c -
bundle="$work/cacert-$roots.pem"
curl -fsSL --retry 3 -o "$bundle" "https://curl.se/ca/cacert-$roots.pem"
echo "$roots_sha256  $bundle" | shasum -a 256 -c -

rm -rf "$work/openssl-$version"
tar -xzf "$tarball" -C "$work"
cd "$work/openssl-$version"
./Configure "$target" --prefix="$prefix" --libdir=lib --openssldir=/private/etc/ssl \
  shared no-tests
make -j "$(sysctl -n hw.ncpu)" >"$work/make.log" 2>&1 || { tail -n 40 "$work/make.log" >&2; exit 1; }
rm -rf "$prefix"
make install_sw >"$work/install.log" 2>&1 || { tail -n 40 "$work/install.log" >&2; exit 1; }
# The release opens these two from its own lib/ folder, wherever it was
# unpacked: libssl finds libcrypto beside itself, never at this prefix, and
# neither names the box that built it. install_name_tool voids the linker's
# signature, and Apple Silicon loads no unsigned code, so both are signed
# again (ad hoc, as the linker signs).
cd "$prefix/lib"
install_name_tool -id @loader_path/libcrypto.3.dylib libcrypto.3.dylib
install_name_tool -id @loader_path/libssl.3.dylib \
  -change "$prefix/lib/libcrypto.3.dylib" @loader_path/libcrypto.3.dylib libssl.3.dylib
codesign --force --sign - libcrypto.3.dylib libssl.3.dylib
if otool -L libcrypto.3.dylib libssl.3.dylib | tail -n +2 | grep -F "$prefix"; then
  echo "openssl: a library still names $prefix" >&2
  exit 1
fi
cp "$bundle" "$prefix/cert.pem"
cp "$work/openssl-$version/LICENSE.txt" "$prefix/OPENSSL-LICENSE.txt"
"$prefix/bin/openssl" version
echo "openssl: $version for macOS $floor and Mozilla's roots of $roots installed in $prefix"
