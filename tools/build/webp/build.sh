#!/bin/sh
# build.sh --- the bundled libwebp decoder sidecar every release carries in lib/
# (or beside nodecode.exe on Windows): libwebp 1.6.0 decoded and demuxed through
# webp.c, built from upstream source with cc alone (no cmake, no runtime deps
# beyond libc/libm or Windows kernel32/msvcrt).
#
#   tools/build/webp/build.sh PREFIX [WORKDIR]
#   tools/build/webp/build.sh --windows [--check] [OUT]
#
# Installs into PREFIX:
#   lib/libnodecode-webp.so (Linux) or lib/libnodecode-webp.dylib (macOS)
#   lib/webp/COPYING, lib/webp/PATENTS
#
# SPDX-License-Identifier: MIT
set -eu

here=$(cd "$(dirname "$0")" && pwd)
version=1.6.0
sha256=e4ab7009bf0629fd11982d4c2aa83964cf244cffba7347ecd39019a9e38c4564
url="https://storage.googleapis.com/downloads.webmproject.org/releases/webp/libwebp-$version.tar.gz"

sha_check() {
  if command -v sha256sum >/dev/null 2>&1; then
    printf '%s  %s\n' "$1" "$2" | sha256sum -c - >/dev/null
  else
    printf '%s  %s\n' "$1" "$2" | shasum -a 256 -c - >/dev/null
  fi
}

fetch_source() {
  work="$1"
  mkdir -p "$work"
  if [ -n "${NODECODE_WEBP_ARCHIVE:-}" ] && [ -f "$NODECODE_WEBP_ARCHIVE" ]; then
    tarball="$NODECODE_WEBP_ARCHIVE"
  else
    tarball="$work/libwebp-$version.tar.gz"
    [ -s "$tarball" ] || curl -fsSL --retry 3 -o "$tarball" "$url"
  fi
  sha_check "$sha256" "$tarball"
  rm -rf "$work/libwebp-$version"
  tar -xzf "$tarball" -C "$work"
  src="$work/libwebp-$version"
  # Decoder + demux sources only; SIMD files guard themselves via cpu.h.
  srcs=$(find "$src/src/dec" "$src/src/demux" -name '*.c' | LC_ALL=C sort)
  srcs="$srcs $(find "$src/src/dsp" -name '*.c' \
    ! -name '*_enc*' ! -name 'enc*.c' ! -name 'cost*.c' ! -name 'ssim*.c' \
    ! -name 'quant*.c' ! -name '*mips*' ! -name '*msa*' | LC_ALL=C sort)"
  srcs="$srcs $(find "$src/src/utils" -name '*.c' \
    ! -name '*_enc*' ! -name 'bit_writer*' ! -name 'huffman_encode*' \
    ! -name 'quant_levels_utils*' | LC_ALL=C sort)"
}

if [ "${1:-}" = "--windows" ]; then
  shift
  check=0
  if [ "${1:-}" = "--check" ]; then check=1; shift; fi
  checked_in="$here/nodecode-webp-x64.dll"
  out="${1:-$checked_in}"
  work=$(mktemp -d)
  trap 'rm -rf "$work"' EXIT
  fetch_source "$work"
  mkdir -p "$work/obj"
  export SOURCE_DATE_EPOCH=1752019200
  X=x86_64-w64-mingw32
  objs=""
  i=0
  for f in "$here/webp.c" $srcs; do
    i=$((i + 1))
    obj=$(printf '%s/obj/%03d.o' "$work" "$i")
    "$X-gcc" -O2 -fvisibility=hidden -std=c99 -DWEBP_EXTERN=extern \
      -ffile-prefix-map="$work"=libwebp -ffile-prefix-map="$here"=webp \
      -I"$src" -I"$src/src" -c "$f" -o "$obj"
    objs="$objs $obj"
  done
  built="$work/nodecode-webp.dll"
  # shellcheck disable=SC2086
  "$X-gcc" -shared -static-libgcc -Wl,--image-base,0x10000000 -Wl,--no-insert-timestamp \
    -o "$built" $objs
  "$X-strip" --strip-all -p "$built"
  if [ "$check" = 1 ]; then
    if cmp -s "$built" "$checked_in"; then
      echo "webp: reproduced $checked_in"
      exit 0
    fi
    echo "webp: differs from $checked_in" >&2
    exit 1
  fi
  cp "$built" "$out"
  cp "$src/COPYING" "$here/COPYING"
  cp "$src/PATENTS" "$here/PATENTS"
  sha256sum "$out"
  exit 0
fi

prefix="$1"
work="${2:-$(mktemp -d)}"
cleanup_work=0
if [ -z "${2:-}" ]; then cleanup_work=1; fi
trap '[ "$cleanup_work" = 1 ] && rm -rf "$work" || true' EXIT

os=$(uname -s)
if [ "$os" = Darwin ]; then
  # Same macOS floors as tools/build/sbcl/build.sh and tools/build/openssl/build.sh
  # (release-test.sh compares all of them).
  case "$(uname -m)" in
    x86_64) floor=10.15 ;;
    arm64) floor=11 ;;
    *) echo "webp: no Mac build for a $(uname -m) Mac" >&2; exit 1 ;;
  esac
  case "$floor" in
    *.*) MACOSX_DEPLOYMENT_TARGET="$floor" ;;
    *) MACOSX_DEPLOYMENT_TARGET="$floor.0" ;;
  esac
  export MACOSX_DEPLOYMENT_TARGET
fi

fetch_source "$work"
rm -rf "$prefix"
mkdir -p "$prefix/lib/webp"

if [ "$os" = Darwin ]; then
  lib="$prefix/lib/libnodecode-webp.dylib"
  # shellcheck disable=SC2086
  cc -O2 -fPIC -fvisibility=hidden -std=c99 -DWEBP_EXTERN=extern \
    -ffile-prefix-map="$work"=libwebp -ffile-prefix-map="$here"=webp \
    -I"$src" -I"$src/src" -dynamiclib -install_name @loader_path/libnodecode-webp.dylib \
    -o "$lib" "$here/webp.c" $srcs
  strip -x "$lib"
  codesign --force --sign - "$lib"
  if otool -L "$lib" | tail -n +2 | grep -F "$prefix"; then
    echo "webp: $lib still names $prefix" >&2
    exit 1
  fi
  echo "webp: $version for macOS $floor installed in $prefix"
else
  lib="$prefix/lib/libnodecode-webp.so"
  # shellcheck disable=SC2086
  cc -O2 -fPIC -fvisibility=hidden -std=c99 -DWEBP_EXTERN=extern \
    -ffile-prefix-map="$work"=libwebp -ffile-prefix-map="$here"=webp \
    -I"$src" -I"$src/src" -shared -Wl,--exclude-libs,ALL \
    -o "$lib" "$here/webp.c" $srcs -lm
  strip --strip-unneeded "$lib"
  echo "webp: $version for Linux installed in $prefix"
fi

cp "$src/COPYING" "$src/PATENTS" "$prefix/lib/webp/"
