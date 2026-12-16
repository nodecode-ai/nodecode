# Bundled WebP prototype

This sidecar uses the public libwebp and demux APIs. Nodecode still owns the
image bounds, straight RGB/RGBA layout, and the first-frame canvas. The
library is opened from the installed binary's `lib/` directory, not from the
system's library search path. A source checkout instead reads its explicitly
built `build/webp/lib/` sidecar. Normal builds and release recipes still use
the Lisp decoder and do not need this dependency.

Build offline from the [official v1.6.0 source archive](https://storage.googleapis.com/downloads.webmproject.org/releases/webp/libwebp-1.6.0.tar.gz).
CMake checks the pinned archive digest before unpacking; nothing is downloaded
by the build and no runtime dependencies are installed.

```sh
cmake -S tools/webp -B build/webp-native \
  -DWEBP_ARCHIVE=/path/to/libwebp-1.6.0.tar.gz -DCMAKE_BUILD_TYPE=Release
cmake --build build/webp-native --config Release --target nodecode-webp
cmake --install build/webp-native --config Release --prefix "$PWD/build/webp"
```

With the project's normal SBCL and Quicklisp setup, opt in from the
checkout root by enabling the feature before loading the system:

```sh
sbcl --dynamic-space-size 4096 --control-stack-size 8MB --non-interactive --eval '(require :asdf)' \
  --eval '(pushnew :nodecode-native-webp *features*)' \
  --eval '(push (truename ".") asdf:*central-registry*)' \
  --eval '(asdf:test-system :nodecode)'
```

Use a fresh process for each backend. The opt-in intentionally has no
fallback: a missing sidecar fails the native test rather than silently
testing the Lisp decoder.

For packaging, install into the release's staging root instead. This puts
the platform's single sidecar under `lib/` and includes upstream COPYING and
PATENTS there. Build Linux with its existing glibc floor, macOS separately
for x86-64 (10.15) and arm64 (11) using the release deployment target, and
Windows x64 with an installed C toolchain. The MSVC build links the CRT
statically. On macOS the dylib needs the same release signing treatment as
the other carried libraries.

This worktree is a prototype, not a release pipeline change. Before adopting
it, add the sidecar and its notices to every packager's required-file checks,
include it in the existing import/deployment-floor and signing checks, and
run the image tests plus a relocated installed-binary smoke test on each
target without optional image converters. Those runs must exercise the image
load path after an image save and restart, not just the source checkout.
