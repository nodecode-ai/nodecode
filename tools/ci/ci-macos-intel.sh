#!/bin/bash
# ci-macos-intel.sh --- the Intel Mac CI job: the release's own Intel Mac arm
# on the checked-out commit.
#
# SPDX-License-Identifier: MIT
#
# ci-macos.sh with NODECODE_MACOS_ARCH=x86_64: tools/release/pack-macos.sh
# --arch x86_64, exactly as a release runs it, on the Intel Mac the publish
# setting NODECODE_MACOS_INTEL_HOST names (an ssh host the runner's account
# reaches). mac-build.sh builds nodecode-<label>-x86_64-darwin there for
# macOS 10.15 and later, against zstd and openssl@3 under /usr/local, and the
# tarball comes back proven byte-equal to the tree. The runner that drives the
# Apple Silicon Mac drives this one too, one job after the other.
#
# The Intel Mac builds under CI's own neutral root (NODECODE_MACOS_BUILD_DIR,
# /Users/Shared/nodecode-ci by default), apart from the release's root, as
# the Apple Silicon job does (ci-macos.sh refuses the release's).
set -euo pipefail
repo="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
export NODECODE_MACOS_ARCH=x86_64
export NODECODE_MACOS_BUILD_DIR="${NODECODE_MACOS_BUILD_DIR:-/Users/Shared/nodecode-ci}"
exec "$repo/tools/ci/ci-macos.sh"
