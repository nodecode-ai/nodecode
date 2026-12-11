#!/usr/bin/env bash
# pull-cells-test.sh --- pull-cells.sh lays a pinned folder down under OS X
# 10.10's mktemp, which takes no bare `mktemp -d'.
#
# The hub is a repository on disk, served under the https URL the manifest
# must name (a git url.insteadOf in a config of the test's own), so nothing
# leaves the box.
#
# SPDX-License-Identifier: MIT
set -euo pipefail

here="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
pull="${PULL_CELLS:-$here/pull-cells.sh}"
root="$(mktemp -d "${TMPDIR:-/tmp}/pull-cells-test.XXXXXX")"
trap 'rm -rf "$root"' EXIT
fail() { echo "pull-cells-test: FAIL $1" >&2; exit 1; }

export GIT_CONFIG_GLOBAL="$root/gitconfig" GIT_CONFIG_NOSYSTEM=1
git init -q "$root/hub"
mkdir -p "$root/hub/tools/demo"
printf '(defsystem "demo")\n' > "$root/hub/tools/demo/demo.asd"
git -C "$root/hub" add -A
git -C "$root/hub" -c user.name=test -c user.email=test@example.invalid commit -qm demo
commit="$(git -C "$root/hub" rev-parse HEAD)"
git config --global url."file://$root/hub".insteadOf https://hub.example.invalid/cells

mkdir -p "$root/cells"
printf '{"git": "https://hub.example.invalid/cells", "commit": "%s", "cells": {"demo": "tools/demo"}}\n' \
  "$commit" > "$root/cells/bundle.json"

# OS X 10.10's mktemp (Apple's shell_cmds-179) refuses a call with no
# template and no -t: its usage, exit 1. A call with one goes to this box's.
mkdir -p "$root/osx10.10"
printf '#!/bin/sh\nfor a in "$@"; do case "$a" in -*) ;; *) exec %s "$@" ;; esac; done\necho "usage: mktemp [-d] [-q] [-t prefix] [-u] template ..." >&2\nexit 1\n' \
  "$(command -v mktemp)" > "$root/osx10.10/mktemp"
chmod +x "$root/osx10.10/mktemp"

status=0
PATH="$root/osx10.10:$PATH" "$pull" "$root/cells" >"$root/out" 2>"$root/err" || status=$?
[ "$status" -eq 0 ] || fail "under OS X 10.10's mktemp, exit $status: $(cat "$root/err")"
[ -f "$root/cells/demo/demo.asd" ] || fail "the pinned folder was not laid down: $(cat "$root/out" "$root/err")"
[ "$(sed -n 2p "$root/cells/demo/.bundle")" = "$commit" ] || fail "the folder is not marked with its commit"

echo "pull-cells-test: ok (a pinned folder laid down under OS X 10.10's mktemp)"
