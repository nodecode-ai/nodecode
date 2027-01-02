#!/usr/bin/env bash
# Make an isolated Snapcraft project from the Linux job's archive, not
# another checkout/build or a download of whatever stable means by now.
set -euo pipefail
fail() { echo "snap-stage: $*" >&2; exit 1; }
[[ $# == 5 ]] || fail 'expected MODE VERSION LABEL DIST PROJECT'
mode=$1 version=$2 label=$3 dist=$4 project=$5
recipe="$(cd "$(dirname "$0")/../../snap" && pwd)"
[[ $version =~ ^[0-9][0-9A-Za-z.-]*$ && $label =~ ^[0-9a-f]{9,40}$ ]] || fail 'invalid version or build label'
case $mode in
  publish) channel=stable ;;
  nightly) channel=edge; version+="+$label" ;;
  rehearse) channel='' ;;
  *) fail "unknown release mode: $mode" ;;
esac

root="nodecode-$label-x86_64-linux"
archive="$root.tar.gz"
# Check the sidecar names exactly this archive before unpacking it.
(cd "$dist" && sha256sum "$archive" | cmp - "$archive.sha256") || fail "checksum mismatch: $archive"
mkdir "$project"
cp -R "$recipe" "$project/snap"
sed -i "s/^version: .*/version: \"$version\"/" "$project/snap/snapcraft.yaml"
mkdir "$project/payload"
# Keep the entire source tree next to the executable. The regular installer
# has no place in a snap: snapd is the only updater.
tar -xzf "$dist/$archive" -C "$project/payload" --strip-components=1 \
  "$root/nodecode" "$root/src" "$root/README.txt"
[[ -x $project/payload/nodecode && -f $project/payload/src/nodecode.asd && -d $project/payload/src/cells ]] || fail 'incomplete Linux archive'
printf 'channel=%s\nversion=%s\n' "$channel" "$version"
