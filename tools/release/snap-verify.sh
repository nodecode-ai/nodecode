#!/usr/bin/env bash
# Store processing and the public channel map do not update in lockstep.
set -euo pipefail
channel=$1 version=$2 file=$3
hash=$(openssl dgst -sha3-384 -r "$file" | cut -d' ' -f1)
url='https://api.snapcraft.io/v2/snaps/info/nodecode?fields=confinement,version,revision,download,architectures'
for attempt in {1..20}; do
  if curl -fsS --max-time 15 -H 'Snap-Device-Series: 16' "$url" |
    jq -er --arg channel "$channel" --arg version "$version" --arg hash "$hash" '
      .["channel-map"][] |
      select(.channel.track == "latest" and .channel.risk == $channel and
             .channel.architecture == "amd64" and .confinement == "strict" and
             .version == $version and .download["sha3-384"] == $hash) |
      "nodecode \(.version) revision \(.revision) verified on latest/\($channel)"'; then
    exit 0
  fi
  if (( attempt < 20 )); then sleep 10; fi
done
echo "snap: latest/$channel does not yet confirm $version ($hash); check the Store before retrying" >&2
exit 1
