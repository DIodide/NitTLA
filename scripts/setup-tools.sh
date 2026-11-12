#!/usr/bin/env sh
set -eu

cd "$(dirname "$0")/.."
# Upstream 1.8.0 prerelease, built 2026-11-06. Pin the asset ID as well as
# its checksum because the v1.8.0 tag is updated with new builds.
version=1.8.0-20261106
asset_id=718777374
sha256=e1f11b75c4b5bc4478ba0ac5cb6ae28e40a01b0016bc33e0aa97da22dfdbcd7f
destination=.tools/tla2tools.jar
mkdir -p .tools
temporary=$(mktemp .tools/download.XXXXXX)
trap 'rm -f "$temporary"' EXIT HUP INT TERM

curl --fail --location --retry 3 --header 'Accept: application/octet-stream' \
  --output "$temporary" \
  "https://api.github.com/repos/tlaplus/tlaplus/releases/assets/$asset_id"

if command -v sha256sum >/dev/null 2>&1; then
  printf '%s  %s\n' "$sha256" "$temporary" | sha256sum --check -
else
  printf '%s  %s\n' "$sha256" "$temporary" | shasum -a 256 --check -
fi

mv "$temporary" "$destination"
printf 'Installed TLA+ tools %s in %s\n' "$version" "$destination"
