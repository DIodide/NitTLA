#!/usr/bin/env sh
set -eu

cd "$(dirname "$0")/.."
# Upstream 1.8.0 prerelease, built 2026-10-28. Pin the asset ID as well as
# its checksum because the v1.8.0 tag is updated with new builds.
version=1.8.0-20261028
asset_id=683491413
sha256=fc6878c603f0fdc18b9fe3e5bf51860cb90ab5b1154e3c371660c036d6bdd63e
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
