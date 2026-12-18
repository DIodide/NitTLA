#!/usr/bin/env sh
set -eu

cd "$(dirname "$0")/.."
# Verify the release contents even if upstream replaces the tagged asset.
version=1.8.0
sha256=b6cd3c359d6b9f5ee8af6699fb8e0e87606cbbff644954fbe79fd8f4b68da6f7
destination=.tools/tla2tools.jar
mkdir -p .tools
temporary=$(mktemp .tools/download.XXXXXX)
trap 'rm -f "$temporary"' EXIT HUP INT TERM

curl --fail --location --retry 3 --output "$temporary" \
  "https://github.com/tlaplus/tlaplus/releases/download/v$version/tla2tools.jar"

if command -v sha256sum >/dev/null 2>&1; then
  printf '%s  %s\n' "$sha256" "$temporary" | sha256sum --check -
else
  printf '%s  %s\n' "$sha256" "$temporary" | shasum -a 256 --check -
fi

mv "$temporary" "$destination"
printf 'Installed TLA+ tools %s in %s\n' "$version" "$destination"
