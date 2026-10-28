#!/usr/bin/env sh
set -eu

cd "$(dirname "$0")/.."
version=1.7.4
sha256=936a262061c914694dfd669a543be24573c45d5aa0ff20a8b96b23d01e050e88
destination=".tools/tla2tools-$version.jar"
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
