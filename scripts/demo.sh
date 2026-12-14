#!/usr/bin/env bash
# Run with bash scripts/demo.sh. All changes stay in a new temporary directory.
set -euo pipefail
cd "$(dirname "$0")/.."
dune build bin/main.exe
nit="$PWD/_build/default/bin/main.exe"
export TLA_JAR="${TLA_JAR:-$PWD/.tools/tla2tools.jar}"
if [[ "$TLA_JAR" != /* ]]; then export TLA_JAR="$PWD/$TLA_JAR"; fi
demo=$(mktemp -d)
echo "Demo directory: $demo"

echo "1. Create a repository and merge two independent changes"
mkdir "$demo/repo"
cd "$demo/repo"
"$nit" init
echo base > base.txt
"$nit" commit -m base
"$nit" branch topic
echo left > left.txt
"$nit" commit -m left
"$nit" switch topic
echo right > right.txt
"$nit" commit -m right
"$nit" switch main
"$nit" merge topic

echo "2. Find and replay a witness"
"$nit" verify

echo "3. Move the topic ref out of a copy, keeping the merge commit"
cp -R "$demo/repo" "$demo/broken"
cd "$demo/broken"
mv .nit/refs/heads/topic "$demo/topic.ref"
echo "4. Check that TLC rejects the remaining history"
status=0
"$nit" verify || status=$?
echo "Verifier exit code: $status (expected 2)"
[[ $status == 2 ]]
