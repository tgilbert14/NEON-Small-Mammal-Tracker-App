#!/usr/bin/env bash
# manifest.json tells Connect which files and which package versions to
# publish. Two questions, answered separately:
#   1. Do the file checksums match the files?   (fix: node ci/manifest.mjs fix)
#   2. Do the package records match what this runner installs from the dated
#      snapshot? Build stamps and installer metadata are ignored, so this only
#      fails when a package, a version or its source really changed.
source "$(dirname "${BASH_SOURCE[0]}")/lib.sh"
writer="${MANIFEST_WRITER:-scripts/write_manifest.R}"
tmp="${RUNNER_TEMP:-$(mktemp -d)}"
committed="$tmp/manifest.committed.json"
generated="$tmp/manifest.generated.json"

status=0
node ci/manifest.mjs check || status=1

cp manifest.json "$committed"
trap 'cp "$committed" manifest.json' EXIT
rm -f "$generated"
Rscript --vanilla "$writer"
cp manifest.json "$generated"
cp "$committed" manifest.json

node ci/manifest.mjs compare "$committed" "$generated" || status=1
exit "$status"
