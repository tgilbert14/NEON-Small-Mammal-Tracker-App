#!/usr/bin/env bash
# Run on your own machine what check.yml runs, in the same order. The one part
# left to CI is comparing package versions, which needs CI's pinned packages.
source "$(dirname "${BASH_SOURCE[0]}")/lib.sh"
bash ci/static.sh
Rscript --vanilla ci/parse.R
bash ci/test.sh
bash ci/boot.sh
node ci/manifest.mjs check
echo "All local checks passed."
