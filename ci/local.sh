#!/usr/bin/env bash
# Run on your own machine what check.yml runs, in the same order. The one part
# left to CI is comparing package versions, which needs CI's pinned packages.
# After boot.sh, the phone first session (ci/phone.mjs) runs here only: it needs
# Playwright and prints one line and skips without it.
source "$(dirname "${BASH_SOURCE[0]}")/lib.sh"
bash ci/static.sh
Rscript --vanilla ci/parse.R
bash ci/test.sh
bash ci/boot.sh
NODE_PATH="${NODE_PATH:-$(npm root -g 2>/dev/null || true)}" node ci/phone.mjs
node ci/manifest.mjs check
echo "All local checks passed."
