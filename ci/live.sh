#!/usr/bin/env bash
# After a push to the watched branch, wait until Connect serves this commit.
# The app prints a digest of its own files in a <meta name="ddl-build"> tag;
# scripts/post_deploy_smoke.sh computes the same digest from this checkout and
# polls until the two match, so a pass means this commit is what is live.
source "$(dirname "${BASH_SOURCE[0]}")/lib.sh"
export SMOKE_REPO_ROOT="$PWD"
export SMOKE_REQUIRE_BUILD=1
# About 20 minutes of polling: a rebuild that restores packages can take that long.
export SMOKE_MAX_ATTEMPTS="${SMOKE_MAX_ATTEMPTS:-30}"
export SMOKE_SLEEP_BASE="${SMOKE_SLEEP_BASE:-20}"
sleep "${LIVE_FIRST_WAIT:-45}"
bash scripts/post_deploy_smoke.sh \
  "Connect Cloud app=$CONNECT_URL" \
  "GitHub Pages landing=$COVER_URL"
