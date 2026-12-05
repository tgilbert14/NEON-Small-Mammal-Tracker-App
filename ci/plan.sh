#!/usr/bin/env bash
# First step of check.yml: hand ci/app.conf and ci/packages.txt to the workflow
# and decide whether this run needs R at all.
source "$(dirname "${BASH_SOURCE[0]}")/lib.sh"
: "${R_VERSION:?set in ci/app.conf}" "${CRAN_SNAPSHOT:?set in ci/app.conf}" "${CACHE_VERSION:?set in ci/app.conf}"

packages=$(grep -Ev '^[[:space:]]*(#|$)' ci/packages.txt | sed 's/[[:space:]]*$//' | paste -sd, -)
[[ -n "$packages" ]] || { echo "ci/packages.txt lists no packages." >&2; exit 1; }

# A pull request that changes only Markdown, the LICENSE or files under
# assets/ cannot change what the app does, so it skips R. Pushes to the
# watched branch always run everything.
full=true
if [[ "${EVENT:-}" == "pull_request" ]]; then
  # A pull request is checked out as its merge commit; HEAD^1 is the base.
  changed=$(git diff --name-only HEAD^1 HEAD)
  if [[ -n "$changed" ]] && ! grep -Evq '(\.md$|^LICENSE$|^assets/)' <<<"$changed"; then
    full=false
    echo "Only documentation changed; skipping the R steps:"
    sed 's/^/  /' <<<"$changed"
  fi
fi

{
  echo "full=$full"
  echo "r_version=$R_VERSION"
  echo "snapshot=$CRAN_SNAPSHOT"
  echo "cache_version=$CACHE_VERSION"
  echo "packages=$packages"
} >> "${GITHUB_OUTPUT:-/dev/stdout}"
{
  echo "RSPM=$CRAN_SNAPSHOT"
  echo "RENV_CONFIG_REPOS_OVERRIDE=$CRAN_SNAPSHOT"
} >> "${GITHUB_ENV:-/dev/stdout}"
