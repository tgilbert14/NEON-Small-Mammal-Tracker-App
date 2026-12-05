#!/usr/bin/env bash
# Issue bookkeeping for live.yml. Titles and the review branch come from
# ci/app.conf, so the suite's weekly probe keeps finding the same issues.
#   down            open the outage issue, or add a comment if it is open
#   up              close the outage issue if one is open
#   refresh-merged  close the "refresh ready" issue once its candidate is merged
# OUTAGE_ISSUE_TITLE is matched exactly. REVIEW_ISSUE_TITLE is the start of the
# title, because some apps add the row count and date after it.
source "$(dirname "${BASH_SOURCE[0]}")/lib.sh"
: "${OUTAGE_ISSUE_TITLE:?set in ci/app.conf}"
sha="${GITHUB_SHA:-$(git rev-parse HEAD)}"
run_url="${GITHUB_SERVER_URL:-https://github.com}/${GITHUB_REPOSITORY:-}/actions/runs/${GITHUB_RUN_ID:-}"

open_issue() {
  gh issue list --state open --limit 50 --json number,title \
    --jq "map(select(.title == \"$1\")) | .[0].number // empty"
}

case "${1:-}" in
  down)
    body="The published app did not serve commit ${sha} within the wait. Run: ${run_url}"
    number=$(open_issue "$OUTAGE_ISSUE_TITLE")
    if [[ -n "$number" ]]; then gh issue comment "$number" --body "$body"
    else gh issue create --title "$OUTAGE_ISSUE_TITLE" --body "$body"; fi
    ;;
  up)
    number=$(open_issue "$OUTAGE_ISSUE_TITLE")
    if [[ -n "$number" ]]; then
      gh issue close "$number" --comment "The published app serves commit ${sha}. Run: ${run_url}"
    fi
    ;;
  refresh-merged)
    [[ -n "${REVIEW_BRANCH:-}" && -n "${REVIEW_ISSUE_TITLE:-}" ]] || { echo "No review branch for this app."; exit 0; }
    if ! git fetch --no-tags --quiet --filter=blob:none origin \
        "refs/heads/${REVIEW_BRANCH}:refs/remotes/origin/${REVIEW_BRANCH}" 2>/dev/null; then
      echo "No ${REVIEW_BRANCH} branch; nothing to close."
      exit 0
    fi
    head=$(git rev-parse "refs/remotes/origin/${REVIEW_BRANCH}")
    if ! git merge-base --is-ancestor "$head" "$sha"; then
      echo "Refresh candidate ${head} is not part of ${sha}; leaving its issue open."
      exit 0
    fi
    gh issue list --state open --limit 50 --json number,title \
      --jq "map(select(.title | startswith(\"${REVIEW_ISSUE_TITLE}\"))) | .[].number" |
    while read -r number; do
      gh issue close "$number" --comment "Refresh candidate ${head} was merged at ${sha}. Run: ${run_url}"
    done
    ;;
  *)
    echo "usage: ci/live-issue.sh down | up | refresh-merged" >&2
    exit 2
    ;;
esac
