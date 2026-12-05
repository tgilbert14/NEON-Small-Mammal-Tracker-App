#!/usr/bin/env bash
# Checks that need neither R nor the app's packages: the workflows are valid,
# and every shell and JavaScript file the repo runs parses.
source "$(dirname "${BASH_SOURCE[0]}")/lib.sh"

ACTIONLINT_VERSION=1.7.12
ACTIONLINT_SHA256=8aca8db96f1b94770f1b0d72b6dddcb1ebb8123cb3712530b08cc387b349a3d8

if ! command -v actionlint >/dev/null && [[ "${CI:-}" == "true" ]]; then
  archive="actionlint_${ACTIONLINT_VERSION}_linux_amd64.tar.gz"
  curl -sSfL --retry 3 -o "$RUNNER_TEMP/$archive" \
    "https://github.com/rhysd/actionlint/releases/download/v${ACTIONLINT_VERSION}/$archive"
  echo "$ACTIONLINT_SHA256  $RUNNER_TEMP/$archive" | sha256sum --check --strict
  mkdir -p "$RUNNER_TEMP/actionlint"
  tar -xzf "$RUNNER_TEMP/$archive" -C "$RUNNER_TEMP/actionlint" actionlint
  PATH="$RUNNER_TEMP/actionlint:$PATH"
fi
if command -v actionlint >/dev/null; then
  # Workflow syntax and expressions only; shell style inside run blocks is
  # not checked here.
  actionlint -shellcheck= -pyflakes=
  echo "workflows ok"
else
  echo "actionlint is not installed; skipping the workflow lint (CI runs it)."
fi

n=0
while IFS= read -r f; do bash -n "$f"; n=$((n + 1)); done \
  < <(git ls-files ':(glob)ci/*.sh' ':(glob)scripts/**/*.sh')
while IFS= read -r f; do node --check "$f"; n=$((n + 1)); done \
  < <(git ls-files ':(glob)ci/*.mjs' ':(glob)scripts/**/*.mjs' ':(glob)www/*.js' | grep -v '\.min\.js$')
echo "scripts ok: $n shell and JavaScript files parse"
