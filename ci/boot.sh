#!/usr/bin/env bash
# Start the app the way Connect does and load its first page. This catches a
# missing package, a file that fails when sourced and a UI that does not render.
source "$(dirname "${BASH_SOURCE[0]}")/lib.sh"
: "${BOOT_MARKER:?set in ci/app.conf}"
port="${BOOT_PORT:-7461}"
log=$(mktemp)
body=$(mktemp)

Rscript --vanilla -e "shiny::runApp('.', port = ${port}, host = '127.0.0.1', launch.browser = FALSE)" >"$log" 2>&1 &
pid=$!
trap 'kill "$pid" 2>/dev/null || true; rm -f "$log" "$body"' EXIT

for _ in $(seq 1 90); do
  if ! kill -0 "$pid" 2>/dev/null; then
    echo "The app stopped while it was starting:" >&2
    cat "$log" >&2
    exit 1
  fi
  if curl -fsS --max-time 20 -o "$body" "http://127.0.0.1:${port}/" 2>/dev/null; then
    if grep -Fq "$BOOT_MARKER" "$body"; then
      echo "boot ok: the first page loads and contains: $BOOT_MARKER"
      exit 0
    fi
    echo "The first page loaded but does not contain: $BOOT_MARKER" >&2
    head -c 2000 "$body" >&2
    exit 1
  fi
  sleep 2
done
echo "The app did not answer on port ${port} within 3 minutes:" >&2
cat "$log" >&2
exit 1
