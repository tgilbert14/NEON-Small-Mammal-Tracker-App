# Shared start for the ci/ scripts: stop on errors, work from the repo root,
# and load this app's settings. Source it, do not run it.
set -euo pipefail
cd "$(dirname "${BASH_SOURCE[0]}")/.."
set -a
# shellcheck source=/dev/null
. ci/app.conf
set +a
