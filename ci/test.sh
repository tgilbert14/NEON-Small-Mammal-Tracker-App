#!/usr/bin/env bash
# This app's own tests. check.yml runs this after the packages are installed;
# run it yourself with `bash ci/test.sh` before you push.
source "$(dirname "${BASH_SOURCE[0]}")/lib.sh"

# The browser and the server must agree on message names, and the cover page
# and in-app landing must keep their agreed content.
node scripts/check_custom_message_handlers.mjs
node scripts/check_cover.mjs
node scripts/check_in_app_landing.mjs
# Dialog titles and site codes stay readable on the header bar in both themes.
node scripts/check_dialog_header.mjs
# A SweetAlert2 popup ("How it works") gives the page its own right padding
# back when it closes: every popup opens through smtSwal() in www/app.js.
node scripts/check_popup_padding.mjs
# Focus goes back to the control that opened a dialog (www/dialog-focus.js):
# ci/phone.mjs checks the openers in ci/app.conf. A dialog opened from inside a
# dialog (Compare, then "Detection is not abundance") is checked by
# scripts/check_dialog_chain.mjs, run against a started app.
# A tab chosen the moment a site is ready stays chosen: the ready messages go
# out after the flush that switches tabs, and the overlay's 95 s safety lift
# cannot close a later load's overlay. The browser version of this check is
# scripts/check_tab_after_load.mjs, run against a started app.
Rscript --vanilla scripts/test_ready_signal.R
# An observer that sets a value the outputs read runs before those outputs, so
# Shiny's browser never gets a flush it refuses.
Rscript --vanilla scripts/test_setter_priority.R

# The numbers: helper maths, provenance rules, and the server's outputs.
Rscript --vanilla scripts/test_helpers.R
Rscript --vanilla scripts/test_provenance.R
Rscript --vanilla scripts/test_server.R
# The shared climate method: settings, seasons, the stated driver table.
Rscript --vanilla scripts/test_climate.R
# The layer, the table and the weather file are the release's, and Connect
# publishes all three; the message names the file and the fix.
Rscript --vanilla -e 'source("R/climate.R"); climate_ci_check("data", "terrestrial", "mammal_cpue")'
# The card's lines reach the page through climate_nbsp(), so a phone does not
# break "r = +0.65" or "16 °C" across two lines.
Rscript --vanilla scripts/test_climate_card.R
# The aquatic weather file is built here (scripts/refresh_climate.R --aquatic)
# but ships only in Water Chemistry and Inverts, and data/*.rds would publish it.
for f in data/climate_aquatic.rds data/aquatic_settings.csv; do
  if [[ -e "$f" ]]; then
    echo "$f does not belong in this app: build it with CLIMATE_OUT set outside data/, then copy it to the aquatic apps." >&2
    exit 1
  fi
done

# The committed search and site indexes must be what the committed site
# bundles produce.
Rscript --vanilla scripts/check_index_drift.R

# The Atlas feed (contract neon-annual-signals-v1): rebuild it from the
# committed bundles into a temporary file; it must match data/annual_signals.rds
# by content (everything identical, value and effort within 1e-6). The fix is
# scripts/build_annual_signals.R.
feed_tmp="$(mktemp -d)/annual_signals.rds"
Rscript --vanilla scripts/build_annual_signals.R "$feed_tmp" > /dev/null
Rscript --vanilla scripts/check_annual_signals.R "$feed_tmp"
rm -f "$feed_tmp"

# Every site bundle has the schema and provenance the app expects.
Rscript --vanilla scripts/verify_bundle.R
