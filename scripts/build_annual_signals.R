# ===========================================================================
# build_annual_signals.R: the yearly small-mammal signals the NEON Cross-Product
# Response Atlas reads (data/annual_signals.rds).
#
# Reads every COMMITTED site bundle (data/sites/<SITE>.rds), no live NEON fetch,
# and writes one long table: one row per site, year and signal, with columns
#   site, year, signal, value, unit, effort, effort_unit, thin, note
#
# Signals (both from the app's own functions, so the app and the Atlas cannot
# disagree; annual_signals() in R/sampling_notes.R):
#   mammal_cpue         annual_cpue_index()$value (R/seasonal_env.R): each
#                       plot-month's captures per 100 trap-nights minus the
#                       site's mean for that calendar month, averaged over the
#                       year, so a year that trapped different months is not
#                       read as a different year. A calendar month trapped in
#                       only one year at a site is left out, because there is
#                       no usual level to compare it with; a year with no other
#                       month has no value (NA). The month-adjusted index the
#                       app's climate driver card uses.
#   mammal_cpue_pooled  captures per 100 trap-nights pooled over the year.
# effort = that year's trap-nights (clean_mam()'s trap_effort), on both rows.
# The pooled row is thin for a site-year below the effort floor (fewer than
# EFFORT_FLOOR_MONTHS trapped months or under EFFORT_FLOOR_TN trap-nights); the
# index row is thin also when fewer than EFFORT_FLOOR_MONTHS of its months, or
# under EFFORT_FLOOR_TN of its trap-nights, have another year to compare with.
# A value stays filled unless it is undefined, and note says why a row is thin.
# note also names a design change that starts that year (SAMPLING_NOTES, or a
# grid-size break measured with grid_design_breaks()), and is "" when there is
# nothing to say. A year with no trapped night has no row.
#
# The file meets contract neon-annual-signals-v1 (R/sampling_notes.R): a plain
# data.frame, the nine typed columns, value and effort rounded to 6 places, and
# the attributes contract, product, release, data_through (data/bundle_meta.json),
# thin_rule and signals. It carries no build date, so the same bundles give the
# same content (ci/test.sh checks); the script refuses to write a feed that
# breaks the contract.
#
# Re-run after the bundles change (the refresh workflow does):
#   Rscript --vanilla scripts/build_annual_signals.R            # data/annual_signals.rds
#   Rscript --vanilla scripts/build_annual_signals.R <out.rds>  # anywhere else (ci/test.sh)
# ===========================================================================

suppressMessages({
  library(dplyr)
  library(tibble)
})
source("R/site_metadata.R")
source("R/helpers.R")
source("R/seasonal_env.R")
source("R/sampling_notes.R")

SITE_DIR <- "data/sites"
args <- commandArgs(trailingOnly = TRUE)
OUT <- if (length(args) && nzchar(args[1])) args[1] else "data/annual_signals.rds"
files <- list.files(SITE_DIR, pattern = "\\.rds$", full.names = TRUE)
if (length(files) == 0) stop("No bundles in ", SITE_DIR, " - run scripts/refresh_data.R first.")
if (!file.exists("data/bundle_meta.json"))
  stop("data/bundle_meta.json is missing: the Atlas feed needs the release and data_through it names.")
meta <- jsonlite::fromJSON("data/bundle_meta.json", simplifyVector = FALSE)

cat(sprintf("Building the annual signals feed from %d bundled sites...\n", length(files)))

rows <- lapply(files, function(f) {
  code <- sub("\\.rds$", "", basename(f))
  d <- tryCatch(tibble::as_tibble(readRDS(f)), error = function(e) NULL)
  if (is.null(d) || !nrow(d)) return(NULL)
  cl <- clean_mam(d)
  annual_signals(cl, site = code, breaks = grid_design_breaks(cl))
})

sig <- do.call(rbind, c(list(annual_signals_empty()), Filter(Negate(is.null), rows)))
sig <- sig[order(sig$site, sig$year, sig$signal, method = "radix"), names(ANNUAL_SIGNALS_COLS), drop = FALSE]
rownames(sig) <- NULL
# the contract's rounding (annual_signals() already rounds; this keeps the
# saved file to the rule whatever the function does)
sig$value <- round(sig$value, 6)
sig$effort <- round(sig$effort, 6)
sig <- annual_signals_attrs(sig, meta)
bad <- annual_signals_contract_problems(sig)
if (length(bad))
  stop("the Atlas feed breaks contract ", ANNUAL_SIGNALS_CONTRACT, ": ", paste(bad, collapse = "; "))
saveRDS(sig, OUT, compress = "xz")

cat(sprintf("Wrote %s: %d rows, %d sites, years %d-%d, %d site-years below the effort floor, %d thin index rows (%d with no index).\n",
            OUT, nrow(sig), length(unique(sig$site)), min(sig$year), max(sig$year),
            sum(sig$thin & sig$signal == "mammal_cpue_pooled"),
            sum(sig$thin & sig$signal == "mammal_cpue"),
            sum(is.na(sig$value) & sig$signal == "mammal_cpue")))
print(as.data.frame(sig[sig$site == "SRER", c("year", "signal", "value", "effort", "thin")]), digits = 4)
