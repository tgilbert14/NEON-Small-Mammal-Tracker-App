# The Atlas feed, data/annual_signals.rds (contract neon-annual-signals-v1),
# must be what the committed bundles give. ci/test.sh rebuilds it into a
# temporary file with scripts/build_annual_signals.R and passes the path here.
# This checks the committed file against the contract, then compares the two
# by content: identical() on the dimensions, the column names, every column
# other than value and effort, the positions of NA in value and all the
# attributes; value and effort may differ by at most 1e-6 (R sums in long
# double on x86_64 Linux and in double on arm64 macOS, so a Mac build and the
# CI rebuild can differ in the last digits).
#   Rscript --vanilla scripts/check_annual_signals.R <rebuilt.rds>
suppressMessages(library(dplyr))
source("R/site_metadata.R")
source("R/helpers.R")
source("R/seasonal_env.R")
source("R/sampling_notes.R")

FIX <- "Fix: run Rscript --vanilla scripts/build_annual_signals.R and commit data/annual_signals.rds."
fail <- function(msg) {
  cat(sprintf("::error title=Atlas feed::%s %s\n", msg, FIX))
  quit(save = "no", status = 1L)
}

args <- commandArgs(trailingOnly = TRUE)
if (!length(args) || !file.exists(args[1])) fail("no rebuilt feed was passed in.")
if (!file.exists("data/annual_signals.rds")) fail("data/annual_signals.rds is missing.")
committed <- readRDS("data/annual_signals.rds")
rebuilt <- readRDS(args[1])

bad <- annual_signals_contract_problems(committed)
if (length(bad))
  fail(sprintf("data/annual_signals.rds breaks contract %s: %s.", ANNUAL_SIGNALS_CONTRACT,
               paste(bad, collapse = "; ")))

TOL <- 1e-6
by_name <- function(a) a[sort(names(a), method = "radix")]
max_diff <- function(a, b) {
  ok <- !is.na(a) & !is.na(b)
  if (!any(ok)) 0 else max(abs(a[ok] - b[ok]))
}
diffs <- character(0)
if (!identical(dim(committed), dim(rebuilt)))
  diffs <- c(diffs, sprintf("dimensions %s vs %s", paste(dim(committed), collapse = "x"),
                            paste(dim(rebuilt), collapse = "x")))
if (!identical(names(committed), names(rebuilt))) diffs <- c(diffs, "column names")
if (!length(diffs)) {
  for (k in setdiff(names(committed), c("value", "effort")))
    if (!identical(committed[[k]], rebuilt[[k]])) diffs <- c(diffs, sprintf("column %s", k))
  if (!identical(is.na(committed$value), is.na(rebuilt$value))) diffs <- c(diffs, "NA positions in value")
  for (k in c("value", "effort")) {
    if (!is.numeric(committed[[k]]) || !is.numeric(rebuilt[[k]])) {
      diffs <- c(diffs, sprintf("%s is not numeric", k))
    } else {
      m <- max_diff(committed[[k]], rebuilt[[k]])
      if (m > TOL) diffs <- c(diffs, sprintf("%s differs by up to %.3g (allowed %g)", k, m, TOL))
    }
  }
}
if (!identical(by_name(attributes(committed)), by_name(attributes(rebuilt))))
  diffs <- c(diffs, "attributes")
if (length(diffs))
  fail(sprintf("data/annual_signals.rds is not what the committed bundles give (%s).",
               paste(diffs, collapse = "; ")))
cat(sprintf("Atlas feed ok: data/annual_signals.rds meets %s and matches a rebuild (%d rows, %d sites, %s, data through %s)\n",
            ANNUAL_SIGNALS_CONTRACT, nrow(committed), length(unique(committed$site)),
            attr(committed, "release"), attr(committed, "data_through")))
