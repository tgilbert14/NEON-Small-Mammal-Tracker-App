# The committed indexes must be what the committed site bundles produce.
# Rebuild them in a scratch copy of the repo (about a minute) and compare
# content, not bytes: columns and rows sorted, then all.equal. A bundle
# change without an index rebuild, or an index edited by hand, fails here.
# The Atlas feed (data/annual_signals.rds) has its own, stricter identical()
# check in ci/test.sh (scripts/check_annual_signals.R).
src <- normalizePath(".")
work <- file.path(tempdir(), "index-drift")
unlink(work, recursive = TRUE)
dir.create(work)
keep <- setdiff(list.files(src, all.files = TRUE, no.. = TRUE), ".git")
stopifnot(all(file.copy(file.path(src, keep), work, recursive = TRUE)))

run <- function(script) {
  status <- system2(file.path(R.home("bin"), "Rscript"), c("--vanilla", script),
                    stdout = FALSE, env = character())
  if (status != 0L) stop(sprintf("%s failed in the scratch copy", script), call. = FALSE)
}
old <- setwd(work)
run("scripts/build_site_index.R")
run("scripts/build_search_index.R")
setwd(old)

canon <- function(x) {
  x <- as.data.frame(x, stringsAsFactors = FALSE)
  x <- x[, sort(names(x)), drop = FALSE]
  x <- x[do.call(order, unname(as.list(x))), , drop = FALSE]
  rownames(x) <- NULL
  x
}
bad <- 0L
for (f in c("data/site_index.rds", "data/search_index.rds", "data/species_ranges.rds")) {
  committed <- canon(readRDS(file.path(src, f)))
  rebuilt <- canon(readRDS(file.path(work, f)))
  eq <- all.equal(committed, rebuilt, check.attributes = FALSE)
  if (isTRUE(eq)) {
    cat(sprintf("index ok: %s (%d rows)\n", f, nrow(rebuilt)))
  } else {
    bad <- bad + 1L
    cat(sprintf("::error title=Index drift::%s differs from a rebuild: %s\n", f,
                paste(utils::head(eq, 5L), collapse = "; ")))
  }
}
unlink(work, recursive = TRUE)
if (bad) stop(sprintf("%d committed index file(s) drifted from their bundles", bad), call. = FALSE)
