# Parse every tracked R file, so a syntax error anywhere in the repo fails the
# check even when no test happens to load that file. Then check the order
# Shiny's browser needs: an observer that sets a value outputs read beside its
# trigger runs before them (ci/setter-priority.R).
files <- system2("git", c("ls-files", shQuote("*.R")), stdout = TRUE)
stopifnot("no R files found" = length(files) > 0)
bad <- 0L
for (f in files) {
  res <- tryCatch(parse(f), error = function(e) e)
  if (inherits(res, "error")) {
    bad <- bad + 1L
    cat(sprintf("::error file=%s::%s\n", f, gsub("\n", " ", conditionMessage(res))))
  }
}
if (bad) stop(sprintf("%d of %d R files do not parse", bad, length(files)), call. = FALSE)
cat(sprintf("R ok: %d files parse\n", length(files)))
source("ci/setter-priority.R")
