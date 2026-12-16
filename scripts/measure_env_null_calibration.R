#!/usr/bin/env Rscript
# Type I calibration of env_corr_pvalue() (best |r| over driver x lag, with a
# circular-shift null that runs every shift of the months once). For each site
# the response is a synthetic series generated on the full monthly calendar
# between the site's first and last sampled month and then kept only on the
# months the site actually sampled (the real gap pattern), so it is independent
# of every driver by construction. The drivers are the site's real monthly env
# bundle (data/env/<SITE>.rds). P(p < alpha) should be close to alpha for a
# calibrated test; the app's gate is ENV_P_GATE in server.R (0.05).
# The p is exact, so a run takes no seed or draw count; each site and rho seeds
# its synthetic responses as the 2026-10-22 run did.
# Run from the repo root (about two minutes):
#   Rscript --vanilla scripts/measure_env_null_calibration.R [runs]
# Default: 400 runs per cell.
suppressPackageStartupMessages(library(dplyr))
args <- commandArgs(trailingOnly = TRUE)
runs <- if (length(args) >= 1) as.integer(args[1]) else 400L
eval(Filter(function(e) is.call(e) && identical(e[[1]], as.name("<-")) &&
              identical(e[[2]], as.name("ENV_LAYERS")), as.list(parse("global.R")))[[1]])
source("R/helpers.R", chdir = TRUE)
sites <- c("SRER", "HARV", "JORN", "STEI", "KONA"); rhos <- c(0, 0.8)
res <- list()
for (s in sites) {
  d <- clean_mam(readRDS(file.path("data/sites", paste0(s, ".rds"))))
  env <- readRDS(file.path("data/env", paste0(s, ".rds")))
  sampled <- .mam_cpue_series(d)$date
  cal <- seq(min(sampled), max(sampled), by = "month")
  keep <- match(sampled, cal)
  for (rho in rhos) {
    set.seed(1000L + match(s, sites) * 10L + round(rho * 10))
    out <- lapply(seq_len(runs), function(i) {
      y <- if (rho == 0) stats::rnorm(length(cal)) else
        as.numeric(stats::arima.sim(list(ar = rho), n = length(cal)))
      env_corr_pvalue(NULL, env, series = data.frame(date = cal[keep], cpue = y[keep]))
    })
    p <- vapply(out, function(o) if (is.null(o)) NA_real_ else o$p, numeric(1))
    ny <- vapply(out, function(o) if (is.null(o)) NA_integer_ else as.integer(o$n_months), integer(1))
    ok <- is.finite(p)
    res[[length(res) + 1L]] <- data.frame(
      site = s, rho = rho, months = length(sampled), span_months = length(cal),
      compared_months = stats::median(ny[ok]), smallest_p = 1 / stats::median(ny[ok]),
      runs = sum(ok), hits_05 = sum(p[ok] < 0.05), p_lt_05 = mean(p[ok] < 0.05),
      p_lt_02 = mean(p[ok] < 0.02), se_05 = sqrt(0.05 * 0.95 / sum(ok)))
    cat(sprintf("%s rho %.1f: months %d of %d (%d compared, smallest p %.3f), runs %d, P(p<0.05) %.4f, P(p<0.02) %.4f\n",
                s, rho, length(sampled), length(cal), stats::median(ny[ok]), 1 / stats::median(ny[ok]),
                sum(ok), mean(p[ok] < 0.05), mean(p[ok] < 0.02)))
  }
}
tab <- do.call(rbind, res)
print(tab, row.names = FALSE)
pool <- function(w) sum(tab$hits_05[w]) / sum(tab$runs[w])
cat(sprintf("\nP(p < 0.05) pooled: SRER, HARV and JORN %.4f (%d runs); all five sites %.4f (%d runs); cells %.4f to %.4f\n",
            pool(tab$site %in% c("SRER", "HARV", "JORN")), sum(tab$runs[tab$site %in% c("SRER", "HARV", "JORN")]),
            pool(TRUE), sum(tab$runs), min(tab$p_lt_05), max(tab$p_lt_05)))
saveRDS(tab, file.path(tempdir(), "env_null_calibration.rds"))
