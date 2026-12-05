# ===========================================================================
# seasonal_env.R: the yearly catch-rate index the climate driver card and the
# Atlas feed read (annual_cpue_index).
#
# The seasonal driver test that used to live here (NEON gauge seasons, a site
# list of water-limited sites, a search over seasons) is gone. The site's
# climate driver now comes from R/climate.R: Daymet seasons, the site's climate
# setting set by rule from its normals, and the driver stated for that setting
# in data/driver_priors.csv before any test.
# ===========================================================================

# ---- month-adjusted annual response index ---------------------------------
# Pooled CPUE over whichever months a year happened to sample mixes a sampling
# calendar effect into the year-to-year signal (a year trapped only in a
# high-catch month looks like a boom). This index removes it: per plot-month
# CPUE (100 x captures / trap-nights, trapped plot-months only), minus the
# site's long-run mean CPUE for that calendar month (the mean over all
# plot-months of that month), then the anomalies averaged within each year.
# Returns one row per year: year, value (= index, so it drops straight into
# seasonal_driver_links()'s `response`), index (CPUE units above or below the
# usual for those months), n_months (distinct calendar months sampled),
# trap_nights, ok (n_months >= 3 and trap_nights >= 300). ok_only = TRUE keeps
# only the ok years. Captures and effort are the same as the server's pooled
# read: is_capture rows over trap_effort.
annual_cpue_index <- function(d, ok_only = FALSE, min_months = 3L, min_trap_nights = 300) {
  empty <- data.frame(year = integer(), value = numeric(), index = numeric(),
                      n_months = integer(), trap_nights = numeric(), ok = logical())
  if (is.null(d) || !nrow(d) || !all(c("ym", "plotID", "is_capture", "trap_effort") %in% names(d)))
    return(empty)
  e <- suppressWarnings(as.numeric(d$trap_effort))
  pm <- stats::aggregate(
    cbind(cap = as.numeric(d$is_capture %in% TRUE), tn = ifelse(is.finite(e), e, 0)) ~ plotID + ym,
    data = data.frame(plotID = d$plotID, ym = d$ym,
                      is_capture = d$is_capture, e = e)[!is.na(d$ym) & !is.na(d$plotID), ],
    FUN = sum)
  pm <- pm[pm$tn > 0, , drop = FALSE]
  if (!nrow(pm)) return(empty)
  pm$cpue <- 100 * pm$cap / pm$tn
  pm$year <- as.integer(substr(pm$ym, 1, 4))
  pm$mon  <- as.integer(substr(pm$ym, 6, 7))
  clim <- tapply(pm$cpue, pm$mon, mean)
  pm$anom <- pm$cpue - as.numeric(clim[as.character(pm$mon)])
  yrs <- sort(unique(pm$year))
  out <- data.frame(
    year = yrs,
    index = vapply(yrs, function(y) mean(pm$anom[pm$year == y]), numeric(1)),
    n_months = vapply(yrs, function(y) length(unique(pm$mon[pm$year == y])), integer(1)),
    trap_nights = vapply(yrs, function(y) sum(pm$tn[pm$year == y]), numeric(1)))
  out$value <- out$index
  out$ok <- out$n_months >= min_months & out$trap_nights >= min_trap_nights
  out <- out[, c("year", "value", "index", "n_months", "trap_nights", "ok")]
  if (isTRUE(ok_only)) out <- out[out$ok, , drop = FALSE]
  rownames(out) <- NULL
  out
}
