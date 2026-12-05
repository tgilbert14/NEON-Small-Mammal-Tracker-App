#!/usr/bin/env Rscript
# measure_resource_signals.R
# Measurement run for the two resource signals (seed fall, herbaceous peak biomass).
# Design: effort-audit/resource-signals.md, sections B. This script is the test of that
# design on real NEON data; it is NOT the producer.
#
#   NEON_TOKEN=... Rscript --vanilla measure_resource_signals.R <cache_dir> [litter|clip|both] [SITE ... | all]
#   Rscript --vanilla measure_resource_signals.R --selftest        (no network, synthetic tables)
#
# Needs neonUtilities >= 4.0.1 for the pull. The token is read from the environment and never
# printed. Pulled tables are cached as .rds in <cache_dir> (a new, empty directory of its own),
# so a second run does not download again. Base R only for the computation.
#
# Results are written as CSV to RS_OUT_DIR (default <cache_dir>_results) after every site, so a
# run cut short still leaves what it measured:
#   seed_fall_yearly.csv   one row per site x seed year (signal seed_fall, fixed panel)
#   seed_fall_sites.csv    one row per site: years, rule passes, between-year range, panel
#   seed_fall_losses.csv   one row per site x cause: share of elevated trap intervals lost
#   herb_peak_yearly.csv   one row per site x year x signal (herb_peak; herb_early at two-peak sites)
#   herb_peak_sites.csv    one row per site x signal: usual date, rule passes, range, panel, cages
#   value_strings.csv      every published value of the coded fields the filters read
#   site_status.csv        one row per site x product: ok, no usable rows, or the error text
# The process exits 1 when any site errored, after writing everything it has.

LTR <- "DP1.10033.001"; HBP <- "DP1.10023.001"
LTR_SITES <- c("HARV","BART","SCBI","ORNL","UNDE","ABBY","SRER","SJER","TALL")
HBP_SITES <- c("SRER","JORN","CPER","KONZ","ONAQ","SJER","HARV","MOAB","OAES")
# Every site the open catalog lists (product metadata, 2026-12-04): 33 litter, 47 clip.
LTR_ALL <- c("ABBY","BART","BLAN","BONA","CLBJ","DEJU","DELA","GRSM","GUAN","HARV","HEAL","JERC","KONZ",
  "LENO","MLBS","NIWO","ORNL","OSBS","PUUM","RMNP","SCBI","SERC","SJER","SOAP","SRER","STEI","TALL","TEAK",
  "TREE","UKFS","UNDE","WREF","YELL")
HBP_ALL <- c("ABBY","BARR","BART","BLAN","BONA","CLBJ","CPER","DCFS","DEJU","DELA","DSNY","GRSM","GUAN",
  "HARV","HEAL","JERC","JORN","KONA","KONZ","LAJA","LENO","MLBS","MOAB","NIWO","NOGP","OAES","ONAQ","ORNL",
  "OSBS","PUUM","RMNP","SCBI","SERC","SJER","SOAP","SRER","STEI","STER","TALL","TEAK","TOOL","TREE","UKFS",
  "UNDE","WOOD","WREF","YELL")
B_BOOT <- 500L; MIN_PLOTS <- 5L
MAX_INTERVAL_DAYS <- 240L           # longer than any scheduled interval; holds two seasons
DAYS_OK <- c(299, 430)              # NEON's own completeness window (ltr_OptimizationReport_2019, 3.2)
AUTUMN <- c("08-01", "12-31"); AUTUMN_MIN <- 0.80
PEAK_WINDOW <- 28L                  # days either side of the site's usual peak-clip date
LTR_EXCLUDE <- list(GRSM = 2020L)   # seed years NEON says not to use for productivity (issue log)

# Tower peak or peak-sort date, NEON.DOC.014037vN Table 15 (month, day). Anchor only: the
# site's own median clip date replaces it once measured (the protocol dates moved over time).
HBP_PEAK <- list(BART=c(7,17),HARV=c(7,17),BLAN=c(8,5),SCBI=c(8,4),SERC=c(8,11),DSNY=c(7,28),JERC=c(8,18),
  OSBS=c(7,25),GUAN=c(10,15),LAJA=c(10,15),STEI=c(8,12),TREE=c(8,12),UNDE=c(8,13),KONA=c(8,11),KONZ=c(7,30),
  UKFS=c(8,11),GRSM=c(8,9),MLBS=c(8,11),ORNL=c(7,23),DELA=c(7,22),LENO=c(7,25),TALL=c(7,20),DCFS=c(7,28),
  NOGP=c(7,21),WOOD=c(8,2),CPER=c(7,10),RMNP=c(8,6),CLBJ=c(10,1),OAES=c(11,11),YELL=c(7,23),MOAB=c(8,13),
  NIWO=c(8,1),JORN=c(9,7),SRER=c(9,2),ONAQ=c(6,10),ABBY=c(6,27),WREF=c(6,26),SJER=c(4,6),SOAP=c(6,26),
  TEAK=c(7,27),BARR=c(7,27),TOOL=c(7,26),BONA=c(7,26),DEJU=c(7,27),HEAL=c(7,28),PUUM=c(5,21))
HBP_EARLY <- list(SRER=c(4,1), CLBJ=c(6,13))
# Sites where exclosure == "Y" rows are trial or entry errors (neonPlants::scaleHerbMass).
EXCL_ERR <- c("SERC","JERC","OSBS","TREE","UKFS","JORN","SRER","TEAK")

`%||%` <- function(a, b) if (is.null(a)) b else a
as_d <- function(x) as.Date(substr(as.character(x), 1, 10))
ok_si <- function(x) is.na(x) | x == "" | toupper(x) == "OK"
col <- function(d, nm) if (nm %in% names(d)) d[[nm]] else rep(NA, nrow(d))
boot_ci <- function(plot_ids, f) {          # resample plots, the sampling unit
  u <- unique(plot_ids); if (length(u) < 2) return(c(NA_real_, NA_real_))
  set.seed(20261204)
  v <- vapply(seq_len(B_BOOT), function(i) f(sample(u, length(u), replace = TRUE)), numeric(1))
  unname(stats::quantile(v, c(0.05, 0.95), na.rm = TRUE))
}

# ----------------------------------------------------------------------------- result files
OUT <- new.env()
OUT$tabs <- list()
add_rows <- function(name, df) if (!is.null(df) && nrow(df)) OUT$tabs[[name]] <- rbind(OUT$tabs[[name]], df)
write_out <- function() {
  if (is.null(OUT$dir)) return(invisible())
  dir.create(OUT$dir, showWarnings = FALSE, recursive = TRUE)
  for (nm in names(OUT$tabs)) {
    f <- file.path(OUT$dir, paste0(nm, ".csv")); tmp <- paste0(f, ".tmp")
    utils::write.csv(OUT$tabs[[nm]], tmp, row.names = FALSE, na = ""); file.rename(tmp, f)
  }
}
record_values <- function(site, dp, tab, d, fields) {
  for (fl in fields) if (fl %in% names(d)) {
    t <- table(as.character(d[[fl]]), useNA = "ifany")
    add_rows("value_strings", data.frame(site = site, product = dp, table = tab, field = fl,
      value = ifelse(is.na(names(t)), "<NA>", names(t)), n = as.integer(t), stringsAsFactors = FALSE))
  }
}

# ----------------------------------------------------------------------------- litterfall
# One row per elevated trap interval with seed, flower, total and mixed mass, and the reason
# an interval is not used.
ltr_intervals <- function(pertrap, field, mass) {
  pt <- as.data.frame(pertrap); fd <- as.data.frame(field); ms <- as.data.frame(mass)
  cat("  trapType values:", paste(names(table(pt$trapType)), collapse = " | "), "\n")
  cat("  functionalGroup values:", paste(names(table(ms$functionalGroup)), collapse = " | "), "\n")
  cat("  trapCondition values:", paste(names(table(col(fd, "trapCondition"))), collapse = " | "), "\n")
  if (!any(grepl("^seed", ms$functionalGroup, ignore.case = TRUE)))
    stop("No functionalGroup starting with 'Seed' in ltr_massdata; check the value list above.")
  pt <- pt[grepl("elevated", pt$trapType, ignore.case = TRUE), ]
  pt <- pt[!duplicated(pt$trapID), c("trapID", "plotID", "trapSize")]
  pt$trapSize <- suppressWarnings(as.numeric(pt$trapSize))
  fd <- fd[fd$trapID %in% pt$trapID, ]
  fd$set <- as_d(fd$setDate); fd$col <- as_d(fd$collectDate)
  n0 <- nrow(fd); fd <- fd[!duplicated(fd[c("trapID", "col")]), ]
  cat(sprintf("  field records %d, duplicate trap x collectDate rows dropped %d\n", nrow(fd), n0 - nrow(fd)))
  fd$days <- as.integer(fd$col - fd$set)
  d2 <- suppressWarnings(as.integer(col(fd, "daysOfTrapping")))
  fd$days <- ifelse(is.na(fd$days), d2, fd$days)
  # mass: mean of QA reweighs within massSampleID, then sum within field sample x group
  ms <- ms[ok_si(col(ms, "samplingImpractical")), ]
  ms$dryMass <- suppressWarnings(as.numeric(ms$dryMass))
  key <- if ("massSampleID" %in% names(ms)) ms$massSampleID else paste(ms$fieldSampleID, ms$functionalGroup)
  m1 <- stats::aggregate(ms$dryMass, list(fieldSampleID = ms$fieldSampleID, grp = ms$functionalGroup, k = key),
                         function(x) if (all(is.na(x))) NA_real_ else mean(x, na.rm = TRUE))
  g <- function(rx) { z <- m1[grepl(rx, m1$grp, ignore.case = TRUE), ]
    if (!nrow(z)) return(stats::setNames(numeric(0), character(0))); tapply(z$x, z$fieldSampleID, sum, na.rm = TRUE) }
  seeds <- g("^seed"); flow <- g("^flower"); mixed <- g("^mixed"); total <- g(".")
  nsorted <- tapply(!grepl("^mixed", m1$grp, ignore.case = TRUE), m1$fieldSampleID, sum)
  id <- as.character(fd$fieldSampleID)
  pick <- function(v) { o <- unname(v[id]); o }
  fd$has_mass <- !is.na(id) & id %in% names(total)
  fd$empty <- grepl("^TE\\b|empty", col(fd, "trapCondition"), ignore.case = TRUE)
  fd$total <- ifelse(fd$has_mass, pick(total), ifelse(fd$empty, 0, NA))
  fd$mixed <- ifelse(fd$has_mass, pick(mixed), 0); fd$mixed[is.na(fd$mixed)] <- 0
  ns <- pick(nsorted); ns[is.na(ns)] <- 0
  fd$sorted <- !is.na(fd$total) & (fd$total == 0 | (ns > 0 & fd$mixed <= 0.5 * fd$total))
  z0 <- function(v) { o <- pick(v); o[is.na(o)] <- 0; o }
  fd$seeds <- ifelse(fd$sorted, z0(seeds), NA); fd$flowers <- ifelse(fd$sorted, z0(flow), NA)
  si_ok <- ok_si(col(fd, "samplingImpractical"))
  fd$valid <- si_ok & !is.na(fd$days) & fd$days > 0 & fd$days <= MAX_INTERVAL_DAYS & !is.na(fd$total)
  # why an interval is not used, first matching cause wins
  fd$cause <- ifelse(!si_ok, "samplingImpractical not OK",
              ifelse(is.na(fd$days) | fd$days <= 0, "no usable dates",
              ifelse(fd$days > MAX_INTERVAL_DAYS, sprintf("longer than %d days", MAX_INTERVAL_DAYS),
              ifelse(is.na(fd$total), "no mass and not marked empty",
              ifelse(!fd$sorted, "weighed but not sorted", "used")))))
  fd <- merge(fd, pt[c("trapID", "trapSize")], by = "trapID")
  cat(sprintf("  intervals: %d valid of %d; valid but unsorted %d; longer than %d days %d; trapSize values %s\n",
      sum(fd$valid), nrow(fd), sum(fd$valid & !fd$sorted), MAX_INTERVAL_DAYS,
      sum(!is.na(fd$days) & fd$days > MAX_INTERVAL_DAYS), paste(sort(unique(fd$trapSize)), collapse = ",")))
  # bout: eventID where present, otherwise collections less than 10 days apart
  ev <- as.character(col(fd, "eventID")); o <- order(fd$col)
  cl <- integer(nrow(fd)); cl[o] <- cumsum(c(1, diff(as.numeric(fd$col[o])) > 10))
  fd$bout <- ifelse(is.na(ev) | ev == "", paste0("d", cl), ev)
  fd
}

# Seed-year table for one site. year Y = bouts collected 1 June Y to 31 May Y+1.
ltr_site_years <- function(fd, grp = "seeds", panel = TRUE, site = "") {
  fd <- fd[fd$valid, ]
  if (!nrow(fd)) return(NULL)
  bmid <- tapply(as.numeric(fd$col), fd$bout, stats::median); fd$bmid <- as.Date(bmid[fd$bout], origin = "1970-01-01")
  lt <- as.POSIXlt(fd$bmid); fd$sy <- lt$year + 1900 + ifelse(lt$mon + 1 >= 6, 0, -1)
  yrs <- sort(unique(fd$sy)); if (!length(yrs)) return(NULL)
  full <- yrs[vapply(yrs, function(y) sum(fd$days[fd$sy == y & fd$sorted]) > 0, logical(1))]
  if (!length(full)) return(NULL)
  # latest seed year that is not the open one; a one-year record uses that year
  last <- if (any(full < max(full))) max(full[full < max(full)]) else max(full)
  pan <- if (panel) unique(fd$plotID[fd$sy == last & fd$sorted]) else unique(fd$plotID)
  fd$y <- fd[[grp]] / fd$trapSize / fd$days                    # g per m2 of trap per day
  out <- lapply(yrs, function(Y) {
    d <- fd[fd$sy == Y & fd$plotID %in% pan, ]; s <- d[d$sorted, ]
    est <- function(plots, autumn_only = FALSE) {
      tot <- 0; dd <- 0; np <- integer(0); iv <- NULL
      for (b in unique(s$bout)) {
        x <- s[s$bout == b, ]
        if (autumn_only) { md <- format(x$bmid[1], "%m-%d"); if (md < AUTUMN[1] || md > AUTUMN[2]) next }
        pm <- tapply(x$y, x$plotID, mean)                      # traps within plot
        pm <- pm[as.character(plots)]; pm <- pm[!is.na(pm)]    # bootstrap draws repeat a plot
        if (length(unique(names(pm))) < MIN_PLOTS) next
        D <- stats::median(x$days)
        tot <- tot + mean(pm) * D; dd <- dd + D; np <- c(np, length(unique(names(pm))))
        iv <- rbind(iv, c(stats::median(as.numeric(x$set)), stats::median(as.numeric(x$col))))
      }
      list(tot = tot, days = dd, np = np, iv = iv)
    }
    e <- est(pan); a <- est(pan, TRUE)
    aut <- seq(as.Date(sprintf("%d-%s", Y, AUTUMN[1])), as.Date(sprintf("%d-%s", Y, AUTUMN[2])), by = 1)
    cov_a <- if (is.null(e$iv)) 0 else mean(vapply(as.numeric(aut), function(t) any(t > e$iv[, 1] & t <= e$iv[, 2]), logical(1)))
    val <- if (e$days > 0) e$tot * 365 / e$days else NA_real_
    ci <- if (is.na(val)) c(NA, NA) else boot_ci(pan, function(p) { z <- est(p); if (z$days > 0) z$tot * 365 / z$days else NA_real_ })
    f_lo <- e$days < DAYS_OK[1]; f_hi <- e$days > DAYS_OK[2]; f_aut <- cov_a < AUTUMN_MIN
    f_pl <- !length(e$np) || stats::median(e$np) < MIN_PLOTS
    f_ex <- isTRUE(Y %in% LTR_EXCLUDE[[site]])
    why <- c(if (f_lo) sprintf("only %d of 365 days covered", round(e$days)),
             if (f_hi) sprintf("%d days: intervals overlap", round(e$days)),
             if (f_aut) sprintf("autumn %d%% covered", round(100 * cov_a)),
             if (f_pl) "fewer than 5 plots sorted",
             if (f_ex) "NEON: do not use this year for productivity")
    data.frame(year = Y, value = round(val, 2), lo90 = round(ci[1], 2), hi90 = round(ci[2], 2),
      autumn_only = round(a$tot, 2), plots = if (length(e$np)) stats::median(e$np) else 0L,
      traps = length(unique(s$trapID)), trap_days = sum(s$days), days = round(e$days),
      autumn_cov = round(cov_a, 2), unsorted_share = round(1 - nrow(s) / max(1, nrow(d)), 2),
      mixed_share = round(sum(s$mixed) / max(1e-9, sum(s$total)), 3),
      fail_days = f_lo | f_hi, fail_autumn = f_aut, fail_plots = f_pl, fail_excluded = f_ex,
      thin = length(why) > 0, note = paste(why, collapse = "; "), stringsAsFactors = FALSE)
  })
  r <- do.call(rbind, out)
  attr(r, "panel") <- pan; attr(r, "panel_year") <- last
  r
}

# ----------------------------------------------------------------------------- clip harvest
hbp_strips <- function(perbout, massdata, site) {
  pb <- as.data.frame(perbout); ms <- as.data.frame(massdata)
  cat("  herbGroup values:", paste(names(table(ms$herbGroup)), collapse = " | "), "\n")
  cat("  exclosure values:", paste(names(table(col(pb, "exclosure"), useNA = "ifany")), collapse = " | "),
      "; plotType:", paste(names(table(pb$plotType)), collapse = " | "), "\n")
  if (any(grepl("dead", ms$herbGroup, ignore.case = TRUE)))
    stop("An old-standing-dead herbGroup is published; it must be excluded before summing. Stop and tell the lead.")
  pb <- pb[grepl("tower", pb$plotType, ignore.case = TRUE) & ok_si(col(pb, "samplingImpractical")), ]
  pb$excl <- toupper(substr(as.character(col(pb, "exclosure")), 1, 1)) %in% "Y"
  n_excl_raw <- sum(pb$excl)
  if (site %in% EXCL_ERR) pb <- pb[!pb$excl, ]
  ms <- ms[ok_si(col(ms, "samplingImpractical")) & !grepl("bryo", ms$herbGroup, ignore.case = TRUE), ]
  ms$dryMass <- suppressWarnings(as.numeric(ms$dryMass))
  k <- if ("subsampleID" %in% names(ms)) ms$subsampleID else paste(ms$sampleID, ms$herbGroup)
  m1 <- stats::aggregate(ms$dryMass, list(sampleID = ms$sampleID, k = k), function(x) if (all(is.na(x))) NA_real_ else mean(x, na.rm = TRUE))
  tot <- tapply(m1$x, m1$sampleID, function(x) if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE))
  srt <- tapply(!grepl("^all", ms$herbGroup, ignore.case = TRUE), ms$sampleID, any)
  pb$date <- as_d(pb$collectDate); pb$area <- suppressWarnings(as.numeric(pb$clipArea))
  id <- as.character(pb$sampleID)
  pb$gm2 <- unname(tot[id]) / pb$area
  pb$gm2[toupper(substr(as.character(col(pb, "targetTaxaPresent")), 1, 1)) %in% "N"] <- 0
  pb$sorted <- unname(srt[id]) %in% TRUE
  pb$year <- as.integer(format(pb$date, "%Y"))
  if (site == "SJER") pb$year <- pb$year + (format(pb$date, "%m-%d") >= "07-15")   # growth year = year of the spring peak
  pb$bio_ok <- { b <- as.character(col(pb, "biophysicalCriteria")); ifelse(is.na(b) | b == "", NA, grepl("^OK", b)) }
  ev <- as.character(col(pb, "eventID")); pb$bout <- ifelse(is.na(ev) | ev == "", format(pb$date, "%Y-%U"), ev)
  cat(sprintf("  tower strips %d (exclosure %d); with a mass %d; clipArea values %s\n", nrow(pb), sum(pb$excl),
      sum(!is.na(pb$gm2)), paste(sort(unique(pb$area)), collapse = ",")))
  r <- pb[!is.na(pb$gm2) & !is.na(pb$date), ]
  attr(r, "n_excl_raw") <- n_excl_raw
  r
}

hbp_site_years <- function(st, site, target = HBP_PEAK[[site]]) {
  amb <- st[!st$excl, ]; if (!nrow(amb)) return(NULL)
  # days from the start of the growth year, so SJER's April peak sorts after its October start
  off <- function(d, y) as.integer(d - as.Date(sprintf("%d-%s", y - (site == "SJER"), if (site == "SJER") "07-15" else "01-01")))
  bouts <- stats::aggregate(cbind(t = as.numeric(amb$date)) ~ bout + year, amb, stats::median)
  bouts$np <- mapply(function(b, y) length(unique(amb$plotID[amb$bout == b & amb$year == y])), bouts$bout, bouts$year)
  bouts <- bouts[bouts$np >= 3, ]; if (!nrow(bouts)) return(NULL)
  bouts$off <- mapply(function(t, y) off(as.Date(t, origin = "1970-01-01"), y), bouts$t, bouts$year)
  tgt0 <- off(as.Date(sprintf("%d-%02d-%02d", 2019, target[1], target[2])), 2019)
  if (site == "SJER") tgt0 <- as.integer(as.Date(sprintf("2019-%02d-%02d", target[1], target[2])) - as.Date("2018-07-15"))
  near <- function(tg) do.call(rbind, lapply(split(bouts, bouts$year), function(b) b[which.min(abs(b$off - tg)), ]))
  tgt <- stats::median(near(tgt0)$off)                     # the site's own usual date, anchored on the protocol date
  pk <- near(tgt)
  last <- if (any(pk$year < max(pk$year))) max(pk$year[pk$year < max(pk$year)]) else max(pk$year)
  pan <- unique(amb$plotID[amb$bout == pk$bout[pk$year == last] & amb$year == last])
  usual <- format((if (site == "SJER") as.Date("2018-07-15") else as.Date("2019-01-01")) + round(tgt), "%m-%d")
  cat(sprintf("  protocol date %02d/%02d; this site's median peak-clip date is %s (%+d days); panel %d plots (from %d)\n",
      target[1], target[2], usual, round(tgt - tgt0), length(pan), last))
  out <- lapply(pk$year, function(Y) {
    b <- pk[pk$year == Y, ]; x <- amb[amb$bout == b$bout & amb$year == Y & amb$plotID %in% pan, ]
    f <- function(plots) { pm <- tapply(x$gm2, x$plotID, mean)[as.character(plots)]; mean(pm, na.rm = TRUE) }
    n <- length(unique(x$plotID)); val <- if (n) f(unique(x$plotID)) else NA_real_
    ci <- if (n >= 2) boot_ci(unique(x$plotID), f) else c(NA, NA)
    xa <- amb[amb$bout == b$bout & amb$year == Y, ]                                   # all plots at the bout
    allb <- amb[amb$year == Y, ]; mx <- max(tapply(allb$gm2, allb$bout, mean))      # neonPlants rule, for comparison
    ex <- st[st$excl & st$bout == b$bout & st$year == Y, ]
    f_win <- abs(b$off - tgt) > PEAK_WINDOW; f_pl <- n < MIN_PLOTS
    why <- c(if (f_win) sprintf("clipped %d days from the usual date", round(b$off - tgt)),
             if (f_pl) sprintf("%d plots", n))
    data.frame(year = Y, value = round(val, 1), lo90 = round(ci[1], 1), hi90 = round(ci[2], 1),
      all_plots = round(mean(tapply(xa$gm2, xa$plotID, mean)), 1), plots_all = length(unique(xa$plotID)),
      date = format(as.Date(b$t, origin = "1970-01-01")), days_from_usual = round(b$off - tgt), plots = n,
      strips = nrow(x), bouts_in_year = length(unique(allb$bout)), max_bout_mean = round(mx, 1),
      exclosure_mean = if (nrow(ex)) round(mean(ex$gm2), 1) else NA_real_, exclosure_strips = nrow(ex),
      sorted = any(x$sorted),
      not_at_peak = if (all(is.na(x$bio_ok))) NA_real_ else round(mean(!x$bio_ok, na.rm = TRUE), 2),
      fail_window = f_win, fail_plots = f_pl,
      thin = length(why) > 0, note = paste(why, collapse = "; "), stringsAsFactors = FALSE)
  })
  r <- do.call(rbind, out)
  attr(r, "usual") <- usual; attr(r, "usual_minus_protocol") <- round(tgt - tgt0)
  attr(r, "panel") <- pan; attr(r, "panel_year") <- last
  r
}

variation <- function(tab, label) {
  ok <- tab[!tab$thin & !is.na(tab$value), ]
  if (nrow(ok) < 2) { cat(sprintf("  %s: %d passing years\n", label, nrow(ok))); return(invisible()) }
  v <- ok$value
  cat(sprintf("  %s: %d of %d years pass (%s). min %.1f, median %.1f, max %.1f; max/median %.1f; max/min %s; CV %.2f\n",
      label, nrow(ok), nrow(tab), paste(ok$year, collapse = " "), min(v), stats::median(v), max(v),
      max(v) / max(1e-9, stats::median(v)), if (min(v) > 0) sprintf("%.1f", max(v) / min(v)) else "inf (a zero year)",
      stats::sd(v) / mean(v)))
  ciw <- stats::median((ok$hi90 - ok$lo90) / pmax(1e-9, ok$value), na.rm = TRUE)
  cat(sprintf("    median 90%% interval width is %.0f%% of the value; between-year range is %.0f%% of the median.\n",
      100 * ciw, 100 * (max(v) - min(v)) / max(1e-9, stats::median(v))))
}
range_stats <- function(tab) {
  ok <- tab[!tab$thin & !is.na(tab$value), ]; v <- ok$value
  data.frame(pass_years = paste(ok$year, collapse = " "),
    min = if (length(v)) min(v) else NA_real_, median = if (length(v)) stats::median(v) else NA_real_,
    max = if (length(v)) max(v) else NA_real_,
    max_over_min = if (length(v) >= 2 && min(v) > 0) round(max(v) / min(v), 2) else NA_real_,
    cv = if (length(v) >= 2) round(stats::sd(v) / mean(v), 3) else NA_real_,
    median_ci_width_share = if (length(v)) round(stats::median((ok$hi90 - ok$lo90) / pmax(1e-9, v), na.rm = TRUE), 3) else NA_real_)
}

# ----------------------------------------------------------------------------- pull + run
pull <- function(dp, site, cache) {
  f <- file.path(cache, sprintf("%s_%s.rds", dp, site))
  if (file.exists(f)) return(readRDS(f))
  tok <- trimws(Sys.getenv("NEON_TOKEN", ""))
  if (nchar(tok) < 10) stop("NEON_TOKEN is not set; NEON data endpoints refuse anonymous requests.")
  stopifnot(utils::packageVersion("neonUtilities") >= "4.0.1")
  # neonUtilities 4.0.x sets its API base URL in .onAttach, so the package must be attached:
  # with only `neonUtilities::` every request goes to a relative URL and reports "No response".
  if (!"package:neonUtilities" %in% search()) suppressPackageStartupMessages(library(neonUtilities))
  x <- neonUtilities::loadByProduct(dpID = dp, site = site, package = "basic", check.size = FALSE,
                                    include.provisional = TRUE, token = tok)
  if (is.null(x)) {
    # neonUtilities' getAPI turns any transport error into "No response" and returns NULL.
    # Name the real error, without printing the token or any header.
    probe <- function(...) {
      r <- try(httr::GET(sprintf("https://data.neonscience.org/api/v0/products/%s", dp), httr::timeout(60), ...), silent = TRUE)
      if (inherits(r, "response")) sprintf("HTTP %d", httr::status_code(r)) else conditionMessage(attr(r, "condition"))
    }
    cat(sprintf("  diagnostic: products endpoint from R, anonymous: %s; with token header: %s; httr %s, curl %s, libcurl %s\n",
        probe(), probe(httr::add_headers(`X-API-Token` = tok)), utils::packageVersion("httr"),
        utils::packageVersion("curl"), curl::curl_version()$version))
    stop("loadByProduct returned nothing (neonUtilities: 'No response')")
  }
  # keep every table, the variables file and the issue log, so later work needs no second pull
  x <- lapply(x[vapply(x, is.data.frame, logical(1))], as.data.frame)
  saveRDS(x, f); Sys.sleep(2); x
}
show <- function(t) print(t, row.names = FALSE, right = FALSE)
UNIT_LTR <- "g/m2/yr"; UNIT_HBP <- "g/m2"

run_litter <- function(x, site) {
  cat(sprintf("\n==== LITTERFALL %s ====\n", site))
  need <- c("ltr_pertrap", "ltr_fielddata", "ltr_massdata")
  if (!all(need %in% names(x))) stop("missing table(s): ", paste(setdiff(need, names(x)), collapse = ", "))
  record_values(site, LTR, "ltr_pertrap", x$ltr_pertrap, c("trapType", "trapSize", "release"))
  record_values(site, LTR, "ltr_fielddata", x$ltr_fielddata, c("trapCondition", "samplingImpractical", "release"))
  record_values(site, LTR, "ltr_massdata", x$ltr_massdata, c("functionalGroup", "samplingImpractical", "qaDryMass"))
  fd <- ltr_intervals(x$ltr_pertrap, x$ltr_fielddata, x$ltr_massdata)
  ct <- table(fd$cause); tc <- as.character(col(fd, "trapCondition"))
  add_rows("seed_fall_losses", data.frame(site = site, cause = names(ct), intervals = as.integer(ct),
    share = round(as.integer(ct) / nrow(fd), 3), stringsAsFactors = FALSE))
  nm <- fd$cause == "no mass and not marked empty"
  if (any(nm)) { t2 <- table(ifelse(is.na(tc[nm]) | tc[nm] == "", "<blank>", tc[nm]))
    add_rows("seed_fall_losses", data.frame(site = site, cause = paste0("  of which trapCondition: ", names(t2)),
      intervals = as.integer(t2), share = round(as.integer(t2) / nrow(fd), 3), stringsAsFactors = FALSE)) }
  p <- ltr_site_years(fd, "seeds", TRUE, site)
  if (is.null(p)) { cat("  no valid sorted intervals\n"); return("no usable rows") }
  a <- ltr_site_years(fd, "seeds", FALSE, site); fl <- ltr_site_years(fd, "flowers", TRUE, site)
  p$all_plots <- a$value[match(p$year, a$year)]; p$flowers <- fl$value[match(p$year, fl$year)]
  show(p[c("year","value","lo90","hi90","all_plots","autumn_only","flowers","plots","traps","trap_days","days","autumn_cov","unsorted_share","mixed_share","thin","note")])
  variation(p, "seed fall, g/m2 of trap per seed year (fixed panel)")
  ok <- p[!p$thin, ]
  rk <- function(a, b) if (nrow(ok) >= 4) round(suppressWarnings(stats::cor(a, b, method = "spearman", use = "complete.obs")), 2) else NA_real_
  r_pa <- rk(ok$value, ok$all_plots); r_fa <- rk(ok$value, ok$autumn_only)
  if (nrow(ok) >= 4) cat(sprintf("    rank agreement, panel vs all plots %.2f; full seed year vs autumn only %.2f\n", r_pa, r_fa))
  add_rows("seed_fall_yearly", data.frame(site = site, year = p$year, signal = "seed_fall", value = p$value,
    unit = UNIT_LTR, lo90 = p$lo90, hi90 = p$hi90, effort = p$trap_days, effort_unit = "trap-days",
    plots = p$plots, traps = p$traps, days_covered = p$days, autumn_cov = p$autumn_cov,
    unsorted_share = p$unsorted_share, mixed_share = p$mixed_share, all_plots_value = p$all_plots,
    autumn_only = p$autumn_only, flower_fall = p$flowers, fail_days = p$fail_days, fail_autumn = p$fail_autumn,
    fail_plots = p$fail_plots, fail_excluded = p$fail_excluded, thin = p$thin, note = p$note,
    stringsAsFactors = FALSE))
  pv <- function(y, f) { z <- p[[f]][p$year == y]; if (length(z)) z[1] else NA }
  add_rows("seed_fall_sites", cbind(data.frame(site = site, seed_years = nrow(p),
    first_year = min(p$year), last_year = max(p$year),
    pass_days = sum(!p$fail_days), pass_autumn = sum(!p$fail_autumn), pass_plots = sum(!p$fail_plots),
    pass_all = sum(!p$thin), panel_plots = length(attr(p, "panel")), panel_year = attr(p, "panel_year"),
    plots_2018 = pv(2018, "plots"), unsorted_2018 = pv(2018, "unsorted_share"),
    plots_2019 = pv(2019, "plots"), unsorted_2019 = pv(2019, "unsorted_share"),
    rank_panel_vs_all = r_pa, rank_full_vs_autumn = r_fa, stringsAsFactors = FALSE), range_stats(p)))
  "ok"
}
run_clip <- function(x, site) {
  cat(sprintf("\n==== CLIP HARVEST %s ====\n", site))
  if (is.null(HBP_PEAK[[site]])) { cat("  no protocol Tower peak date (crop site); not measured\n"); return("no protocol date") }
  need <- c("hbp_perbout", "hbp_massdata")
  if (!all(need %in% names(x))) stop("missing table(s): ", paste(setdiff(need, names(x)), collapse = ", "))
  record_values(site, HBP, "hbp_perbout", x$hbp_perbout, c("plotType", "exclosure", "samplingImpractical",
    "targetTaxaPresent", "clipArea", "biophysicalCriteria", "release"))
  record_values(site, HBP, "hbp_massdata", x$hbp_massdata, c("herbGroup", "samplingImpractical", "qaDryMass"))
  st <- hbp_strips(x$hbp_perbout, x$hbp_massdata, site)
  one <- function(signal, target) {
    p <- hbp_site_years(st, site, target)
    if (is.null(p)) { cat("  no Tower bout with 3 or more plots\n"); return(FALSE) }
    show(p); variation(p, sprintf("%s, g/m2 (ambient strips, fixed panel)", signal))
    add_rows("herb_peak_yearly", data.frame(site = site, year = p$year, signal = signal, value = p$value,
      unit = UNIT_HBP, lo90 = p$lo90, hi90 = p$hi90, effort = p$strips, effort_unit = "clip strips",
      plots = p$plots, all_plots_value = p$all_plots, plots_all = p$plots_all, clip_date = p$date,
      days_from_usual = p$days_from_usual, bouts_in_year = p$bouts_in_year, max_bout_mean = p$max_bout_mean,
      exclosure_mean = p$exclosure_mean, exclosure_strips = p$exclosure_strips, sorted = p$sorted,
      not_at_peak = p$not_at_peak, fail_window = p$fail_window, fail_plots = p$fail_plots,
      thin = p$thin, note = p$note, stringsAsFactors = FALSE))
    add_rows("herb_peak_sites", cbind(data.frame(site = site, signal = signal,
      protocol_date = sprintf("%02d-%02d", target[1], target[2]), usual_date = attr(p, "usual"),
      usual_minus_protocol_days = attr(p, "usual_minus_protocol"), years = nrow(p),
      first_year = min(p$year), last_year = max(p$year),
      pass_window = sum(!p$fail_window), pass_plots = sum(!p$fail_plots), pass_all = sum(!p$thin),
      panel_plots = length(attr(p, "panel")), panel_year = attr(p, "panel_year"),
      exclosure_rows_tower = attr(st, "n_excl_raw"), exclosure_dropped_as_error = site %in% EXCL_ERR,
      stringsAsFactors = FALSE), range_stats(p)))
    TRUE
  }
  got <- one("herb_peak", HBP_PEAK[[site]])
  if (!is.null(HBP_EARLY[[site]])) { cat("  -- early bout --\n"); one("herb_early", HBP_EARLY[[site]]) }
  if (got) "ok" else "no usable rows"
}

selftest <- function() {
  set.seed(1); plots <- sprintf("TEST_%03d", 1:10); traps <- paste0(rep(plots, each = 2), c("_A", "_B"))
  pt <- data.frame(trapID = traps, plotID = rep(plots, each = 2), trapType = "Elevated", trapSize = 0.5)
  cols <- as.Date(unlist(lapply(2019:2023, function(y) sprintf("%d-%s", y, c("04-20","08-15","09-01","09-15","10-01","10-15","11-01","11-12")))))
  boom <- c("2020" = 30, "2022" = 12)
  fd <- do.call(rbind, lapply(traps, function(t) data.frame(trapID = t, plotID = sub("_[AB]$", "", t),
        setDate = c(as.Date("2018-11-10"), utils::head(cols, -1)), collectDate = cols, trapCondition = "OK",
        samplingImpractical = "OK", eventID = paste0("LTR.TEST.", format(cols, "%Y.%U")))))
  fd$fieldSampleID <- paste(fd$trapID, fd$collectDate)
  yr <- format(fd$collectDate, "%Y"); aut <- format(fd$collectDate, "%m") %in% c("10", "11")
  mu <- ifelse(aut, ifelse(yr %in% names(boom), boom[yr], 0.3), 0.05)
  seedm <- round(stats::rexp(nrow(fd), 1 / mu) * (stats::runif(nrow(fd)) < 0.6), 2)
  ms <- rbind(data.frame(fieldSampleID = fd$fieldSampleID, functionalGroup = "Leaves", dryMass = 20, qaDryMass = "N"),
              data.frame(fieldSampleID = fd$fieldSampleID, functionalGroup = "Seeds", dryMass = seedm, qaDryMass = "N")[seedm > 0, ],
              data.frame(fieldSampleID = fd$fieldSampleID, functionalGroup = "Flowers", dryMass = 0.2, qaDryMass = "N"))
  ms$massSampleID <- paste(ms$fieldSampleID, ms$functionalGroup); ms$samplingImpractical <- "OK"
  miss <- fd$collectDate == as.Date("2021-10-15"); fd$trapCondition[miss] <- "RE"; ms <- ms[!ms$fieldSampleID %in% fd$fieldSampleID[miss], ]
  stopifnot(run_litter(list(ltr_pertrap = pt, ltr_fielddata = fd, ltr_massdata = ms), "TEST") == "ok")
  p <- OUT$tabs$seed_fall_yearly
  stopifnot(p$value[p$year == 2020] > 5 * p$value[p$year == 2021], !p$thin[p$year == 2020], p$thin[p$year == 2018])
  stopifnot(any(OUT$tabs$seed_fall_losses$cause == "no mass and not marked empty"))
  # the GRSM rule marks its excluded year thin
  stopifnot(run_litter(list(ltr_pertrap = pt, ltr_fielddata = fd, ltr_massdata = ms), "GRSM") == "ok")
  g <- OUT$tabs$seed_fall_yearly; stopifnot(g$thin[g$site == "GRSM" & g$year == 2020], g$fail_excluded[g$site == "GRSM" & g$year == 2020])
  pb <- do.call(rbind, lapply(2018:2023, function(y) do.call(rbind, lapply(c("04-02","09-03"), function(md)
        data.frame(plotID = plots, sampleID = paste(plots, y, md), collectDate = as.Date(sprintf("%d-%s", y, md)) + 0:9 %% 3,
                   plotType = "tower", clipArea = 0.2, exclosure = "N", samplingImpractical = "OK", targetTaxaPresent = "Y",
                   eventID = sprintf("HBP.%d.SRER.%s.TOWER", y, substr(md, 1, 2)), biophysicalCriteria = "OK - no known exceptions")))))
  wet <- c("2018" = 8, "2019" = 25, "2020" = 3, "2021" = 40, "2022" = 30, "2023" = 6)
  late <- format(pb$collectDate, "%m") == "09"
  hm <- data.frame(sampleID = pb$sampleID, subsampleID = paste(pb$sampleID, "WSG"), herbGroup = "Warm Season Graminoids",
        dryMass = round(stats::rgamma(nrow(pb), 2, 2 / ifelse(late, wet[format(pb$collectDate, "%Y")], 2)), 2),
        qaDryMass = "N", samplingImpractical = "OK")
  stopifnot(run_clip(list(hbp_perbout = pb, hbp_massdata = hm), "SRER") == "ok")
  q <- OUT$tabs$herb_peak_yearly; q <- q[q$signal == "herb_peak", ]
  stopifnot(nrow(q) == 6, all(!q$thin), q$value[q$year == 2021] > 4 * q$value[q$year == 2020])
  stopifnot(nrow(OUT$tabs$herb_peak_yearly[OUT$tabs$herb_peak_yearly$signal == "herb_early", ]) == 6)
  stopifnot(run_clip(list(), "STER") == "no protocol date")
  cat("\nSELFTEST OK\n")
}

args <- commandArgs(trailingOnly = TRUE)
if (length(args) && args[1] == "--selftest") { selftest(); quit(save = "no", status = 0) }
if (!length(args)) stop("usage: measure_resource_signals.R <cache_dir> [litter|clip|both] [SITE ... | all]")
cache <- args[1]; dir.create(cache, showWarnings = FALSE, recursive = TRUE)
OUT$dir <- Sys.getenv("RS_OUT_DIR", paste0(sub("/+$", "", cache), "_results"))
what <- if (length(args) >= 2) args[2] else "both"; only <- args[-(1:2)]
pick_sites <- function(def, all) {
  s <- if (!length(only)) def else if (identical(toupper(only), "ALL")) all else intersect(all, toupper(only))
  sh <- Sys.getenv("RS_SHARD", "")                         # "i/n": every n-th site starting at i, for parallel jobs
  if (grepl("^[0-9]+/[0-9]+$", sh)) { k <- as.integer(strsplit(sh, "/")[[1]]); s <- s[(seq_along(s) - 1L) %% k[2] == k[1] - 1L] }
  s
}
cat(sprintf("R %s; neonUtilities %s; results to %s\n", getRversion(),
    tryCatch(as.character(utils::packageVersion("neonUtilities")), error = function(e) "not installed"), OUT$dir))
fails <- 0L
step <- function(dp, s, fun) {
  t0 <- Sys.time()
  r <- tryCatch(fun(pull(dp, s, cache), s), error = function(e) { cat("  ERROR", s, conditionMessage(e), "\n"); paste("ERROR:", conditionMessage(e)) })
  add_rows("site_status", data.frame(site = s, product = dp, status = r,
    minutes = round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1), stringsAsFactors = FALSE))
  write_out()
  if (startsWith(r, "ERROR")) { fails <<- fails + 1L; if (fails >= 3L) stop("Three sites failed; stopping instead of retrying.") }
}
if (what %in% c("litter", "both")) for (s in pick_sites(LTR_SITES, LTR_ALL)) step(LTR, s, run_litter)
if (what %in% c("clip", "both")) for (s in pick_sites(HBP_SITES, HBP_ALL)) step(HBP, s, run_clip)
write_out()
if (fails > 0L) { cat(sprintf("\n%d site(s) failed; see site_status.csv\n", fails)); quit(save = "no", status = 1) }
cat("\nDONE\n")
