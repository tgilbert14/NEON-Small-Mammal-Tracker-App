#!/usr/bin/env Rscript
# measure_tick_signal.R
# Measurement run for the yearly tick signal (nymphs per 100 m2 dragged, by species) and the
# pathogen table. Design: effort-audit/tick-signal.md, part B. This script is the test of that
# design on real NEON data; it is NOT the producer.
#
#   NEON_TOKEN=... Rscript --vanilla measure_tick_signal.R <cache_dir> [drag|pathogen|both] [SITE ...]
#   Rscript --vanilla measure_tick_signal.R --selftest          (no network, synthetic tables)
#
# Needs neonUtilities >= 4.0.1 for the pull. The token is read from the environment and never
# printed. Pulled tables are cached as .rds in <cache_dir> (a new, empty directory of its own),
# so a second run does not download again. Files written to <cache_dir>/out:
#   tick_signal_yearly.csv   one row per site x year x signal (the tidy yearly table)
#   tick_site_summary.csv    one row per site x signal (window, passing years, spread)
#   tick_effort_yearly.csv   one row per site x year (bouts, drags, m2, cadence) for "How this site was sampled"
#   tick_pathogen_yearly.csv one row per site x year x tick species x pathogen (tested, positive)
# Base R only for the computation.

DRAG <- "DP1.10093.001"; PATHO <- "DP1.10092.001"
# All 46 sites with drag sampling in the open catalog (measured 2026-12-04). PUUM has none.
SITES <- c("HARV","BART","BLAN","SCBI","SERC","TREE","STEI","UNDE","MLBS","GRSM","ORNL","UKFS","KONZ","KONA",
           "OSBS","TALL","LENO","DELA","JERC","DSNY","CLBJ","OAES","WOOD","NOGP","DCFS","CPER","STER","RMNP",
           "YELL","NIWO","MOAB","ONAQ","JORN","SRER","ABBY","WREF","SJER","SOAP","TEAK","GUAN","LAJA",
           "BONA","DEJU","HEAL","BARR","TOOL")
B_BOOT <- 500L
HALF_WINDOW <- 42L          # days either side of the site's usual nymph date (84 days: 4 or 5 bouts at 3 weeks, 2 at 6)
MAX_GAP <- 35L              # most days allowed between bouts across the window (3 weeks plus the 10-day delay the
                            # protocol allows). A six-week year fails this and is thin; its value is still written.
EDGE_REACH <- 21L           # the first and last bout used must come within this many days of the window's ends
AREA_FLOOR <- 0.5           # share of the site's median window drag area (the suite's default floor)
HOT_PLOT <- 0.25            # a panel plot holding this share of the site's nymphs may not be missing
MAX_NOLAB <- 0.10           # share of tick-positive drags in the window with no usable count
MIN_ID_SHARE <- 0.5         # share of counted nymphs identified to species, for a species signal
ESTABLISHED <- c(n = 30, years = 3)   # identified nymphs and years needed before a species gets a signal
AREA_OK <- c(80, 180)       # NEON.DOC.014045vM SOP B.1: a plot counts at 80 m; 180 m is the stated maximum
PDE_FLAG <- 25              # NEON's own flag threshold: |field - lab| / (field + lab) * 100 (change log 16395)
LAB_ONLY_FROM <- 2019L      # field teams stopped counting by life stage (change log 16400)
MIN_TESTED <- 50L           # tested nymphs per site-year before a yearly prevalence is shown
CROSS_YEAR <- c(SJER = 8L)  # season crosses the new year (protocol Table 7: 5 October to 11 May); season starts August

`%||%` <- function(a, b) if (is.null(a)) b else a
as_d <- function(x) as.Date(substr(as.character(x), 1, 10))
blank <- function(x) is.na(x) | trimws(as.character(x)) == ""
ok_si <- function(x) blank(x) | toupper(trimws(as.character(x))) == "OK"
col <- function(d, nm) if (nm %in% names(d)) d[[nm]] else rep(NA, nrow(d))
vals <- function(x, n = 12) { t <- sort(table(as.character(x), useNA = "ifany"), decreasing = TRUE)
  paste(sprintf("%s (%d)", ifelse(is.na(names(t)), "NA", names(t)), as.integer(t))[seq_len(min(n, length(t)))], collapse = " | ") }
num <- function(x) suppressWarnings(as.numeric(as.character(x)))
wmedian <- function(x, w) { o <- order(x); x <- x[o]; w <- w[o]; x[which(cumsum(w) >= sum(w) / 2)[1]] }
wilson <- function(k, n, z = 1.645) { if (n == 0) return(c(NA_real_, NA_real_)); p <- k / n
  c((p + z^2 / (2 * n) - z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2))) / (1 + z^2 / n),
    (p + z^2 / (2 * n) + z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2))) / (1 + z^2 / n)) }
sig_id <- function(sp) paste0("tick_nymph_", tolower(paste0(substr(sub(" .*", "", sp), 1, 3), substr(sub("^\\S+ ", "", sp), 1, 3))))

# ------------------------------------------------------------------------------ drag table
# One row per valid drag (plot x date) with the nymph count N, where it came from, and the
# identified nymphs by species. A drag with no ticks is a row with N = 0: it is effort.
tick_drags <- function(field, tax, site) {
  fd <- as.data.frame(field); tx <- as.data.frame(tax %||% data.frame())
  cat("  targetTaxaPresent:", vals(col(fd, "targetTaxaPresent")), "\n")
  cat("  samplingImpractical:", vals(col(fd, "samplingImpractical"), 8), "\n")
  cat("  samplingMethod:", vals(col(fd, "samplingMethod"), 6), "\n")
  cat("  field sampleCondition:", vals(col(fd, "sampleCondition"), 8), "\n")
  cat("  field dataQF:", vals(col(fd, "dataQF"), 8), "\n")
  ttp <- toupper(trimws(as.character(col(fd, "targetTaxaPresent"))))
  if (any(!blank(ttp) & !ttp %in% c("Y", "N")))
    stop("targetTaxaPresent holds a value other than Y, N or blank; see the list above.")
  if (nrow(tx)) {
    cat("  sexOrAge:", vals(tx$sexOrAge), "\n")
    cat("  taxonRank:", vals(col(tx, "taxonRank")), "\n")
    cat("  lab sampleCondition:", vals(col(tx, "sampleCondition"), 8), "\n")
    cat("  lab dataQF:", vals(col(tx, "dataQF"), 8), "\n")
    cat("  identificationQualifier:", vals(col(tx, "identificationQualifier"), 6), "\n")
    soa <- toupper(trimws(as.character(tx$sexOrAge)))
    known <- c("MALE", "FEMALE", "ADULT", "NYMPH", "LARVA", "M", "F", "A", "N", "L")
    if (any(!blank(soa) & !soa %in% known)) stop("sexOrAge holds a value this script does not know; see the list above.")
    tx$stage <- ifelse(soa %in% c("NYMPH", "N"), "nymph", ifelse(soa %in% c("LARVA", "L"), "larva", ifelse(blank(soa), NA, "adult")))
    if (!any(tx$stage %in% "nymph")) cat("  NOTE: no nymph rows in the taxonomy table at this site.\n")
    tx$n <- num(tx$individualCount)
    rk <- tolower(as.character(col(tx, "taxonRank")))
    tx$is_sp <- if (all(is.na(rk))) grepl("^[A-Z][a-z]+ [a-z]{3,}$", tx$scientificName) & !grepl(" sp\\.?$", tx$scientificName)
                else rk %in% c("species", "subspecies")
    ny <- tx[tx$stage %in% "nymph" & !is.na(tx$n), ]
    cat("  nymph taxa:", vals(rep(ny$scientificName, pmax(0, round(ny$n))), 8), "\n")
  } else { ny <- data.frame(sampleID = character(0), scientificName = character(0), n = numeric(0), is_sp = logical(0)) }
  fd$date <- as_d(fd$collectDate); fd$area <- num(fd$totalSampledArea)
  fd$valid <- ok_si(col(fd, "samplingImpractical")) & !is.na(fd$area) & fd$area > 0 & !is.na(fd$date)
  cat(sprintf("  field records %d; not sampled or no area %d; ", nrow(fd), sum(!fd$valid)))
  fd <- fd[fd$valid, ]; n0 <- nrow(fd); fd <- fd[!duplicated(fd[c("plotID", "date")]), ]
  cat(sprintf("duplicate plot x date dropped %d; area outside %d to %d m2: %d; area values (quartiles) %s\n",
      n0 - nrow(fd), AREA_OK[1], AREA_OK[2], sum(fd$area < AREA_OK[1] | fd$area > AREA_OK[2]),
      paste(round(stats::quantile(fd$area, c(0, .25, .5, .75, 1))), collapse = "/")))
  fd$present <- toupper(trimws(as.character(col(fd, "targetTaxaPresent")))) %in% "Y"
  sid <- as.character(col(fd, "sampleID"))
  lab_all <- tapply(ny$n, ny$sampleID, sum)                          # every nymph the lab counted
  lab_id <- tapply(ny$n[ny$is_sp], ny$sampleID[ny$is_sp], sum)       # nymphs identified to species
  in_lab <- !blank(sid) & sid %in% as.character(tx$sampleID)
  g <- function(v) { o <- unname(v[sid]); o[is.na(o)] <- 0; o }
  fd$lab_nymph <- ifelse(in_lab, g(lab_all), NA); fd$lab_id <- ifelse(in_lab, g(lab_id), NA)
  fd$field_nymph <- num(col(fd, "nymphCount"))
  yr <- as.integer(format(fd$date, "%Y"))
  pde <- 100 * abs(fd$field_nymph - fd$lab_nymph) / (fd$field_nymph + fd$lab_nymph)
  use_field <- yr < LAB_ONLY_FROM & !is.na(fd$field_nymph) &
               (!in_lab | (fd$field_nymph > fd$lab_nymph & !is.na(pde) & pde > PDE_FLAG))
  fd$N <- ifelse(!fd$present, 0, ifelse(use_field, fd$field_nymph, fd$lab_nymph))
  fd$src <- ifelse(!fd$present, "none", ifelse(use_field, "field", ifelse(in_lab, "lab", "unknown")))
  fd$N[fd$src == "unknown"] <- NA
  # season year and day within the season
  s0 <- CROSS_YEAR[site]; s0 <- if (is.na(s0)) 1L else unname(s0)
  mo <- as.integer(format(fd$date, "%m"))
  fd$year <- yr + as.integer(s0 > 1L & mo >= s0)
  fd$sdoy <- as.integer(fd$date - as.Date(sprintf("%d-%02d-01", fd$year - as.integer(s0 > 1L), s0))) + 1L
  ev <- as.character(col(fd, "eventID")); o <- order(fd$date)
  cl <- integer(nrow(fd)); cl[o] <- cumsum(c(1, diff(as.numeric(fd$date[o])) > 10))
  fd$bout <- ifelse(blank(ev), paste0("d", cl), ev)
  early <- fd[yr < LAB_ONLY_FROM & fd$present, ]
  if (nrow(early)) cat(sprintf("  before %d, drags with ticks %d: field nymphs %d, lab nymphs %d; field count used on %d drags (lab missing %d, lab lower by more than %d%% PDE %d)\n",
      LAB_ONLY_FROM, nrow(early), sum(early$field_nymph, na.rm = TRUE), sum(early$lab_nymph, na.rm = TRUE),
      sum(early$src == "field"), sum(early$src == "field" & is.na(early$lab_nymph)), PDE_FLAG,
      sum(early$src == "field" & !is.na(early$lab_nymph))))
  cat(sprintf("  drags %d: no ticks %d, lab count %d, field count %d, ticks present but no count %d\n", nrow(fd),
      sum(fd$src == "none"), sum(fd$src == "lab"), sum(fd$src == "field"), sum(fd$src == "unknown")))
  sp <- ny[ny$is_sp, ]
  spc <- if (nrow(sp)) tapply(sp$n, list(sp$sampleID, sp$scientificName), sum) else NULL
  if (!is.null(spc)) spc[is.na(spc)] <- 0
  list(d = fd[c("plotID", "date", "year", "sdoy", "bout", "area", "present", "N", "src", "lab_nymph", "lab_id", "field_nymph")],
       sid = sid, spc = spc, nlcd = tapply(as.character(col(fd, "nlcdClass")), fd$plotID, function(x) x[1]))
}

# Nymphs of one species on each drag. Unidentified nymphs (over the invoice limit, or a field
# count with no lab record) are shared out by the identified mix of the same drag, then of the
# same site-year, then of the site. NEON states the lab picks ticks for identification at
# random within bout and life stage (user guide vH, 3.3).
species_counts <- function(x, sp) {
  d <- x$d; k <- if (is.null(x$spc) || !sp %in% colnames(x$spc)) rep(0, nrow(d)) else { v <- unname(x$spc[, sp][x$sid]); v[is.na(v)] <- 0; v }
  idn <- ifelse(is.na(d$lab_id), 0, d$lab_id)
  sy <- tapply(k, d$year, sum) / pmax(1e-9, tapply(idn, d$year, sum)); st <- sum(k) / max(1e-9, sum(idn))
  share <- ifelse(idn > 0, k / pmax(1e-9, idn), { s <- unname(sy[as.character(d$year)]); ifelse(tapply(idn, d$year, sum)[as.character(d$year)] > 0, s, st) })
  list(n = ifelse(is.na(d$N), NA, d$N * share), identified = k)
}

# The site's usual nymph date: the day of the season by which half of the catch has come in,
# every year given the same weight. Fixed once measured.
tick_window <- function(d, n) {
  ok <- !is.na(n) & n > 0; if (!any(ok)) return(NA_integer_)
  dens <- n[ok] / d$area[ok]; yr <- d$year[ok]; day <- d$sdoy[ok]
  big <- names(which(tapply(n[ok], yr, sum) >= 10))
  if (!length(big)) return(as.integer(round(sum(day * dens) / sum(dens))))
  as.integer(round(stats::median(vapply(big, function(y) sum(day[yr == y] * dens[yr == y]) / sum(dens[yr == y]), numeric(1)))))
}

# Mean density over the window for one plot: join that plot's drags with straight lines and
# average the line over every day of the window. A drag outside the window anchors the line at
# the window's edge; where there is none the nearest value is held.
window_mean <- function(day, dens, lo, hi) {
  if (!length(day)) return(NA_real_); if (length(day) == 1L) return(dens)
  mean(stats::approx(day, dens, xout = lo:hi, rule = 2, ties = mean)$y)
}

tick_site_years <- function(d, n, identified = NULL, centre, label) {
  d$n <- n; d$idn <- identified %||% rep(NA_real_, nrow(d))
  lo <- centre - HALF_WINDOW; hi <- centre + HALF_WINDOW
  d$inw <- d$sdoy >= lo & d$sdoy <= hi
  w <- d[d$inw, ]; if (!nrow(w)) return(NULL)
  yrs <- sort(unique(d$year))
  knots <- function(Y, known = TRUE) {                      # bout days that carry the line across the window
    a <- d[d$year == Y & (!known | !is.na(d$n)), ]; if (!nrow(a)) return(numeric(0))
    tt <- sort(tapply(a$sdoy, a$bout, stats::median)); ins <- tt[tt >= lo & tt <= hi]
    c(if (any(tt < lo)) max(tt[tt < lo]), ins, if (any(tt > hi)) min(tt[tt > hi]))
  }
  covered <- function(kn) length(kn) >= 2 && any(kn >= lo & kn <= hi) && min(kn) <= lo + EDGE_REACH &&
                          max(kn) >= hi - EDGE_REACH && max(diff(kn)) <= MAX_GAP
  cand <- yrs[vapply(yrs, function(y) covered(knots(y, FALSE)), logical(1)) & yrs < max(yrs)]
  last <- if (length(cand)) max(cand) else max(yrs)
  pan <- sort(unique(w$plotID[w$year == last]))
  k <- w[!is.na(w$n), ]
  share <- tapply(k$n, k$plotID, sum)[pan]; share[is.na(share)] <- 0; share <- share / max(1e-9, sum(share))
  area_y <- vapply(yrs, function(y) sum(w$area[w$year == y & w$plotID %in% pan]), numeric(1))
  med_area <- stats::median(area_y[area_y > 0])
  out <- lapply(yrs, function(Y) {
    a <- w[w$year == Y & w$plotID %in% pan, ]; x <- a[!is.na(a$n), ]
    yy <- d[d$year == Y & d$plotID %in% pan & !is.na(d$n), ]             # the whole season: outside drags anchor the edges
    pos <- a[a$present, ]; nolab <- if (nrow(pos)) mean(is.na(pos$n)) else 0
    pd <- if (nrow(x)) vapply(split(yy, yy$plotID)[unique(x$plotID)], function(z) 100 * window_mean(z$sdoy, z$n / z$area, lo, hi), numeric(1)) else numeric(0)
    val <- if (length(pd) && nolab <= MAX_NOLAB) mean(pd) else NA_real_   # ticks seen but not yet counted: unknown, never zero
    ci <- if (length(pd) >= 2 && !is.na(val)) { set.seed(20261204)
      unname(stats::quantile(vapply(seq_len(B_BOOT), function(i) mean(sample(pd, length(pd), replace = TRUE)), numeric(1)), c(.05, .95))) } else c(NA, NA)
    kn <- knots(Y); nin <- sum(kn >= lo & kn <= hi)
    missing <- setdiff(pan, unique(x$plotID)); hot <- missing[share[missing] >= HOT_PLOT]
    ids <- if (all(is.na(x$idn)) || !nrow(x)) NA_real_ else {
      tot <- sum(x$N); if (tot > 0) min(1, sum(pmin(x$lab_id, x$N), na.rm = TRUE) / tot) else NA_real_ }
    all_y <- d[d$year == Y, ]; gaps <- diff(sort(tapply(as.numeric(all_y$date), all_y$bout, stats::median)))
    f_nowin <- !nin
    f_gap <- !f_nowin && (length(kn) < 2 || max(diff(kn)) > MAX_GAP)
    f_edge <- !f_nowin && !f_gap && (min(kn) > lo + EDGE_REACH || max(kn) < hi - EDGE_REACH)
    f_area <- sum(a$area) < AREA_FLOOR * med_area
    f_plots <- length(unique(x$plotID)) < length(pan) - 1L
    f_hot <- length(hot) > 0
    f_nocount <- nolab > MAX_NOLAB
    f_id <- !is.na(ids) && ids < MIN_ID_SHARE
    why <- c(if (f_nowin) "no bout in the window"
             else if (f_gap) sprintf("%s days between bouts across the window", if (length(kn) < 2) "no second bout:" else max(diff(kn)))
             else if (f_edge) "bouts do not reach both ends of the window",
             if (f_area) sprintf("%d m2 dragged, under half the usual %d", round(sum(a$area)), round(med_area)),
             if (f_plots) sprintf("%d of %d plots", length(unique(x$plotID)), length(pan)),
             if (f_hot) sprintf("plot %s missing (holds %d%% of this site's nymphs)", paste(hot, collapse = ","), round(100 * max(share[hot]))),
             if (f_nocount) sprintf("%d of %d drags with ticks have no count yet", sum(is.na(pos$n)), nrow(pos)),
             if (f_id) sprintf("%d%% of nymphs identified", round(100 * ids)))
    data.frame(year = Y, value = round(val, 3), lo90 = round(ci[1], 3), hi90 = round(ci[2], 3),
      effort_m2 = round(sum(x$area)), bouts = nin, plots = length(unique(x$plotID)), drags = nrow(x),
      zero_drags = sum(x$n == 0), nymphs = round(sum(x$n), 1), ratio_all = round(100 * sum(x$n) / max(1e-9, sum(x$area)), 3),
      peak_bout = if (nrow(x)) round(max(100 * tapply(x$n, x$bout, sum) / tapply(x$area, x$bout, sum)), 3) else NA_real_,
      catch_day = if (sum(x$n) > 0) round(sum(x$sdoy * x$n) / sum(x$n)) else NA_real_,
      id_share = round(ids, 2), no_count_share = round(nolab, 2), field_count_share = round(mean(x$src == "field"), 2),
      bouts_year = length(unique(all_y$bout)), median_gap_days = if (length(gaps)) round(stats::median(gaps)) else NA_real_,
      nolab_drags = sum(is.na(pos$n)), positive_drags = nrow(pos),
      fail_cadence = f_nowin | f_gap | f_edge, fail_area = f_area, fail_plots = f_plots, fail_hot_plot = f_hot,
      fail_no_count = f_nocount, fail_id_share = f_id,
      thin = length(why) > 0, note = paste(why, collapse = "; "), stringsAsFactors = FALSE)
  })
  r <- do.call(rbind, out); attr(r, "panel") <- pan; attr(r, "hot") <- round(share, 2); r
}

variation <- function(tab, label) {
  ok <- tab[!tab$thin & !is.na(tab$value), ]
  if (nrow(ok) < 2) { cat(sprintf("  %s: %d passing years\n", label, nrow(ok))); return(invisible()) }
  v <- ok$value
  cat(sprintf("  %s: %d of %d years pass (%s). min %.2f, median %.2f, max %.2f; max/median %.1f; max/min %s; CV %.2f\n",
      label, nrow(ok), nrow(tab), paste(ok$year, collapse = " "), min(v), stats::median(v), max(v),
      max(v) / max(1e-9, stats::median(v)), if (min(v) > 0) sprintf("%.1f", max(v) / min(v)) else "inf (a zero year)",
      stats::sd(v) / max(1e-9, mean(v))))
  ciw <- stats::median((ok$hi90 - ok$lo90) / pmax(1e-9, ok$value), na.rm = TRUE)
  cat(sprintf("    median 90%% interval width is %.0f%% of the value; rank agreement with the pooled ratio %.2f, with the peak bout %.2f\n",
      100 * ciw, suppressWarnings(stats::cor(ok$value, ok$ratio_all, method = "spearman")),
      suppressWarnings(stats::cor(ok$value, ok$peak_bout, method = "spearman"))))
}
show <- function(t) print(t, row.names = FALSE, right = FALSE)

run_drag <- function(x, site) {
  cat(sprintf("\n==== TICK DRAGS %s ====\n", site))
  td <- tick_drags(x$tck_fielddata, x$tck_taxonomyProcessed, site); d <- td$d
  eff <- do.call(rbind, lapply(sort(unique(d$year)), function(Y) { a <- d[d$year == Y, ]
    gaps <- diff(sort(tapply(as.numeric(a$date), a$bout, stats::median)))
    data.frame(site = site, year = Y, bouts = length(unique(a$bout)), plots = length(unique(a$plotID)), drags = nrow(a),
      area_m2 = round(sum(a$area)), median_gap_days = if (length(gaps)) round(stats::median(gaps)) else NA_real_,
      first = format(min(a$date)), last = format(max(a$date)), drags_with_ticks = sum(a$present),
      nymphs_counted = sum(a$N, na.rm = TRUE), no_count = sum(is.na(a$N)), stringsAsFactors = FALSE) }))
  cat("  -- effort by year --\n"); show(eff[-1])
  sp_tot <- if (is.null(td$spc)) numeric(0) else sort(colSums(td$spc), decreasing = TRUE)
  yrs_with <- vapply(names(sp_tot), function(s) { v <- td$spc[, s][td$sid]; length(unique(d$year[!is.na(v) & v > 0])) }, integer(1))
  est <- names(sp_tot)[sp_tot >= ESTABLISHED["n"] & yrs_with >= ESTABLISHED["years"]]
  cat(sprintf("  identified nymphs by species: %s\n  species with a signal (at least %d nymphs in %d years): %s\n",
      if (length(sp_tot)) paste(sprintf("%s %d in %d years", names(sp_tot), round(sp_tot), yrs_with), collapse = "; ") else "none",
      ESTABLISHED["n"], ESTABLISHED["years"], if (length(est)) paste(est, collapse = ", ") else "none"))
  yearly <- NULL; summ <- NULL
  for (s in c("all", est)) {
    sc <- if (s == "all") list(n = d$N, identified = NULL) else species_counts(td, s)
    centre <- tick_window(d, sc$n)
    signal <- if (s == "all") "tick_nymph_all" else sig_id(s)
    if (is.na(centre)) { cat(sprintf("  %s: no nymphs counted; no window, no signal\n", signal)); next }
    p <- tick_site_years(d, sc$n, sc$identified, centre, signal)
    cat(sprintf("  -- %s (%s): usual nymph date is day %d of the season, window %d to %d; panel %d plots; nymph share by plot %s --\n",
        signal, s, centre, centre - HALF_WINDOW, centre + HALF_WINDOW, length(attr(p, "panel")),
        paste(sprintf("%s %.2f", sub(".*_", "", names(attr(p, "hot"))), attr(p, "hot")), collapse = " ")))
    show(p); variation(p, sprintf("%s, nymphs per 100 m2", signal))
    ok <- p[!p$thin & !is.na(p$value), ]
    yearly <- rbind(yearly, data.frame(site = site, year = p$year, signal = signal, value = p$value, unit = "nymphs/100 m2",
      lo90 = p$lo90, hi90 = p$hi90, effort = p$effort_m2, effort_unit = "m2 dragged", bouts = p$bouts, plots = p$plots,
      drags = p$drags, zero_drags = p$zero_drags, nymphs = p$nymphs, id_share = p$id_share, no_count_share = p$no_count_share,
      field_count_share = p$field_count_share, catch_day = p$catch_day, ratio_all = p$ratio_all, peak_bout = p$peak_bout,
      bouts_year = p$bouts_year, median_gap_days = p$median_gap_days, positive_drags = p$positive_drags,
      nolab_drags = p$nolab_drags, fail_cadence = p$fail_cadence, fail_area = p$fail_area, fail_plots = p$fail_plots,
      fail_hot_plot = p$fail_hot_plot, fail_no_count = p$fail_no_count, fail_id_share = p$fail_id_share,
      thin = p$thin, note = p$note, stringsAsFactors = FALSE))
    s0 <- CROSS_YEAR[site]; s0 <- if (is.na(s0)) 1L else unname(s0)
    usual <- format(as.Date(sprintf("2019-%02d-01", s0)) - (s0 > 1L) * 365 + centre - 1L, "%m-%d")
    summ <- rbind(summ, data.frame(site = site, signal = signal, species = s, window_centre_day = centre,
      usual_date = usual, panel_plots = length(attr(p, "panel")),
      pass_cadence = sum(!p$fail_cadence), pass_area = sum(!p$fail_area), pass_plots = sum(!p$fail_plots),
      pass_hot_plot = sum(!p$fail_hot_plot), pass_no_count = sum(!p$fail_no_count), pass_id_share = sum(!p$fail_id_share),
      pass_years = paste(ok$year, collapse = " "),
      positive_drags_no_lab_row = sum(d$src == "unknown"),
      years = nrow(p), years_pass = nrow(ok), first_pass = if (nrow(ok)) min(ok$year) else NA, last_pass = if (nrow(ok)) max(ok$year) else NA,
      min = if (nrow(ok)) min(ok$value) else NA, median = if (nrow(ok)) stats::median(ok$value) else NA, max = if (nrow(ok)) max(ok$value) else NA,
      cv = if (nrow(ok) > 1) round(stats::sd(ok$value) / max(1e-9, mean(ok$value)), 2) else NA, nymphs_total = round(sum(p$nymphs)),
      zero_drag_share = round(sum(p$zero_drags) / max(1, sum(p$drags)), 2), stringsAsFactors = FALSE))
  }
  invisible(list(yearly = yearly, summary = summ, effort = eff))
}

# ------------------------------------------------------------------------------ pathogens
run_pathogen <- function(p, tax, site) {
  cat(sprintf("\n==== TICK PATHOGENS %s ====\n", site))
  p <- as.data.frame(p %||% data.frame()); if (!nrow(p)) { cat("  no pathogen records\n"); return(invisible(NULL)) }
  cat("  testResult:", vals(p$testResult), "\n  testPathogenName:", vals(p$testPathogenName, 20), "\n")
  res <- tolower(trimws(as.character(p$testResult)))
  if (any(blank(res))) cat(sprintf("  %d rows with a blank result (untested; removed by NEON from RELEASE-2026 on) are dropped\n", sum(blank(res))))
  if (any(!blank(res) & !grepl("^(pos|neg)", res))) stop("testResult holds a value other than Positive or Negative; see the list above.")
  p <- p[!blank(res), ]; p$pos <- grepl("^pos", tolower(p$testResult))
  tax <- as.data.frame(tax %||% data.frame())
  p$species <- if (nrow(tax)) as.character(tax$scientificName[match(p$subsampleID, tax$subsampleID)]) else NA
  p$species[is.na(p$species)] <- "not matched"
  yr <- as.integer(substr(as.character(p$collectDate), 1, 4)); mo <- as.integer(substr(as.character(p$collectDate), 6, 7))
  s0 <- CROSS_YEAR[site]; p$year <- yr + as.integer(!is.na(s0) & mo >= (if (is.na(s0)) 13L else s0))
  if (anyDuplicated(p[c("testingID", "testPathogenName")])) { cat("  duplicate testingID x pathogen rows dropped:", sum(duplicated(p[c("testingID", "testPathogenName")])), "\n")
    p <- p[!duplicated(p[c("testingID", "testPathogenName")]), ] }
  a <- stats::aggregate(cbind(tested = 1, positive = as.integer(p$pos)) ~ year + species + testPathogenName, p, sum)
  a$months <- mapply(function(y, s, n) length(unique(substr(as.character(p$collectDate[p$year == y & p$species == s & p$testPathogenName == n]), 6, 7))),
                     a$year, a$species, a$testPathogenName)
  ci <- t(mapply(wilson, a$positive, a$tested))
  a$prevalence <- round(a$positive / a$tested, 3); a$lo90 <- round(ci[, 1], 3); a$hi90 <- round(ci[, 2], 3)
  a$usable <- a$tested >= MIN_TESTED; a <- a[order(a$species, a$testPathogenName, a$year), ]
  show(a[a$positive > 0 | grepl("burgdorferi|chaffeensis", a$testPathogenName), ])
  ty <- tapply(p$testingID, list(p$year, p$species), function(v) length(unique(v)))
  cat("  ticks tested per year by species:\n"); print(ty)
  invisible(cbind(site = site, a, stringsAsFactors = FALSE))
}

# ------------------------------------------------------------------------------ pull + run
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
  if (is.null(x)) stop("loadByProduct returned nothing (neonUtilities: 'No response')")
  # keep every table, the variables file and the issue log, so later work needs no second pull
  x <- lapply(x[vapply(x, is.data.frame, logical(1))], as.data.frame)
  saveRDS(x, f); Sys.sleep(2); x
}
write_out <- function(tab, dir, name) { if (is.null(tab) || !nrow(tab)) return(invisible())
  tmp <- file.path(dir, paste0(name, ".tmp")); utils::write.csv(tab, tmp, row.names = FALSE, na = ""); file.rename(tmp, file.path(dir, name))
  cat(sprintf("wrote %s (%d rows)\n", file.path(dir, name), nrow(tab))) }

selftest <- function() {
  set.seed(7); plots <- sprintf("TEST_%03d", 1:6); rich <- c(3, 2, 1, .5, 0, 0)     # two plots never hold ticks
  level <- c("2015" = 4, "2016" = 1, "2017" = 6, "2018" = 1.5, "2019" = 12, "2020" = 2, "2021" = 3, "2022" = 1, "2023" = 8, "2024" = 2, "2025" = 5)
  mk <- function(y) { step <- if (y == 2016) 42 else 21                             # 2016 at the six-week cadence
    b <- seq(as.Date(sprintf("%d-04-20", y)), as.Date(sprintf("%d-09-20", y)), by = step)
    if (y == 2020) b <- b[format(b, "%m") %in% c("08", "09")]                        # a COVID year: season missed
    e <- expand.grid(plotID = plots, collectDate = b, stringsAsFactors = FALSE)
    doy <- as.integer(format(e$collectDate, "%j"))
    mu <- level[as.character(y)] * rich[match(e$plotID, plots)] * exp(-((doy - 165) / 25)^2) * 1.6
    e$true_n <- stats::rpois(nrow(e), mu); e$adults <- stats::rpois(nrow(e), .3); e }
  f <- do.call(rbind, lapply(2015:2025, mk))
  f$totalSampledArea <- 160; f$samplingImpractical <- "OK"; f$nlcdClass <- "deciduousForest"
  f$eventID <- paste0("TCK.TEST.", format(f$collectDate, "%Y.%U"))
  f$targetTaxaPresent <- ifelse(f$true_n + f$adults > 0, "Y", "N")
  f$sampleID <- ifelse(f$targetTaxaPresent == "Y", paste0(f$plotID, ".", format(f$collectDate, "%Y%m%d")), NA)
  yr <- as.integer(format(f$collectDate, "%Y"))
  f$nymphCount <- ifelse(yr < 2019, f$true_n, NA); f$adultCount <- ifelse(yr < 2019, f$adults, NA); f$larvaCount <- ifelse(yr < 2019, 0, NA)
  short <- f$plotID == plots[1] & f$collectDate == f$collectDate[yr == 2017][2]     # a half-length drag
  f$totalSampledArea[short] <- 80
  skip <- yr == 2021 & format(f$collectDate, "%m") == "06" & f$plotID == plots[6]   # a flooded plot, no ticks ever there
  f$samplingImpractical[skip] <- "location flooded"; f$totalSampledArea[skip] <- NA
  pos <- f[!is.na(f$sampleID) & !(yr[match(f$sampleID, f$sampleID)] == 2025), ]      # 2025: lab counts not back yet
  tx <- do.call(rbind, lapply(seq_len(nrow(pos)), function(i) { r <- pos[i, ]; y <- as.integer(format(r$collectDate, "%Y")); n <- r$true_n
    if (y == 2017 && n >= 4) n <- 1                                                  # lab stopped at the invoice limit: field count is right
    unid <- if (y == 2023) floor(n / 2) else 0                                       # over the invoice limit: counted, not identified
    isc <- stats::rbinom(1, n - unid, .7)
    o <- data.frame(sampleID = r$sampleID, scientificName = c("Ixodes scapularis", "Amblyomma americanum", "Ixodidae sp.", "Ixodes scapularis"),
      taxonRank = c("species", "species", "family", "species"), sexOrAge = c("Nymph", "Nymph", "Nymph", "Female"),
      individualCount = c(isc, n - unid - isc, unid, r$adults), sampleCondition = "OK", stringsAsFactors = FALSE)
    o <- o[o$individualCount > 0, ]; if (nrow(o)) o$subsampleID <- paste(o$sampleID, o$scientificName, o$sexOrAge); o }))
  r <- run_drag(list(tck_fielddata = f, tck_taxonomyProcessed = tx), "TEST")
  y <- r$yearly; a <- y[y$signal == "tick_nymph_all", ]; s <- y[y$signal == "tick_nymph_ixosca", ]
  v <- function(t, yy) t$value[t$year == yy]; th <- function(t, yy) t$thin[t$year == yy]
  truth <- function(yy, cen) { k <- f[yr == yy & !is.na(f$totalSampledArea), ]; k$doy <- as.integer(format(k$collectDate, "%j"))
    mean(vapply(split(k, k$plotID), function(z) 100 * window_mean(z$doy, z$true_n / z$totalSampledArea, cen - HALF_WINDOW, cen + HALF_WINDOW), numeric(1))) }
  cen <- r$summary$window_centre_day[r$summary$signal == "tick_nymph_all"]
  stopifnot(abs(cen - 165) <= 7,                                    # the planted peak is found
            v(a, 2019) > 4 * v(a, 2022), !th(a, 2019), !th(a, 2022), # boom against bust
            th(a, 2016), grepl("42 days between bouts", a$note[a$year == 2016]), !is.na(v(a, 2016)),   # a six-week year is thin, value kept
            abs(v(a, 2017) - truth(2017, cen)) < 1e-3,              # the field count replaces a lab count cut at the invoice limit
            abs(v(a, 2023) - truth(2023, cen)) < 1e-3,              # unidentified nymphs are still counted
            abs(v(a, 2021) - truth(2021, cen)) < 1e-3, !th(a, 2021), # a skipped drag on an empty plot costs nothing
            th(a, 2020), grepl("no bout in the window", a$note[a$year == 2020]),   # the missed season is thin
            th(a, 2025), grepl("no count", a$note[a$year == 2025]), is.na(v(a, 2025)),  # ticks present, lab not back: thin, never zero
            nrow(s) == nrow(a), v(s, 2019) < v(a, 2019), v(s, 2019) > 0.5 * v(a, 2019),
            abs(v(s, 2023) / v(a, 2023) - 0.7) < 0.2,               # the species share survives the unidentified half
            s$id_share[s$year == 2023] < 0.7, !th(s, 2023))
  # the same season curve read by bouts on different dates must give the same number
  curve <- function(days, y) { e <- expand.grid(plotID = plots, sdoy = days, stringsAsFactors = FALSE)
    data.frame(e, year = y, bout = paste(y, e$sdoy), area = 160, present = TRUE, src = "lab", lab_id = NA, date = as.Date(sprintf("%d-01-01", y)) + e$sdoy - 1,
               N = 160 * exp(-((e$sdoy - 165) / 25)^2), stringsAsFactors = FALSE) }
  cv <- rbind(curve(seq(102, 228, 21), 2021), curve(seq(112, 238, 21), 2022), curve(seq(95, 240, 21), 2023), curve(seq(102, 228, 42), 2024), curve(seq(102, 228, 21), 2025))
  z <- tick_site_years(cv, cv$N, NULL, 165L, "curve")
  cat(sprintf("  one curve, four bout calendars: %s (true mean over the window 51.8); pooled ratio %s\n", paste(z$value[1:4], collapse = " "), paste(z$ratio_all[1:4], collapse = " ")))
  stopifnot(max(z$value[1:3]) / min(z$value[1:3]) < 1.05, abs(z$value[1] - 51.8) < 3, max(z$ratio_all[1:3]) / min(z$ratio_all[1:3]) > 1.15,
            !any(z$thin[1:3]), z$thin[4])
  # adding bouts outside the window must not move the value
  extra <- f[yr == 2019, ][1:6, ]; extra$collectDate <- as.Date("2019-11-15"); extra$eventID <- "TCK.TEST.2019.46"
  extra$targetTaxaPresent <- "N"; extra$sampleID <- NA; extra$true_n <- 0
  r2 <- run_drag(list(tck_fielddata = rbind(f, extra), tck_taxonomyProcessed = tx), "TEST")
  stopifnot(abs(r2$yearly$value[r2$yearly$signal == "tick_nymph_all" & r2$yearly$year == 2019] - v(a, 2019)) < 1e-9)
  # pathogens: 120 nymphs a year, one year with 20; prevalence 0.25
  pt <- do.call(rbind, lapply(2019:2024, function(yy) { n <- if (yy == 2022) 20 else 120
    data.frame(testingID = sprintf("T%d.%03d", yy, seq_len(n)), subsampleID = tx$subsampleID[tx$scientificName == "Ixodes scapularis"][1],
      collectDate = as.Date(sprintf("%d-06-15", yy)), testPathogenName = "Borrelia burgdorferi sensu lato",
      testResult = ifelse(stats::runif(n) < .25, "Positive", "Negative"), stringsAsFactors = FALSE) }))
  q <- run_pathogen(pt, tx, "TEST")
  stopifnot(nrow(q) == 6, !q$usable[q$year == 2022], all(q$usable[q$year != 2022]), all(abs(q$prevalence[q$usable] - .25) < .12),
            all(q$species == "Ixodes scapularis"))
  cat("\nSELFTEST OK\n")
}

args <- commandArgs(trailingOnly = TRUE)
if (length(args) && args[1] == "--selftest") { selftest(); quit(save = "no", status = 0) }
if (!length(args)) stop("usage: measure_tick_signal.R <cache_dir> [drag|pathogen|both] [SITE ...]")
cache <- args[1]; dir.create(cache, showWarnings = FALSE, recursive = TRUE)
# RS_OUT_DIR (the measurement workflow) or <cache_dir>/out
outdir <- Sys.getenv("RS_OUT_DIR", file.path(cache, "out")); dir.create(outdir, showWarnings = FALSE, recursive = TRUE)
what <- if (length(args) >= 2) args[2] else "both"; only <- args[-(1:2)]
sites <- if (length(only) && !identical(toupper(only), "ALL")) intersect(SITES, toupper(only)) else SITES
sh <- Sys.getenv("RS_SHARD", "")                           # "i/n": every n-th site starting at i, for parallel jobs
if (grepl("^[0-9]+/[0-9]+$", sh)) { k <- as.integer(strsplit(sh, "/")[[1]]); sites <- sites[(seq_along(sites) - 1L) %% k[2] == k[1] - 1L] }
cat(sprintf("R %s; neonUtilities %s; sites %s; results to %s\n", getRversion(),
    tryCatch(as.character(utils::packageVersion("neonUtilities")), error = function(e) "not installed"),
    paste(sites, collapse = " "), outdir))
record_values <- function(site, d, tab, fields) do.call(rbind, lapply(intersect(fields, names(d)), function(fl) {
  t <- table(as.character(d[[fl]]), useNA = "ifany")
  data.frame(site = site, product = DRAG, table = tab, field = fl, value = ifelse(is.na(names(t)), "<NA>", names(t)),
             n = as.integer(t), stringsAsFactors = FALSE) }))
fails <- 0L; Y <- NULL; S <- NULL; E <- NULL; P <- NULL; V <- NULL; ST <- NULL
for (s in sites) {
  t0 <- Sys.time(); status <- "ok"
  x <- tryCatch(pull(DRAG, s, cache), error = function(e) { status <<- paste("ERROR pull:", conditionMessage(e)); cat("  ERROR pull", s, conditionMessage(e), "\n"); NULL })
  if (!is.null(x)) {
    V <- rbind(V, record_values(s, x$tck_fielddata %||% data.frame(), "tck_fielddata",
                 c("targetTaxaPresent", "samplingImpractical", "samplingMethod", "sampleCondition", "dataQF", "release")),
                  record_values(s, x$tck_taxonomyProcessed %||% data.frame(), "tck_taxonomyProcessed",
                 c("sexOrAge", "taxonRank", "scientificName", "sampleCondition", "dataQF", "identificationQualifier", "release")))
    if (is.null(x$tck_fielddata) || !nrow(x$tck_fielddata)) { status <- "no drag rows"; x <- NULL }
  }
  r <- if (is.null(x)) NULL else if (what %in% c("drag", "both"))
    tryCatch(run_drag(x, s), error = function(e) { status <<- paste("ERROR:", conditionMessage(e)); cat("  ERROR", s, conditionMessage(e), "\n"); NULL }) else list()
  if (!is.null(r)) {
    Y <- rbind(Y, r$yearly); S <- rbind(S, r$summary); E <- rbind(E, r$effort)
    if (what %in% c("pathogen", "both")) {
      q <- tryCatch({ px <- pull(PATHO, s, cache); run_pathogen(px$tck_pathogen, x$tck_taxonomyProcessed, s) },
                    error = function(e) { cat("  pathogen:", s, conditionMessage(e), "\n"); NULL })
      P <- rbind(P, q)
    }
  }
  ST <- rbind(ST, data.frame(site = s, product = DRAG, status = status,
    minutes = round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1), stringsAsFactors = FALSE))
  write_out(Y, outdir, "tick_signal_yearly.csv"); write_out(S, outdir, "tick_site_summary.csv")
  write_out(E, outdir, "tick_effort_yearly.csv"); write_out(P, outdir, "tick_pathogen_yearly.csv")
  write_out(V, outdir, "tick_value_strings.csv"); write_out(ST, outdir, "tick_site_status.csv")
  if (startsWith(status, "ERROR")) { fails <- fails + 1L; if (fails >= 3L) stop("Three sites failed; stopping instead of retrying.") }
}
if (!is.null(S)) {
  sp <- S[S$signal != "tick_nymph_all", ]
  cat(sprintf("\nSites with a species signal: %d. With at least 6 passing years: %d (%s).\n", length(unique(sp$site)),
      length(unique(sp$site[sp$years_pass >= 6])), paste(sort(unique(sp$site[sp$years_pass >= 6])), collapse = " ")))
  cat("Signals by species:\n"); print(table(sp$species, passing6 = sp$years_pass >= 6))
}
if (fails > 0L) { cat(sprintf("\n%d site(s) failed; see tick_site_status.csv\n", fails)); quit(save = "no", status = 1) }
cat("\nDONE\n")
