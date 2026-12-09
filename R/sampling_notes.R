# ===========================================================================
# sampling_notes.R: how each site was sampled.
#
# SAMPLING_NOTES is the one table of dated sampling changes and gaps. The chart
# marks on the time axis, the "How this site was sampled" modal, the PDF report,
# the monthly-series CSV and the Atlas feed (data/annual_signals.rds) all read
# it. Every row is documented by NEON (issue log or user guide); where the
# bundle can show the change, it was also measured there (2026-12-04, the 46
# committed bundles, numbers in the comments). A row from memory does not go in.
#
# Columns: site (a NEON code or "all"), start, end (Date; end NA for a change
# that persists), kind (design = a new normal, gap = no or few visits, site,
# method), label (<= 40 characters, drawn on the chart; a design label reads
# "<what> from <when>" so two changes in one month merge), text (one sentence,
# <= 30 words: the hover and the modal), source_label, source_url.
#
# Sourced by global.R after R/helpers.R and R/seasonal_env.R; the scripts that
# use it source those two first.
# ===========================================================================

SMN_USER_GUIDE <- "https://data.neonscience.org/api/v0/documents/NEON_smammal_userGuide_vH"
SMN_ISSUE_LOG <- "https://data.neonscience.org/data-products/DP1.10072.001"

local({
  row <- function(site, start, end, kind, label, text, source_label, source_url)
    data.frame(site = site, start = as.Date(start), end = as.Date(end), kind = kind,
               label = label, text = text, source_label = source_label,
               source_url = source_url, stringsAsFactors = FALSE)
  words <- c("2" = "two", "3" = "three", "4" = "four", "5" = "five", "6" = "six",
             "7" = "seven", "8" = "eight")

  # Issue 85604 core sites with more than 4 bouts. Measured site-level bouts a
  # year (nights grouped when under 15 days apart), typical 2016-2019 -> 2023-24:
  # six -> four at all of these, five -> four at UNDE. NIWO is in the issue's
  # list but ran three or four throughout, so no mark there.
  core_bouts <- c(CLBJ = 6, CPER = 6, HARV = 6, KONZ = 6, ONAQ = 6, ORNL = 6, OSBS = 6,
                  SCBI = 6, SJER = 6, SRER = 6, TALL = 6, UNDE = 5, WOOD = 6, WREF = 6)
  # Issue 85604 sites over six grids, with the measured grids a year before the
  # cap and the first capped year. ORNL is in the issue's list but trapped six
  # grids a year from 2016 on, so no mark there.
  six_grid <- data.frame(
    site = c("CPER", "UNDE", "BONA", "CLBJ", "SERC", "SJER", "TALL", "TOOL"),
    year = c(2023L, 2023L, 2024L, 2024L, 2024L, 2024L, 2024L, 2024L),
    before = c(8, 7, 7, 8, 8, 8, 8, 8), stringsAsFactors = FALSE)
  # Issue 85604 low-yield sites: one bout a year from 2023 (measured: 1 in 2023
  # and 2024). Bouts a year before, 2016-2022 where trapped.
  low_yield <- c(DSNY = "three or four", LENO = "four", BARR = "two or three")

  notes <- rbind(
    # one-night plot-bouts: 7% of 447 in 2013-14, 52% of 725 in 2015
    row("all", "2015-03-23", NA, "design", "Diversity grids 1 night from 2015",
        "From 2015 NEON trapped diversity grids one night per bout instead of three, so each of those bouts has a third of the trap-nights; pathogen grids kept three.",
        "NEON issue 16695; user guide rev. H §3.3", SMN_USER_GUIDE),
    # 1,654 of 2,390 grid-nights in 2020 had no trap set; 14 of 44 site-years at 0 TN
    row("all", "2020-03-23", "2020-12-31", "gap", "2020: COVID, few visits",
        "COVID-19 safety rules cancelled or cut bouts from March 2020; across the network 1,654 of 2,390 grid-nights that year had no traps set.",
        "NEON issue 17953", SMN_ISSUE_LOG),
    # median traps per grid-night 96 before, 47 from May 2017 (first 49-trap
    # night 2017-05-17; last full grid 2017-03-27); grid_design_breaks() finds it
    row("SRER", "2017-05-01", NA, "design", "49 traps from May 2017",
        "SRER grids cut from 100 traps (10×10) to 49 (7×7) in May 2017 (NEON user guide, rev. H, §3.3); per-grid MNKA and N̂ before and after are not comparable.",
        "NEON user guide rev. H §3.3", SMN_USER_GUIDE),
    do.call(rbind, lapply(names(core_bouts), function(s)
      row(s, "2023-01-01", NA, "design", "4 bouts a year from 2023",
          sprintf("From 2023 NEON capped trapping at four bouts a year; this site ran %s a year before, so yearly totals cover fewer months.",
                  words[[as.character(core_bouts[[s]])]]),
          "NEON issue 85604; user guide rev. H §3.3", SMN_ISSUE_LOG))),
    do.call(rbind, lapply(seq_len(nrow(six_grid)), function(i) with(six_grid[i, ],
      row(site, sprintf("%d-01-01", year), NA, "design", sprintf("6 grids from %d", year),
          sprintf("From %d NEON trapped at most six grids at this site, down from %s, so site totals from %d cover fewer grids.",
                  year, words[[as.character(before)]], year),
          "NEON issue 85604; user guide rev. H §3.3", SMN_ISSUE_LOG)))),
    do.call(rbind, lapply(names(low_yield), function(s)
      row(s, "2023-01-01", NA, "design", "1 bout a year from 2023",
          sprintf("From 2023 NEON trapped this low-yield site for one bout a year, down from %s, so yearly totals cover one month.",
                  low_yield[[s]]),
          "NEON issue 85604", SMN_ISSUE_LOG))),
    # YELL 2022: 0 trap-nights
    row("YELL", "2022-06-12", "2022-10-31", "gap", "2022: flood, no trapping",
        "Floods closed the roads into Yellowstone from June to October 2022, so NEON trapped no YELL grids that year.",
        "NEON issue 68612", SMN_ISSUE_LOG),
    # GRSM: last trapped night 2024-06-13
    row("GRSM", "2024-09-01", NA, "gap", "Suspended from Sep 2024 (bears)",
        "NEON suspended trapping at GRSM from September 2024 for at least three years after bear incidents at the grids rose to about three a week.",
        "NEON issue 101404", SMN_ISSUE_LOG))
  rownames(notes) <- NULL
  assign("SAMPLING_NOTES", notes, envir = globalenv())
})

# "May 2017", "2023", "Jun to Oct 2022", "From Sep 2024": the date a note covers.
sampling_note_when <- function(start, end = NA, kind = "design") {
  one <- function(s, e, k) {
    fs <- if (format(s, "%m-%d") == "01-01") format(s, "%Y") else format(s, "%b %Y")
    if (k != "gap") return(fs)
    if (is.na(e)) return(paste("From", format(s, "%b %Y")))
    if (format(s, "%Y") == format(e, "%Y"))
      return(sprintf("%s to %s", format(s, "%b"), format(e, "%b %Y")))
    sprintf("%s to %s", format(s, "%b %Y"), format(e, "%b %Y"))
  }
  vapply(seq_along(start), function(i) one(start[i], end[i], kind[i]), character(1))
}

# The notes for one site (its own rows and the "all" rows), optionally only those
# that touch the window [from, to], plus a measured row for any grid-size break
# in `breaks` (grid_design_breaks() output) that no documented design row
# within three months already names. Sorted by start date.
sampling_notes_for <- function(site, from = NULL, to = NULL, breaks = NULL,
                               notes = SAMPLING_NOTES) {
  out <- notes[notes$site %in% c(site, "all"), , drop = FALSE]
  if (!is.null(breaks) && nrow(breaks)) {
    for (i in seq_len(nrow(breaks))) {
      b <- breaks[i, ]
      named <- out$kind == "design" & out$site == site &
        abs(as.numeric(out$start - b$date)) <= 92
      if (any(named)) next
      dir <- if (b$traps_after < b$traps_before) "fell" else "rose"
      out <- rbind(out, data.frame(
        site = site, start = b$date, end = as.Date(NA), kind = "design",
        label = sprintf("%d traps from %s", as.integer(round(b$traps_after)), format(b$date, "%b %Y")),
        text = sprintf("Traps set per grid-night %s from about %d to %d in %s, measured from the bundle; per-grid counts before and after are not comparable.",
                       dir, as.integer(round(b$traps_before)), as.integer(round(b$traps_after)),
                       format(b$date, "%B %Y")),
        source_label = "Measured from the NEON records", source_url = NA_character_,
        stringsAsFactors = FALSE))
    }
  }
  if (!is.null(to)) out <- out[out$start <= as.Date(to), , drop = FALSE]
  if (!is.null(from)) out <- out[is.na(out$end) | out$end >= as.Date(from), , drop = FALSE]
  out <- out[order(out$start, out$label), , drop = FALSE]
  rownames(out) <- NULL
  out
}

# The site's grid-size breaks: the precomputed columns in data/site_index.rds
# when present (built from the full bundle, so a short window still knows the
# break), else grid_design_breaks() on the data at hand.
site_grid_breaks <- function(d, index = get0("SITE_INDEX", envir = globalenv(), inherits = FALSE)) {
  code <- mode_chr(d$siteID)
  if (!is.null(index) && "grid_break" %in% names(index) && !is.na(code) && code %in% index$site) {
    r <- index[index$site == code, , drop = FALSE][1, ]
    if (is.na(r$grid_break)) return(grid_design_breaks(NULL))
    month <- as.Date(paste0(r$grid_break, "-01"))
    return(data.frame(date = month, ym = r$grid_break, traps_before = r$traps_before,
                      traps_after = r$traps_after, plots = NA_integer_,
                      plots_tested = NA_integer_, stringsAsFactors = FALSE))
  }
  grid_design_breaks(d)
}

# Effort at one site in each calendar year, measured from the records. Months
# and trap-nights are the year's full effort, every trapped plot-month
# (annual_cpue_index()'s n_months_all and trap_nights_all): thin = fewer than
# EFFORT_FLOOR_MONTHS trapped months or under EFFORT_FLOOR_TN trap-nights. The
# yearly index applies the same floor to the plot-months it compares (its own
# `ok`), so a year can pass here and still have a thin index; the effort tables,
# the trend and the pooled rate read this one. grids = plots trapped;
# grid_nights and traps_per_night come from grid_night_traps().
effort_by_year <- function(d) {
  empty <- data.frame(year = integer(), months = integer(), grids = integer(),
                      grid_nights = integer(), trap_nights = numeric(), traps_per_night = numeric(),
                      captures = integer(), cpue = numeric(), thin = logical(),
                      thin_reason = character(), stringsAsFactors = FALSE)
  ai <- annual_cpue_index(d, min_months = EFFORT_FLOOR_MONTHS, min_trap_nights = EFFORT_FLOOR_TN)
  if (!nrow(ai)) return(empty)
  # the plot-month frame annual_cpue_index() uses: plot-months with effort > 0
  e <- suppressWarnings(as.numeric(d$trap_effort))
  live <- !is.na(d$ym) & !is.na(d$plotID)
  pm <- stats::aggregate(
    list(cap = as.numeric(d$is_capture[live] %in% TRUE), tn = ifelse(is.finite(e[live]), e[live], 0)),
    by = list(plotID = d$plotID[live], ym = d$ym[live]), FUN = sum)
  pm <- pm[pm$tn > 0, , drop = FALSE]
  pm$year <- as.integer(substr(pm$ym, 1, 4))
  gn <- grid_night_traps(d)
  gn$year <- as.integer(format(gn$date, "%Y"))
  out <- data.frame(
    year = ai$year, months = ai$n_months_all,
    grids = vapply(ai$year, function(y) length(unique(pm$plotID[pm$year == y])), integer(1)),
    grid_nights = vapply(ai$year, function(y) sum(gn$year == y), integer(1)),
    trap_nights = ai$trap_nights_all,
    traps_per_night = vapply(ai$year, function(y) {
      v <- gn$traps[gn$year == y]; if (length(v)) stats::median(v) else NA_real_ }, numeric(1)),
    captures = vapply(ai$year, function(y) as.integer(sum(pm$cap[pm$year == y])), integer(1)),
    stringsAsFactors = FALSE)
  out$cpue <- 100 * out$captures / out$trap_nights
  out$thin <- !(out$months >= EFFORT_FLOOR_MONTHS & out$trap_nights >= EFFORT_FLOOR_TN)
  out$thin_reason <- ifelse(!out$thin, "",
    ifelse(out$months < EFFORT_FLOOR_MONTHS & out$trap_nights < EFFORT_FLOOR_TN,
      sprintf("below the effort floor: %d trapped month%s and %s trap-nights (needs %d months and %d)",
              out$months, ifelse(out$months == 1, "", "s"), fmt_int(out$trap_nights),
              EFFORT_FLOOR_MONTHS, as.integer(EFFORT_FLOOR_TN)),
    ifelse(out$months < EFFORT_FLOOR_MONTHS,
      sprintf("below the effort floor: %d trapped month%s (needs %d)", out$months,
              ifelse(out$months == 1, "", "s"), EFFORT_FLOOR_MONTHS),
      sprintf("below the effort floor: %s trap-nights (needs %d)", fmt_int(out$trap_nights),
              as.integer(EFFORT_FLOOR_TN)))))
  out
}

# Marks for a time axis whose sampled months are `dates` (first of the month).
#   line: a design change inside the plotted span (documented, or a measured
#         grid-size break), drawn half a month before the first month it covers;
#         two changes in one month share one line and one label.
#   band: each run of more than `gap_days` without trapping, labelled with the
#         documented gap that starts inside it, else "no sampling"; and an
#         open-ended documented gap that starts after the last sampled month
#         (GRSM), drawn to `data_through` or three months past its start.
# Returns type, x0, x1, label, text.
sampling_marks <- function(site, dates, breaks = NULL, gap_days = 124, data_through = NULL) {
  empty <- data.frame(type = character(), x0 = as.Date(character()), x1 = as.Date(character()),
                      label = character(), text = character(), stringsAsFactors = FALSE)
  dates <- sort(unique(as.Date(dates[!is.na(dates)])))
  if (length(dates) < 1) return(empty)
  lo <- min(dates); hi <- max(dates)
  nt <- sampling_notes_for(site, breaks = breaks)
  out <- empty

  des <- nt[nt$kind == "design", , drop = FALSE]
  des$month <- as.Date(format(des$start, "%Y-%m-01"))
  des <- des[des$month > lo & des$month <= hi, , drop = FALSE]
  if (nrow(des)) {
    for (m in unique(format(des$month, "%Y-%m"))) {
      g <- des[format(des$month, "%Y-%m") == m, , drop = FALSE]
      lab <- if (nrow(g) == 1) g$label else {
        when <- sub("^.* from ", "", g$label[1])
        paste(paste(sub(" from .*$", "", g$label), collapse = ", "), "from", when)
      }
      out <- rbind(out, data.frame(type = "line", x0 = g$month[1] - 15, x1 = g$month[1] - 15,
                                   label = lab, text = paste(g$text, collapse = " "),
                                   stringsAsFactors = FALSE))
    }
  }

  gaps <- nt[nt$kind == "gap", , drop = FALSE]
  if (length(dates) > 1) {
    gi <- which(as.numeric(diff(dates)) > gap_days)
    for (k in gi) {
      a <- dates[k]; b <- dates[k + 1]
      hit <- gaps[gaps$start >= a & gaps$start <= b, , drop = FALSE]
      out <- rbind(out, data.frame(type = "band", x0 = a, x1 = b,
        label = if (nrow(hit)) hit$label[1] else "no sampling",
        text = if (nrow(hit)) hit$text[1] else
          sprintf("No trapping between %s and %s.", format(a, "%b %Y"), format(b, "%b %Y")),
        stringsAsFactors = FALSE))
    }
  }
  open <- gaps[is.na(gaps$end) & gaps$start > hi, , drop = FALSE]
  for (i in seq_len(nrow(open))) {
    s <- open$start[i]
    e <- if (!is.null(data_through) && !is.na(data_through) && as.Date(data_through) > s + 31)
      as.Date(data_through) else s + 92
    out <- rbind(out, data.frame(type = "band", x0 = s, x1 = e, label = open$label[i],
                                 text = open$text[i], stringsAsFactors = FALSE))
  }
  out
}

# ---- the Atlas feed (contract neon-annual-signals-v1) ----------------------
# data/annual_signals.rds, built by scripts/build_annual_signals.R: a plain
# data.frame with these columns in this order and of these types, one row per
# site, year and signal, and the attributes annual_signals_attrs() sets. No NA
# except an undefined value on a thin row whose note says why (here only the
# month-adjusted index of a year trapped in no calendar month another year also
# covers; the pooled rate is defined for every sampled site-year); note is ""
# when empty; a true zero stays 0. No build date or time. ci/test.sh rebuilds it
# and compares by content (scripts/check_annual_signals.R).
ANNUAL_SIGNALS_CONTRACT <- "neon-annual-signals-v1"
ANNUAL_SIGNALS_COLS <- c(site = "character", year = "integer", signal = "character",
                         value = "numeric", unit = "character", effort = "numeric",
                         effort_unit = "character", thin = "logical", note = "character")
ANNUAL_SIGNALS_UNITS <- c(
  mammal_cpue = "captures per 100 trap-nights, difference from the site's mean for each trapped calendar month",
  mammal_cpue_pooled = "captures per 100 trap-nights")
ANNUAL_SIGNALS_TEXT <- c(
  mammal_cpue = paste0(
    "Month-adjusted catch index: each trapped plot-month's captures per 100 trap-nights ",
    "minus the site's mean for that calendar month, averaged over the year, so a year ",
    "trapped in other months is not read as a change. A calendar month trapped in only ",
    "one year at a site is left out, because there is no usual level to compare it with; ",
    "axis label: captures/100 trap-nights vs month mean."),
  mammal_cpue_pooled = paste0(
    "Captures per 100 trap-nights pooled over every trap-night set in the year; ",
    "axis label: captures per 100 trap-nights."))
# value and effort are rounded to 6 places (the contract's rule): mean() and
# sum() accumulate in long double on x86_64 Linux but not on arm64 macOS, so
# unrounded numbers differ between the CI rebuild and a Mac build.
ANNUAL_SIGNALS_DIGITS <- 6L

annual_signals_thin_rule <- function()
  sprintf(paste0("A site-year is thin when it had fewer than %d trapped months or under %s ",
                 "trap-nights; its value is kept, and it is left out of trends and rankings. ",
                 "The month-adjusted index (mammal_cpue) counts only calendar months that another ",
                 "year at the site also trapped: its row is also thin when it has fewer than %d ",
                 "such months or under %s trap-nights in them, and it has no value when it has none."),
          EFFORT_FLOOR_MONTHS, format(EFFORT_FLOOR_TN, big.mark = ","),
          EFFORT_FLOOR_MONTHS, format(EFFORT_FLOOR_TN, big.mark = ","))

annual_signals_empty <- function()
  data.frame(site = character(), year = integer(), signal = character(), value = numeric(),
             unit = character(), effort = numeric(), effort_unit = character(),
             thin = logical(), note = character(), stringsAsFactors = FALSE)

# The attributes the Atlas reads, from data/bundle_meta.json's fields.
annual_signals_attrs <- function(x, meta) {
  get1 <- function(k) {
    v <- meta[[k]]
    if (is.null(v) || length(v) != 1L || is.na(v) || !nzchar(trimws(as.character(v))))
      stop(sprintf("bundle metadata has no %s; the Atlas feed needs it", k), call. = FALSE)
    trimws(as.character(v))
  }
  attr(x, "contract") <- ANNUAL_SIGNALS_CONTRACT
  attr(x, "product") <- get1("product")
  attr(x, "release") <- get1("release")
  attr(x, "data_through") <- substr(get1("data_through"), 1L, 10L)
  attr(x, "thin_rule") <- annual_signals_thin_rule()
  attr(x, "signals") <- ANNUAL_SIGNALS_TEXT[sort(unique(x$signal), method = "radix")]
  x
}

# Every way `x` breaks the contract, as plain sentences; character(0) when it
# meets it. The builder refuses to write a feed that fails; the tests and
# verify_bundle.R run it on the committed file.
annual_signals_contract_problems <- function(x) {
  p <- character(0)
  if (!identical(class(x), "data.frame")) p <- c(p, "not a plain data.frame")
  if (!identical(names(x), names(ANNUAL_SIGNALS_COLS)))
    return(c(p, paste("columns are not", paste(names(ANNUAL_SIGNALS_COLS), collapse = ", "))))
  type <- vapply(x, function(v) class(v)[1], character(1))
  if (any(type != ANNUAL_SIGNALS_COLS))
    p <- c(p, paste("wrong type:", paste(names(x)[type != ANNUAL_SIGNALS_COLS], collapse = ", ")))
  for (k in c("site", "year", "signal", "unit", "effort_unit", "thin", "note"))
    if (anyNA(x[[k]])) p <- c(p, sprintf("NA in %s", k))
  if (!nrow(x)) p <- c(p, "no rows")
  if (anyDuplicated(paste(x$site, x$year, x$signal))) p <- c(p, "more than one row per site, year and signal")
  undef <- is.na(x$value) & !is.nan(x$value)
  if (any(!undef & !is.finite(x$value))) p <- c(p, "value not finite")
  if (any(undef & !(x$thin %in% TRUE & nzchar(x$note) %in% TRUE)))
    p <- c(p, "an undefined value on a row that is not thin or has no note saying why")
  if (!all(is.finite(x$effort) & x$effort >= 0)) p <- c(p, "effort not finite or negative")
  if (isTRUE(any(x$effort == 0, na.rm = TRUE))) p <- c(p, "a row for a year with no trap-nights")
  if (any(tapply(x$unit, x$signal, function(u) length(unique(u))) != 1L))
    p <- c(p, "more than one unit for a signal")
  if (!all(x$signal %in% names(ANNUAL_SIGNALS_UNITS)) ||
      !all(x$unit == ANNUAL_SIGNALS_UNITS[x$signal]))
    p <- c(p, "a signal or unit not in ANNUAL_SIGNALS_UNITS")
  a <- attributes(x)
  if (!identical(a$contract, ANNUAL_SIGNALS_CONTRACT)) p <- c(p, "contract attribute missing or wrong")
  for (k in c("product", "release", "data_through", "thin_rule"))
    if (!is.character(a[[k]]) || length(a[[k]]) != 1L || is.na(a[[k]]) || !nzchar(a[[k]]))
      p <- c(p, sprintf("%s attribute missing", k))
  if (!is.character(a$signals) || is.null(names(a$signals)) ||
      !setequal(names(a$signals), unique(x$signal)) || anyNA(a$signals) || any(!nzchar(a$signals)))
    p <- c(p, "signals attribute must name one sentence per signal")
  extra <- setdiff(names(a), c("names", "row.names", "class", "contract", "product", "release",
                               "data_through", "thin_rule", "signals"))
  if (length(extra)) p <- c(p, paste("unexpected attributes:", paste(extra, collapse = ", ")))
  p
}

# Why a year's month-adjusted index is thin, beyond the year's effort: the
# reason on its mammal_cpue row. `ai` is annual_cpue_index() for the years of
# `ey` (effort_by_year()), row for row. A year with no compared month has no
# index; a year below the effort floor keeps the effort reason; a year that
# passes the effort floor but has too few compared months or trap-nights says
# how many it has. "" where the index is ok.
INDEX_NO_COMPARISON_NOTE <-
  "trapped only in months that no other year covers, so there is no usual level to compare with"
index_thin_reason <- function(ai, ey) {
  m <- ai$n_months; tn <- ai$trap_nights
  short_m <- m < EFFORT_FLOOR_MONTHS; short_tn <- tn < EFFORT_FLOOR_TN
  s <- ifelse(m == 1L, "", "s")
  support <- ifelse(short_m & short_tn,
    sprintf("only %d trapped month%s, with %s trap-nights, that another year also covers (needs %d months and %d trap-nights)",
            m, s, fmt_int(tn), EFFORT_FLOOR_MONTHS, as.integer(EFFORT_FLOOR_TN)),
    ifelse(short_m,
      sprintf("only %d trapped month%s that another year also covers (needs %d)", m, s, EFFORT_FLOOR_MONTHS),
      sprintf("only %s trap-nights in months that another year also covers (needs %d)",
              fmt_int(tn), as.integer(EFFORT_FLOOR_TN))))
  ifelse(ai$ok %in% TRUE, "",
    ifelse(m == 0L, INDEX_NO_COMPARISON_NOTE,
      ifelse(ey$thin, ey$thin_reason, support)))
}

# The Atlas feed for one site: one row per year and signal, long format.
#   mammal_cpue         annual_cpue_index()$value, the month-adjusted yearly
#                       index (each compared plot-month's captures per 100
#                       trap-nights minus the site's mean for that calendar
#                       month, averaged over the year); NA in a year trapped
#                       only in calendar months no other year covers
#   mammal_cpue_pooled  captures per 100 trap-nights over the year
# effort = trap-nights that year, on both rows. The two rows of a year can
# differ in thin and note. The pooled row: thin = the year's effort is below the
# floor (effort_by_year()), with the reason in note. The index row: thin = the
# index's own support is below the floor (annual_cpue_index()'s ok: 3 compared
# months and 300 trap-nights in them), with index_thin_reason() in note; a year
# below the effort floor is always thin here too. note also names a documented
# or measured design change that starts that year, and a documented gap when the
# row is thin; "" when there is nothing to say. Years without a trapped night
# have no row. Values are rounded to ANNUAL_SIGNALS_DIGITS places.
annual_signals <- function(d, site = mode_chr(d$siteID), breaks = NULL) {
  cols <- names(ANNUAL_SIGNALS_COLS)
  ey <- effort_by_year(d)
  ey <- ey[ey$trap_nights > 0, , drop = FALSE]
  if (!nrow(ey)) return(annual_signals_empty())
  ai <- annual_cpue_index(d, min_months = EFFORT_FLOOR_MONTHS, min_trap_nights = EFFORT_FLOOR_TN)
  ai <- ai[match(ey$year, ai$year), , drop = FALSE]
  if (is.null(breaks)) breaks <- grid_design_breaks(d)
  nt <- sampling_notes_for(site, breaks = breaks)
  year_note <- function(y, thin, reason) {
    des <- nt$label[nt$kind == "design" & as.integer(format(nt$start, "%Y")) == y]
    gap <- if (thin) nt$label[nt$kind == "gap" & as.integer(format(nt$start, "%Y")) <= y &
                                (is.na(nt$end) | as.integer(format(nt$end, "%Y")) >= y)] else character(0)
    parts <- c(if (thin) reason, des, gap)
    if (length(parts)) paste(parts, collapse = "; ") else ""
  }
  pooled_note <- vapply(seq_len(nrow(ey)), function(i)
    year_note(ey$year[i], ey$thin[i], ey$thin_reason[i]), character(1))
  idx_thin <- !(ai$ok %in% TRUE)
  idx_reason <- index_thin_reason(ai, ey)
  idx_note <- vapply(seq_len(nrow(ey)), function(i)
    year_note(ey$year[i], idx_thin[i], idx_reason[i]), character(1))
  base <- data.frame(site = as.character(site), year = as.integer(ey$year),
                     effort = round(as.numeric(ey$trap_nights), ANNUAL_SIGNALS_DIGITS),
                     effort_unit = "trap-nights", stringsAsFactors = FALSE)
  out <- rbind(
    data.frame(base, thin = idx_thin, note = idx_note, signal = "mammal_cpue",
               value = round(ai$value, ANNUAL_SIGNALS_DIGITS),
               unit = ANNUAL_SIGNALS_UNITS[["mammal_cpue"]], stringsAsFactors = FALSE),
    data.frame(base, thin = as.logical(ey$thin), note = pooled_note, signal = "mammal_cpue_pooled",
               value = round(ey$cpue, ANNUAL_SIGNALS_DIGITS),
               unit = ANNUAL_SIGNALS_UNITS[["mammal_cpue_pooled"]], stringsAsFactors = FALSE))
  out <- out[order(out$year, out$signal, method = "radix"), cols, drop = FALSE]
  rownames(out) <- NULL
  out
}
