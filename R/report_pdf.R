# ===========================================================================
# report_pdf.R — deploy-safe server-side PDF site report.
#
# Replaces the old browser-print "report card" (window.print of hidden HTML,
# which cut off / mis-paginated, esp. on mobile) with a TRUE vector PDF built
# from base grDevices + base grid + ggplot2 (already a dependency), streamed by
# a Shiny downloadHandler. NO LaTeX, NO headless Chrome, NO extra packages.
#
# Design from the report-card-pdf workflow (Don=structure, Quinn=honest content,
# Vera=static charts, Quill=PDF mechanics). Sourced from global.R after helpers.R.
# Verify locally without Shiny:
#   Rscript -e 'source("global.R"); source("R/report_pdf.R");
#     d <- read_bundle(DEMO_PATH); render_report_pdf("test.pdf", d,
#       "JORN · Jornada Experimental Range")'
# ===========================================================================
suppressPackageStartupMessages(library(grid))

# cairo_pdf renders system fonts + full Unicode; plain pdf() is base-14 WinAnsi
# and would tofu em-dashes / the paw glyph — the ascii() sanitizer covers that
# fallback either way. Probe once at source time.
PDF_DEV <- if (isTRUE(capabilities("cairo"))) grDevices::cairo_pdf else grDevices::pdf

# The PDF prints on WHITE PAPER, so its palette stays the LIGHT Girth-Index house
# colors — DELIBERATELY decoupled from DDL (which goes desert-night for the dark-default
# app; reading DDL here would print near-white ink on white = invisible).
PG <- list(w = 8.5, h = 11, margin = 0.75, lineH = 0.165,
           navy = "#0C234B", navy2 = "#16386e", gold = "#FFD200", gold2 = "#c9a300",
           cardinal = "#AB0520", sky = "#2f7fb5", green = "#1a7f37",
           ink = "#1c2733", muted = "#647585", line = "#dbe2ec",  # muted nudged 4.4:1 -> 4.75:1 on white (WCAG text gate)
           tint = "#eef2f8", zebra = "#f6f8fc")
PG$cw <- PG$w - 2 * PG$margin      # 7.0in content width
PG$ch <- PG$h - 2 * PG$margin      # 9.5in content height

# ---- text + cursor helpers -------------------------------------------------
# Drop emoji / non-Latin1 and map the few typographic glyphs so a base-pdf()
# fallback never boxes; harmless under cairo_pdf.
ascii <- function(x) {
  x <- gsub("\u2014|\u2013", "-", x)   # em/en dash
  x <- gsub("·", " | ", x)         # middot
  x <- gsub("≈", "~", x)           # almost-equal
  x <- gsub("±", "+/-", x)         # plus-minus
  x <- gsub("≥", ">=", x); x <- gsub("≤", "<=", x)
  x <- gsub("→", "to", x)          # fmt_range uses an arrow date separator
  x <- gsub("N̂", "N-hat", x); x <- gsub("p̂", "p-hat", x)   # combining hat: not Latin-1
  enc2utf8(iconv(x, "UTF-8", "latin1", sub = ""))
}
gy <- function(yTop) unit(1, "npc") - unit(yTop, "in")   # top-down cursor -> grid's bottom-up

# Measure-then-wrap (run only AFTER the device is open — metrics are device-specific).
wrap_to_width <- function(txt, fontsize, width_in, fontface = 1) {
  gp <- gpar(fontsize = fontsize, fontface = fontface)
  words <- strsplit(txt, " ")[[1]]; lines <- character(0); cur <- ""
  for (w in words) {
    test <- if (nzchar(cur)) paste(cur, w) else w
    wpx <- convertWidth(grobWidth(textGrob(test, gp = gp)), "in", valueOnly = TRUE)
    if (wpx > width_in && nzchar(cur)) { lines <- c(lines, cur); cur <- w } else cur <- test
  }
  c(lines, cur)
}
draw_para <- function(txt, yTop, fontsize = 10, col = PG$ink, fontface = 1, gapAfter = 0.10) {
  for (ln in wrap_to_width(ascii(txt), fontsize, PG$cw, fontface)) {
    grid.text(ln, x = unit(0, "npc"), y = gy(yTop), just = c("left", "top"),
              gp = gpar(fontsize = fontsize, col = col, fontface = fontface))
    yTop <- yTop + PG$lineH
  }
  yTop + gapAfter
}
draw_h4 <- function(txt, yTop) {
  grid.text(ascii(txt), x = unit(0, "npc"), y = gy(yTop), just = c("left", "top"),
            gp = gpar(fontsize = 11, fontface = "bold", col = PG$navy))
  yTop + 0.24
}

# ---- stat tile band (the omitted-in-draft helper) --------------------------
# cells: list of c(value, label). Lays them into `ncol` columns of height cellH.
draw_stat_grid <- function(cells, yTop, ncol, cellH = 0.5, gap = 0.10) {
  n <- length(cells); cwn <- 1 / ncol
  for (i in seq_len(n)) {
    r <- (i - 1) %/% ncol; cc <- (i - 1) %% ncol
    x0 <- cc * cwn; yc <- yTop + r * (cellH + gap)
    grid.rect(x = unit(x0, "npc") + unit(2, "pt"), y = gy(yc),
              width = unit(cwn, "npc") - unit(4, "pt"), height = unit(cellH, "in"),
              just = c("left", "top"), gp = gpar(fill = PG$tint, col = NA))
    grid.rect(x = unit(x0, "npc") + unit(2, "pt"), y = gy(yc),     # navy left spine
              width = unit(3, "pt"), height = unit(cellH, "in"),
              just = c("left", "top"), gp = gpar(fill = PG$navy, col = NA))
    grid.text(ascii(cells[[i]][1]), x = unit(x0, "npc") + unit(11, "pt"), y = gy(yc + 0.12),
              just = c("left", "top"), gp = gpar(fontsize = 17, fontface = "bold", col = PG$navy))
    grid.text(ascii(cells[[i]][2]), x = unit(x0, "npc") + unit(11, "pt"), y = gy(yc + 0.40),
              just = c("left", "top"), gp = gpar(fontsize = 8.5, col = PG$muted))
  }
  yTop + ceiling(n / ncol) * (cellH + gap) + 0.04
}

# ---- hand-drawn table (zebra + header rule + page-break/reprint) -----------
draw_table <- function(cols, rows, colx, yTop, faces = rep(1, length(cols)),
                       fs = 9, rowH = 0.205, repeat_header, row_cols = NULL) {
  draw_header <- function(yT) {
    for (j in seq_along(cols))
      grid.text(ascii(cols[j]), x = unit(colx[j], "npc"), y = gy(yT), just = c("left", "top"),
                gp = gpar(fontface = "bold", fontsize = fs, col = PG$navy))
    grid.lines(x = unit(c(0, 1), "npc"), y = gy(yT + 0.17), gp = gpar(col = PG$line, lwd = 1))
    yT + 0.26
  }
  yTop <- draw_header(yTop)
  for (i in seq_along(rows)) {
    if (yTop + rowH > PG$ch - 0.45) yTop <- draw_header(repeat_header())
    if (i %% 2 == 0)
      grid.rect(x = unit(0, "npc"), y = gy(yTop), width = unit(1, "npc"), height = unit(rowH, "in"),
                just = c("left", "top"), gp = gpar(fill = PG$zebra, col = NA))
    r <- rows[[i]]
    rc <- if (is.null(row_cols)) PG$ink else row_cols[i]   # e.g. grey for a thin year
    for (j in seq_along(r))
      grid.text(ascii(r[j]), x = unit(colx[j], "npc"), y = gy(yTop + 0.02), just = c("left", "top"),
                gp = gpar(fontsize = fs, fontface = faces[j], col = rc))
    yTop <- yTop + rowH
  }
  yTop + 0.12
}

# ---- static charts (Vera) --------------------------------------------------
theme_report <- function(base = 9) {
  ggplot2::theme_minimal(base_size = base) + ggplot2::theme(
    plot.title    = ggplot2::element_text(face = "bold", colour = PG$navy, size = base + 2),
    plot.subtitle = ggplot2::element_text(colour = PG$muted, size = base - 1),
    plot.caption  = ggplot2::element_text(colour = PG$muted, size = base - 2, hjust = 0),
    plot.title.position = "plot", plot.caption.position = "plot",
    axis.title = ggplot2::element_text(colour = PG$ink, size = base - 1),
    axis.text  = ggplot2::element_text(colour = PG$ink),
    panel.grid.minor = ggplot2::element_blank(),
    panel.grid.major = ggplot2::element_line(colour = PG$line, linewidth = 0.3),
    legend.position = "none")
}
note_gg <- function(msg = "Not enough data for this window") {
  ggplot2::ggplot() + ggplot2::annotate("text", 0, 0, label = msg, colour = PG$muted, size = 4) +
    ggplot2::theme_void()
}
scope_cap <- function(cs)
  ascii(sprintf("NEON small-mammal trapping  |  %s to %s  |  %s trap-nights, %s plots",
                cs$date_min, cs$date_max, format(round(cs$trap_nights), big.mark = ","), cs$plots))

# Monthly MNKA per trapped grid (bars, top) and captures per 100 trap-nights
# (line, bottom), with the site's sampling marks from R/sampling_notes.R: a
# dashed line where the design changed (SRER's 49-trap grids from May 2017) and
# a light band over a gap in trapping. The line breaks across a gap of more than
# two months instead of bridging it.
chart_mnka <- function(d, cs) {
  mn <- tryCatch(mnka_series(d), error = function(e) NULL)
  if (is.null(mn) || nrow(mn) == 0) return(note_gg())
  pg <- mnka_per_grid(mn)
  lv <- c("MNKA per\ntrapped grid", "Captures per\n100 trap-nights")
  bars <- data.frame(date = pg$date, value = pg$mnka_per_grid,
                     metric = factor(lv[1], lv), stringsAsFactors = FALSE)
  rate <- data.frame(date = pg$date,
                     value = ifelse(pg$trap_nights > 0, 100 * pg$captures / pg$trap_nights, NA_real_))
  rate <- insert_gap_breaks(rate, max_gap_months = 2L, group = NULL, value_cols = "value")
  rate$metric <- factor(lv[2], lv)
  site <- mode_chr(d$siteID)
  mk <- tryCatch(sampling_marks(site, pg$date, breaks = site_grid_breaks(d),
                                data_through = neon_data_through()),
                 error = function(e) NULL)
  span <- range(pg$date)
  p <- ggplot2::ggplot(mapping = ggplot2::aes(.data$date, .data$value))
  if (!is.null(mk) && nrow(mk)) {
    bands <- mk[mk$type == "band", , drop = FALSE]
    lines <- mk[mk$type == "line", , drop = FALSE]
    if (nrow(bands)) {
      # every gap gets a band; only a gap NEON documents gets a label (seasonal
      # pauses are many, and the subtitle says what a band is)
      named <- bands[bands$label != "no sampling", , drop = FALSE]
      named$xmid <- named$x0 + as.numeric(named$x1 - named$x0) / 2
      p <- p + ggplot2::geom_rect(data = bands, inherit.aes = FALSE,
          ggplot2::aes(xmin = .data$x0, xmax = .data$x1, ymin = -Inf, ymax = Inf),
          fill = PG$line, alpha = 0.55)
      if (nrow(named))
        p <- p + ggplot2::geom_text(data = transform(named, metric = factor(lv[2], lv)), inherit.aes = FALSE,
          ggplot2::aes(x = .data$xmid, y = Inf, label = ascii(.data$label)),
          vjust = 1.3, size = 2.3, colour = PG$muted)
    }
    if (nrow(lines)) {
      # labels alternate between two rows and sit left of a line past 60% of the span
      lines$row <- ifelse(seq_len(nrow(lines)) %% 2 == 1, 1.3, 2.7)
      lines$hj <- ifelse(as.numeric(lines$x0 - span[1]) > 0.6 * as.numeric(diff(span)), 1.04, -0.04)
      p <- p + ggplot2::geom_vline(data = lines, ggplot2::aes(xintercept = .data$x0),
          linetype = "dashed", colour = PG$muted, linewidth = 0.35) +
        ggplot2::geom_text(data = transform(lines, metric = factor(lv[1], lv)), inherit.aes = FALSE,
          ggplot2::aes(x = .data$x0, y = Inf, label = ascii(.data$label),
                       vjust = .data$row, hjust = .data$hj),
          size = 2.3, colour = PG$ink)
    }
  }
  p +
    ggplot2::geom_col(data = bars, fill = PG$navy, width = 22) +
    ggplot2::geom_line(data = rate, colour = PG$gold2, linewidth = 0.9, na.rm = TRUE) +
    ggplot2::geom_point(data = rate, colour = PG$gold2, size = 1.4, na.rm = TRUE) +
    ggplot2::facet_wrap(~metric, ncol = 1, scales = "free_y", strip.position = "left") +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0, 0.28))) +
    ggplot2::expand_limits(y = 0) +
    ggplot2::labs(title = "Monthly small-mammal abundance",
      subtitle = paste0("Known alive per trapped grid (top) and captures per 100 trap-nights (bottom).\n",
                        "Dashed line: a change in how the site was trapped. Band: a gap in trapping."),
      x = NULL, y = NULL, caption = scope_cap(cs)) +
    theme_report() + ggplot2::theme(strip.placement = "outside",
      strip.text.y.left = ggplot2::element_text(angle = 90, colour = PG$navy2, face = "bold"))
}
chart_species <- function(d, cs) {
  s <- utils::head(species_summary(d), 12)
  if (nrow(s) == 0) return(note_gg())
  s$sci <- factor(s$scientificName, levels = rev(s$scientificName))
  ggplot2::ggplot(s, ggplot2::aes(.data$captures, .data$sci)) +
    ggplot2::geom_col(fill = PG$green, width = 0.72) +
    ggplot2::geom_text(ggplot2::aes(label = paste0(format(.data$individuals, big.mark = ","), " indiv")),
      hjust = -0.12, size = 3, colour = PG$muted) +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = c(0, 0.18))) +
    ggplot2::labs(title = "Species composition, by capture count",
      subtitle = "Bar = total captures; label = distinct ear-tagged individuals",
      x = "captures", y = NULL, caption = scope_cap(cs)) +
    theme_report() + ggplot2::theme(panel.grid.major.y = ggplot2::element_blank(),
      axis.text.y = ggplot2::element_text(face = "italic", colour = PG$ink))
}
# Reserve a region and print a ggplot into it (newpage=FALSE because vp != NULL).
embed_chart <- function(p, yTop, height_in) {
  vp <- viewport(x = unit(0, "npc"), y = gy(yTop), width = unit(PG$cw, "in"),
                 height = unit(height_in, "in"), just = c("left", "top"))
  tryCatch(print(p, vp = vp),
           error = function(e) grid.text("(chart unavailable)", y = gy(yTop + height_in / 2),
                                          gp = gpar(col = PG$muted, fontsize = 9)))
  yTop + height_in + 0.18
}

# ---- per-page frame (content viewport + footer) ----------------------------
FOOT <- paste("Data: NEON Small Mammal Box Trapping (DP1.10072.001).",
  "Generated by the NEON Small Mammal Tracker - Desert Data Labs.",
  "Unofficial educational summary; not affiliated with NEON, Battelle, or NSF.")
new_page <- function(page_i, title, footer_full = FALSE) {
  grid.newpage()
  pushViewport(viewport(width = unit(PG$cw, "in"), height = unit(PG$ch, "in"), name = "content"))
  if (page_i > 1) {
    # truncate a long site label so the running header never collides with the
    # right-corner title (e.g. UNDE = "University of Notre Dame Environmental
    # Research Center" used to run straight into it).
    hl <- ascii(title); if (nchar(hl) > 50) hl <- paste0(substr(hl, 1, 49), "…")
    grid.text(hl, x = unit(0, "npc"), y = gy(0), just = c("left", "top"),
              gp = gpar(fontsize = 10, fontface = "bold", col = PG$navy))
    grid.text("NEON Small Mammal Report Card", x = unit(1, "npc"), y = gy(0),
              just = c("right", "top"), gp = gpar(fontsize = 8.5, col = PG$muted))
    grid.lines(x = unit(c(0, 1), "npc"), y = gy(0.24), gp = gpar(col = PG$line, lwd = 1))
  }
  ftxt <- if (footer_full)
    paste(FOOT, "MNKA = Minimum Number Known Alive (Krebs 1966); Hill numbers (Jost 2006);",
          "closed-capture estimators (Schnabel 1938; Chapman 1951; Otis et al. 1978).") else FOOT
  fl <- wrap_to_width(ascii(ftxt), 7, PG$cw)
  for (k in seq_along(fl))
    grid.text(fl[k], x = unit(0, "npc"), y = unit((length(fl) - k) * 0.12 + 0.04, "in"),
              just = c("left", "bottom"), gp = gpar(fontsize = 7, col = PG$muted))
}

# ---- the composer ----------------------------------------------------------
# Everything is a pure function of `d` except cc (the detection reactive), which
# the downloadHandler passes in.
render_report_pdf <- function(file, d, label, cc = NULL) {
  lb <- tryCatch(build_leaderboard(d), error = function(e) NULL)
  cs <- community_stats(d, lb)
  hn <- hill_numbers(d)
  sp <- species_summary(d)
  bio <- tryCatch(site_bio(mode_chr(d$siteID)), error = function(e) NULL)
  has_gg <- requireNamespace("ggplot2", quietly = TRUE)

  # population structure + breeding (lifted from the old reportCard)
  h <- dplyr::filter(d, !is.na(.data$tagID)); n_handled <- nrow(h)
  sex_ratio <- if (cs$n_male > 0) sprintf("%.2f F per M", cs$n_female / cs$n_male) else "-"
  stage_tbl <- if (n_handled > 0)
    sort(table(factor(ifelse(is.na(h$lifeStage) | h$lifeStage == "", "unknown", h$lifeStage))),
         decreasing = TRUE) else NULL
  stage_txt <- if (!is.null(stage_tbl))
    paste(sprintf("%s %s", format(as.integer(stage_tbl), big.mark = ","), names(stage_tbl)),
          collapse = " | ") else "-"
  fr <- tryCatch(flag_repro(d), error = function(e) NULL); repro_txt <- "-"
  if (!is.null(fr)) {
    fh <- fr[!is.na(fr$tagID), ]
    nd <- function(lvl) dplyr::n_distinct(fh$tagID[fh$repro == lvl & mam_tag_marked(fh$tagID)])
    repro_txt <- sprintf("%s breeding males | %s pregnant | %s lactating/receptive (distinct individuals)",
      fmt_int(nd("breeding male")), fmt_int(nd("pregnant female")), fmt_int(nd("lactating/receptive female")))
  }

  PDF_DEV(file, width = PG$w, height = PG$h, onefile = TRUE)
  on.exit(grDevices::dev.off(), add = TRUE)   # CRITICAL — an unclosed device truncates the file

  # ---------- PAGE 1 (stands alone) ----------
  new_page(1, label)
  grid.rect(x = unit(0, "npc"), y = gy(0), width = unit(1, "npc"), height = unit(0.9, "in"),
            just = c("left", "top"), gp = gpar(fill = PG$navy, col = NA))
  grid.text("NEON Small Mammal Report Card", x = unit(0.12, "in"), y = gy(0.20),
            just = c("left", "top"), gp = gpar(col = "white", fontsize = 17, fontface = "bold"))
  grid.text(ascii(paste0(label, "  |  ", fmt_range(cs$date_min, cs$date_max))),
            x = unit(0.12, "in"), y = gy(0.56), just = c("left", "top"),
            gp = gpar(col = "white", fontsize = 10.5))
  grid.lines(x = unit(c(0, 1), "npc"), y = gy(0.90), gp = gpar(col = PG$gold, lwd = 3))
  y <- 1.06
  top_sp <- if (nrow(sp) > 0) sp$scientificName[1] else "n/a"
  lead <- sprintf(paste("Across %s plots at %s, roughly %s trap-nights between %s recorded %s",
    "captures of %s individual animals spanning %s species. The most-captured species was %s;",
    "the recapture rate was %s%%."),
    cs$plots, label, format(cs$trap_nights, big.mark = ","), fmt_range(cs$date_min, cs$date_max),
    format(cs$total_captures, big.mark = ","), format(cs$individuals, big.mark = ","),
    cs$species, top_sp, cs$recap_rate)
  y <- draw_para(lead, y, fontsize = 10.5, gapAfter = 0.14)
  y <- draw_stat_grid(list(
    c(format(cs$total_captures, big.mark = ","), "captures"),
    c(format(cs$individuals, big.mark = ","), "individuals"),
    c(as.character(cs$species), "species"),
    c(paste0(cs$recap_rate, "%"), "recapture rate"),
    c(format(cs$trap_nights, big.mark = ","), "trap-nights"),
    c(as.character(cs$legendary), "10+ caught")), y, ncol = 3)
  y <- draw_para(paste("Counts are minima from box-trapping conditioned on effort - not a landscape census.",
    sprintf("Individuals are distinct ear-tagged animals; %s further captures had no lasting tag ID and count as captures only.",
            format(cs$untagged_captures %||% 0L, big.mark = ",")),
    "Trap-nights: set-and-empty = 1, partial = 0.5, not-set = 0. Recapture rate counts cross-session",
    "re-encounters, distinct from the within-bout recaptures used to estimate detection."),
    y, fontsize = 8, col = PG$muted, gapAfter = 0.08)
  if (!is.null(bio)) y <- draw_para(bio, y, fontsize = 9.5, fontface = 3, gapAfter = 0.14)
  y <- draw_h4("Diversity", y)
  y <- draw_stat_grid(list(
    c(as.character(hn$q0), "richness (q0)"),
    c(ifelse(is.na(hn$q1), "-", format(hn$q1, nsmall = 1)), "common (q1)"),
    c(ifelse(is.na(hn$q2), "-", format(hn$q2, nsmall = 1)), "dominant (q2)"),
    c(ifelse(is.na(hn$even), "-", format(hn$even, nsmall = 2)), "evenness")), y, ncol = 4, cellH = 0.46)
  y <- draw_para(sprintf(paste("Hill numbers are effective species counts (q0 >= q1 >= q2);",
    "evenness = q1/q0 (1 = even). Abundances are distinct ear-tagged individuals per species (genus-only IDs",
    "excluded), so a heavily re-trapped animal isn't double-counted. Descriptive of this sample,",
    "not effort-rarefied; n = %s individuals."), format(hn$n_ind, big.mark = ",")), y, fontsize = 9)

  # ---------- PAGE 2 (detail) ----------
  new_page(2, label); y <- 0.5
  y <- draw_h4("Species recorded", y)
  sp_show <- utils::head(sp, 14)
  rows <- lapply(seq_len(nrow(sp_show)), function(i) {
    nm <- sp_show$scientificName[i]
    if (!is.na(sp_show$nickname[i])) nm <- paste0(nm, " (", sp_show$nickname[i], ")")
    c(nm, format(sp_show$individuals[i], big.mark = ","),
      format(sp_show$captures[i], big.mark = ","),
      ifelse(is.na(sp_show$avg_weight[i]), "-", as.character(sp_show$avg_weight[i])))
  })
  rh_fn <- function() { new_page(2, label); 0.5 }
  y <- draw_table(c("Species", "Indiv.", "Caps", "Adult g"), rows,
                  colx = c(0.00, 0.66, 0.78, 0.90), yTop = y, faces = c(3, 1, 1, 1), repeat_header = rh_fn)
  more_n <- nrow(sp) - nrow(sp_show)
  if (more_n > 0) y <- draw_para(sprintf("+ %d more taxa recorded", more_n), y, 9, PG$muted, 3)

  # Body-measurement profile (adults only). Weight + hindfoot are measured at
  # nearly every handling; tail/ear are too sparse for a clean table, so they're
  # left to the on-screen profile. Ranges are the robust 5th-95th percentile.
  mm <- tryCatch(species_measurements(d), error = function(e) NULL)
  if (!is.null(mm) && nrow(mm) > 0) {
    y <- draw_h4("Body measurements (adults)", y)
    mm_show <- utils::head(mm, 12)
    mcell <- function(med, lo, hi, n) if (is.na(med) || n < 3) "-" else
      sprintf("%s [%s-%s]  n=%s", med, lo, hi, format(n, big.mark = ","))
    mrows <- lapply(seq_len(nrow(mm_show)), function(i) {
      r <- mm_show[i, ]
      c(r$scientificName, mcell(r$w_med, r$w_lo, r$w_hi, r$w_n),
        mcell(r$hf_med, r$hf_lo, r$hf_hi, r$hf_n))
    })
    rh_m <- function() { new_page(2, label); 0.5 }
    y <- draw_table(c("Species", "Weight (g)", "Hindfoot (mm)"), mrows,
                    colx = c(0.00, 0.40, 0.72), yTop = y, faces = c(3, 1, 1), repeat_header = rh_m)
    y <- draw_para(paste("Adults only; median with the [5th-95th-percentile] range (a typical-adult envelope;",
      "extreme values that look like data-entry errors are excluded from it). Tail & ear lengths are sparse",
      "and shown in the app's Community profile."), y, 8, PG$muted)
  }

  y <- draw_h4("Population structure", y)
  y <- draw_para(sprintf("Sex ratio: %s (%s F, %s M of %s handled). Life stage: %s.",
    sex_ratio, fmt_int(cs$n_female), fmt_int(cs$n_male), fmt_int(n_handled), stage_txt), y, 9.5)
  y <- draw_h4("Breeding & phenology", y)
  y <- draw_para(repro_txt, y, 9.5, gapAfter = 0.04)
  y <- draw_para(paste("Reproductive condition is scored from field-collected fields and is most reliable",
    "for adults. These are counts of distinct individuals, not rates; a window spanning seasons mixes cohorts."),
    y, 8.5, PG$muted)
  # the methods block (and the data-source lines under it) needs ~2.4 in; a
  # site with many species fills page 2, so start a fresh page instead of
  # drawing past the footer
  if (y + 2.4 > PG$ch - 0.5) { new_page(2, label); y <- 0.5 }
  y <- draw_h4("Methods: detection-corrected abundance", y)
  p_txt <- if (!is.null(cc) && !is.null(cc$series) && nrow(cc$series) > 0 && !is.na(cc$mean_p))
    sprintf("~%.0f%% per-night capture probability of ear-tagged animals (Model M0), across %d of %d estimable bouts.",
            100 * cc$mean_p, cc$n_estimable, cc$n_bouts)
  else "not estimable here (single-night grids or too few within-bout recaptures - MNKA & CPUE are the right index for these)."
  y <- draw_para(paste("Detection:", p_txt,
    "Schnabel (>=3 nights) or Chapman (2) on within-bout recaptures of real ear tags; untagged captures count once as known alive,",
    "the dead leave the marked pool. N >= MNKA and needs >= 3 recaptures, else MNKA only. Bout limits: Poisson on recaptures",
    "(Krebs 1999); the monthly value is the mean per estimable grid. These are MNKA over N-hat for ear-tagged animals;",
    "Schnabel assumes equal catchability, so trap-happy desert sites read high, and untagged captures are counted as fully detected."),
    y, 9)
  # data source: the NEON citation and the last collection date, only when the
  # refresh bot wrote data/bundle_meta.json (nothing printed otherwise)
  cite <- neon_citation_text()
  thru <- neon_data_through()
  if (!is.null(cite) || !is.na(thru)) {
    y <- draw_h4("Data source", y)
    if (!is.na(thru)) y <- draw_para(sprintf("Data through %s.", format(thru, "%b %Y")), y, 9, gapAfter = 0.04)
    if (!is.null(cite)) y <- draw_para(cite, y, 8.5, PG$muted)
  }

  # ---------- PAGE 3 (notable + charts) ----------
  new_page(3, label, footer_full = TRUE); y <- 0.5
  if (!is.null(lb) && nrow(lb) > 0) {
    y <- draw_h4("Notable individuals", y)
    mc <- lb[which.max(lb$captures), ]
    nrows <- list(c("Most caught", as.character(mc$scientificName), paste0(fmt_int(mc$captures), " captures")))
    if (any(is.finite(lb$max_weight))) {
      hv <- lb[which.max(replace(lb$max_weight, !is.finite(lb$max_weight), -Inf)), ]
      nrows <- c(nrows, list(c("Heaviest", as.character(hv$scientificName), paste0(hv$max_weight, " g"))))
    }
    cp <- lb[!lb$tag_suspect & !is.na(lb$career_days), ]
    if (nrow(cp) > 0) { cr <- cp[which.max(cp$career_days), ]
      nrows <- c(nrows, list(c("Longest career", as.character(cr$scientificName),
                               paste0(fmt_int(cr$career_days), " d")))) }
    y <- draw_table(c("", "Species", "Value"), nrows, colx = c(0.00, 0.24, 0.66),
                    yTop = y, faces = c(2, 3, 1), repeat_header = function() { new_page(3, label, TRUE); 0.5 })
    y <- draw_para(paste("Career length excludes only records that can't be one animal (same tag at two plots in a day, or a span beyond any wild lifespan); genuine multi-year careers are kept."),
                   y, 8, PG$muted)
  }
  if (has_gg) {
    y <- embed_chart(chart_mnka(d, cs), y, 3.5)
    embed_chart(chart_species(d, cs), y, 3.0)
  } else {
    draw_para("(Charts require the ggplot2 package, which isn't available in this build.)", y, 9, PG$muted)
  }
  popViewport()

  # ---------- PAGE 4 (how this site was sampled) ----------
  draw_sampling_page(d, label)
  popViewport()
  invisible(file)
}

# The app's "How this site was sampled" view on paper: trap-nights and grids by
# year, measured from the records (effort_by_year(); a year below the effort
# floor in grey with an asterisk), then the site's dated notes from
# SAMPLING_NOTES with NEON's source. Leaves the page viewport pushed.
draw_sampling_page <- function(d, label, page_i = 4) {
  new_page(page_i, label); y <- 0.5
  y <- draw_h4("How this site was sampled", y)
  ey <- tryCatch(effort_by_year(d), error = function(e) NULL)
  if (is.null(ey) || !nrow(ey)) {
    return(invisible(draw_para("No trapped nights in this window.", y, 9, PG$muted)))
  }
  rows <- lapply(seq_len(nrow(ey)), function(i) c(
    paste0(ey$year[i], if (ey$thin[i]) " *" else ""),
    as.character(ey$months[i]), as.character(ey$grids[i]),
    fmt_int(ey$trap_nights[i]),
    if (is.na(ey$traps_per_night[i])) "-" else fmt_int(ey$traps_per_night[i])))
  y <- draw_table(c("Year", "Trapped months", "Grids", "Trap-nights", "Traps per grid-night"),
                  rows, colx = c(0.00, 0.16, 0.38, 0.52, 0.72), yTop = y,
                  repeat_header = function() { new_page(page_i, label); 0.5 },
                  row_cols = ifelse(ey$thin, PG$muted, PG$ink))
  if (any(ey$thin))
    y <- draw_para(sprintf("* Below the effort floor (fewer than %d trapped months or under %s trap-nights): shown, but left out of yearly trends and rankings.",
                           EFFORT_FLOOR_MONTHS, fmt_int(EFFORT_FLOOR_TN)), y, 8, PG$muted)
  y <- draw_para("A trap-night is one trap set for one night; a sprung or disturbed trap counts half. Traps per grid-night is the median number of traps set on a grid each night.",
                 y, 8, PG$muted, gapAfter = 0.16)
  site <- mode_chr(d$siteID)
  rng <- range(d$date, na.rm = TRUE)
  nt <- tryCatch(sampling_notes_for(site, from = rng[1], to = rng[2], breaks = site_grid_breaks(d)),
                 error = function(e) NULL)
  if (!is.null(nt) && nrow(nt)) {
    y <- draw_h4("Changes and gaps", y)
    when <- sampling_note_when(nt$start, nt$end, nt$kind)
    for (i in seq_len(nrow(nt))) {
      if (y > PG$ch - 0.8) { new_page(page_i, label); y <- 0.5 }
      y <- draw_para(sprintf("%s: %s", when[i], nt$text[i]), y, 9, gapAfter = 0.02)
      y <- draw_para(sprintf("Source: %s%s", nt$source_label[i],
                             if (!is.na(nt$source_url[i])) paste0(", ", nt$source_url[i]) else ""),
                     y, 7.5, PG$muted, gapAfter = 0.10)
    }
  }
  invisible(y)
}

# ---- two-site comparison report -------------------------------------------
# Side-by-side PDF for two sites: a winner-highlighted metric table, species
# overlap, top species per site, and (if ggplot2) composition charts on page 2.
render_compare_pdf <- function(file, dA, labelA, dB, labelB) {
  pack <- function(d) {
    sp_all <- species_summary(d); sp_lvl <- species_level_only(sp_all)
    cs <- community_stats(d)
    # counts per unit effort, on the precise trap-night sum (cs$trap_nights is rounded)
    tn <- sum(d$trap_effort, na.rm = TRUE)
    list(
    cs = cs, hn = hill_numbers(d),
    cpue = if (tn > 0) 100 * cs$total_captures / tn else NA_real_,
    ind_rate = if (tn > 0) 1000 * cs$individuals / tn else NA_real_,
    sp = utils::head(sp_all, 6),
    sp_counts = if (!is.null(sp_lvl) && nrow(sp_lvl)) sp_lvl$individuals[sp_lvl$individuals > 0] else numeric(0),
    all_sp = sort(unique(species_level_only(dplyr::filter(d, !is.na(.data$scientificName)))$scientificName)))
  }
  A <- pack(dA); B <- pack(dB)
  # same rules as the in-app compare panel: rarefied richness at the smaller
  # site's Individuals count, and no winner on raw richness when one site has
  # 2x or more the individuals
  ia <- A$cs$individuals; ib <- B$cs$individuals
  size_mismatch <- !is.finite(ia) || !is.finite(ib) || min(ia, ib) <= 0 || max(ia, ib) / min(ia, ib) >= 2
  n_rare <- suppressWarnings(min(ia, ib, sum(A$sp_counts), sum(B$sp_counts)))
  ra <- hurlbert_rarefy(A$sp_counts, n_rare); rb <- hurlbert_rarefy(B$sp_counts, n_rare)
  codeA <- sub("[ ].*$", "", labelA); codeB <- sub("[ ].*$", "", labelB)
  has_gg <- requireNamespace("ggplot2", quietly = TRUE)

  PDF_DEV(file, width = PG$w, height = PG$h, onefile = TRUE)
  on.exit(grDevices::dev.off(), add = TRUE)

  new_page(1, "")
  y <- 0.05
  grid.text(ascii("Two-site comparison"), x = unit(0, "npc"), y = gy(y),
            just = c("left", "top"), gp = gpar(fontsize = 20, fontface = "bold", col = PG$navy))
  y <- y + 0.36
  grid.text(ascii(sprintf("%s   vs   %s", labelA, labelB)), x = unit(0, "npc"), y = gy(y),
            just = c("left", "top"), gp = gpar(fontsize = 11, col = PG$muted))
  y <- y + 0.44

  cax <- 0.58; cbx <- 0.79
  grid.text("Metric", x = unit(0, "npc"), y = gy(y), just = c("left", "top"), gp = gpar(fontface = "bold", fontsize = 10, col = PG$navy))
  grid.text(ascii(codeA), x = unit(cax, "npc"), y = gy(y), just = c("left", "top"), gp = gpar(fontface = "bold", fontsize = 10, col = PG$navy))
  grid.text(ascii(codeB), x = unit(cbx, "npc"), y = gy(y), just = c("left", "top"), gp = gpar(fontface = "bold", fontsize = 10, col = PG$navy))
  grid.lines(x = unit(c(0, 1), "npc"), y = gy(y + 0.19), gp = gpar(col = PG$line, lwd = 1))
  y <- y + 0.30
  mrow <- function(lab, va, vb, fmt = function(x) format(round(x), big.mark = ","), higher = TRUE,
                   highlight = TRUE) {
    tie <- !highlight || is.na(va) || is.na(vb) || va == vb
    aw <- !tie && ((va > vb) == higher); bw <- !tie && !aw && !(va == vb)
    list(lab = lab, sa = fmt(va), sb = fmt(vb), fa = if (aw) 2 else 1, fb = if (bw) 2 else 1)
  }
  rows <- list(
    # raw counts mix how detectable animals are with how many there are (the PDF
    # carries no p-hat to gate on), so they are never bolded as a winner
    mrow("Captures", A$cs$total_captures, B$cs$total_captures, highlight = FALSE),
    mrow("Individuals (ear-tagged)", A$cs$individuals, B$cs$individuals, highlight = FALSE),
    # the same two counts per unit effort; still detection-dependent, so not bolded
    mrow("Captures per 100 trap-nights", A$cpue, B$cpue, highlight = FALSE,
         fmt = function(x) if (is.na(x)) "-" else format(round(x, 1), nsmall = 1)),
    mrow("Individuals per 1,000 trap-nights", A$ind_rate, B$ind_rate, highlight = FALSE,
         fmt = function(x) if (is.na(x)) "-" else format(round(x, 1), nsmall = 1)),
    mrow("Species (richness)", A$cs$species, B$cs$species, highlight = !size_mismatch),
    mrow(sprintf("Rarefied richness at n = %s", format(n_rare, big.mark = ",")), ra, rb,
         fmt = function(x) if (is.na(x)) "-" else format(round(x, 1), nsmall = 1)),
    mrow("Effective common species (Hill q1)", A$hn$q1, B$hn$q1, fmt = function(x) format(round(x, 1), nsmall = 1)),
    mrow("Evenness (0-1)", A$hn$even, B$hn$even, fmt = function(x) format(round(x, 2), nsmall = 2)),
    # depends on grid design and trap nights, so never bolded as a winner
    mrow("Recapture rate", A$cs$recap_rate, B$cs$recap_rate, fmt = function(x) paste0(round(x, 1), "%"),
         highlight = FALSE),
    mrow("Trap-nights (effort)", A$cs$trap_nights, B$cs$trap_nights, highlight = FALSE))
  for (i in seq_along(rows)) {
    r <- rows[[i]]
    if (i %% 2 == 0)
      grid.rect(x = unit(0, "npc"), y = gy(y), width = unit(1, "npc"), height = unit(0.22, "in"),
                just = c("left", "top"), gp = gpar(fill = PG$zebra, col = NA))
    grid.text(ascii(r$lab), x = unit(0, "npc"), y = gy(y + 0.02), just = c("left", "top"), gp = gpar(fontsize = 9.5))
    grid.text(ascii(r$sa), x = unit(cax, "npc"), y = gy(y + 0.02), just = c("left", "top"),
              gp = gpar(fontsize = 9.5, fontface = r$fa, col = if (r$fa == 2) PG$navy else PG$ink))
    grid.text(ascii(r$sb), x = unit(cbx, "npc"), y = gy(y + 0.02), just = c("left", "top"),
              gp = gpar(fontsize = 9.5, fontface = r$fb, col = if (r$fb == 2) PG$navy else PG$ink))
    y <- y + 0.24
  }
  y <- y + 0.05
  foot <- paste0("Higher value per row in bold navy, except captures, individuals, their rates per trap-night, trap-nights and recapture rate (never: they depend on detection, grid design and effort)",
    if (size_mismatch) " and raw richness (one site has 2x or more the individuals; read the rarefied row)",
    ". Diversity is Hill numbers over distinct ear-tagged individuals.")
  y <- draw_para(foot, y, 8, PG$muted, gapAfter = 0.2)

  shared <- intersect(A$all_sp, B$all_sp); onlyA <- setdiff(A$all_sp, B$all_sp); onlyB <- setdiff(B$all_sp, A$all_sp)
  y <- draw_h4("Species overlap", y)
  y <- draw_para(sprintf("%d species shared - %d only at %s - %d only at %s.",
                         length(shared), length(onlyA), codeA, length(onlyB), codeB), y, 9.5)
  y <- y + 0.12

  y <- draw_h4("Top species (by individuals)", y)
  grid.text(ascii(codeA), x = unit(0, "npc"), y = gy(y), just = c("left", "top"), gp = gpar(fontsize = 9.5, fontface = "bold", col = PG$navy))
  grid.text(ascii(codeB), x = unit(0.5, "npc"), y = gy(y), just = c("left", "top"), gp = gpar(fontsize = 9.5, fontface = "bold", col = PG$navy))
  y <- y + 0.24
  splist <- function(p, x0) {
    yy <- y
    for (i in seq_len(nrow(p$sp))) {
      grid.text(ascii(sprintf("%s  (%s ind)", p$sp$scientificName[i], format(p$sp$individuals[i], big.mark = ","))),
                x = unit(x0, "npc"), y = gy(yy), just = c("left", "top"), gp = gpar(fontsize = 9, fontface = 3))
      yy <- yy + 0.2
    }
    yy
  }
  y <- max(splist(A, 0.0), splist(B, 0.5)) + 0.1
  popViewport()

  if (has_gg) {
    new_page(2, sprintf("%s vs %s", codeA, codeB)); yy <- 0.5
    yy <- draw_h4(sprintf("Species composition - %s", codeA), yy)
    yy <- embed_chart(chart_species(dA, A$cs), yy, 3.2)
    yy <- draw_h4(sprintf("Species composition - %s", codeB), yy)
    embed_chart(chart_species(dB, B$cs), yy, 3.2)
    popViewport()
  }
  invisible(file)
}

# ---- shared rarefaction (compare panel and compare PDF) ---------------------
# Hurlbert (1971) rarefied richness E[S_n]: the expected number of species in a
# random draw of n individuals without replacement from per-species counts.
# E[S_n] = sum_i (1 - C(N - N_i, n) / C(N, n)); lchoose keeps large N stable.
# Returns NA when n is missing, < 1 or larger than the pooled count.
hurlbert_rarefy <- function(counts, n) {
  counts <- counts[is.finite(counts) & counts > 0]
  N <- sum(counts)
  if (!length(counts) || !is.finite(n) || n < 1 || n > N) return(NA_real_)
  n <- floor(n)
  sum(1 - exp(lchoose(N - counts, n) - lchoose(N, n)))
}

# ---- shared provenance helpers (PDF, footer, About, landing) ---------------
# Sourced into the global environment by global.R, so ui.R and server.R both
# see them. Each returns NULL when data/bundle_meta.json is absent, so nothing
# empty or "NA" ever renders.

# "NEON RELEASE-2026 · data through Sep 2026" (either half alone if the other
# is missing), or NULL.
neon_provenance_line <- function(meta = BUNDLE_META) {
  if (is.null(meta)) return(NULL)
  rel <- .meta_chr(meta, "release")
  thru <- neon_data_through(meta)
  parts <- c(if (!is.na(rel)) paste("NEON", rel),
             if (!is.na(thru)) paste("data through", format(thru, "%b %Y")))
  if (!length(parts)) NULL else paste(parts, collapse = " \u00B7 ")
}

# The citation as HTML: the DOI and the CC BY 4.0 licence become links; every
# other character is escaped. NULL without metadata.
neon_citation_tag <- function(meta = BUNDLE_META, class = "neon-citation") {
  txt <- neon_citation_text(meta)
  if (is.null(txt)) return(NULL)
  doi <- .meta_chr(meta, "doi")
  doi_href <- if (grepl("^https?://", doi)) doi else paste0("https://doi.org/", sub("^doi:\\s*", "", doi))
  lic <- "CC BY 4.0"
  esc <- function(x) htmltools::htmlEscape(x)
  link <- function(href, label) sprintf("<a href=\"%s\" target=\"_blank\" rel=\"noopener\">%s</a>",
                                        esc(href), esc(label))
  lic_link <- function(x) gsub(esc(lic), link("https://creativecommons.org/licenses/by/4.0/", lic),
                               esc(x), fixed = TRUE)
  at <- regexpr(doi, txt, fixed = TRUE)
  html <- if (at > 0)
    paste0(lic_link(substr(txt, 1, at - 1)), link(doi_href, doi),
           lic_link(substr(txt, at + nchar(doi), nchar(txt))))
  else lic_link(txt)
  htmltools::tags$p(class = class, htmltools::HTML(html))
}
