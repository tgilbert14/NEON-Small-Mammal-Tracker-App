#!/usr/bin/env Rscript

# Server contract tests (shiny::testServer, no browser, no network). Covers the
# site-picker cascade (contract B), the site-code allowlist, clearing the
# Track-an-individual picker, and the SRER startup default. Run from the
# repository root: `Rscript --vanilla scripts/test_server.R`.

args <- commandArgs(trailingOnly = FALSE)
file_arg <- sub("^--file=", "", args[grepl("^--file=", args)])
root <- if (length(file_arg)) normalizePath(file.path(dirname(file_arg), "..")) else
  normalizePath(".")
setwd(root)
Sys.setenv(SMT_LIVE = "0")
suppressPackageStartupMessages(source("global.R"))

# Record what the server sends to the select inputs. server.R calls these
# unqualified, so a global wrapper sees every call and still forwards it.
sent <- new.env()
sent$select <- list()
updateSelectInput <- function(session, inputId, label = NULL, choices = NULL, selected = NULL) {
  sent$select[[length(sent$select) + 1L]] <- list(id = inputId, choices = choices, selected = selected)
  shiny::updateSelectInput(session, inputId, label = label, choices = choices, selected = selected)
}
last_selected <- function(id) {
  hits <- Filter(function(m) identical(m$id, id) && !is.null(m$selected), sent$select)
  if (length(hits)) hits[[length(hits)]]$selected else NULL
}
# Notifications: capture the text so the allowlist message can be checked.
notes <- new.env(); notes$text <- character(0)
showNotification <- function(ui, ...) {
  notes$text <- c(notes$text, paste(as.character(ui), collapse = ""))
  invisible("id")
}
# Modals: keep the last one shown so a modal's content can be checked.
modals <- new.env(); modals$last <- NULL
showModal <- function(ui = NULL, session = shiny::getDefaultReactiveDomain()) {
  modals$last <- paste(as.character(ui), collapse = "")
  shiny::showModal(ui, session = session)
}

source("server.R")
# ui.R helpers (footer suite directory and provenance) are checked directly
ui_env <- new.env()
suppressPackageStartupMessages(sys.source("ui.R", envir = ui_env))
html_of <- function(x) paste(as.character(x), collapse = "")
TEST_META <- list(product = "DP1.10072.001", release = "RELEASE-2099",
                  doi = "https://doi.org/10.48443/test-0000", data_through = "2099-09-30")

passed <- 0L
check <- function(ok, label) {
  if (!isTRUE(ok)) stop(sprintf("FAIL: %s", label), call. = FALSE)
  passed <<- passed + 1L
  cat(sprintf("PASS %02d: %s\n", passed, label))
}

idx <- SITE_INDEX
wa <- sort(idx$site[idx$state %in% "WA"])
stopifnot(length(wa) >= 2)

shiny::testServer(server, {
  # (d) startup: the state select defaults to Arizona, so SRER is the default site
  check(identical(last_selected("stateSel"), "AZ"), "startup selects AZ (SRER default)")
  session$setInputs(stateSel = "AZ")
  check(identical(last_selected("site"), "SRER"), "AZ cascade selects SRER")

  # (a) contract B: a site in another state goes through rv$pendingSite ...
  session$setInputs(siteExplore = wa[2])
  check(identical(rv$pendingSite, wa[2]), sprintf("cross-state pick (%s) parks the site as pending", wa[2]))
  check(identical(last_selected("stateSel"), "WA"), "cross-state pick moves the state select to WA")
  # a late, unrelated state event must not drop the pending site
  session$setInputs(stateSel = "NM")
  check(identical(rv$pendingSite, wa[2]), "an unrelated state event keeps the pending site")
  session$setInputs(stateSel = "WA")
  check(is.null(rv$pendingSite), "the WA state event consumes the pending site")
  check(identical(last_selected("site"), wa[2]),
        sprintf("deep link to a non-first site lands on %s, not %s", wa[2], wa[1]))
  check(!is.null(rv$data) && identical(mode_chr(rv$data$siteID), wa[2]), "the cross-state site loaded")

  # ... and a second site in the SAME state sets the site select directly
  session$setInputs(siteExplore = wa[1])
  check(is.null(rv$pendingSite), "same-state pick leaves no pending site")
  check(identical(last_selected("site"), wa[1]), sprintf("same-state pick selects %s in the site select", wa[1]))
  check(identical(mode_chr(rv$data$siteID), wa[1]), "the same-state site loaded")

  # the label (report card, exports) carries the loaded data's own span
  span <- fmt_range(safe_date_min(rv$data$date), safe_date_max(rv$data$date))
  check(endsWith(rv$label, span) && identical(rv$site_name, site_label(wa[1])),
        "the label ends with the loaded data span, the hero name is the site alone")
  check(grepl(gsub("[^A-Za-z0-9]+", "-", format(safe_date_max(rv$data$date), "%b %Y")),
              export_slug(), fixed = TRUE), "export filenames carry the data span")
  pop <- as.character(site_popup_html(SITE_INDEX[SITE_INDEX$site == "SRER", , drop = FALSE]))
  check(!grepl("onclick", pop, fixed = TRUE) && grepl("data-smt-value='SRER'", pop, fixed = TRUE),
        "the site popup carries its payload in data attributes, not onclick")

  # item 1: the species banner's denominator is the Individuals card, and the
  # named species is a species-level row (never a genus-only "sp.")
  ban <- html_of(output$speciesBarInsight$html)
  tot <- community_stats(rv$data, rv$lb)$individuals
  check(grepl(sprintf(" of %s)", fmt_int(tot)), ban, fixed = TRUE),
        "species banner share is out of the Individuals card count")
  named <- sub("^.*<i>([^<]+)</i>.*$", "\\1", ban)
  check(nrow(species_level_only(data.frame(scientificName = named))) == 1,
        sprintf("species banner names a species-level row (%s)", named))

  # item 8: About renders cleanly without bundle metadata, and shows the
  # citation with a linked DOI when it is present
  meta_now <- BUNDLE_META
  assign("BUNDLE_META", NULL, envir = globalenv())
  about0 <- html_of(neon_citation_tag())
  assign("BUNDLE_META", meta_now, envir = globalenv())
  check(!grepl("neon-citation", about0, fixed = TRUE) && !grepl(">NA<", about0, fixed = TRUE),
        "without BUNDLE_META the citation renders nothing and no NA")
  aboutp <- html_of(output$aboutPanel$html)
  check(!grepl(">NA<", aboutp, fixed = TRUE) &&
          (is.null(meta_now) || grepl("10.48443", aboutp, fixed = TRUE)),
        "About shows the citation when the bundle metadata is present, and never NA")
  old_meta <- BUNDLE_META
  assign("BUNDLE_META", TEST_META, envir = globalenv())
  about1 <- html_of(neon_citation_tag())
  assign("BUNDLE_META", old_meta, envir = globalenv())
  check(grepl('href="https://doi.org/10.48443/test-0000"', about1, fixed = TRUE) &&
          grepl("RELEASE-2099", about1, fixed = TRUE), "with BUNDLE_META the citation links the DOI")

  # (c) clearing the Track-an-individual picker returns the dossier to its prompt
  tag <- rv$lb$tagID[1]
  session$setInputs(indiv = tag)
  check(identical(rv$tag, tag), "picking an individual sets the tag")
  session$setInputs(indiv = "")
  check(is.null(rv$tag), "clearing the picker sets the tag to NULL")

  # (c2) a pick made in code after an earlier pick (a Size Lab QC chip, a QC
  # drill): the picker reloads its options, echoing "" and then the tag, and
  # neither echo may undo the pick. The last animal sits past the 1000 options
  # the browser holds, where the old `selected =` update cleared the card.
  first <- rv$lb$tagID[1]; far <- rv$lb$tagID[nrow(rv$lb)]
  session$setInputs(indiv = first)
  session$setInputs(qcCardRequest = far)
  check(identical(rv$tag, far), "a QC chip pick selects that animal")
  session$setInputs(indiv = "")
  check(identical(rv$tag, far), "the picker's reload echo (empty) keeps the chip's animal")
  session$setInputs(indiv = far)
  check(identical(rv$tag, far), "the picker's tag echo keeps the chip's animal")
  session$setInputs(indiv = "")
  check(is.null(rv$tag), "a later clear by the user still resets the tag")

  # (b) allowlist: refused codes load nothing and say so
  before <- mode_chr(rv$data$siteID)
  for (bad in c("../site_index", "srer", "ZZZZ")) {
    n0 <- length(notes$text)
    session$setInputs(siteExplore = bad)
    check(identical(mode_chr(rv$data$siteID), before), sprintf("'%s' is refused without loading", bad))
    check(length(notes$text) > n0 && grepl("No NEON site called", notes$text[length(notes$text)], fixed = TRUE),
          sprintf("'%s' shows the no-such-site notice", bad))
  }
  session$setInputs(siteExplore = "<b>x</b>")
  check(grepl("&lt;b&gt;", notes$text[length(notes$text)], fixed = TRUE), "markup in a refused code is escaped")

  # ---- phase B: load SRER (cross-state: the AZ state event consumes it) ----
  session$setInputs(siteExplore = "SRER")
  session$setInputs(stateSel = "AZ")
  check(identical(mode_chr(rv$data$siteID), "SRER"), "SRER loaded for the phase B checks")

  # item B1: the climate driver card names the driver stated for the site's
  # setting (R/climate.R), not the best of a search. Santa Rita is a monsoon
  # desert: July to September rain the year before, never spring temperature.
  sea <- html_of(output$climateDriver$html)
  ct <- clim_test(); ln <- clim_lines()
  check(identical(ct$setting$setting, "monsoon_desert") &&
          identical(ct$links$driver[ct$links$role == "lead"], "precip_monsoon") &&
          identical(ct$links$lag[ct$links$role == "lead"], 1L),
        "Santa Rita's stated main driver is July to September rain, the year before")
  check(grepl("Expected main driver: July to September rain, the year before", sea, fixed = TRUE) &&
          grepl("Monsoon desert", sea, fixed = TRUE),
        "the Santa Rita card leads with the monsoon setting and the monsoon driver")
  check(!grepl("temperature", sea, ignore.case = TRUE), "temperature is not on Santa Rita's main card")
  check(!grepl("drives|causes|explains", sea), "the card never says drives, causes or explains")
  check(all(ct$links$tier[ct$links$role != "lead"] %in% c("too_few", "no_clear_link", "opposite", "suggestive")),
        "a second or explored driver can never read as supported")
  srer_feed <- CLIM_FEED[CLIM_FEED$site == "SRER", ]
  check(!any(srer_feed$year[srer_feed$thin] %in% as.integer(strsplit(ct$links$years[1], ",")[[1]])),
        "thin years are not among the years the driver test uses")
  # a forest site states no weather driver; a site with under 6 pairs shows no r
  fy <- function(s) { f <- CLIM_FEED[CLIM_FEED$site == s & !CLIM_FEED$thin & is.finite(CLIM_FEED$value), c("year", "value")]
    climate_card_lines(climate_driver_test(CLIM, s, "mammal_cpue", f, explore = CLIM_EXPLORE), "Catch rate", "small mammals") }
  harv <- fy("HARV"); soap <- fy("SOAP")
  check(identical(harv$tier, "none") && grepl("No weather driver is stated", harv$driver, fixed = TRUE),
        "Harvard Forest's card states no weather driver")
  check(identical(soap$tier, "too_few") && !grepl("r = ", paste(soap$driver, soap$caveat), fixed = TRUE) &&
          grepl("^[0-9] of 6 year-pairs so far\\.$", soap$caveat),
        "a site with under 6 year-pairs shows no correlation")

  # item B2: the driver gate is p < ENV_P_GATE, and the detection auto-overlay
  # obeys it. The gate is 0.05 on the exact circular-shift p (2026-12-15,
  # docs/audit-fixes/2026-12-15-env-null-calibration.md); it was 0.02 on the
  # p drawn from 500 random shifts.
  check(identical(ENV_P_GATE, 0.05), "monthly driver gate is p < 0.05 on the exact shift p (calibrated)")
  pv <- env_pval()
  ov <- detect_overlay()
  if (is.null(pv) || !is.finite(pv$p) || pv$p >= ENV_P_GATE) {
    check(is.null(ov), sprintf("no auto overlay when the dredge p (%s) is not below %s",
                               if (is.null(pv)) "NA" else format(round(pv$p, 3)), ENV_P_GATE))
  } else {
    check(isTRUE(ov$auto), sprintf("auto overlay present when the dredge p is below %s", ENV_P_GATE))
  }
  en <- html_of(output$envCorrNote$html)
  if (!is.null(pv) && is.finite(pv$p) && pv$p >= ENV_P_GATE)
    check(grepl("Apparent", en, fixed = TRUE), sprintf("a driver at p >= %s reads as Apparent", ENV_P_GATE))
  # the card prints the p to three decimals (fails on 2dcc9e3: "p = 0.67")
  check(!is.null(pv) && is.finite(pv$p) &&
          grepl(sprintf("p%s=%s%.3f</b> (best of %d", intToUtf8(160L), intToUtf8(160L), pv$p, pv$n_search), en, fixed = TRUE),
        sprintf("the scan card prints the p to three decimals (p = %.3f at SRER)", if (is.null(pv)) NA else pv$p))

  # item B4: the three QC downloads write non-empty CSVs at SRER
  csv_rows <- function(path) nrow(utils::read.csv(path, stringsAsFactors = FALSE))
  check(csv_rows(output$dlQcReportCsv) > 0, "QC report CSV is non-empty at SRER")
  sp_flag <- NULL
  for (sp in unique(species_level_only(rv$data)$scientificName)) {
    fc <- flagged_measure_captures(rv$data, sp, "weight")
    if (!is.null(fc) && nrow(fc)) { sp_flag <- sp; n_fc <- nrow(fc); break }
  }
  check(!is.null(sp_flag), "SRER has a species with a flagged weight")
  session$setInputs(showOutliers = paste0(sp_flag, "||weight"))
  check(csv_rows(output$dlOutliersCsv) == n_fc, sprintf("outlier CSV writes exactly the %d rows shown", n_fc))
  session$setInputs(showMovers = 1)
  check(csv_rows(output$dlMoversCsv) == nrow(inspect_rows$movers) && nrow(inspect_rows$movers) > 0,
        "movers CSV writes exactly the rows shown")
  session$setInputs(indiv = rv$lb$tagID[1])
  qh <- utils::read.csv(output$qcHistoryCsv, stringsAsFactors = FALSE)
  check(nrow(qh) > 0 && "qc_flags" %in% names(qh), "QC history CSV carries a qc_flags column")

  # item B5: MNKA lines break across gaps and edge months are hollow
  mj <- paste(as.character(output$mnkaPlot), collapse = "")
  mn_s <- mnka_series(rv$data)
  check(nrow(insert_gap_breaks(mn_s, 2L)) > nrow(mn_s) && grepl("null", mj, fixed = TRUE),
        "MNKA lines carry gap-break rows (null y) so seasonal gaps are not bridged")
  check(!any(mn_s$edge) || grepl("circle-open", mj, fixed = TRUE),
        "edge months draw as hollow markers")
  check(!any(mn_s$edge) || grepl("edge month: MNKA is biased low here", mj, fixed = TRUE),
        "edge-month hover says MNKA is biased low")

  # ---- 2026-12-04 sampling effort (effort audit D1-D7) ----------------------
  # D2: SRER's grid change is marked on the MNKA, captures-over-time and
  # detection charts; D1: captures over time is a rate per 100 trap-nights
  check(grepl("49 traps from May 2017", mj, fixed = TRUE),
        "MNKA chart marks SRER's grid change (49 traps from May 2017)")
  tj <- paste(as.character(output$plotTrend), collapse = "")
  check(grepl("captures per 100 trap-nights", tj, fixed = TRUE) &&
          grepl("in %s trap-nights", gsub("[0-9,]+", "%s", tj), fixed = TRUE) &&
          grepl("49 traps from May 2017", tj, fixed = TRUE),
        "captures over time: per 100 trap-nights on the axis, raw captures and trap-nights in the hover, the grid change marked")
  dj <- paste(as.character(output$detectPlot), collapse = "")
  check(grepl("49 traps from May 2017", dj, fixed = TRUE),
        "detection chart marks the grid change")
  check(any(detect_cc()$series$grid_break), "the detection series breaks at the grid change")
  check(grepl('"fill":"toself"', dj, fixed = TRUE) && !grepl('"fill":"tonexty"', dj, fixed = TRUE),
        "the 95% band is one closed polygon per unbroken run, never bridged across a break")

  # the one "How this site was sampled" view: yearly effort and dated notes
  session$setInputs(samplingHow = "||0.1")
  hw <- modals$last %||% ""
  check(grepl("How SRER was sampled", hw, fixed = TRUE) && grepl("Trap-nights", hw, fixed = TRUE) &&
          grepl("SRER grids cut from 100 traps", hw, fixed = TRUE) &&
          grepl("2020*", hw, fixed = TRUE) && grepl("below the effort floor", hw, fixed = TRUE),
        "the sampling view lists yearly effort, greys 2020 with its reason and carries SRER's notes")

  # D5: the monthly-series CSV leads with MNKA per trapped grid and carries
  # effort, the rate and the sampling note beside every count
  sc_csv <- utils::read.csv(output$dlSeriesCsv, stringsAsFactors = FALSE)
  check(all(c("mnka_per_grid", "mnka_sum_plots", "n_plots", "captures", "trap_nights",
              "cpue_per100tn", "traps_per_grid_night", "sampling_note") %in% names(sc_csv)) &&
          !"mnka" %in% names(sc_csv) &&
          sc_csv$mnka_per_grid[sc_csv$ym == "2016-09"] == 52 &&
          sc_csv$mnka_sum_plots[sc_csv$ym == "2016-09"] == 416 &&
          grepl("49 traps from May 2017", sc_csv$sampling_note[sc_csv$ym == "2017-05"], fixed = TRUE),
        "series CSV: MNKA per grid (Sept 2016: 416 over 8 plots = 52), effort, rate and the May 2017 note")

  # D3: Compare carries both rates and N-hat on one grid design
  pk <- compare_pack("SRER"); ph <- compare_pack("HARV")
  check(pk$nhat_pm == 40 && identical(format(pk$nhat_from, "%Y-%m"), "2017-05") &&
          round(pk$cpue, 1) == 41.6 && round(ph$cpue, 1) == 18.8 &&
          round(pk$ind_rate, 1) == 148.7 && round(ph$ind_rate, 1) == 69.2 && is.na(ph$nhat_from),
        "compare: SRER N-hat 40 from May 2017; 41.6 vs 18.8 captures per 100 and 148.7 vs 69.2 individuals per 1,000 trap-nights")

  # D4: search ranks by individuals per 1,000 trap-nights, peak MNKA per grid;
  # the range summary names the top site by that rate
  session$setInputs(searchTaxon = "Dipodomys merriami")
  sr <- search_taxon_rows()
  check(identical(sr$site[1], "SRER") && round(sr$mnka_per_grid[1], 1) == 30.3 &&
          all(diff(sr$ind_per_1k_tn) <= 0),
        "search: D. merriami sorted by individuals per 1,000 trap-nights, SRER peak 30.3 per grid")
  session$setInputs(rangeSpecies = "Peromyscus maniculatus")
  rs_html <- html_of(output$rangeSummary$html)
  check(grepl("highest rate at <b>KONA</b>", rs_html, fixed = TRUE) && grepl("41.3", rs_html, fixed = TRUE),
        "range summary: P. maniculatus highest rate at KONA (41.3 per 1,000 trap-nights), not ONAQ by raw count")

  # ---- 2026-12-15: a picked driver reads its own p ---------------------------
  # STEI's top driver is green-up (p 0.025, no shift reaches it). Air
  # temperature, picked, gets its own p from the same shifts: the shifts whose
  # best |r| over the whole search reaches its r at the lag its card shows. Its
  # card prints that p, and the word and the faded rail follow it; the auto
  # overlay and the ranking caption keep the top driver's p. The picked-card
  # check fails on 4724d1d, which printed green-up's p on every pick.
  nb <- intToUtf8(160L)
  session$setInputs(siteExplore = "STEI")
  session$setInputs(stateSel = "WI")
  check(identical(mode_chr(rv$data$siteID), "STEI"), "STEI loaded for the picked-driver checks")
  pv_top <- env_pval()
  en_def <- html_of(output$envCorrNote$html)
  check(!is.null(pv_top) && identical(pv_top$layer, "greenup") && is.finite(pv_top$p) && pv_top$p < ENV_P_GATE &&
          grepl(sprintf("p%s=%s%.3f</b>", nb, nb, pv_top$p), en_def, fixed = TRUE) &&
          grepl(">Strong<", en_def, fixed = TRUE),
        sprintf("STEI default card: green-up, Strong, p = %.3f (the top driver's p)", if (is.null(pv_top)) NA else pv_top$p))
  session$setInputs(envLayer = "temp")
  sc_t <- env_corr_scan(rv$data, rv$env, "temp")
  dp_t <- if (exists("env_driver_pvalue", mode = "function")) env_driver_pvalue(pv_top, "temp", sc_t$lag) else NULL
  en_t <- html_of(output$envCorrNote$html)
  hand_t <- if (is.null(dp_t)) NA_real_ else
    (sum(pv_top$shift_best >= abs(dp_t$r_obs) - 1e-9, na.rm = TRUE) + 1) / (pv_top$n_shifts + 1)
  word_t <- if (!is.null(dp_t) && dp_t$p < ENV_P_GATE) ">Moderate<" else ">Apparent<"
  check(!is.null(dp_t) && identical(dp_t$p, hand_t) && dp_t$p > pv_top$p &&
          identical(round(dp_t$r_obs, 2), sc_t$r) &&
          grepl(sprintf("p%s=%s%.3f</b>", nb, nb, dp_t$p), en_t, fixed = TRUE) &&
          !grepl(sprintf("p%s=%s%.3f</b>", nb, nb, pv_top$p), en_t, fixed = TRUE) &&
          grepl(word_t, en_t, fixed = TRUE) && (dp_t$p < ENV_P_GATE || grepl("rail-weak", en_t, fixed = TRUE)),
        sprintf("STEI, air temperature picked (r %+.2f, lag %d): the card prints its own p = %s, not green-up's %.3f, and reads %s",
                sc_t$r, sc_t$lag, if (is.null(dp_t)) "none" else sprintf("%.3f", dp_t$p), pv_top$p, gsub("[<>]", "", word_t)))
  rj <- paste(as.character(output$envDriverRank), collapse = "")
  check(grepl(sprintf("top bar shuffle-null p = %.3f", pv_top$p), rj, fixed = TRUE),
        sprintf("with a driver picked, the ranking caption keeps the top bar's p = %.3f", pv_top$p))
  session$setInputs(envLayer = "none")
  ov_s <- detect_overlay()
  check(isTRUE(ov_s$auto) && identical(ov_s$layer, "greenup"),
        "STEI auto overlay: green-up, on the top driver's p")
})

# item 4: Hurlbert rarefaction on a small fixture
check(isTRUE(all.equal(hurlbert_rarefy(c(2, 1), 2), 1 + 2 / 3)), "E[S_2] of (2, 1) is 5/3")
check(isTRUE(all.equal(hurlbert_rarefy(c(5, 3, 2), 10), 3)), "rarefying to the full count returns raw richness")
check(isTRUE(all.equal(hurlbert_rarefy(c(5, 3, 2), 1), 1)), "a draw of one individual holds one species")
check(is.na(hurlbert_rarefy(c(5, 3, 2), 11)) && is.na(hurlbert_rarefy(numeric(0), 1)),
      "n above the pooled count, or no counts, is NA")

# item 7: footer suite directory lists all ten apps, the current one unlinked
nav <- html_of(ui_env$suite_directory_nav())
self <- SUITE_APPS[SUITE_APPS$is_self, ]
check(lengths(regmatches(nav, gregexpr("<li>", nav, fixed = TRUE))) == 10, "footer lists ten suite apps")
check(lengths(regmatches(nav, gregexpr("<a ", nav, fixed = TRUE))) == 9 &&
        grepl('aria-current="page"', nav, fixed = TRUE) &&
        !grepl(self$cover_url, nav, fixed = TRUE), "the current app is marked, not linked")
check(grepl('aria-label="NEON Explorer Suite directory"', nav, fixed = TRUE) &&
        grepl("NEON Cross-Product Response Atlas", nav, fixed = TRUE), "footer nav is named and uses the Atlas name")

# item 8: footer and landing line with and without bundle metadata
f0 <- html_of(ui_env$footer_provenance(NULL))
f1 <- html_of(ui_env$footer_provenance(TEST_META))
check(!grepl("ddl-footer-cite", f0, fixed = TRUE) && !grepl("NA", gsub("NEON|NSF", "", f0)) &&
        grepl("CC BY 4.0", f0, fixed = TRUE), "footer without BUNDLE_META: licence line only, no NA")
check(grepl("ddl-footer-cite", f1, fixed = TRUE) && grepl("10.48443/test-0000</a>", f1, fixed = TRUE),
      "footer with BUNDLE_META: citation with the DOI linked")
check(is.null(neon_provenance_line(NULL)) &&
        identical(neon_provenance_line(TEST_META), "NEON RELEASE-2099 \u00B7 data through Sep 2099"),
      "landing line reads NEON <release> \u00B7 data through <Mon YYYY>, NULL without metadata")

cat(sprintf("\nAll %d server contract tests passed.\n", passed))
