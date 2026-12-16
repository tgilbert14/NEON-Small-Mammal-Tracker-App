#!/usr/bin/env Rscript

# Tests for the shared climate layer, version 2026-12-4: R/climate.R, data/driver_priors.csv,
# data/climate.rds, data/climate_aquatic.rds and data/aquatic_settings.csv.
# No network. Runs from anywhere: Rscript --vanilla climate-v4/tests/test_climate.R
#
# The checks that need tests/fixtures/ (the six live apps' frozen answers from 2026-12-1, 2026-12-2,
# 2026-12-3 and this release, every app's and the Atlas's answers under 2026-12-3 and this release,
# the 2026-12-1, 2026-12-2 and 2026-12-3 layers and tables, and Plant Diversity's survey functions)
# and the byte-level release claims run in the staging folder only. Copied into an app as
# scripts/test_climate.R, the file runs everything else with the weather files that app ships
# (data/climate.rds, data/climate_aquatic.rds or both) and says which parts it skipped. Each app's
# ci/test.sh also calls climate_ci_check() with its own kinds, responses and manifest (see SYNC.md
# in the staging folder). The file pins R/climate.R by content (LAYER_MD5 below): a copy of the
# layer that differs from the release by more than line endings fails here.

args <- commandArgs(trailingOnly = FALSE)
file_arg <- sub("^--file=", "", args[grepl("^--file=", args)])
root <- if (length(file_arg)) normalizePath(file.path(dirname(file_arg), "..")) else normalizePath(".")
source(file.path(root, "R", "climate.R"))
fixtures <- file.path(root, "tests", "fixtures")
STAGING <- file.exists(file.path(fixtures, "golden_2026-12-4.rds"))
data_dir <- file.path(root, "data")
HAS_TERRESTRIAL <- file.exists(file.path(data_dir, "climate.rds"))
HAS_AQUATIC <- file.exists(file.path(data_dir, "climate_aquatic.rds"))
if (!HAS_TERRESTRIAL && !HAS_AQUATIC) stop("FAIL: this copy has neither data/climate.rds nor data/climate_aquatic.rds", call. = FALSE)
WFILE <- c(terrestrial = "climate.rds", aquatic = "climate_aquatic.rds")
KINDS <- names(WFILE)[c(HAS_TERRESTRIAL, HAS_AQUATIC)]
K1 <- KINDS[1]; K2 <- setdiff(names(WFILE), K1)

passed <- 0L; skipped <- character(0)
check <- function(ok, label) {
  if (!isTRUE(ok)) stop(sprintf("FAIL: %s", label), call. = FALSE)
  passed <<- passed + 1L
  cat(sprintf("PASS %02d: %s\n", passed, label))
}
skip <- function(label) { skipped <<- c(skipped, label); cat(sprintf("SKIP: %s\n", label)) }
errmsg <- function(expr) tryCatch({ force(expr); "" }, error = function(e) conditionMessage(e))

# Every card line and link table made below is kept, so the wording and "no r under six" checks
# at the end cover all of them.
ALL_LINES <- character(0); ALL_LINKS <- list()
run <- function(...) {
  t <- climate_driver_test(...)
  if (!is.null(t$links)) ALL_LINKS[[length(ALL_LINKS) + 1L]] <<- t$links
  t
}
card <- function(t, ...) {
  ln <- climate_card_lines(t, ...)
  ALL_LINES <<- c(ALL_LINES, unlist(ln[setdiff(names(ln), "tier")]))
  ln
}

# ---- the release ------------------------------------------------------------------------------
# R/climate.R by content, line endings aside (.clim_text_md5): re-pinned with every release, so an
# app's copy of the layer that was edited, or copied from another release, fails here first.
LAYER_MD5 <- "846fe21e1f6d1747f0d8a24e6c3075b3"
check(identical(.clim_text_md5(file.path(root, "R", "climate.R")), LAYER_MD5) && identical(CLIMATE_PRIORS_VERSION, "2026-12-4"),
      sprintf("R/climate.R is the 2026-12-4 release (md5 %s, line endings aside); if this fails, copy R/climate.R again from the staging folder", substr(LAYER_MD5, 1, 8)))

# ---- setting rules ---------------------------------------------------------------------------
nrm <- function(...) {
  base <- list(t_warm = 22, t_cold = -3, months_frozen = 2L, aridity = 1.2, share_jas = 0.30,
               share_oct_mar = 0.45, share_apr_sep = 0.55, precip_oct_may_mm = 500)
  x <- utils::modifyList(base, list(...)); as.data.frame(x)
}
rule <- function(...) .clim_setting_rule(nrm(...))[1]
check(rule() == "temperate_forest" && rule(aridity = 0.7) == "grassland_savanna" &&
        rule(aridity = 0.2, share_jas = 0.5) == "monsoon_desert" &&
        rule(aridity = 0.3, share_jas = 0.2, share_oct_mar = 0.55) == "cold_desert" &&
        rule(aridity = 0.4, share_jas = 0.01, share_oct_mar = 0.85, t_cold = 8) == "mediterranean" &&
        rule(aridity = 2.5, share_jas = 0.06, share_oct_mar = 0.75, t_cold = 3) == "maritime_forest" &&
        rule(t_cold = 10, aridity = 1.0) == "southeast_warm_humid" &&
        rule(months_frozen = 5L, t_warm = 15, t_cold = -6) == "montane_snowfed" &&
        rule(t_warm = 26, t_cold = 23, aridity = 0.5) == "tropical_dry" &&
        rule(t_warm = 17, t_cold = 14, aridity = 3) == "tropical_wet",
      "each terrestrial rule assigns its setting")
check(rule(months_frozen = 8L, t_warm = 5, t_cold = -25, aridity = 0.64, share_oct_mar = 0.3) == "cold_snowbound",
      "a site frozen for most of the year is cold before it is dry")
check(rule(aridity = 0.33, share_jas = 0.33, share_oct_mar = 0.23) == "grassland_savanna",
      "a semi-arid site with neither a summer nor a winter rain season is grassland, not desert")

anrm <- function(...) {
  base <- list(site = "TEST", waterbody = "wadeable stream", t_warm = 22, t_cold = -3, months_frozen = 2L, aridity = 1.2,
               share_jas = 0.30, share_oct_mar = 0.45, snow_ratio = 0.02, wettest3 = "May to Jul")
  as.data.frame(utils::modifyList(base, list(...)), stringsAsFactors = FALSE)
}
arule <- function(...) .clim_aquatic_setting_rule(anrm(...))[1]
check(arule(waterbody = "large river", months_frozen = 9L) == "aq_large_river" &&
        arule(waterbody = "lake", months_frozen = 8L) == "aq_arctic_lake" &&
        arule(waterbody = "lake", months_frozen = 5L, aridity = 0.68) == "aq_prairie_lake" &&
        arule(waterbody = "lake", months_frozen = 5L, aridity = 1.2) == "aq_icecovered_lake" &&
        arule(waterbody = "lake", months_frozen = 0L, aridity = 0.94, t_cold = 13) == "aq_warm_lake" &&
        arule(t_warm = 27, t_cold = 24, aridity = 1.1) == "aq_tropical_stream" &&
        arule(months_frozen = 7L, snow_ratio = 0.3) == "aq_arctic_stream" &&
        arule(snow_ratio = 0.20) == "aq_snowmelt_stream" &&
        arule(aridity = 0.21, t_cold = 10.4, share_oct_mar = 0.68, share_jas = 0.25) == "aq_desert_stream" &&
        arule(aridity = 0.38, t_cold = -1.3, share_oct_mar = 0.21) == "aq_dryland_stream" &&
        arule(aridity = 2.4, share_oct_mar = 0.75, share_jas = 0.05) == "aq_maritime_stream" &&
        arule(aridity = 0.7, share_oct_mar = 0.84, share_jas = 0.01) == "aq_winter_wet_stream" &&
        arule(aridity = 0.81, share_oct_mar = 0.60) == "aq_mountain_dry_stream" &&
        arule(aridity = 0.81, share_oct_mar = 0.26) == "aq_plains_stream" &&
        arule(aridity = 1.09, t_cold = 7.2) == "aq_southeast_stream" &&
        arule(aridity = 1.4, t_cold = 2.5) == "aq_humid_stream",
      "each aquatic rule assigns its setting, waterbody type first")
check(arule(aridity = 0.21, t_cold = 10.4, share_oct_mar = 0.68, share_jas = 0.25, snow_ratio = 0) == "aq_desert_stream" &&
        arule(aridity = 0.21, t_cold = 3, share_oct_mar = 0.68, share_jas = 0.25) == "aq_dryland_stream" &&
        arule(waterbody = "lake", aridity = 0.21, t_cold = 10.4, share_oct_mar = 0.68) == "aq_warm_lake" &&
        !any(vapply(c(CLIMATE_AQUATIC_SITES, CLIMATE_TERRESTRIAL_SITES), grepl, logical(1),
                    x = paste(deparse(.clim_aquatic_setting_rule), collapse = " "), fixed = TRUE)),
      "a warm winter-wet desert stream is reached by the numbers alone, a warm dry lake is a warm lake, not a prairie pothole (decision J); the rules name no site")
alake <- function(mf, ar) .clim_aquatic_setting_rule(anrm(waterbody = "lake", months_frozen = mf, aridity = ar))
check(alake(4L, 0.89)[1] == "aq_prairie_lake" && alake(3L, 0.89)[1] == "aq_warm_lake" && alake(4L, 0.9)[1] == "aq_icecovered_lake" &&
        alake(3L, 0.9)[1] == "aq_warm_lake" && alake(6L, 0.5)[1] == "aq_arctic_lake" &&
        identical(alake(4L, 0.89)[2], "lake; months below freezing 4 >= 4 and < 6; aridity 0.89 < 0.9") &&
        identical(alake(3L, 0.89)[2], "lake; aridity 0.89 < 0.9; months below freezing 3 < 4") &&
        identical(alake(3L, 0.9)[2], "lake; aridity 0.90 >= 0.9; months below freezing 3 < 4") &&
        identical(CLIMATE_AQUATIC_SETTING_LABELS[["aq_arctic_stream"]], "Arctic and subarctic stream"),
      "lake cold guard (decision J): a prairie pothole needs 4 or more months below freezing as well as aridity under 0.9, the rule text says which cut held, and the Arctic stream label reads Arctic and subarctic")
check(grepl("Unknown waterbody type", errmsg(arule(waterbody = "pond"))), "an unknown waterbody type stops the build")

# ---- pre-season window ---------------------------------------------------------------------
check(identical(.clim_preseason_months(c(-6, -4, 0, 6, 12, 17, 20, 19, 15, 9, 3, -3)), 2:4) &&
        identical(.clim_preseason_months(c(8, 10, 13, 17, 21, 26, 28, 27, 24, 18, 12, 8)), c(12L, 1L, 2L)) &&
        identical(.clim_preseason_months(c(-25, -26, -24, -17, -6, 2, 4.9, 4, 0, -9, -18, -23)), 5:7),
      "the pre-season window ends in the first month at 5 °C, is December to February where no month is colder, and ends in the warmest month where none reaches it")

# ---- daily to monthly, snow, onset -------------------------------------------------------------
dy <- data.frame(year = 2001L, yday = 1:365, prcp = 1, tmax = c(rep(-2, 31), rep(20, 334)), tmin = c(rep(-10, 31), rep(8, 334)))
mm <- climate_monthly_from_daily(dy, "TEST", 40)
check(nrow(mm) == 12L && mm$precip_mm[1] == 31 && mm$precip_mm[2] == 28 && mm$pet_mm[1] == 0 && mm$pet_mm[7] > 100 &&
        isTRUE(all.equal(mm$wb_mm, round(mm$precip_mm - mm$pet_mm, 1))),
      "daily values sum to complete months, and no evaporative demand is counted on frozen days")
check(nrow(climate_monthly_from_daily(dy[-200, ], "TEST", 40)) == 11L, "a month with a missing day is left out")
swe <- rep(0, 730); swe[320:480] <- 40; swe[481:485] <- 0; swe[486:488] <- 5
w <- data.frame(year = rep(2001:2002, each = 365), yday = rep(1:365, 2), swe = swe)
sn <- climate_snow_from_daily(w, "TEST")
check(nrow(sn) == 1L && sn$year == 2002L && sn$melt_doy == 481L - 365L && sn$snow_days == 164L && sn$swe_max_mm == 40,
      "the snow-free date is the day after the longest run of snow cover, not after a late flurry")
swe3 <- rep(0, 730); swe3[300:730] <- 60
check(is.na(climate_snow_from_daily(data.frame(year = rep(2001:2002, each = 365), yday = rep(1:365, 2), swe = swe3), "TEST")$melt_doy),
      "a pack that outlasts September has no snow-free date")
rain <- rep(0, 365); rain[c(150, 190, 195)] <- c(50, 8, 15)
on <- climate_onset_from_daily(data.frame(year = 2001L, yday = 1:365, prcp = rain), "TEST", threshold_mm = 20)
check(on$monsoon_onset_doy == 195L, "monsoon onset counts rain from 15 June only and is the day the total reaches the threshold")

# ---- seasonal windows, calendar and water year ---------------------------------------------------
mon <- expand.grid(month = 1:12, year = 2001:2003); mon$site <- "TEST"
mon$precip_mm <- mon$month + 100 * (mon$year - 2001); mon$temp_c <- mon$month; mon$wb_mm <- 0; mon$pet_mm <- 0
st <- data.frame(site = "TEST", preseason_months = "12,1,2", preseason_label = "December to February", stringsAsFactors = FALSE)
se <- climate_seasonal(mon, settings = st)
check(is.na(se$precip_winter[se$year == 2001]) &&
        se$precip_winter[se$year == 2002] == sum(10:12) + sum(1:3 + 100) &&
        se$precip_monsoon[se$year == 2002] == sum(7:9 + 100) && max(se$year) == 2003L,
      "a winter is credited to the year it ends, a window missing a month is NA, and no year past the record appears")
check(se$precip_wy[se$year == 2002] == sum(10:12) + sum(1:9 + 100) &&
        se$precip_cool[se$year == 2002] == sum(10:12) + sum(1:5 + 100) &&
        se$precip_gs[se$year == 2002] == sum(4:9 + 100),
      "water year 2002 is October 2001 to September 2002; its winter, cool season and growing season lie inside it")
check(!.clim_crosses_water_year(CLIMATE_WINDOW_MONTHS$precip_winter) && !.clim_crosses_water_year(CLIMATE_WINDOW_MONTHS$precip_wy) &&
        .clim_crosses_water_year(CLIMATE_WINDOW_MONTHS$precip_wet_trop) && !.clim_crosses_water_year(CLIMATE_WINDOW_MONTHS$temp_winter),
      "a window crosses the water-year boundary only when September runs on into October inside it")
check(identical(.clim_year_basis("swc_spc"), "water_year") && identical(.clim_year_basis("swc_doc"), "water_year") &&
        identical(.clim_year_basis("inv_density"), "calendar") && identical(.clim_year_basis("mammal_cpue"), "calendar"),
      "conductance and DOC are water-year responses; every other response stays a calendar year")

# ---- pairs and tiers -------------------------------------------------------------------------
x <- data.frame(year = 2010:2020, x = 1:11); y <- data.frame(year = c(2011:2014, 2016:2020), value = 1:9)
pr <- climate_pairs(x, y, 1L)
check(nrow(pr) == 9L && !2014 %in% pr$year && all(pr$response_year - pr$year == 1L),
      "a lag pairs years, and a missing response year drops its pair")
tier <- function(...) climate_evidence_tier(...)
check(tier("lead", 5, 0.9, NA, NA, NA, NA, NA, "+") == "too_few" &&
        tier("lead", 8, 0.3, 0.4, 0.6, -0.5, 0.8, 0.3, "+") == "no_clear_link" &&
        tier("lead", 8, 0.75, 0.03, 0.2, 0.1, 0.95, 0.7, "+") == "suggestive" &&
        tier("lead", 12, 0.8, 0.004, 0.02, 0.4, 0.94, 0.7, "+") == "supported" &&
        tier("lead", 12, 0.8, 0.03, 0.2, 0.4, 0.94, 0.7, "+") == "suggestive" &&
        tier("lead", 12, 0.8, 0.004, 0.02, 0.4, 0.94, -0.1, "+") == "suggestive" &&
        tier("lead", 12, -0.8, 0.004, 0.02, -0.94, -0.4, -0.7, "+") == "opposite" &&
        tier("second", 12, 0.8, 0.004, 0.2, 0.4, 0.94, 0.7, "+") == "no_clear_link" &&
        tier("explore", 12, 0.8, 0.004, 0.02, 0.4, 0.94, 0.7, "") == "suggestive",
      "tiers: under 6 pairs says nothing, a lead needs p < 0.05, supported needs 10 pairs, p < 0.01 and the detrended direction, other drivers use the corrected p and stop at suggestive")
check(tier("lead", 12, 0.8, 0.004, 0.02, 0.4, 0.94, 0.7, "+", confidence = "low") == "suggestive" &&
        tier("lead", 12, 0.8, 0.004, 0.02, 0.4, 0.94, 0.7, "+", confidence = "moderate") == "supported" &&
        tier("lead", 12, -0.8, 0.004, 0.02, -0.94, -0.4, -0.7, "+", confidence = "low") == "opposite",
      "a lead stated with low confidence stops at suggestive (decision 5); other tiers are untouched")

# ---- the driver table ---------------------------------------------------------------------------
pri_path <- file.path(data_dir, "driver_priors.csv")
P <- climate_read_priors(pri_path)
check(nrow(P) == 163L && identical(unique(P$version), "2026-12-4") && identical(names(P), CLIMATE_PRIOR_COLS),
      "data/driver_priors.csv is version 2026-12-4 with 163 rows and passes its checks")
counts <- table(P$response)
check(all(counts[c("mammal_cpue", "greenup_doy", "plant_richness_m2", "plant_intro_pct", "beetle_activity", "mosq_activity", "bird_index")] ==
            c(14, 14, 12, 11, 11, 11, 11)) && counts[["veg_dbh_increment"]] == 11L &&
        sum(counts[c("swc_spc", "swc_doc")]) == 35L && sum(counts[c("inv_density", "inv_ept_share")]) == 33L &&
        !any(P$site == "TECR") && !any(P$driver == "swe_max_mm" & P$tier == "second"),
      "84 terrestrial rows, 11 for Vegetation, 35 for Water Chemistry (the Teakettle peak-snow row is gone, so no site row is left), 33 for Inverts")
veg_rows <- P[P$response == "veg_dbh_increment", ]
check(all(P$testable[P$response == "veg_dbh_increment"] == "no") && all(P$testable[P$response != "veg_dbh_increment"] == "yes") &&
        sum(veg_rows$tier == "lead") == 2L && all(veg_rows$confidence[veg_rows$tier == "lead"] == "low") && sum(veg_rows$tier == "none") == 9L,
      "Vegetation is marked not testable in the table's `testable` column: two low-confidence leads and nine none")
if (STAGING) {
  old <- utils::read.csv(file.path(fixtures, "driver_priors_2026-12-1.csv"), stringsAsFactors = FALSE, na.strings = "NA", encoding = "UTF-8")
  for (col in setdiff(names(old), "lag_years")) old[[col]][is.na(old[[col]])] <- ""
  # 2026-12-3 changes these cells of the 84 terrestrial rows on purpose and no others. Lines are
  # the table's CSV lines, line 1 the header: the lead's named rows 2, 5, 9, 14, 29 and 58; the
  # none rows reworded off "sets" and "because" (41, 65, 79 to 81, 83 to 85); and a wait filled in
  # on every none row that had none (29 rows, each empty in 2026-12-1). 2026-12-4 adds the lead
  # reasons on lines 2, 19 and 27, reworded off "sets".
  ALLOWED <- c("2:confidence", "2:source_label", "2:source_url", "5:basis", "9:confidence", "14:confidence",
               "29:reason", "29:basis", "58:confidence", "58:source_label", "58:source_url",
               paste0(c(41, 65, 79:81, 83:85), ":reason"), paste0(c(2, 19, 27), ":reason"))
  WAITS <- c(18, 23, 30, 33, 36, 37, 40, 44, 47, 52, 53, 56, 60, 61, 64, 67, 68, 70, 71, 75, 76, 78:85)
  changed <- character(0)
  for (i in 1:84) for (cc in setdiff(names(old), "version"))
    if (!identical(as.character(old[[cc]][i]), as.character(P[[cc]][i]))) changed <- c(changed, sprintf("%d:%s", i + 1L, cc))
  check(nrow(old) == 84L && length(WAITS) == 29L && setequal(changed, c(ALLOWED, paste0(WAITS, ":waiting_for"))) &&
          all(old$waiting_for[WAITS - 1L] == "") && all(P$tier[WAITS - 1L] == "none") && all(P$testable[1:84] == "yes") &&
          identical(P$confidence[c(1, 8, 13)], rep("low", 3)) && identical(P$confidence[57], "moderate") &&
          identical(P$basis[c(4, 28)], rep("ecological expectation", 2)) &&
          identical(P$source_url[c(1, 57)], c("https://doi.org/10.1034/j.1600-0706.2000.880302.x", "https://doi.org/10.1111/gcb.13619")),
        sprintf("the 84 terrestrial rows of 2026-12-1 differ only in the %d cells the lead named (rows 2, 5, 9, 14, 29 and 58, eight none reasons reworded, and in 2026-12-4 the lead reasons on rows 2, 19 and 27) and the %d waits filled in", length(ALLOWED), length(WAITS)))
  old2 <- utils::read.csv(file.path(fixtures, "driver_priors_2026-12-2.csv"), stringsAsFactors = FALSE, na.strings = "NA", encoding = "UTF-8")
  check(nrow(old2) == 164L && identical(old2$site[122], "TECR") && identical(old2$driver[122], "swe_max_mm") &&
          identical(old2[c(107, 158), "tier"], c("lead", "lead")) && identical(P[c(107, 157), "tier"], c("none", "none")) &&
          identical(P$reason[107], "Hurricane years (2017, 2022) dominate a record this short, and the weather record at the sampling point does not hold the 2017 storm") &&
          identical(P$waiting_for[107], "NEON discharge and storm dates") &&
          identical(P$waiting_for[157], "evidence that this reach dries in dry years") &&
          identical(P$confidence[111], "low") && all(P$basis[c(113, 114, 116, 127, 129, 159)] == "ecological expectation") &&
          grepl("three-year", P$reason[147], fixed = TRUE) && identical(P$basis[148], "ecological expectation") &&
          identical(P$source_url[148], "https://doi.org/10.1111/j.1365-2427.2006.01691.x"),
        "the lead's aquatic edits: line 108 (tropical stream conductance) and line 159 (mountain dry stream EPT share) state no driver, line 123 is gone, and lines 112, 114, 115, 117, 129, 131, 149, 150 and 161 read as decided")
  # 2026-12-4 is wording only. Lines are this table's (the 2026-12-3 numbering, line 1 the header).
  old3 <- utils::read.csv(file.path(fixtures, "driver_priors_2026-12-3.csv"), stringsAsFactors = FALSE, na.strings = "NA", encoding = "UTF-8")
  for (col in setdiff(names(old3), "lag_years")) old3[[col]][is.na(old3[[col]])] <- ""
  REWORDED <- c(
    "2:reason" = "The grass and summer-annual seed crop is expected to follow summer rain, and seed-eating rodents breed on that crop the next year. The response is known to be irregular",
    "19:reason" = "Annual-grass and seed production is expected to follow winter rain; oak acorn crops also matter and are not weather in the same year",
    "27:reason" = "Grass production and seed are expected to follow growing-season rain, and rodents follow a year later",
    "115:reason" = "Winter frontal storms bring the long floods and sustained flow here; a dry winter leaves a short, concentrating, often broken stream",
    "115:waiting_for" = "NEON discharge and flood dates",
    "120:reason" = "After a wetter winter the stream is expected to run high for longer before the dry-summer recession",
    "122:reason" = "After more winter rain and snow the high-flow season is expected to last longer, before solutes concentrate in the summer recession",
    "124:reason" = "Spring and early-summer flow is expected to follow October to May rain and snow",
    "148:reason" = "Rain totals mix floods that scour the bed and drying that shrinks it; a three-year record at one desert stream showed a seasonal cycle that floods did little to alter")
  changed3 <- character(0)
  for (cc in setdiff(names(old3), "version")) for (i in seq_len(nrow(old3)))
    if (!identical(as.character(old3[[cc]][i]), as.character(P[[cc]][i]))) changed3 <- c(changed3, sprintf("%d:%s", i + 1L, cc))
  cell <- function(k) P[[sub("^[0-9]+:", "", k)]][as.integer(sub(":.*$", "", k)) - 1L]
  check(nrow(old3) == 163L && identical(unique(old3$version), "2026-12-3") && setequal(changed3, names(REWORDED)) &&
          identical(vapply(names(REWORDED), cell, ""), REWORDED) &&
          all(grepl("\\bsets?\\b", old3$reason[c(2, 19, 27, 120, 122, 124) - 1L], perl = TRUE)) &&
          grepl("Sycamore", old3$reason[147], fixed = TRUE) && grepl("68%", old3$reason[114], fixed = TRUE),
        "2026-12-4 changes nine text cells of the 2026-12-3 table and nothing else: the six lead reasons that said a season sets the response (lines 2, 19, 27, 120, 122 and 124) and the desert stream rows that carried one site's facts (line 115's reason and wait, line 148), each as written here")
  # Every site, response and survey month: the same stated rows as 2026-12-3 but for their words.
  v3 <- new.env(); sys.source(file.path(fixtures, "climate_2026-12-3.R"), envir = v3)
  t3_path <- file.path(fixtures, "driver_priors_2026-12-3.csv")
  old_b <- list(terrestrial = v3$climate_load(file.path(data_dir, "climate.rds"), priors = t3_path),
                aquatic = v3$climate_load(file.path(data_dir, "climate_aquatic.rds"), priors = t3_path))
  new_b <- list(terrestrial = climate_load(file.path(data_dir, "climate.rds")), aquatic = climate_load(file.path(data_dir, "climate_aquatic.rds")))
  DECIDE <- c("setting", "site", "response", "tier", "driver", "sign", "lag_years", "confidence", "basis", "source_label", "source_url", "testable")
  bare <- function(d, cols) { d <- as.data.frame(d)[cols]; rownames(d) <- NULL; d }
  cells <- 0L; moved <- worded <- character(0)
  for (k in names(new_b)) for (s in new_b[[k]]$settings$site) for (r in CLIMATE_RESPONSE_INFO$response[CLIMATE_RESPONSE_INFO$domain == k])
    for (m in c(NA_integer_, 1:12)) {
      po <- v3$climate_priors_for(old_b[[k]], s, r, survey_month = m); pn <- climate_priors_for(new_b[[k]], s, r, survey_month = m)
      cells <- cells + 1L
      if (!identical(bare(po, DECIDE), bare(pn, DECIDE)) || !identical(attr(po, "survey"), attr(pn, "survey"))) moved <- c(moved, sprintf("%s %s %s", s, r, m))
      if (!identical(bare(po, c("reason", "waiting_for")), bare(pn, c("reason", "waiting_for")))) worded <- c(worded, paste(s, r))
    }
  rw_rows <- old3[as.integer(sub(":.*$", "", names(REWORDED))) - 1L, c("setting", "response")]
  in_rw <- function(bb) { st <- bb$settings[, c("site", "setting")]; unlist(lapply(seq_len(nrow(rw_rows)), function(i) {
    s_in <- st$site[st$setting == rw_rows$setting[i]]                # none: an aquatic row in the land file, or the other way
    if (length(s_in)) paste(s_in, rw_rows$response[i]) })) }
  where <- unique(c(in_rw(new_b$terrestrial), in_rw(new_b$aquatic)))
  if (length(moved)) cat("  stated rows that moved:", paste(utils::head(moved, 10), collapse = "; "), "\n")
  check(cells == 13L * (47L * 8L + 34L * 4L) && !length(moved) && setequal(unique(worded), where) && length(where) == 21L,
        sprintf("at every site, response and survey month (%d cells) the stated rows' tier, driver, sign, lag, confidence, basis, source and survey choice are 2026-12-3's; only the words differ, at the %d site-responses whose setting row was reworded", cells, length(where)))
} else skip("the table edits against 2026-12-1, 2026-12-2 and 2026-12-3 (needs tests/fixtures)")
none <- P$tier == "none"
check(all(nzchar(trimws(P$waiting_for[none]))) && sum(none) == 103L,
      "every one of the 103 rows that states no driver says what it waits for")
codes <- c(CLIMATE_AQUATIC_SITES, CLIMATE_TERRESTRIAL_SITES)
check(!any(vapply(codes, function(s) any(grepl(paste0("\\b", s, "\\b"), c(P$reason, P$waiting_for), perl = TRUE)), logical(1))),
      "no reason or wait names a NEON site code, since each is printed at every site of its setting")
check(!any(grepl("\\b(sets?|because)\\b", P$reason, perl = TRUE, ignore.case = TRUE)),
      "no row says a factor sets the response or that something happens because of it (the none rows since 2026-12-3, every row since 2026-12-4)")
text_cols <- unlist(P[, c("reason", "waiting_for", "source_label")])
check(!any(grepl("\\b(drives|causes|explains)\\b", text_cols, ignore.case = TRUE)) && !any(grepl("\u2014", text_cols)) &&
        !any(grepl("\\bEPT\\b|\\bet al\\b", text_cols)) && all(grepl("^https://", P$source_url[nzchar(P$source_url)])),
      "the table never says drives, causes or explains, has no em dash, spells out EPT and links every source")
aq_dom <- .clim_setting_domain(P$setting) == "aquatic"
check(all(P$response[aq_dom] %in% c("swc_spc", "swc_doc", "inv_density", "inv_ept_share")) &&
        setequal(unique(P$setting[aq_dom]), names(CLIMATE_AQUATIC_SETTING_LABELS)) &&
        all(P$site[aq_dom & nzchar(P$site)] %in% CLIMATE_AQUATIC_SITES),
      "aquatic rows use the 16 aquatic settings, aquatic responses and aquatic site codes only")
after23 <- grepl("This expectation was written after the 2023 high-water records had been seen.", paste0(P$reason, "."), fixed = TRUE)
check(setequal(paste(P$setting[after23], P$response[after23], P$tier[after23], P$confidence[after23], P$basis[after23]),
               c("aq_snowmelt_stream inv_density lead low ecological expectation", "aq_winter_wet_stream inv_density lead low ecological expectation")) &&
        sum(after23) == 2L && !any(grepl("pre-registration", c(P$basis, P$reason), fixed = TRUE)),
      "the two Inverts density leads written after the 2023 high-water records say so on the card, in the reason, and their basis is an ecological expectation")
# A broken copy of the table is refused, each for its own reason.
broken <- function(edit) {
  q <- utils::read.csv(pri_path, stringsAsFactors = FALSE, na.strings = "NA", encoding = "UTF-8")
  q <- edit(q); f <- tempfile(fileext = ".csv")
  utils::write.csv(q, f, row.names = FALSE, na = "")
  errmsg(climate_read_priors(f))
}
i_spc <- function(q) which(q$setting == "aq_humid_stream" & q$response == "swc_spc" & q$tier == "lead")
check(nzchar(broken(function(q) { q$driver[i_spc(q)] <- "precip_wet_trop"; q })) &&
        nzchar(broken(function(q) { q$driver[i_spc(q)] <- "temp_preseason"; q })),
      "a water-year response may not name a window that runs across two water years")
check(nzchar(broken(function(q) q[-which(q$setting == "aq_warm_lake" & q$response == "inv_density"), ])) &&
        nzchar(broken(function(q) { q$version <- "2026-12-1"; q })) &&
        nzchar(broken(function(q) { q$testable[q$response == "veg_dbh_increment"][1] <- "yes"; q })) &&
        nzchar(broken(function(q) { q$site[q$site == "CRAM"] <- "SRER"; q })) &&
        nzchar(broken(function(q) { q$setting[q$site == "CRAM"] <- "aq_humid_stream"; q })) &&
        nzchar(broken(function(q) { q$setting[q$setting == "aq_large_river" & q$response == "swc_spc"] <- "temperate_forest"; q })),
      "a missing cell, a wrong version, a mixed testable flag, a site of the wrong kind, a site lead over a stated setting lead, and a cross-domain row are each refused")
bad_dir <- file.path(tempdir(), "badtable"); dir.create(bad_dir, showWarnings = FALSE)
invisible(file.copy(file.path(data_dir, WFILE[[K1]]), bad_dir, overwrite = TRUE))
writeLines(readLines(pri_path)[-2], file.path(bad_dir, "driver_priors.csv"))     # drops a lead row
warned <- FALSE
bad <- withCallingHandlers(climate_load(file.path(bad_dir, WFILE[[K1]])),
                           warning = function(w) { warned <<- TRUE; invokeRestart("muffleWarning") })
check(is.null(bad) && warned, "a bundle beside a table that fails its checks does not load, and says why")
pri <- function(bb, s, r, m = NA_integer_) climate_priors_for(bb, s, r, survey_month = m)

if (HAS_TERRESTRIAL) {
  # ---- the committed terrestrial bundle ----------------------------------------------------------
  raw <- readRDS(file.path(data_dir, "climate.rds"))
  check(raw$meta$years[1] == 1991L && raw$meta$years[2] >= 2025L && identical(raw$meta$schema, CLIMATE_SCHEMA),
        "data/climate.rds is the suite climate schema, 1991 to 2025 or later")
  b <- climate_load(file.path(data_dir, "climate.rds"))
  check(isTRUE(climate_validate(raw, 47L)) && isTRUE(climate_validate(b, 47L)) && nrow(b$settings) == 47L &&
          setequal(b$settings$site, CLIMATE_TERRESTRIAL_SITES),
        "the terrestrial file loads, holds the 47 terrestrial sites and passes climate_validate(b, 47) as before")
  check(identical(b$meta$priors_version, "2026-12-4") && identical(b$meta$priors_version_built, "2026-12-1") &&
          identical(b$meta$priors_md5, unname(tools::md5sum(pri_path))) && nrow(b$priors) == 95L &&
          all(.clim_setting_domain(b$priors$setting) == "terrestrial"),
        "loading reads the terrestrial rows of the 2026-12-4 table beside the file and records both versions")
  again <- climate_settings(b$normals, b$climatology)
  check(identical(again$setting, b$settings$setting) && identical(again$preseason_months, b$settings$preseason_months),
        "every terrestrial site's setting is what the rules give for its normals")
  set_of <- function(bb, s) bb$settings$setting[bb$settings$site == s]
  check(set_of(b, "SRER") == "monsoon_desert" && set_of(b, "JORN") == "monsoon_desert" && set_of(b, "MOAB") == "cold_desert" &&
          set_of(b, "BARR") == "cold_snowbound" && set_of(b, "HARV") == "temperate_forest" && set_of(b, "CPER") == "grassland_savanna" &&
          set_of(b, "SJER") == "mediterranean" && set_of(b, "PUUM") == "tropical_wet",
        "Santa Rita and Jornada are monsoon deserts; Utqiagvik is cold, not dry")
  k20 <- climate_rank(b, "SRER", "precip_monsoon", 2020L); k21 <- climate_rank(b, "SRER", "precip_monsoon", 2021L)
  check(k20$rank == 1L && k21$rank == k21$n && k20$n >= 35L && grepl("the driest of", climate_rank_words(b, "SRER", "precip_monsoon", 2020L)),
        "at Santa Rita the 2020 monsoon is the driest on record and 2021 the wettest")
  # Ties (decision K): years that share a value share one wording, and neither is called "the" driest.
  bt <- b; it <- which(bt$seasonal$site == "SRER")
  y2 <- bt$seasonal$year[it][order(bt$seasonal$precip_monsoon[it])][2]
  bt$seasonal$precip_monsoon[it][bt$seasonal$year[it] == y2] <- min(bt$seasonal$precip_monsoon[it], na.rm = TRUE)
  wt20 <- climate_rank_words(bt, "SRER", "precip_monsoon", 2020L); wt2 <- climate_rank_words(bt, "SRER", "precip_monsoon", y2)
  kt <- climate_rank(bt, "SRER", "precip_monsoon", 2020L)
  check(isTRUE(kt$tied) && kt$rank == 1L && grepl("tied driest of", wt20, fixed = TRUE) && !grepl("the driest", wt20, fixed = TRUE) &&
          identical(sub("^[0-9]+ mm, ", "", wt20), sub("^[0-9]+ mm, ", "", wt2)) && isFALSE(k20$tied),
        "two years that tie for the driest both read \"tied driest\", never \"the driest\"")
  y_any <- data.frame(year = 2014:2025, value = as.numeric(1:12))
  e1 <- errmsg(climate_setting(b, "SYCA")); e3 <- errmsg(climate_driver_test(b, "SYCA", "mammal_cpue", y_any))
  e4 <- errmsg(climate_driver_test(b, "SRER", "swc_spc", y_any))
  check(grepl("^SYCA is an aquatic site\\. Its weather is in data/climate_aquatic\\.rds", e1) && identical(e3, e1) &&
          identical(e4, "swc_spc is measured at aquatic sites; load data/climate_aquatic.rds for it.") && is.null(climate_setting(b, "ZZZZ")),
        "the terrestrial file refuses an aquatic code and an aquatic response, naming the file to load")

  # ---- the test and the card, terrestrial ------------------------------------------------------
  mons <- climate_driver_series(b, "SRER", "precip_monsoon")
  resp <- data.frame(year = mons$year + 1L, value = mons$x / 50 + rep(c(-1, 1), length.out = nrow(mons)))
  resp <- resp[resp$year %in% 2014:2025, ]
  t1 <- run(b, "SRER", "mammal_cpue", resp, explore = c(precip_gs = 1L, precip_winter = 0L, temp_preseason = 0L), nperm = 500L)
  L <- t1$links
  check(L$role[1] == "lead" && L$driver[1] == "precip_monsoon" && L$lag[1] == 1L && L$r[1] > 0.8 && L$n[1] == nrow(resp) &&
          !"precip_gs" %in% L$driver && all(L$p > 0, na.rm = TRUE) && all(L$p_adj >= L$p - 1e-9, na.rm = TRUE),
        "the stated lead is tested at its lag, a window that repeats it is not counted again, and no p is zero")
  c1 <- card(t1, "Catch rate", "small mammals")
  check(grepl("^Monsoon desert: ", c1$setting) && grepl("Expected main driver: July to September rain, the year before", c1$driver) &&
          grepl("the year after a wetter July to September", c1$driver),
        "the card names the setting, the stated driver and the result in plain words")
  c2 <- card(run(b, "HARV", "mammal_cpue", resp, nperm = 200L), "Catch rate", "small mammals")
  check(c2$tier == "none" && grepl("^No weather driver is stated for small mammals here", c2$driver) && grepl("^Waiting for ", c2$caveat),
        "where no weather driver is stated the card says so and says what it waits for")
  t3 <- run(b, "SRER", "mammal_cpue", resp[1:4, ], nperm = 200L)
  c3 <- card(t3, "Catch rate", "small mammals")
  check(c3$tier == "too_few" && identical(c3$caveat, "4 of 6 year-pairs so far.") && !grepl("r = ", paste(c3$driver, c3$caveat)) &&
          is.na(t3$links$r[1]),
        "under six pairs a lagged driver's card reads \"4 of 6 year-pairs so far\" and no r leaves the test")
  c0 <- card(run(b, "SRER", "mammal_cpue", data.frame(year = integer(), value = numeric()), nperm = 200L), "Catch rate", "small mammals")
  check(c0$tier == "too_few" && identical(c0$caveat, "0 usable year-pairs so far."),
        "a site with no usable pairs for a lagged driver reads \"0 usable year-pairs so far\"")
  strong <- data.frame(year = 2014:2025, value = b$seasonal$precip_monsoon[b$seasonal$site == "SRER" & b$seasonal$year %in% 2013:2024] +
                         rep(c(-5, 5), 6))
  gs <- climate_driver_series(b, "HARV", "temp_preseason"); gs <- gs[gs$year %in% 2014:2025, ]
  early <- data.frame(year = gs$year, value = 140 - 6 * gs$x + rep(c(-3, 3), length.out = nrow(gs)))
  t6 <- run(b, "HARV", "greenup_doy", early, nperm = 2000L)
  c6 <- card(t6, "Green-up", "plants", up = "came later", down = "came earlier")
  check(c6$tier == "supported" && t6$tried == 1L && isFALSE(t6$links$capped[1]) && identical(t6$links$confidence[1], "strong") &&
          identical(c6$caveat, "Supported at this site: p under 0.001 for this one stated test. The direction holds with the trend removed.") &&
          abs(t6$links$r_detrended[1]) > tanh(1.96 / sqrt(t6$links$n[1] - 4)),
        "a strong-confidence lead can read supported; the caveat prints its p as a suggestive card does, a very small p reads \"p under 0.001\", and the detrended r clears zero (decisions D and K)")
  t7 <- run(b, "SRER", "mammal_cpue", strong, nperm = 2000L)
  c7 <- card(t7, "Catch rate", "small mammals")
  check(c7$tier == "suggestive" && isTRUE(t7$links$capped[1]) && identical(t7$links$confidence[1], "low") &&
          grepl("^Suggestive, not settled, because the expectation was stated with low confidence: p under 0.001 for this one stated test and (0\\.[0-9]{3}|under 0\\.001) when both seasonal drivers on this card are counted\\.$", c7$caveat),
        "the SRER catch-rate lead is stated with low confidence in this release (table line 2), so a result that would read supported reads suggestive and says why")
  one <- t6; one$links$tier <- "suggestive"; one$links$p <- 0.019
  c8 <- card(one, "Green-up", "plants", up = "came later", down = "came earlier")
  check(identical(c8$caveat, "Suggestive, not settled: p = 0.019 for this one stated test."),
        "with one driver tried the caveat reads \"Suggestive, not settled: p = 0.019 for this one stated test.\"")
  bs <- b
  i <- which(bs$priors$setting == "temperate_forest" & bs$priors$response == "mammal_cpue" & bs$priors$tier == "none")
  bs$priors$tier[i] <- "lead"; bs$priors$driver[i] <- "seed_fall"; bs$priors$sign[i] <- "+"
  bs$priors$lag_years[i] <- 1L; bs$priors$confidence[i] <- "moderate"
  seed <- data.frame(year = 2015:2024, x = c(4, 40, 6, 9, 55, 5, 30, 7, 61, 8))
  mice <- data.frame(year = 2016:2025, value = c(2.1, 4.3, 2.0, 2.8, 4.9, 2.6, 3.2, 2.2, 5.4, 2.5))
  t4 <- run(bs, "HARV", "mammal_cpue", mice, nperm = 500L, signals = list(seed_fall = seed))
  c4 <- card(t4, "Catch rate", "mice and chipmunks")
  check(length(i) == 1L && t4$links$driver[1] == "seed_fall" && t4$links$n[1] == 10L && t4$links$r[1] > 0.8 &&
          grepl("Expected main driver: seed fall, the year before", c4$driver) && grepl("the year after a larger seed crop", c4$driver),
        "a yearly signal from another product can be the stated driver, tested the same way")
  c5 <- card(run(bs, "HARV", "mammal_cpue", mice, nperm = 200L), "Catch rate", "mice and chipmunks")
  check(c5$tier == "too_few" && identical(c5$caveat, "Seed fall is not measured at this site."),
        "a stated signal with no series at the site says it is not measured there")
  t_fd <- run(bs, "HARV", "mammal_cpue", mice, nperm = 200L, signals = list(seed_fall = data.frame(year = 2015:2024, x = 5)))
  c_fd <- card(t_fd, "Catch rate", "mice and chipmunks")
  check(c_fd$tier == "too_few" && identical(t_fd$links$flat[1], "driver") && is.na(t_fd$links$r[1]) &&
          identical(c_fd$caveat, "Seed fall did not change over these 10 years, so no link can be measured."),
        "a stated driver that never changed says so by name (decision B), rather than count 10 of 6")

  # ---- six live apps: this release's answers pinned; the numbers unchanged since 2026-12-1 -------------
  # golden_2026-12-4.rds holds what this layer and table give for the 325 live site-responses
  # (scripts/make_regression_fixture.R --answers); scripts/compare_golden.R lists every line it
  # changes against golden_2026-12-3.rds (none), and NOTES.md gives the reason for each kind.
  if (STAGING) {
    fx <- readRDS(file.path(fixtures, "six_app_feeds.rds"))
    gold1 <- readRDS(file.path(fixtures, "golden_2026-12-1.rds"))
    gold2 <- readRDS(file.path(fixtures, "golden_2026-12-2.rds"))
    gold3 <- readRDS(file.path(fixtures, "golden_2026-12-3.rds"))
    gold4 <- readRDS(file.path(fixtures, "golden_2026-12-4.rds"))
    explore_of <- function(s) {
      kv <- strsplit(strsplit(s, ",")[[1]], "=")
      stats::setNames(as.integer(vapply(kv, `[`, "", 2)), vapply(kv, `[`, "", 1))
    }
    # Decision A keeps a p under 0.0005 unrounded (the 2,000-shuffle floor, 1/2001) where the
    # earlier releases stored 0; both print "p under 0.001", so the floor is one value here.
    at_floor <- function(l) {
      for (cc in c("p", "p_adj")) l[[cc]] <- ifelse(is.finite(l[[cc]]) & l[[cc]] < 5e-4, 0, l[[cc]])
      l
    }
    numeric_cols <- c("role", "driver", "label", "more", "lag", "expected", "n", "p", "p_adj", "lo", "hi", "r_detrended",
                      "measured", "first_year", "last_year", "years")
    bad4 <- bad1 <- character(0); r_blanked <- 0L; tier_moves <- moves_since_2 <- character(0)
    for (k in seq_along(gold4$results)) {
      g4 <- gold4$results[[k]]; g2 <- gold2$results[[k]]; g1 <- gold1$results[[k]]
      key <- function(g) paste(g$app, g$site, g$response)
      if (!identical(key(g1), key(g4)) || !identical(key(g2), key(g4)) || !identical(key(gold3$results[[k]]), key(g4))) {
        bad4 <- c(bad4, "fixture order"); next
      }
      a <- fx$apps[fx$apps$app == g4$app & fx$apps$response == g4$response, ]
      y <- fx$feeds[fx$feeds$app == g4$app & fx$feeds$response == g4$response & fx$feeds$site == g4$site, c("year", "value")]
      t <- run(b, g4$site, g4$response, y, explore = explore_of(a$explore))
      ln <- card(t, a$noun, a$plural, up = a$up, down = a$down)
      id <- key(g4)
      if (!isTRUE(all.equal(t$links, g4$links)) || !identical(t$tried, g4$tried) || !identical(!is.null(t$none), g4$none) ||
          !identical(ln, g4$lines)) bad4 <- c(bad4, id)
      if (!identical(is.null(g1$links), is.null(t$links)) || !identical(g1$tried, t$tried) || !identical(g1$none, !is.null(t$none))) {
        bad1 <- c(bad1, id); next
      }
      if (!identical(g2$lines$tier, ln$tier)) moves_since_2 <- c(moves_since_2, paste(id, "card"))
      if (is.null(g1$links)) next
      if (nrow(g1$links) != nrow(t$links) ||
          !isTRUE(all.equal(at_floor(g1$links)[numeric_cols], at_floor(t$links)[numeric_cols], check.attributes = FALSE))) {
        bad1 <- c(bad1, paste(id, "links")); next
      }
      small <- g1$links$n < 6
      r_blanked <- r_blanked + sum(small & is.finite(g1$links$r))
      if (!isTRUE(all.equal(g1$links$r[!small], t$links$r[!small])) || any(is.finite(t$links$r[small]))) bad1 <- c(bad1, paste(id, "r"))
      for (j in which(g1$links$tier != t$links$tier))
        tier_moves <- c(tier_moves, sprintf("%s %s %s: %s to %s", id, t$links$role[j], t$links$driver[j], g1$links$tier[j], t$links$tier[j]))
      for (j in which(g2$links$tier != t$links$tier)) moves_since_2 <- c(moves_since_2, paste(id, t$links$driver[j]))
    }
    if (length(bad4)) cat("  differences from golden_2026-12-4.rds:", paste(utils::head(bad4, 20), collapse = "; "), "\n")
    if (length(bad1)) cat("  differences from golden_2026-12-1.rds:", paste(utils::head(bad1, 20), collapse = "; "), "\n")
    check(!length(bad4) && length(gold4$results) == 325L && identical(gold4$version, CLIMATE_PRIORS_VERSION) &&
            identical(gold4$layer_md5, .clim_text_md5(file.path(root, "R", "climate.R"))) && identical(gold4$table_md5, CLIMATE_PRIORS_MD5) &&
            identical(gold4$bundle_md5, unname(tools::md5sum(file.path(data_dir, "climate.rds")))),
          "six live apps, 325 site-responses: every link table and card line is this release's pinned answer, made from this layer, table and weather file")
    check(identical(gold4$results, gold3$results) && identical(gold3$version, "2026-12-3") &&
            identical(gold3$layer_md5, .clim_text_md5(file.path(fixtures, "climate_2026-12-3.R"))) &&
            identical(gold3$table_md5, .clim_text_md5(file.path(fixtures, "driver_priors_2026-12-3.csv"))),
          "and they are 2026-12-3's answers, made from the frozen 2026-12-3 layer and table: every link table at full precision, every driver tried and every card line, so the wording release moved no tier, number or line at any of the 325")
    check(!length(bad1),
          sprintf("and every n, r, p, counted p, interval, detrended r and year is what the shipped 2026-12-1 layer gave (a p under 0.0005 read as one value), apart from the r no longer returned under six pairs (%d links)", r_blanked))
    cat(sprintf("  tier moves since 2026-12-1: %s\n", paste(tier_moves, collapse = "; ")))
    if (length(moves_since_2)) cat("  tier moves since 2026-12-2:", paste(moves_since_2, collapse = "; "), "\n")
    check(setequal(tier_moves, c("small-mammal STER mammal_cpue lead precip_gs: supported to suggestive",
                                 "mosquito CPER mosq_activity lead precip_gs: supported to suggestive")) && !length(moves_since_2),
          "since 2026-12-1 exactly two live cards changed tier (decision 5: Small Mammal at STER, Mosquito at CPER), and none since 2026-12-2")
  } else skip("the six live apps against their pinned answers (needs tests/fixtures)")

  # ---- the survey month ---------------------------------------------------------------------------
  srer8 <- pri(b, "SRER", "plant_richness_m2", 8L); jorn4 <- pri(b, "JORN", "plant_richness_m2", 4L)
  intro8 <- pri(b, "SRER", "plant_intro_pct", 8L); intro4 <- pri(b, "SRER", "plant_intro_pct", 4L)
  check(identical(srer8$driver[srer8$tier == "lead"], "precip_monsoon") && identical(srer8$driver[srer8$tier == "second"], "precip_winter") &&
          nrow(srer8) == 2L && isTRUE(attr(srer8, "survey")$kept) &&
          identical(jorn4$driver, "precip_winter") && identical(jorn4$tier, "lead") && isFALSE(attr(jorn4, "survey")$kept),
        "Plant Diversity: SRER surveyed in August leads with July to September rain and keeps the winter that ended before it as second (decision H); JORN surveyed in April follows October to March rain alone")
  check(identical(intro8$tier, "none") && identical(intro8$driver, "") &&
          identical(intro8$reason, "A link with winter rain is expected only in a spring survey; NEON's yearly survey here is usually in August, during the summer monsoon") &&
          identical(intro8$waiting_for, "a spring survey") &&
          identical(intro4$driver, "precip_winter") && identical(intro4$tier, "lead"),
        "Plant Diversity: introduced share at a late-summer survey states no driver and says the link is expected only in a spring survey (decision K); a spring survey keeps winter rain")
  check(identical(attr(srer8, "survey")$note,
                  "NEON's yearly survey here is usually in August, so this card uses the summer monsoon rain of the same year. Rain after the survey is in that total.") &&
          identical(attr(jorn4, "survey")$note, "NEON's yearly survey here is usually in April, so this card uses the winter rain before it.") &&
          is.null(attr(intro8, "survey")$note) && is.null(attr(intro4, "survey")$note),
        "the survey note is Plant Diversity's text, on the richness card only")
  check(identical(pri(b, "SRER", "plant_richness_m2")$driver, c("precip_winter", "precip_monsoon")) &&
          is.null(attr(pri(b, "SRER", "plant_richness_m2"), "survey")) &&
          identical(pri(b, "KONZ", "plant_richness_m2", 8L)$driver, pri(b, "KONZ", "plant_richness_m2")$driver),
        "with no survey month, or outside a two-season setting, the stated rows are left as they are")
  yr <- data.frame(year = 2014:2025, value = b$seasonal$precip_monsoon[b$seasonal$site == "SRER" & b$seasonal$year %in% 2014:2025])
  tl <- run(b, "SRER", "plant_richness_m2", yr, explore = c(precip_gs = 0L), nperm = 300L, survey_month = 8L)
  cl <- card(tl, "Species per quadrat", "plant species")
  check(identical(tl$links$driver[tl$links$role == "lead"], "precip_monsoon") && identical(tl$links$driver[tl$links$role == "second"], "precip_winter") &&
          tl$tried == 2L && grepl(" for this one stated test and 0\\.[0-9]{3} when both seasonal drivers on this card are counted\\.$", cl$caveat) &&
          identical(cl$note, attr(srer8, "survey")$note),
        "the August card at SRER leads with monsoon rain, counts the winter kept as second, prints both p values and carries the survey note")
  t03 <- run(b, "SRER", "plant_richness_m2", yr[1:3, ], nperm = 200L, survey_month = 8L)
  c03 <- card(t03, "Species per quadrat", "plant species")
  z03 <- card(run(b, "SRER", "plant_richness_m2", yr[0, ], nperm = 200L, survey_month = 8L), "Species per quadrat", "plant species")
  check(isTRUE(all(t03$links$lag[t03$links$role == "lead"] == 0L)) && identical(c03$caveat, "3 of 6 years so far.") &&
          identical(z03$caveat, "0 usable years so far.") && identical(c3$caveat, "4 of 6 year-pairs so far."),
        "a same-year driver counts years and a lagged one counts year-pairs; the two words stay apart (lead decision 4)")
  ci <- card(run(b, "SRER", "plant_intro_pct", yr, explore = c(precip_gs = 0L), nperm = 300L, survey_month = 8L),
             "Introduced share of cover", "introduced plants")
  check(ci$tier == "none" && identical(ci$caveat, "Waiting for a spring survey.") &&
          identical(ci$driver, "No weather driver is stated for introduced plants here. A link with winter rain is expected only in a spring survey; NEON's yearly survey here is usually in August, during the summer monsoon."),
        "the August introduced-share card reads the lead's sentence and waits for a spring survey (decision K)")
  if (STAGING) {
    pd <- new.env(); old_env <- new.env()
    sys.source(file.path(fixtures, "climate_2026-12-1.R"), envir = old_env)
    for (fn in c("climate_setting", "climate_priors_for")) assign(fn, get(fn, envir = old_env), envir = pd)
    sys.source(file.path(fixtures, "pd_survey_9fa6709.R"), envir = pd)
    bold <- old_env$climate_load(file.path(data_dir, "climate.rds"))
    same_choice <- same_note <- kept_second <- logical(0)
    lead_none <- function(p) p[p$tier %in% c("lead", "none"), c("tier", "driver")]
    for (s in c("SRER", "JORN")) for (r in c("plant_richness_m2", "plant_intro_pct")) for (m in 1:12) {
      a <- pd$climate_priors_for(pd$clim_for_survey(bold, s, r, m), s, r)
      n <- pri(b, s, r, m)
      key <- sprintf("%s %s %d", s, r, m)
      same_choice[key] <- identical(lead_none(a)$tier, lead_none(n)$tier) && identical(lead_none(a)$driver, lead_none(n)$driver)
      kept_second[key] <- any(n$tier == "second") && identical(n$driver[n$tier == "second"], "precip_winter") && isTRUE(attr(n, "survey")$kept)
      same_note[key] <- identical(pd$clim_survey_note("monsoon_desert", r, m), attr(n, "survey")$note)
    }
    months_of <- function(v) as.integer(sub(".* ", "", names(v)))
    check(all(same_choice[months_of(same_choice) %in% 1:10]) && !any(same_choice[months_of(same_choice) %in% 11:12]),
          "the shared rule picks Plant Diversity's lead or no-driver row in every month 1 to 10; in November and December it follows the monsoon that just ended, where the app took winter (no site surveys then)")
    rich <- grepl("richness", names(kept_second))
    check(all(kept_second[rich & months_of(kept_second) %in% 7:12]) && !any(kept_second[rich & months_of(kept_second) %in% 1:6]) &&
            !any(kept_second[!rich]),
          "from July to December the richness card also keeps the winter that ended before the survey as second (decision H), so only the counted p moves; the introduced-share card has one season and keeps none")
    check(all(same_note[months_of(same_note) %in% 4:9]) &&
            !any(same_note[grepl("richness", names(same_note)) & months_of(same_note) %in% c(1:3, 10:12)]),
          "the note matches Plant Diversity's text for surveys in April to September; in January to March and October it says whether the season was still under way")
  } else skip("the survey rule against Plant Diversity's own functions (needs tests/fixtures)")

  # ---- vegetation: stated, never tested ------------------------------------------------------------
  veg_y <- data.frame(year = 2008:2025, value = seq(0.1, 0.9, length.out = 18))
  veg_cards <- lapply(CLIMATE_TERRESTRIAL_SITES, function(s) {
    t <- run(b, s, "veg_dbh_increment", veg_y, explore = c(precip_gs = 0L, temp_spring = 0L), nperm = 200L)
    list(t = t, c = card(t, "Tree growth", "trees"))
  })
  vl <- do.call(rbind, lapply(veg_cards, function(v) v$t$links))
  check(nrow(vl) > 0L && all(is.na(vl$r)) && all(is.na(vl$p)) && all(vl$tier == "not_tested") && all(vl$role == "lead") &&
          all(vapply(veg_cards, function(v) v$t$tried == 0L && isFALSE(v$t$testable), logical(1))) &&
          !any(grepl("r = |p = |p under", unlist(lapply(veg_cards, function(v) unlist(v$c))))),
        "the vegetation response never returns an r or a p, at any of the 47 sites, even for a perfectly smooth series")
  harv_veg <- veg_cards[[which(CLIMATE_TERRESTRIAL_SITES == "HARV")]]$c
  srer_veg <- veg_cards[[which(CLIMATE_TERRESTRIAL_SITES == "SRER")]]$c
  check(harv_veg$tier == "not_tested" && grepl("^Expected main driver: April to September rain minus evaporative demand\\.$", harv_veg$driver) &&
          identical(harv_veg$caveat, "Not tested in this release: 18 years on file.") &&
          srer_veg$tier == "none" && grepl("remeasured every 3 to 5 years", srer_veg$driver) &&
          identical(srer_veg$caveat, "Waiting for a yearly measure of woody growth, which this product does not take here."),
        "HARV states its expectation and says it is not tested; SRER says why there is no yearly number")
} else skip("the terrestrial file, its cards, the six live apps, the survey month and Vegetation (data/climate.rds not in this copy)")

# ---- the aquatic bundle ------------------------------------------------------------------------
if (HAS_AQUATIC) {
  aq <- climate_load(file.path(data_dir, "climate_aquatic.rds"))
  check(!is.null(aq) && isTRUE(climate_validate_aquatic(aq, 34L)) && setequal(aq$settings$site, CLIMATE_AQUATIC_SITES) &&
          identical(aq$meta$domain, "aquatic") && aq$meta$years[1] == 1991L && aq$meta$years[2] >= 2025L &&
          (!STAGING || identical(aq$meta$years, c(1991L, 2025L))) && identical(aq$meta$settings_rules, "2026-12-4") &&
          nrow(aq$priors) == 68L && all(.clim_setting_domain(aq$priors$setting) == "aquatic"),
        "data/climate_aquatic.rds loads, holds the 34 aquatic sites from 1991, built with the 2026-12-4 setting rules, with the 68 aquatic rows of the table")
  check(length(intersect(CLIMATE_AQUATIC_SITES, CLIMATE_TERRESTRIAL_SITES)) == 0L, "no aquatic site code is a terrestrial code")
  aqs <- utils::read.csv(file.path(data_dir, "aquatic_settings.csv"), stringsAsFactors = FALSE)
  raw_aq <- readRDS(file.path(data_dir, "climate_aquatic.rds"))
  check(identical(unique(aqs$rules_version), CLIMATE_AQUATIC_RULES_VERSION) && identical(raw_aq$meta$settings_rules, CLIMATE_AQUATIC_RULES_VERSION) &&
          identical(raw_aq$meta$priors_version, CLIMATE_PRIORS_VERSION) && identical(unique(raw_aq$priors$version), CLIMATE_PRIORS_VERSION),
        "data/aquatic_settings.csv and the table inside data/climate_aquatic.rds are this release's, so a sync that copies one aquatic file and not the other fails here")
  m <- merge(aq$pixel, aqs[, c("site", "lat", "lng", "setting", "waterbody")], by = "site", suffixes = c("", ".csv"))
  check(nrow(m) == 34L && isTRUE(all.equal(m$lat, m$lat.csv)) && isTRUE(all.equal(m$lng, m$lng.csv)) &&
          identical(m$setting, aq$settings$setting[match(m$site, aq$settings$site)]),
        "each aquatic site was pulled at the coordinates in data/aquatic_settings.csv, and the table matches the bundle")
  if (HAS_TERRESTRIAL) {
    near <- vapply(seq_len(nrow(m)), function(i) any(abs(raw$pixel$lat - m$lat[i]) < 1e-6 & abs(raw$pixel$lng - m$lng[i]) < 1e-6), logical(1))
    check(!any(near) && !any(aq$pixel$site %in% raw$pixel$site),
          "no aquatic site was pulled at a terrestrial site's coordinates, and neither file holds the other's sites")
  } else skip("aquatic coordinates against the terrestrial file (data/climate.rds not in this copy)")
  caveat_sites <- aqs$site[!is.na(aqs$pixel_caveat) & nzchar(aqs$pixel_caveat)]
  snow6 <- c("BLDE", "COMO", "MCRA", "REDB", "TECR", "WLOU"); basin3 <- c("ARIK", "BLUE", "SYCA")
  blank <- function(v) ifelse(is.na(v), "", v)
  check(setequal(caveat_sites, c(snow6, basin3)) && setequal(CLIMATE_AQUATIC_SNOW_CAVEAT_SITES, snow6) &&
          setequal(CLIMATE_AQUATIC_BASIN_CAVEAT_SITES, basin3) && setequal(CLIMATE_AQUATIC_PIXEL_CAVEAT_SITES, c(snow6, basin3)) &&
          all(aqs$pixel_caveat[match(snow6, aqs$site)] == CLIMATE_AQUATIC_PIXEL_CAVEAT) &&
          all(aqs$pixel_caveat[match(basin3, aqs$site)] == CLIMATE_AQUATIC_BASIN_CAVEAT) &&
          identical(CLIMATE_AQUATIC_PIXEL_CAVEAT, "Weather is read at the sampling point, so snow that falls higher in the catchment is not counted.") &&
          identical(CLIMATE_AQUATIC_BASIN_CAVEAT, "Weather is read at the sampling point; this stream drains a far larger area.") &&
          identical(blank(aq$settings$pixel_caveat[match(aqs$site, aq$settings$site)]), blank(aqs$pixel_caveat)),
        "the pixel caveat (decision I): snow higher in the catchment at the six snow-fed sites, a far larger drainage at ARIK, BLUE and SYCA, the same in data/aquatic_settings.csv and in the bundle, and at no other site")
  wb <- aq$settings[, c("site", "waterbody")]
  again <- climate_settings_aquatic(aq$normals, aq$climatology, wb)
  check(identical(again$setting, aq$settings$setting) && identical(again$rule, aq$settings$rule) &&
          identical(again$preseason_months, aq$settings$preseason_months) && length(unique(aq$settings$setting)) == 16L,
        "every aquatic site's setting and pre-season window is what the rules give for its own normals; all 16 settings are used")
  # Each site's setting in 2026-12-2, before the lake cold guard and the new labels (decision J).
  SET_2026_12_2 <- c(ARIK = "aq_dryland_stream", BARC = "aq_warm_lake", BIGC = "aq_winter_wet_stream", BLDE = "aq_snowmelt_stream",
                     BLUE = "aq_plains_stream", BLWA = "aq_large_river", CARI = "aq_arctic_stream", COMO = "aq_snowmelt_stream",
                     CRAM = "aq_icecovered_lake", CUPE = "aq_tropical_stream", FLNT = "aq_large_river", GUIL = "aq_tropical_stream",
                     HOPB = "aq_humid_stream", KING = "aq_plains_stream", LECO = "aq_humid_stream", LEWI = "aq_humid_stream",
                     LIRO = "aq_icecovered_lake", MART = "aq_maritime_stream", MAYF = "aq_southeast_stream", MCDI = "aq_plains_stream",
                     MCRA = "aq_maritime_stream", OKSR = "aq_arctic_stream", POSE = "aq_humid_stream", PRIN = "aq_plains_stream",
                     PRLA = "aq_prairie_lake", PRPO = "aq_prairie_lake", REDB = "aq_mountain_dry_stream", SUGG = "aq_warm_lake",
                     SYCA = "aq_desert_stream", TECR = "aq_winter_wet_stream", TOMB = "aq_large_river", TOOK = "aq_arctic_lake",
                     WALK = "aq_humid_stream", WLOU = "aq_snowmelt_stream")
  check(length(SET_2026_12_2) == 34L && setequal(names(SET_2026_12_2), aq$settings$site) &&
          identical(stats::setNames(aq$settings$setting, aq$settings$site)[names(SET_2026_12_2)], SET_2026_12_2),
        "no aquatic site changed setting in 2026-12-3: the lake cold guard and the new labels leave all 34 where 2026-12-2 put them (decision J)")
  fact_of <- function(s) aq$settings$fact[aq$settings$site == s]; betw <- function(s) aq$settings$between[aq$settings$site == s]
  check(identical(fact_of("COMO"), "Snowmelt stream: the modelled peak snowpack holds 32% of a year's precipitation.") &&
          identical(betw("BLDE"), "The modelled snowpack at the sampling point peaks at about a fifth of the year's precipitation, the least of the three snowmelt streams.") &&
          identical(betw("REDB"), "Most precipitation falls October to March, but the modelled snowpack at the sampling point peaks at only 8% of the year's total.") &&
          identical(betw("HOPB"), "The modelled snowpack at the sampling point peaks at 12% of the year's precipitation, close to the 15% that marks a snowmelt stream.") &&
          grepl("the modelled snowpack at the sampling point peaks at a tenth of the year's precipitation", betw("TECR"), fixed = TRUE) &&
          identical(betw("BLUE"), "Close to the humid streams: precipitation covers 87% of evaporative demand, just under the 90% that marks a humid stream.") &&
          all(aq$settings$setting_label[aq$settings$setting == "aq_arctic_stream"] == "Arctic and subarctic stream") &&
          grepl("^Arctic and subarctic stream: ", fact_of("CARI")) &&
          all(grepl("modelled", grep("snowpack", c(aq$settings$fact, aq$settings$between), value = TRUE), fixed = TRUE)) &&
          !any(grepl("usual peak snowpack|\\bcut\\b", c(aq$settings$fact, aq$settings$between), perl = TRUE)),
        "snow lines say the snowpack is modelled at the sampling point (decision I); BLUE's line names no cut, and the Arctic streams read Arctic and subarctic")
  syca <- as.list(aq$normals[aq$normals$site == "SYCA", ])
  sy <- climate_setting(aq, "SYCA")
  check(identical(sy$setting, "aq_desert_stream") && grepl("winter-rain led", sy$setting_label) &&
          syca$share_oct_mar >= 0.65 && syca$share_jas <= 0.30 && syca$t_cold > 5 && syca$aridity < 0.5 &&
          identical(sy$fact, "Desert stream, winter-rain led: 68% of the year's precipitation falls October to March and 25% in July to September."),
        "Sycamore Creek classifies as a winter-rain led desert stream from its own pixel (68% October to March)")
  sp <- pri(aq, "SYCA", "swc_spc")
  check(identical(sp$driver[sp$tier == "lead"], "precip_winter") && identical(sp$driver[sp$tier == "second"], "precip_monsoon"),
        "at SYCA conductance leads with October to March precipitation; the monsoon is second")
  ins <- function(s) aq$settings$setting[aq$settings$site == s]
  check(all(vapply(c("BLWA", "FLNT", "TOMB"), ins, "") == "aq_large_river") && ins("TOOK") == "aq_arctic_lake" &&
          all(vapply(c("PRLA", "PRPO"), ins, "") == "aq_prairie_lake") && all(vapply(c("CRAM", "LIRO"), ins, "") == "aq_icecovered_lake") &&
          all(vapply(c("BARC", "SUGG"), ins, "") == "aq_warm_lake") && all(vapply(c("COMO", "WLOU", "BLDE"), ins, "") == "aq_snowmelt_stream") &&
          ins("ARIK") == "aq_dryland_stream" && ins("REDB") == "aq_mountain_dry_stream" && ins("MAYF") == "aq_southeast_stream",
        "the merged rules place the sites the two design notes disagreed on as proposed to the lead")

  # Cross-domain refusal, with the file to load instead (the terrestrial file's half is above).
  y_any <- data.frame(year = 2014:2025, value = as.numeric(1:12))
  e2 <- errmsg(climate_setting(aq, "SRER")); e5 <- errmsg(climate_driver_test(aq, "SYCA", "mammal_cpue", y_any))
  check(grepl("^SRER is a terrestrial site\\. Its weather is in data/climate\\.rds", e2) &&
          identical(e5, "mammal_cpue is measured at terrestrial sites; load data/climate.rds for it.") && is.null(climate_setting(aq, "ZZZZ")),
        "the aquatic file refuses a terrestrial code and a terrestrial response, naming the file to load")

  # Water year: the windows are taken inside the response's water year.
  mo <- aq$monthly[aq$monthly$site == "SYCA", ]
  wy_sum <- function(Y, months) sum(mo$precip_mm[(mo$year == Y - 1L & mo$month >= 10L & mo$month %in% months) |
                                                   (mo$year == Y & mo$month <= 9L & mo$month %in% months)])
  ser <- function(d) climate_driver_series(aq, "SYCA", d)
  check(isTRUE(all.equal(ser("precip_winter")$x[ser("precip_winter")$year == 2020], wy_sum(2020L, c(10:12, 1:3)), tolerance = 1e-6)) &&
          isTRUE(all.equal(ser("precip_wy")$x[ser("precip_wy")$year == 2020], wy_sum(2020L, 1:12), tolerance = 1e-6)) &&
          isTRUE(all.equal(ser("precip_monsoon")$x[ser("precip_monsoon")$year == 2020], wy_sum(2020L, 7:9), tolerance = 1e-6)),
        "for water year 2020 at SYCA the winter is October 2019 to March 2020 and the whole year October 2019 to September 2020")
  wyr <- 2015:2025
  spc <- data.frame(year = wyr, value = 500 - ser("precip_winter")$x[match(wyr, ser("precip_winter")$year)] / 2 + rep(c(-20, 20), length.out = length(wyr)))
  tw <- run(aq, "SYCA", "swc_spc", spc, explore = c(precip_wet_trop = 0L, temp_preseason = 0L, precip_spring = 0L), nperm = 500L)
  cw <- card(tw, "Conductance", "conductance")
  lead <- tw$links[tw$links$role == "lead", ]
  check(identical(tw$year_basis, "water_year") && setequal(tw$set_aside, c("precip_wet_trop", "temp_preseason")) &&
          !any(c("precip_wet_trop", "temp_preseason") %in% tw$links$driver) && "precip_spring" %in% tw$links$driver &&
          lead$driver == "precip_winter" && lead$n == length(wyr) && lead$r < -0.8 &&
          isTRUE(all.equal(lead$r, round(stats::cor(spc$value, ser("precip_winter")$x[match(wyr, ser("precip_winter")$year)]), 2))),
        "a water-year response pairs each water year with its own winter and sets aside windows that cross two water years")
  check(grepl("in water years with a wetter October to March", cw$driver) && grepl(sprintf("over %d water years, 2015 to 2025", length(wyr)), cw$driver),
        "the water-year card says water years")
  cw3 <- card(run(aq, "SYCA", "swc_spc", spc[1:3, ], nperm = 200L), "Conductance", "conductance")
  check(identical(cw3$caveat, "3 of 6 water years so far.") && !grepl("r = ", paste(cw3$driver, cw3$caveat)),
        "under six water years the card counts them and shows no r")
  ti <- run(aq, "SYCA", "inv_density", spc, explore = c(precip_wet_trop = 0L), nperm = 200L)
  check(identical(ti$year_basis, "calendar") && "precip_wet_trop" %in% ti$links$driver && !length(ti$set_aside),
        "a calendar-year aquatic response keeps every window")

  # The survey month at SYCA: bouts January to June follow the winter.
  e4m <- pri(aq, "SYCA", "inv_ept_share", 4L); e3m <- pri(aq, "SYCA", "inv_ept_share", 3L); e8m <- pri(aq, "SYCA", "inv_ept_share", 8L)
  check(identical(e4m$driver[e4m$tier == "lead"], "precip_winter") && identical(e3m$driver[e3m$tier == "lead"], "precip_winter") &&
          identical(e4m$driver[e4m$tier == "second"], "precip_monsoon") && identical(e4m$lag_years[e4m$tier == "second"], 1L) &&
          is.null(attr(e4m, "survey")$note),
        "Inverts at SYCA: a bout in March or April follows the winter; the monsoon of the year before stays second")
  check(identical(e8m$tier[e8m$driver == ""], "none") &&
          identical(e8m$reason[e8m$tier == "none"], "A link with winter rain is expected only in a spring survey; NEON's yearly survey here is usually in August, during the summer monsoon") &&
          identical(e8m$driver[e8m$tier == "second"], "precip_monsoon"),
        "an August bout at SYCA would state no same-year driver, keeping only the lagged monsoon row")

  # Aquatic cards: a lake states no driver, a snowmelt stream names peak snow water.
  cb <- card(run(aq, "BLWA", "swc_spc", spc, nperm = 200L), "Conductance", "conductance")
  cc <- card(run(aq, "COMO", "swc_spc", spc, nperm = 200L), "Conductance", "conductance")
  cp <- card(run(aq, "PRPO", "swc_spc", spc, nperm = 200L), "Conductance", "conductance")
  check(cb$tier == "none" && identical(cb$caveat, "Waiting for NEON discharge or basin-mean precipitation.") &&
          grepl("^Expected main driver: peak snow water \\(modelled\\)\\.", cc$driver) &&
          cp$tier == "none" && grepl("closed-basin prairie ponds", cp$driver),
        "a large river and a prairie lake state no driver; a snowmelt stream names peak snow water, lower case in mid-sentence (decision K)")
  pcards <- lapply(snow6, function(s) card(run(aq, s, "inv_density", spc, nperm = 200L), "Density", "invertebrates"))
  bcards <- lapply(basin3, function(s) card(run(aq, s, "inv_density", spc, nperm = 200L), "Density", "invertebrates"))
  check(all(vapply(pcards, function(x) identical(x$pixel_caveat, CLIMATE_AQUATIC_PIXEL_CAVEAT), logical(1))) &&
          all(vapply(bcards, function(x) identical(x$pixel_caveat, CLIMATE_AQUATIC_BASIN_CAVEAT), logical(1))) &&
          identical(cc$pixel_caveat, CLIMATE_AQUATIC_PIXEL_CAVEAT) && identical(cw$pixel_caveat, CLIMATE_AQUATIC_BASIN_CAVEAT) &&
          is.null(cb$pixel_caveat) && is.null(cp$pixel_caveat) && (!HAS_TERRESTRIAL || is.null(c1$pixel_caveat)),
        "the card prints the snow caveat at the six snow-fed sites and the drainage caveat at ARIK, BLUE and SYCA, as one short line, and at no other site")
} else skip("the aquatic bundle (data/climate_aquatic.rds not in this copy)")

# ---- every app and the Atlas, 2026-12-3 against this release ------------------------------------
# suite_2026-12-3.rds and suite_2026-12-4.rds hold what each release gives for every site and
# response the nine product apps and the Atlas use, each called as that app calls the layer
# (scripts/make_regression_fixture.R --suite, inputs in suite_feeds_2026-12-06.rds); the second was
# made from this layer, table and weather files. scripts/compare_golden.R lists each changed line.
if (STAGING) {
  s3 <- readRDS(file.path(fixtures, "suite_2026-12-3.rds")); s4 <- readRDS(file.path(fixtures, "suite_2026-12-4.rds"))
  decided <- c("app", "response", "site", "survey_month", "links", "tried", "none")
  same_links <- vapply(seq_along(s4$results), function(i) identical(s3$results[[i]][decided], s4$results[[i]][decided]), logical(1))
  line_diff <- why_diff <- character(0)
  for (i in seq_along(s4$results)) {
    a <- s3$results[[i]]; z <- s4$results[[i]]; id <- paste(a$app, a$site, a$response)
    for (f in union(names(a$lines), names(z$lines))) if (!identical(a$lines[[f]], z$lines[[f]])) line_diff <- c(line_diff, paste(id, f))
    for (f in union(names(a$why), names(z$why))) if (!identical(a$why[[f]], z$why[[f]])) why_diff <- c(why_diff, paste(id, f))
  }
  wfiles <- file.path(data_dir, c("climate.rds", "climate_aquatic.rds"))
  check(length(s4$results) == 1016L && length(unique(vapply(s4$results, `[[`, "", "app"))) == 10L && all(same_links) &&
          identical(s4$layer_md5, .clim_text_md5(file.path(root, "R", "climate.R"))) && identical(s4$table_md5, CLIMATE_PRIORS_MD5) &&
          identical(s4$bundle_md5, unname(tools::md5sum(wfiles))) &&
          identical(s3$layer_md5, .clim_text_md5(file.path(fixtures, "climate_2026-12-3.R"))) &&
          identical(s3$table_md5, .clim_text_md5(file.path(fixtures, "driver_priors_2026-12-3.csv"))) &&
          identical(s3$inputs_md5, unname(tools::md5sum(file.path(fixtures, "suite_feeds_2026-12-06.rds")))) && identical(s4$inputs_md5, s3$inputs_md5) &&
          setequal(line_diff, c("inverts SYCA inv_density driver", "atlas SYCA inv_density driver")) && length(why_diff) == 44L,
        "every site and response of the nine apps and the Atlas, 1,016 in all, called as each app calls the layer: every link table and driver tried is 2026-12-3's, and two card lines changed, the desert stream density reason at SYCA in Inverts and in the Atlas")
} else skip("every app and the Atlas against 2026-12-3 (needs tests/fixtures)")

# ---- the loader and the release check each app runs in CI (lead decision 6) ---------------------
# Without the table beside it, a weather file's own copy of the table counts only if it is this
# release's, so an app that does not publish data/driver_priors.csv shows no card rather than an
# older release's drivers.
if (HAS_TERRESTRIAL) {
  lone_t <- file.path(tempfile("lone"), "data"); dir.create(lone_t, recursive = TRUE)
  invisible(file.copy(file.path(data_dir, "climate.rds"), lone_t))
  wl <- character(0)
  lt <- withCallingHandlers(climate_load(file.path(lone_t, "climate.rds")),
                            warning = function(w) { wl <<- c(wl, conditionMessage(w)); invokeRestart("muffleWarning") })
  as_built <- climate_load(file.path(lone_t, "climate.rds"), priors = NULL)
  check(is.null(lt) && length(wl) == 1L && grepl("is version 2026-12-1, not 2026-12-4, so no driver card is shown", wl, fixed = TRUE) &&
          identical(as_built$meta$priors_version, "2026-12-1"),
        "the terrestrial file without the table beside it shows no card and says why, rather than state 2026-12-1's drivers")
}
if (HAS_AQUATIC) {
  lone_a <- file.path(tempfile("lone"), "data"); dir.create(lone_a, recursive = TRUE)
  invisible(file.copy(file.path(data_dir, "climate_aquatic.rds"), lone_a))
  la <- tryCatch(climate_load(file.path(lone_a, "climate_aquatic.rds")), warning = function(w) NULL)
  check(!is.null(la) && nrow(la$priors) == 68L && identical(la$meta$priors_version, "2026-12-4"),
        "the aquatic file, built with this release's table, still reads its own copy when the table beside it is missing")
}
RESP_OF <- c(terrestrial = "mammal_cpue", aquatic = "swc_spc")
ci_copy <- function(files) {
  d <- file.path(tempfile("cicheck"), "data"); dir.create(d, recursive = TRUE)
  invisible(file.copy(file.path(data_dir, files), d))
  d
}
ci_err <- function(...) errmsg(climate_ci_check(...))
ok_here <- climate_ci_check(data_dir, KINDS, unname(RESP_OF[KINDS]), manifest = NULL)
check(identical(ok_here$priors_md5, CLIMATE_PRIORS_MD5) && identical(ok_here$priors_version, "2026-12-4") && all(KINDS %in% names(ok_here)),
      sprintf("climate_ci_check passes on this copy's table and %s weather", paste(KINDS, collapse = " and ")))
d_edit <- ci_copy(c("driver_priors.csv", WFILE[[K1]]))
q <- utils::read.csv(pri_path, stringsAsFactors = FALSE, na.strings = "NA", encoding = "UTF-8")
q$reason[1] <- paste(q$reason[1], "Edited.")
utils::write.csv(q, file.path(d_edit, "driver_priors.csv"), row.names = FALSE, na = "")
d_crlf <- ci_copy(c("driver_priors.csv", WFILE[[K1]]))
writeBin(charToRaw(paste0(paste(readLines(pri_path, encoding = "UTF-8"), collapse = "\r\n"), "\r\n")), file.path(d_crlf, "driver_priors.csv"))
check(grepl("driver_priors.csv is missing", ci_err(ci_copy(WFILE[[K1]]), K1, manifest = NULL), fixed = TRUE) &&
        !nzchar(errmsg(climate_read_priors(file.path(d_edit, "driver_priors.csv")))) &&
        grepl("is not the version 2026-12-4 table this layer was released with", ci_err(d_edit, K1, manifest = NULL), fixed = TRUE) &&
        !nzchar(ci_err(d_crlf, K1, manifest = NULL)) &&
        !identical(unname(tools::md5sum(file.path(d_crlf, "driver_priors.csv"))), CLIMATE_PRIORS_MD5),
      "the release check stops on a missing table and on an edited one that still passes its checks, and passes a copy with Windows line endings")
d_w <- ci_copy("driver_priors.csv")
e_missing_w <- ci_err(d_w, K1, manifest = NULL)
invisible(file.copy(file.path(data_dir, WFILE[[K1]]), file.path(d_w, WFILE[[K2]])))
d_ok <- ci_copy(c("driver_priors.csv", WFILE[[K1]]))
check(grepl(paste(WFILE[[K1]], "is missing"), e_missing_w, fixed = TRUE) &&
        grepl(sprintf("holds %s sites, not %s ones", K1, K2), ci_err(d_w, K2, manifest = NULL), fixed = TRUE) &&
        grepl(sprintf("%s is measured at %s sites", RESP_OF[[K2]], K2), ci_err(d_ok, K1, RESP_OF[[K2]], manifest = NULL), fixed = TRUE) &&
        grepl("fish_count is not a response this layer knows", ci_err(d_ok, K1, "fish_count", manifest = NULL), fixed = TRUE) &&
        grepl("kinds must be", ci_err(d_ok, "marine", manifest = NULL), fixed = TRUE),
      "it stops on a missing weather file, a file of the other kind, a response of the other kind, an unknown response and an unknown kind")
d_set <- ci_copy(c("driver_priors.csv", WFILE[[K1]]))
bx <- readRDS(file.path(d_set, WFILE[[K1]]))
labels_k1 <- names(if (K1 == "aquatic") CLIMATE_AQUATIC_SETTING_LABELS else CLIMATE_SETTING_LABELS)
bx$settings$setting[1] <- setdiff(labels_k1, bx$settings$setting[1])[1]
saveRDS(bx, file.path(d_set, WFILE[[K1]]))
check(grepl("holds settings that this layer's rules do not give for its own normals", ci_err(d_set, K1, manifest = NULL), fixed = TRUE),
      "it stops on a weather file whose settings this layer's rules do not give")
if (HAS_AQUATIC) {
  d_rules <- ci_copy(c("driver_priors.csv", "climate_aquatic.rds"))
  ba <- readRDS(file.path(d_rules, "climate_aquatic.rds")); ba$meta$settings_rules <- "2026-12-3"
  saveRDS(ba, file.path(d_rules, "climate_aquatic.rds"))
  e_rules <- ci_err(d_rules, "aquatic", manifest = NULL)
  check(grepl("climate_aquatic.rds was built with the aquatic setting rules 2026-12-3, not 2026-12-4.", e_rules, fixed = TRUE) &&
          grepl("Copy it and ", e_rules, fixed = TRUE) && grepl("aquatic_settings.csv from the same release as R/climate.R", e_rules, fixed = TRUE) &&
          grepl("Rscript --vanilla scripts/refresh_climate.R --aquatic --settings-only", e_rules, fixed = TRUE),
        "it stops on an aquatic file built for 2026-12-3, naming the file and the fix: copy it and data/aquatic_settings.csv from the release, or rebuild both with the settings-only command")
}
d_m <- ci_copy(c("driver_priors.csv", WFILE[[K1]]))
mf <- file.path(dirname(d_m), "manifest.json")
listed <- function(paths) writeLines(c("{", "  \"files\": {", paste0("    \"", paths, "\": {\"checksum\": \"0\"}", c(rep(",", length(paths) - 1L), "")), "  }", "}"), mf)
listed(c("R/climate.R", paste0("data/", WFILE[[K1]])))
e_m <- ci_err(d_m, K1)
listed(c("R/climate.R", "data/driver_priors.csv", paste0("data/", WFILE[[K1]])))
m_ok <- climate_ci_check(d_m, K1)
check(grepl("^Driver cards may not show on Connect: ", e_m) && grepl("does not list data/driver_priors.csv,", e_m, fixed = TRUE) &&
        identical(m_ok$manifest, mf) && !nzchar(ci_err(d_m, K1, manifest = file.path(dirname(d_m), "absent.json"))),
      "it stops when manifest.json leaves out a file the cards need, since Connect publishes only what it lists, and passes once it is listed")
if (STAGING) {
  check(identical(unname(tools::md5sum(pri_path)), CLIMATE_PRIORS_MD5) && identical(CLIMATE_PRIORS_MD5, "97cccfda3e046e6c99cd35c8a3fa8a16") &&
          identical(unname(tools::md5sum(file.path(data_dir, "climate.rds"))), "7996ccc3a5c60d351502d88b960cac1c") &&
          identical(unname(tools::md5sum(file.path(root, "R", "climate.R"))), LAYER_MD5),
        "release claims: data/driver_priors.csv is the table R/climate.R pins (md5 97cccfda), R/climate.R is the file this test pins, and data/climate.rds is byte for byte the 2026-12-1 file (md5 7996ccc3)")
} else skip("the byte-level release claims (staging only; an app copy checks content)")

AMP1 <- 1.0
# ---- edges and a fresh recomputation (review, 2026-12-05): these run in every copy ----------------
check(tier("lead", 9, 0.9, 0.004, 0.004, 0.5, 0.98, 0.9, "+", "moderate") == "suggestive" &&
        tier("lead", 10, 0.9, 0.004, 0.004, 0.5, 0.98, 0.9, "+", "moderate") == "supported" &&
        tier("lead", 10, 0.9, 0.01, 0.01, 0.5, 0.98, 0.9, "+", "moderate") == "suggestive" &&
        tier("lead", 8, 0.75, 0.05, 0.05, 0.1, 0.95, 0.7, "+") == "no_clear_link" &&
        tier("lead", 8, 0.75, 0.049, 0.2, 0.1, 0.95, 0.7, "+") == "suggestive" &&
        tier("lead", 6, 0.9, 0.03, 0.03, 0.3, 0.99, 0.9, "+") == "suggestive" &&
        tier("lead", 5, 0.9, 0.03, 0.03, 0.3, 0.99, 0.9, "+") == "too_few" &&
        tier("lead", 12, 0.8, 0.004, 0.02, -0.1, 0.94, 0.7, "+", "moderate") == "suggestive" &&
        tier("second", 8, 0.75, 0.01, 0.05, 0.1, 0.95, 0.7, "+") == "no_clear_link",
      "tier edges: 9 pairs never read supported and 10 can; p of exactly 0.05 is no clear link and exactly 0.01 is not supported; 5 pairs say nothing; an interval that reaches zero stops at suggestive")
check(isTRUE(all.equal(.clim_round_p(c(0.0496, 0.0504, 0.00949, 0.0004997501, NA)), c(0.05, 0.05, 0.009, 0.0004997501, NA))) &&
        tier("lead", 8, 0.75, .clim_round_p(0.0496), 0.2, 0.1, 0.95, 0.7, "+") == "no_clear_link",
      "p is rounded to the three decimals the card prints before the tier is decided (decision A), so 0.0496 prints and reads as 0.050, no clear link; a p under 0.0005 stays at its floor rather than become 0")
check(arule(snow_ratio = 0.15) == "aq_snowmelt_stream" && arule(snow_ratio = 0.14) == "aq_humid_stream" &&
        arule(aridity = 0.49, t_cold = 5, share_oct_mar = 0.45) == "aq_desert_stream" &&
        arule(aridity = 0.5, t_cold = 5, share_oct_mar = 0.45) == "aq_plains_stream" &&
        arule(aridity = 0.49, t_cold = 4.9, share_oct_mar = 0.45) == "aq_dryland_stream" &&
        arule(aridity = 0.49, t_cold = 5, share_oct_mar = 0.44) == "aq_dryland_stream" &&
        arule(aridity = 0.89, share_oct_mar = 0.55) == "aq_mountain_dry_stream" && arule(aridity = 0.89, share_oct_mar = 0.54) == "aq_plains_stream" &&
        arule(aridity = 0.9, share_oct_mar = 0.54) == "aq_humid_stream" && arule(aridity = 0.9, t_cold = 5) == "aq_southeast_stream" &&
        arule(aridity = 0.9, t_cold = 4.9) == "aq_humid_stream" &&
        arule(aridity = 0.7, share_oct_mar = 0.70, share_jas = 0.10) == "aq_winter_wet_stream" &&
        arule(aridity = 0.7, share_oct_mar = 0.70, share_jas = 0.11) == "aq_mountain_dry_stream" &&
        arule(aridity = 1.5, share_oct_mar = 0.70, share_jas = 0.10) == "aq_maritime_stream" &&
        arule(months_frozen = 6L) == "aq_arctic_stream" && arule(months_frozen = 5L) == "aq_humid_stream" &&
        arule(t_warm = 27, t_cold = 19.5) == "aq_tropical_stream" && arule(t_warm = 27, t_cold = 19) == "aq_southeast_stream" &&
        arule(waterbody = "lake", months_frozen = 6L, aridity = 0.5) == "aq_arctic_lake" &&
        arule(waterbody = "lake", months_frozen = 5L, aridity = 0.89) == "aq_prairie_lake" &&
        arule(waterbody = "lake", months_frozen = 4L, aridity = 0.9) == "aq_icecovered_lake" &&
        arule(waterbody = "lake", months_frozen = 3L, aridity = 0.9) == "aq_warm_lake",
      "aquatic cut edges: each cut holds at its own value and gives way just past it")
ss <- function(...) climate_survey_season(...)
check(ss("monsoon_desert", 7L)$driver == "precip_monsoon" && isTRUE(ss("monsoon_desert", 7L)$under_way) &&
        ss("monsoon_desert", 6L)$driver == "precip_winter" && isFALSE(ss("monsoon_desert", 6L)$under_way) &&
        ss("monsoon_desert", 3L)$driver == "precip_winter" && isTRUE(ss("monsoon_desert", 3L)$under_way) &&
        ss("monsoon_desert", 12L)$driver == "precip_monsoon" && isFALSE(ss("monsoon_desert", 12L)$under_way) &&
        ss("aq_desert_stream", 10L, "water_year")$driver == "precip_winter" && ss("aq_desert_stream", 6L, "water_year")$driver == "precip_winter" &&
        ss("aq_desert_stream", 7L, "water_year")$driver == "precip_monsoon" && ss("aq_desert_stream", 9L, "water_year")$driver == "precip_monsoon" &&
        is.null(ss("temperate_forest", 7L)),
      "survey month edges: July is the first month that follows the monsoon, June still follows winter, and a water year starts in winter")
check(isFALSE(ss("monsoon_desert", 3L)$other_ended) && isFALSE(ss("monsoon_desert", 6L)$other_ended) &&
        isTRUE(ss("monsoon_desert", 7L)$other_ended) && isTRUE(ss("monsoon_desert", 12L)$other_ended) &&
        isFALSE(ss("aq_desert_stream", 10L, "water_year")$other_ended) && isFALSE(ss("aq_desert_stream", 6L, "water_year")$other_ended) &&
        isTRUE(ss("aq_desert_stream", 7L, "water_year")$other_ended) && isTRUE(ss("aq_desert_stream", 9L, "water_year")$other_ended),
      "the other season counts as ended only when it closed before the survey month in the same year (decision H): the winter by July, never the monsoon before October in a calendar year, and in a water year the winter by July")

# One site with a lag 1 row and a same-year row in either kind of copy.
bb1 <- climate_load(file.path(data_dir, WFILE[[K1]]))
site1 <- if (K1 == "terrestrial") "SRER" else "SYCA"; resp1 <- if (K1 == "terrestrial") "mammal_cpue" else "inv_ept_share"
st1 <- pri(bb1, site1, resp1); st1 <- st1[st1$tier != "none", ]
lead1 <- st1[st1$tier == "lead", ]; lg1 <- as.integer(lead1$lag_years); ds1 <- climate_driver_series(bb1, site1, lead1$driver)
mk1 <- function(years, f) { x <- ds1$x[match(years - lg1, ds1$year)]; data.frame(year = years, value = f(x, seq_along(x))) }
wig <- function(x, i, amp) x + amp * stats::sd(x) * c(1, -1, -1, 1, 1, -1, 1, -1, -1, 1, 1, -1)[i]
check(nrow(st1) == 2L && identical(lead1$sign, "+") && setequal(as.integer(st1$lag_years), 0:1),
      sprintf("%s %s states two rain seasons, one a year back and one in the same year, both expected to raise it", site1, resp1))
t5 <- run(bb1, site1, resp1, mk1(2019:2023, function(x, i) wig(x, i, 0.05))); c5 <- card(t5, "Value")
t6 <- run(bb1, site1, resp1, mk1(2019:2024, function(x, i) wig(x, i, 0.05)))
check(t5$links$n[1] == 5L && t5$links$tier[1] == "too_few" && all(is.na(t5$links$r)) && all(is.na(t5$links$p)) && t5$tried == 0L &&
        grepl("^5 of 6 ", c5$caveat) && !grepl("r = |p = |p under", paste(c5$driver, c5$caveat)) &&
        t6$links$n[1] == 6L && is.finite(t6$links$r[1]) && is.finite(t6$links$p[1]) && t6$links$tier[1] != "too_few" && t6$tried == 2L &&
        all(is.na(t6$links$r_without)) && all(is.na(t6$links$year_without)),
      "five pairs give no r, no p and no verdict even for a near-perfect link; six do")
y_opp <- mk1(2014:2025, function(x, i) wig(-x, i, 0.2)); t_opp <- run(bb1, site1, resp1, y_opp); c_opp <- card(t_opp, "Value")
t_floor <- run(bb1, site1, resp1, y_opp, nperm = 300L)
check(t_opp$links$tier[1] == "opposite" && t_opp$links$r[1] < 0 && all(t_floor$links$p > 0) && all(t_floor$links$p_adj >= t_floor$links$p) && grepl("Value was lower ", c_opp$driver, fixed = TRUE) &&
        !grepl("was higher", c_opp$driver, fixed = TRUE) &&
        grepl("^Opposite to what was expected, not settled: p (= 0\\.[0-9]{3}|under 0\\.001) for this one stated test and (0\\.[0-9]{3}|under 0\\.001) when both seasonal drivers on this card are counted\\.( Without [0-9]{4}, r = [+\u2212]0\\.[0-9]{2}\\.)?$", c_opp$caveat) &&
        !grepl("Suggestive|Supported", c_opp$caveat),
      "a clear link against the stated sign reads opposite, not settled, with both p values (decision F); the result line says the response was lower, and no p is zero")
y_mid <- mk1(2016:2023, function(x, i) wig(x, i, AMP1)); t_mid <- run(bb1, site1, resp1, y_mid); c_mid <- card(t_mid, "Value")
Lm <- t_mid$links[t_mid$links$role == "lead", ]
nums <- as.numeric(regmatches(c_mid$caveat, gregexpr("0\\.[0-9]+", c_mid$caveat))[[1]])
check(Lm$tier == "suggestive" && Lm$r > 0 && grepl("Value was higher ", c_mid$driver, fixed = TRUE) && t_mid$tried == 2L && Lm$p_adj > Lm$p &&
        length(nums) >= 2L && isTRUE(all.equal(nums[1:2], c(Lm$p, Lm$p_adj))) &&
        grepl(" for this one stated test and 0\\.[0-9]{3} when both seasonal drivers on this card are counted\\.", c_mid$caveat),
      "with two drivers tried the caveat prints the stated test's own p, then the larger p that counts both, and says both, not all 2 (decision K)")
li <- which(t_mid$links$role == "lead")
fr <- function(v) sprintf("r = %s%.2f", if (v < 0) "\u2212" else "+", abs(v))
g_on <- t_mid; g_on$links$r_without[li] <- round(Lm$r * 0.4, 2); g_on$links$year_without[li] <- 2019L
g_off <- t_mid; g_off$links$r_without[li] <- round(Lm$r * 0.6, 2); g_off$links$year_without[li] <- 2019L
c_on <- card(g_on, "Value"); c_off <- card(g_off, "Value")
check(endsWith(c_on$caveat, sprintf(" counted. Without 2019, %s.", fr(round(Lm$r * 0.4, 2)))) && !grepl("Without", c_off$caveat, fixed = TRUE) &&
        identical(sub(" Without 2019, .*$", "", c_on$caveat), c_off$caveat),
      "when dropping one year leaves under half the printed r, the caveat names that year and the r without it (decision G); at more than half it says nothing more")
t_e <- t_mid; t_e$links$tier[li] <- "no_clear_link"; c_e <- card(t_e, "Value")
check(grepl(sprintf("^No clear link yet in these 8 (years|year-pairs|water years|water-year pairs), 2016 to 2023: r = [+\u2212]0\\.[0-9]{2}, p = 0\\.[0-9]{2,3}\\. A record this short can only show one beyond about r = \u00b1%s\\.$",
                sprintf("%.2f", Lm$r_need)), c_e$caveat) && is.finite(Lm$r_need) && Lm$r_need > 0 && Lm$r_need < 1,
      "a no-clear-link caveat says \"yet\" and gives the r this record would need, from the same shuffles (decision E)")
shuffles <- .clim_with_seed(7L, lapply(seq_len(2000L), function(j) sample(y_mid$value)))
fresh <- lapply(seq_len(nrow(st1)), function(i) {
  d <- climate_driver_series(bb1, site1, st1$driver[i]); lag <- as.integer(st1$lag_years[i])
  m <- climate_pairs(d, y_mid, lag)
  list(m = m, n = nrow(m), r = stats::cor(m$x, m$y), rd = stats::cor(stats::resid(stats::lm(x ~ year, m)), stats::resid(stats::lm(y ~ year, m))),
       null = vapply(shuffles, function(v) { q <- climate_pairs(d, data.frame(year = y_mid$year, value = v), lag); abs(stats::cor(q$x, q$y)) }, numeric(1)))
})
null_max <- do.call(pmax, lapply(fresh, `[[`, "null"))
round_p <- function(p) if (round(p, 3) == 0) p else round(p, 3)       # three decimals, the floor kept (decision A)
same_numbers <- vapply(seq_len(nrow(st1)), function(i) {
  f <- fresh[[i]]; got <- t_mid$links[t_mid$links$driver == st1$driver[i], ]
  loo <- vapply(seq_len(f$n), function(j) stats::cor(f$m$x[-j], f$m$y[-j]), numeric(1)); jw <- which.min(loo * sign(f$r))
  isTRUE(all.equal(got$r, round(f$r, 2))) && got$n == f$n &&
    isTRUE(all.equal(got$p, round_p((1 + sum(f$null >= abs(f$r) - 1e-9)) / 2001))) &&
    isTRUE(all.equal(got$p_adj, round_p((1 + sum(null_max >= abs(f$r) - 1e-9)) / 2001))) &&
    isTRUE(all.equal(c(got$lo, got$hi), round(tanh(atanh(f$r) + c(-1, 1) * 1.96 / sqrt(f$n - 3)), 2))) &&
    isTRUE(all.equal(got$r_detrended, round(f$rd, 2))) &&
    isTRUE(all.equal(got$r_need, round(unname(stats::quantile(f$null, 0.95, type = 1)), 2))) &&
    isTRUE(all.equal(got$r_without, round(loo[jw], 2))) && identical(got$year_without, as.integer(f$m$response_year[jw]))
}, logical(1))
check(all(same_numbers) && all(vapply(fresh, `[[`, 0L, "n") >= 7L),
      "every r, p, counted p, interval, detrended r, r needed and r without one year on the card is what a fresh pairing at each stated lag gives: 2,000 shuffles from seed 7, the observed order counted as one, the largest |r| across the drivers tried, a 95% interval, the 95th percentile of the shuffled |r|, and the weakest r with one year left out")
if (HAS_AQUATIC) {
  stated <- function(p) p$driver[p$tier != "none"]
  sy <- function(m = NA_integer_) pri(aq, "SYCA", "swc_spc", m)
  check(identical(stated(sy()), c("precip_winter", "precip_monsoon")) && identical(stated(sy(3L)), "precip_winter") &&
          identical(stated(sy(8L)), c("precip_monsoon", "precip_winter")) && identical(sy(8L)$tier, c("lead", "second")) &&
          isTRUE(attr(sy(8L), "survey")$kept) && isFALSE(attr(sy(3L), "survey")$kept) &&
          identical(attr(sy(8L), "survey")$note, "NEON's yearly survey here is usually in August, so this card uses the summer monsoon rain of the same water year. Rain after the survey is in that total."),
        "at the two-season desert stream an August survey leads with the monsoon and keeps the winter that opened the water year as second (decision H); a March survey sets aside the monsoon still to come; the note says water year")
}
# ---- with decisions B, C and D -------------------------------------------------------------------------
c_flat <- card(run(bb1, site1, resp1, data.frame(year = 2016:2023, value = 3)), "Value")
check(c_flat$tier == "too_few" && grepl("^Value did not change over these 8 (years|year-pairs|water years|water-year pairs), so no link can be measured\\.$", c_flat$caveat),
      "a response that never changes says so (decision B); it does not count 8 of 6")
check(grepl("more than one value for a year", errmsg(run(bb1, site1, resp1, rbind(y_mid, y_mid[1, ])))),
      "two values for one year stop the test with a clear message (decision C) rather than count as two years")
check(tier("lead", 12, 0.8, 0.004, 0.02, 0.4, 0.94, 0.3, "+", "moderate") == "suggestive" &&
        tier("lead", 12, 0.8, 0.004, 0.02, 0.4, 0.94, 0.61, "+", "moderate") == "supported",
      "supported needs the detrended r to clear zero, |r| > tanh(1.96 / sqrt(n - 4)), not only to keep its sign (decision D)")

# ---- every card and link made above ---------------------------------------------------------------
links_all <- do.call(rbind, lapply(ALL_LINKS, function(l) l[, c("n", "r", "tier")]))
check(!any(is.finite(links_all$r[links_all$n < 6])) && all(links_all$tier[links_all$n < 6] %in% c("too_few", "not_tested")),
      sprintf("no r under six pairs in any of the %d link rows made here", nrow(links_all)))
check(length(ALL_LINES) > (if (STAGING) 500L else if (HAS_TERRESTRIAL) 100L else 20L) && !any(grepl("P = ", ALL_LINES, fixed = TRUE)) &&
        !any(grepl("(^|[.!?] )[pP] ", ALL_LINES)) &&
        !any(grepl("p = under", ALL_LINES, fixed = TRUE)),
      sprintf("no card line contains \"P = \" or starts a sentence with a p-value (%d lines)", length(ALL_LINES)))
check(!any(grepl("\\b(drives|causes|explains)\\b", ALL_LINES, ignore.case = TRUE)) && !any(grepl("\u2014", ALL_LINES)) &&
        !any(grepl("\\bNA\\b|\\bNaN\\b|\\bInf\\b", ALL_LINES)),
      "no card line says drives, causes or explains, uses an em dash, or prints NA")
check(!any(grepl("all 2 |against a cut|No clear link in these|Opposite to what was expected here|The stated link is", ALL_LINES)) &&
        !any(grepl("[^.] Peak snow water", ALL_LINES)),
      sprintf("no card line keeps a 2026-12-2 phrase: \"all 2\", \"against a cut\", \"No clear link in these\", \"Opposite to what was expected here\", \"The stated link is\", or a capital Peak mid-sentence (%d lines)", length(ALL_LINES)))

# ---- climate_nbsp: a statistic stays on one line of a page (2026-12-4) ----------------------------
# The card's sentences stay plain text (exports, PDFs, copies and these tests read them); an app
# passes a line through climate_nbsp() only where it turns it into HTML. Non-ASCII is typed as
# intToUtf8() and compared byte for byte, so these checks read the same under LANG=C.
NB <- intToUtf8(160L); DEG_C <- paste0(intToUtf8(176L), "C"); MINUS <- intToUtf8(8722L); PLUSMINUS <- intToUtf8(177L)
bytes <- function(x) vapply(x, function(s) if (is.na(s)) NA_character_ else paste(as.character(charToRaw(s)), collapse = " "), "", USE.NAMES = FALSE)
nb_in <- c(driver = paste0("Expected main driver: July to September rain. Catch rate was higher the year after a wetter July to September, ",
                           "r = +0.65 over 12 year-pairs, 2012 to 2023."),
           caveat = paste0("Suggestive, not settled: p = 0.012 for this one stated test and 0.048 when both seasonal drivers on this card are counted. ",
                           "Without 2019, r = ", MINUS, "0.12."),
           short = paste0("No clear link yet in these 8 years, 2016 to 2023: r = +0.21, p = 0.62. ",
                          "A record this short can only show one beyond about r = ", PLUSMINUS, "0.71."),
           setting = paste0("Warm, humid Southeast: the coldest month averages 8 ", DEG_C, " and rain covers 106% of evaporative demand."),
           context = paste0("March to May temperature at the site: 9.4 ", DEG_C, ", the 3rd coldest of 35 years; -2.1 ", DEG_C, " in 1993."),
           alone = paste0("per = 3; rp = 4; up = 5; x.r = 6; R = 2; r=0.5; p under 0.001; 16", DEG_C, "; 8 ", intToUtf8(176L), "F."))
nb_want <- c(paste0("Expected main driver: July to September rain. Catch rate was higher the year after a wetter July to September, ",
                    "r", NB, "=", NB, "+0.65 over 12 year-pairs, 2012 to 2023."),
             paste0("Suggestive, not settled: p", NB, "=", NB, "0.012 for this one stated test and 0.048 when both seasonal drivers on this card are counted. ",
                    "Without 2019, r", NB, "=", NB, MINUS, "0.12."),
             paste0("No clear link yet in these 8 years, 2016 to 2023: r", NB, "=", NB, "+0.21, p", NB, "=", NB, "0.62. ",
                    "A record this short can only show one beyond about r", NB, "=", NB, PLUSMINUS, "0.71."),
             paste0("Warm, humid Southeast: the coldest month averages 8", NB, DEG_C, " and rain covers 106% of evaporative demand."),
             paste0("March to May temperature at the site: 9.4", NB, DEG_C, ", the 3rd coldest of 35 years; -2.1", NB, DEG_C, " in 1993."),
             nb_in[["alone"]])
nb_out <- climate_nbsp(nb_in)
check(identical(bytes(nb_out), bytes(nb_want)) && identical(names(nb_out), names(nb_in)),
      "climate_nbsp() puts a no-break space on each side of the \"=\" in \"r = \" and \"p = \" and between a number and a degree C, and leaves every other \"=\", \"p under\", an unspaced value and degrees F alone")
unmarked <- nb_in[["setting"]]; Encoding(unmarked) <- "unknown"
check(identical(bytes(climate_nbsp(c(a = "r = 1", b = NA))), bytes(c(paste0("r", NB, "=", NB, "1"), NA))) &&
        identical(names(climate_nbsp(c(a = "r = 1", b = NA))), c("a", "b")) &&
        identical(bytes(climate_nbsp(nb_out)), bytes(nb_out)) &&
        identical(bytes(climate_nbsp(unmarked)), bytes(nb_want[4])) &&
        is.null(climate_nbsp(NULL)) && identical(climate_nbsp(1:3), 1:3) && identical(climate_nbsp(character(0)), character(0)) &&
        identical(climate_nbsp(list("r = 1")), list("r = 1")) && identical(climate_nbsp(NA), NA),
      "climate_nbsp() keeps NA and names, changes nothing more on a second call, reads UTF-8 that is not marked as such (source() under LANG=C), and returns anything but text as it was")
# The other signs a page prints beside r and p, typed or as HTML names; a sign with no r or p before
# it, and an unspaced one, stay as they are (2026-12-15).
LE <- intToUtf8(8804L); GE <- intToUtf8(8805L)
nb_signs <- c("<", ">", LE, GE, "&lt;", "&gt;", "&le;", "&ge;")
nb_sign_in <- c(paste0("best of 20, p ", nb_signs, " 0.05; r ", nb_signs, " 0.5"), "p<0.001; if a < b; Map > 3; cup < 4")
nb_sign_want <- c(paste0("best of 20, p", NB, nb_signs, NB, "0.05; r", NB, nb_signs, NB, "0.5"), nb_sign_in[9])
check(identical(bytes(climate_nbsp(nb_sign_in)), bytes(nb_sign_want)) &&
        identical(bytes(climate_nbsp(nb_sign_want)), bytes(nb_sign_want)),
      "climate_nbsp() binds <, >, and the two or-equal signs beside r and p, typed or as HTML names, and leaves every other one alone")
# Every card line made above, plus each weather file's setting lines and the "in context" words for
# its temperature seasons, which carry the degree values.
nb_extra <- character(0)
for (k in KINDS) {
  bk <- climate_load(file.path(data_dir, WFILE[[k]]))
  s_k <- bk$settings$site[1]; y_k <- max(bk$seasonal$year[bk$seasonal$site == s_k])
  t_k <- intersect(CLIMATE_WINDOWS$id[CLIMATE_WINDOWS$var == "temp_c"], names(bk$seasonal))
  nb_extra <- c(nb_extra, bk$settings$fact, bk$settings$between[!is.na(bk$settings$between) & nzchar(bk$settings$between)],
                unlist(lapply(t_k, function(d) climate_rank_words(bk, s_k, d, y_k))))
}
nb_lines <- c(ALL_LINES, nb_extra)
STAT <- paste0("(^|[^[:alnum:]_.])[rp] (=|<|>|", LE, "|", GE, "|&lt;|&gt;|&le;|&ge;) |[0-9] ", DEG_C)
nb_has <- grepl(STAT, nb_lines, perl = TRUE, useBytes = TRUE)
nb_page <- climate_nbsp(nb_lines)
check(!any(grepl(NB, nb_lines, fixed = TRUE, useBytes = TRUE)) &&
        any(grepl("(^|[^[:alnum:]_.])r = ", nb_lines, perl = TRUE, useBytes = TRUE)) &&
        any(grepl("(^|[^[:alnum:]_.])p = ", nb_lines, perl = TRUE, useBytes = TRUE)) &&
        any(grepl(paste0("[0-9] ", DEG_C), nb_lines, perl = TRUE, useBytes = TRUE)) &&
        identical(bytes(gsub(NB, " ", nb_page, fixed = TRUE, useBytes = TRUE)), bytes(nb_lines)) &&
        !any(grepl(STAT, nb_page, perl = TRUE, useBytes = TRUE)) &&
        identical(bytes(nb_page[!nb_has]), bytes(nb_lines[!nb_has])) &&
        identical(bytes(climate_nbsp(nb_page)), bytes(nb_page)),
      sprintf("the card lines stay plain text, and climate_nbsp() binds every r, p and degree value in them and changes nothing else (%d lines, %d with a statistic or a degree value)",
              length(nb_lines), sum(nb_has)))
nb_why <- c(P$reason, P$waiting_for, P$basis, P$source_label)
check(!any(grepl(STAT, nb_why, perl = TRUE, useBytes = TRUE)) && identical(bytes(climate_nbsp(nb_why)), bytes(nb_why)),
      "no reason, wait, basis or source in the table holds an r, a p or a degree value, so the line under \"Why this driver\" needs no climate_nbsp() call (see SYNC.md)")

if (STAGING && length(skipped)) stop(sprintf("FAIL: %d checks skipped in the staging folder", length(skipped)), call. = FALSE)
cat(sprintf("\nAll %d climate checks passed%s.\n", passed,
            if (length(skipped)) sprintf("; %d skipped in this copy: %s", length(skipped), paste(skipped, collapse = "; ")) else ""))
