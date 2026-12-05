#!/usr/bin/env Rscript

# Tests for R/climate.R: the climate setting rules, the seasonal windows, the snow and onset
# dates, the one test a stated driver gets, and the committed bundle data/climate.rds.
# No network. Run from the repository root: Rscript --vanilla scripts/test_climate.R

args <- commandArgs(trailingOnly = FALSE)
file_arg <- sub("^--file=", "", args[grepl("^--file=", args)])
root <- if (length(file_arg)) normalizePath(file.path(dirname(file_arg), "..")) else normalizePath(".")
source(file.path(root, "R", "climate.R"))

passed <- 0L
check <- function(ok, label) {
  if (!isTRUE(ok)) stop(sprintf("FAIL: %s", label), call. = FALSE)
  passed <<- passed + 1L
  cat(sprintf("PASS %02d: %s\n", passed, label))
}

# ---- setting rules -------------------------------------------------------------------------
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
      "each rule assigns its setting")
check(rule(months_frozen = 8L, t_warm = 5, t_cold = -25, aridity = 0.64, share_oct_mar = 0.3) == "cold_snowbound",
      "a site frozen for most of the year is cold before it is dry")
check(rule(aridity = 0.33, share_jas = 0.33, share_oct_mar = 0.23) == "grassland_savanna",
      "a semi-arid site with neither a summer nor a winter rain season is grassland, not desert")

# ---- pre-season window ---------------------------------------------------------------------
check(identical(.clim_preseason_months(c(-6, -4, 0, 6, 12, 17, 20, 19, 15, 9, 3, -3)), 2:4) &&
        identical(.clim_preseason_months(c(8, 10, 13, 17, 21, 26, 28, 27, 24, 18, 12, 8)), c(12L, 1L, 2L)) &&
        identical(.clim_preseason_months(c(-25, -26, -24, -17, -6, 2, 4.9, 4, 0, -9, -18, -23)), 5:7),
      "the pre-season window ends in the first month at 5 °C, is December to February where no month is colder, and ends in the warmest month where none reaches it")

# ---- daily to monthly ----------------------------------------------------------------------
dy <- data.frame(year = 2001L, yday = 1:365, prcp = 1, tmax = c(rep(-2, 31), rep(20, 334)), tmin = c(rep(-10, 31), rep(8, 334)))
mm <- climate_monthly_from_daily(dy, "TEST", 40)
check(nrow(mm) == 12L && mm$precip_mm[1] == 31 && mm$precip_mm[2] == 28 && mm$pet_mm[1] == 0 && mm$pet_mm[7] > 100 &&
        isTRUE(all.equal(mm$wb_mm, round(mm$precip_mm - mm$pet_mm, 1))),
      "daily values sum to complete months, and no evaporative demand is counted on frozen days")
check(nrow(climate_monthly_from_daily(dy[-200, ], "TEST", 40)) == 11L, "a month with a missing day is left out")

# ---- snow ----------------------------------------------------------------------------------
swe <- rep(0, 730); swe[320:480] <- 40; swe[481:485] <- 0; swe[486:488] <- 5       # a flurry after melt-out
w <- data.frame(year = rep(2001:2002, each = 365), yday = rep(1:365, 2), swe = swe)
sn <- climate_snow_from_daily(w, "TEST")
check(nrow(sn) == 1L && sn$year == 2002L && sn$melt_doy == 481L - 365L && sn$snow_days == 164L && sn$swe_max_mm == 40,
      "the snow-free date is the day after the longest run of snow cover, not after a late flurry")
swe2 <- rep(0, 730); swe2[400:410] <- 30
check(is.na(climate_snow_from_daily(data.frame(year = rep(2001:2002, each = 365), yday = rep(1:365, 2), swe = swe2), "TEST")$melt_doy),
      "a pack that lasts under 14 days has no snow-free date")
swe3 <- rep(0, 730); swe3[300:730] <- 60
check(is.na(climate_snow_from_daily(data.frame(year = rep(2001:2002, each = 365), yday = rep(1:365, 2), swe = swe3), "TEST")$melt_doy),
      "a pack that outlasts September has no snow-free date")

# ---- monsoon onset ---------------------------------------------------------------------------
rain <- rep(0, 365); rain[c(150, 190, 195)] <- c(50, 8, 15)
on <- climate_onset_from_daily(data.frame(year = 2001L, yday = 1:365, prcp = rain), "TEST", threshold_mm = 20)
check(on$monsoon_onset_doy == 195L, "monsoon onset counts rain from 15 June only and is the day the total reaches the threshold")

# ---- seasonal windows ------------------------------------------------------------------------
mon <- expand.grid(month = 1:12, year = 2001:2003); mon$site <- "TEST"
mon$precip_mm <- mon$month + 100 * (mon$year - 2001); mon$temp_c <- mon$month; mon$wb_mm <- 0; mon$pet_mm <- 0
st <- data.frame(site = "TEST", preseason_months = "12,1,2", preseason_label = "December to February", stringsAsFactors = FALSE)
se <- climate_seasonal(mon, settings = st)
check(is.na(se$precip_winter[se$year == 2001]) &&
        se$precip_winter[se$year == 2002] == sum(10:12) + sum(1:3 + 100) &&
        se$precip_monsoon[se$year == 2002] == sum(7:9 + 100) && max(se$year) == 2003L,
      "a winter is credited to the year it ends, a window missing a month is NA, and no year past the record appears")
check(is.na(se$temp_preseason[se$year == 2001]) && se$temp_preseason[se$year == 2002] == mean(c(12, 1, 2)),
      "a pre-season window that starts in December belongs to the year it ends")

# ---- pairs and tiers -------------------------------------------------------------------------
x <- data.frame(year = 2010:2020, x = 1:11); y <- data.frame(year = c(2011:2014, 2016:2020), value = 1:9)
pr <- climate_pairs(x, y, 1L)
check(nrow(pr) == 9L && !2014 %in% pr$year && all(pr$response_year - pr$year == 1L),
      "a lag pairs calendar years, and a missing response year drops its pair")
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

# ---- the committed bundle ----------------------------------------------------------------------
b <- climate_load(file.path(root, "data", "climate.rds"))
check(!is.null(b) && nrow(b$settings) == 47L && isTRUE(climate_validate(b, 47L)), "data/climate.rds loads, holds 47 sites and passes its own checks")
check(identical(unname(tools::md5sum(file.path(root, "data", "driver_priors.csv"))), b$meta$priors_md5) &&
        isTRUE(all.equal(climate_read_priors(file.path(root, "data", "driver_priors.csv")), b$priors, check.attributes = FALSE)),
      "the bundle carries the committed driver table, unchanged")
again <- climate_settings(b$normals, b$climatology)
check(identical(again$setting, b$settings$setting) && identical(again$preseason_months, b$settings$preseason_months),
      "every site's setting is what the rules give for its normals")
set_of <- function(s) b$settings$setting[b$settings$site == s]
check(set_of("SRER") == "monsoon_desert" && set_of("JORN") == "monsoon_desert" && set_of("MOAB") == "cold_desert" &&
        set_of("BARR") == "cold_snowbound" && set_of("HARV") == "temperate_forest" && set_of("CPER") == "grassland_savanna" &&
        set_of("SJER") == "mediterranean" && set_of("PUUM") == "tropical_wet",
      "Santa Rita and Jornada are monsoon deserts; Utqiagvik is cold, not dry")
k20 <- climate_rank(b, "SRER", "precip_monsoon", 2020L); k21 <- climate_rank(b, "SRER", "precip_monsoon", 2021L)
check(k20$rank == 1L && k21$rank == k21$n && k20$n >= 35L && k20$value < 30 && k21$value > 400 &&
        grepl("the driest of", climate_rank_words(b, "SRER", "precip_monsoon", 2020L)),
      "at Santa Rita the 2020 monsoon is the driest on record and 2021 the wettest")
check(all(is.na(b$seasonal$melt_doy[b$seasonal$site == "NIWO"])) && sum(!is.na(b$seasonal$melt_doy[b$seasonal$site == "TOOL"])) >= 30L,
      "no snow-free date is given where the modelled pack rarely clears before August")

# ---- the test and the card ---------------------------------------------------------------------
mons <- climate_driver_series(b, "SRER", "precip_monsoon")
resp <- data.frame(year = mons$year + 1L, value = mons$x / 50 + rep(c(-1, 1), length.out = nrow(mons)))
resp <- resp[resp$year %in% 2014:2025, ]
t1 <- climate_driver_test(b, "SRER", "mammal_cpue", resp, explore = c(precip_gs = 1L, precip_winter = 0L, temp_preseason = 0L), nperm = 500L)
L <- t1$links
check(L$role[1] == "lead" && L$driver[1] == "precip_monsoon" && L$lag[1] == 1L && L$r[1] > 0.8 && L$n[1] == nrow(resp) &&
        !"precip_gs" %in% L$driver && all(L$p > 0, na.rm = TRUE) && all(L$p_adj >= L$p - 1e-9, na.rm = TRUE),
      "the stated lead is tested at its lag, a window that repeats it is not counted again, and no p is zero")
card <- climate_card_lines(t1, "Catch rate", "small mammals")
check(grepl("^Monsoon desert: ", card$setting) && grepl("Expected main driver: July to September rain, the year before", card$driver) &&
        grepl("the year after a wetter July to September", card$driver) && !grepl("—", paste(unlist(card), collapse = " ")),
      "the card names the setting, the stated driver and the result in plain words")
t2 <- climate_driver_test(b, "HARV", "mammal_cpue", resp, nperm = 200L)
c2 <- climate_card_lines(t2, "Catch rate", "small mammals")
check(c2$tier == "none" && grepl("^No weather driver is stated for small mammals here", c2$driver) && grepl("^Waiting for ", c2$caveat),
      "where no weather driver is stated the card says so and says what it waits for")
t3 <- climate_driver_test(b, "SRER", "mammal_cpue", resp[1:4, ], nperm = 200L)
c3 <- climate_card_lines(t3, "Catch rate", "small mammals")
check(c3$tier == "too_few" && grepl("Six are needed", c3$caveat) && !grepl("r = ", paste(c3$driver, c3$caveat)),
      "under six year-pairs the card states no correlation")
b2 <- climate_with_onset(b, "HARV", 130)
check(b2$settings$preseason_label[b2$settings$site == "HARV"] == "March to May" &&
        isTRUE(all.equal(b2$seasonal$temp_preseason[b2$seasonal$site == "HARV" & b2$seasonal$year == 2012],
                         b$seasonal$temp_spring[b$seasonal$site == "HARV" & b$seasonal$year == 2012])),
      "a green-up date sets the pre-season window to its month and the two before")

# A row may name another product's yearly signal as the driver (the forest seed crop). The
# next table version writes such rows; here one is set in memory.
bs <- b
i <- which(bs$priors$setting == "temperate_forest" & bs$priors$response == "mammal_cpue" & bs$priors$tier == "none")
bs$priors$tier[i] <- "lead"; bs$priors$driver[i] <- "seed_fall"; bs$priors$sign[i] <- "+"
bs$priors$lag_years[i] <- 1L; bs$priors$confidence[i] <- "moderate"
seed <- data.frame(year = 2015:2024, x = c(4, 40, 6, 9, 55, 5, 30, 7, 61, 8))
mice <- data.frame(year = 2016:2025, value = c(2.1, 4.3, 2.0, 2.8, 4.9, 2.6, 3.2, 2.2, 5.4, 2.5))
t4 <- climate_driver_test(bs, "HARV", "mammal_cpue", mice, nperm = 500L, signals = list(seed_fall = seed))
c4 <- climate_card_lines(t4, "Catch rate", "mice and chipmunks")
check(length(i) == 1L && t4$links$driver[1] == "seed_fall" && t4$links$n[1] == 10L && t4$links$r[1] > 0.8 && isTRUE(t4$links$measured[1]) &&
        grepl("Expected main driver: seed fall, the year before", c4$driver) && grepl("the year after a larger seed crop", c4$driver) &&
        !grepl("p = under", paste(unlist(c4), collapse = " ")) &&
        grepl("largest of 10 years", climate_rank_words(bs, "HARV", "seed_fall", 2023, signals = list(seed_fall = seed))),
      "a yearly signal from another product can be the stated driver, tested the same way")
t5 <- climate_driver_test(bs, "HARV", "mammal_cpue", mice, nperm = 200L)
c5 <- climate_card_lines(t5, "Catch rate", "mice and chipmunks")
check(c5$tier == "too_few" && identical(c5$caveat, "Seed fall is not measured at this site.") && !grepl("r = ", c5$driver),
      "a stated signal with no series at the site says it is not measured there")
strong <- data.frame(year = 2014:2025, value = b$seasonal$precip_monsoon[b$seasonal$site == "SRER" & b$seasonal$year %in% 2013:2024])
c6 <- climate_card_lines(climate_driver_test(b, "SRER", "mammal_cpue", strong, nperm = 2000L), "Catch rate", "small mammals")
check(grepl("p under 0.001", c6$caveat) && !grepl("p = under", c6$caveat), "a very small p reads \"p under 0.001\"")

cat(sprintf("\nAll %d climate checks passed.\n", passed))
