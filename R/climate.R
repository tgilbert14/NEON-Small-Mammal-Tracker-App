# climate.R: the suite's complete climate record, each site's climate setting, the driver stated
# for it before any test, and the one test that driver gets. Version 2026-12-4.
#
#   data/climate.rds          the 47 terrestrial sites
#   data/climate_aquatic.rds  the 34 aquatic sites (lakes, large rivers, wadeable streams), each at
#                             its own pixel, never a neighbouring terrestrial site's
#   data/driver_priors.csv    the stated drivers for both (version 2026-12-4)
#
# Sourced by scripts/refresh_climate.R (the producer) and by the app. One file, the same in every
# app that reads it. The producer lives in the Small Mammal repo. Base R only.

CLIMATE_SCHEMA <- "neon-suite-climate-v1"
CLIMATE_PRIORS_VERSION <- "2026-12-4"
CLIMATE_NORMAL_YEARS <- c(1991L, 2020L)

# ---- seasonal windows ---------------------------------------------------------------------
# Every seasonal driver is a fixed window of months. `year_rule` "water" credits October to
# December to the year in which the window ends, so winter 2021 is October 2020 to March 2021.
CLIMATE_WINDOWS <- data.frame(
  id = c("precip_monsoon", "precip_winter", "precip_cool", "precip_wy", "precip_gs",
         "precip_spring", "precip_wet_trop", "precip_cal", "temp_spring", "temp_summer",
         "temp_winter", "temp_cal", "wb_gs"),
  months = c("July to September", "October to March", "October to May", "October to September",
             "April to September", "March to May", "August to November", "January to December",
             "March to May", "June to August", "December to February", "January to December",
             "April to September"),
  var = c(rep("precip_mm", 8), rep("temp_c", 4), "wb_mm"),
  stat = c(rep("sum", 8), rep("mean", 4), "sum"),
  year_rule = c("calendar", "water", "water", "water", "calendar", "calendar", "calendar",
                "calendar", "calendar", "calendar", "water", "calendar", "calendar"),
  unit = c(rep("mm", 8), rep("°C", 4), "mm"),
  stringsAsFactors = FALSE)
CLIMATE_WINDOW_MONTHS <- list(
  precip_monsoon = 7:9, precip_winter = c(10:12, 1:3), precip_cool = c(10:12, 1:5),
  precip_wy = c(10:12, 1:9), precip_gs = 4:9, precip_spring = 3:5, precip_wet_trop = 8:11,
  precip_cal = 1:12, temp_spring = 3:5, temp_summer = 6:8, temp_winter = c(12, 1, 2),
  temp_cal = 1:12, wb_gs = 4:9)

# Drivers that are not a fixed window: a per-site window (temp_preseason) and dates or peaks
# read from the daily record.
CLIMATE_OTHER_DRIVERS <- data.frame(
  id = c("temp_preseason", "swe_max_mm", "melt_doy", "monsoon_onset_doy"),
  unit = c("°C", "mm", "day of year", "day of year"), stringsAsFactors = FALSE)

CLIMATE_SETTING_LABELS <- c(
  tropical_dry = "Tropical dry forest", tropical_wet = "Tropical wet forest",
  cold_snowbound = "Cold, snow-bound", mediterranean = "Winter-wet, summer-dry",
  maritime_forest = "Maritime conifer forest", monsoon_desert = "Monsoon desert",
  cold_desert = "Cold desert", montane_snowfed = "Mountain, snow-fed",
  southeast_warm_humid = "Warm, humid Southeast", grassland_savanna = "Grassland and savanna",
  temperate_forest = "Temperate forest")

# Aquatic settings: waterbody type first (NEON's aquaticSiteType), then the weather at the site's
# own pixel. The merged rule set of the two aquatic design notes, accepted by the lead on
# 2026-12-05 (climate-v2/NOTES.md lists the sites where the notes disagreed). 2026-12-3 adds a
# cold guard to the prairie pothole lake and names the arctic streams "Arctic and subarctic"; no
# site changes setting. 2026-12-4 changes no rule: the version moves with the table, so an aquatic
# file built for an earlier release is named in CI and copied again.
CLIMATE_AQUATIC_RULES_VERSION <- "2026-12-4"
CLIMATE_AQUATIC_SETTING_LABELS <- c(
  aq_large_river = "Large river", aq_arctic_lake = "Arctic lake",
  aq_prairie_lake = "Prairie pothole lake", aq_icecovered_lake = "Ice-covered lake",
  aq_warm_lake = "Subtropical lake", aq_tropical_stream = "Tropical stream",
  aq_arctic_stream = "Arctic and subarctic stream", aq_snowmelt_stream = "Snowmelt stream",
  aq_desert_stream = "Desert stream, winter-rain led", aq_dryland_stream = "Dryland stream",
  aq_maritime_stream = "Maritime stream", aq_winter_wet_stream = "Winter-wet, summer-dry stream",
  aq_mountain_dry_stream = "Semi-arid mountain stream", aq_plains_stream = "Plains stream",
  aq_southeast_stream = "Warm, humid Southeast stream", aq_humid_stream = "Humid temperate stream")

# The site codes each file answers for. NEON's terrestrial and aquatic codes never overlap, so a
# code tells which file holds its weather.
CLIMATE_TERRESTRIAL_SITES <- c(
  "ABBY", "BARR", "BART", "BLAN", "BONA", "CLBJ", "CPER", "DCFS", "DEJU", "DELA", "DSNY", "GRSM",
  "GUAN", "HARV", "HEAL", "JERC", "JORN", "KONA", "KONZ", "LAJA", "LENO", "MLBS", "MOAB", "NIWO",
  "NOGP", "OAES", "ONAQ", "ORNL", "OSBS", "PUUM", "RMNP", "SCBI", "SERC", "SJER", "SOAP", "SRER",
  "STEI", "STER", "TALL", "TEAK", "TOOL", "TREE", "UKFS", "UNDE", "WOOD", "WREF", "YELL")
CLIMATE_AQUATIC_SITES <- c(
  "ARIK", "BARC", "BIGC", "BLDE", "BLUE", "BLWA", "CARI", "COMO", "CRAM", "CUPE", "FLNT", "GUIL",
  "HOPB", "KING", "LECO", "LEWI", "LIRO", "MART", "MAYF", "MCDI", "MCRA", "OKSR", "POSE", "PRIN",
  "PRLA", "PRPO", "REDB", "SUGG", "SYCA", "TECR", "TOMB", "TOOK", "WALK", "WLOU")

# Settings with two rain seasons a year. A response measured once a year there follows the season
# under way at its survey month, or else the one that ended most recently, counting only seasons
# that pair with the same year: a calendar-year survey in October to December takes the monsoon
# that just ended. The other season stays as a second driver when it ended before the survey and
# is set aside when it comes after it (climate_priors_for()).
CLIMATE_TWO_SEASONS <- list(
  monsoon_desert = c(precip_winter = "winter rain", precip_monsoon = "summer monsoon rain"),
  aq_desert_stream = c(precip_winter = "winter rain", precip_monsoon = "summer monsoon rain"))
.CLIM_SEASON_NAME <- c(precip_winter = "the winter", precip_monsoon = "the summer monsoon")
.CLIM_SEASON_SURVEY <- c(precip_winter = "a spring survey", precip_monsoon = "a late-summer survey")

.CLIM_MDAYS <- c(31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31)
.CLIM_YDAY_MONTH <- rep(1:12, .CLIM_MDAYS)   # a Daymet year always has 365 days

.clim_span <- function(months) {
  if (!length(months)) return(NA_character_)
  paste(month.name[months[1]], "to", month.name[months[length(months)]])
}
.clim_pct <- function(x) sprintf("%d%%", as.integer(round(100 * x)))

# ---- from the daily record (producer) -----------------------------------------------------
# Extraterrestrial radiation as millimetres of evaporation a day (FAO-56 equation 21).
.clim_ra_mm <- function(lat_deg, yday) {
  phi <- lat_deg * pi / 180
  dr <- 1 + 0.033 * cos(2 * pi * yday / 365)
  dl <- 0.409 * sin(2 * pi * yday / 365 - 1.39)
  ws <- acos(pmin(pmax(-tan(phi) * tan(dl), -1), 1))
  ra <- (24 * 60 / pi) * 0.0820 * dr * (ws * sin(phi) * sin(dl) + cos(phi) * cos(dl) * sin(ws))
  pmax(ra, 0) * 0.408
}

# Daily precipitation, tmax, tmin for one pixel to one row per month. Evaporative demand is
# Hargreaves and Samani (1985), with none counted on days whose mean temperature is below
# freezing. Daymet precipitation is rain plus the water in snowfall.
climate_monthly_from_daily <- function(d, site, lat) {
  stopifnot(all(c("year", "yday", "prcp", "tmax", "tmin") %in% names(d)), all(d$yday %in% 1:365))
  d$month <- .CLIM_YDAY_MONTH[d$yday]
  d$tmean <- (d$tmax + d$tmin) / 2
  d$pet <- 0.0023 * .clim_ra_mm(lat, d$yday) * (d$tmean + 17.8) * sqrt(pmax(d$tmax - d$tmin, 0))
  d$pet[d$tmean < 0] <- 0
  key <- list(year = d$year, month = d$month)
  out <- stats::aggregate(cbind(precip_mm = d$prcp, pet_mm = d$pet), key, sum)
  mean_part <- stats::aggregate(cbind(temp_c = d$tmean, temp_max = d$tmax, temp_min = d$tmin), key, mean)
  n <- stats::aggregate(list(n_days = d$prcp), key, length)
  out <- merge(merge(out, mean_part), n)
  out <- out[out$n_days == .CLIM_MDAYS[out$month], , drop = FALSE]   # complete months only
  out$wb_mm <- out$precip_mm - out$pet_mm
  out <- out[order(out$year, out$month), ]
  data.frame(site = site, year = as.integer(out$year), month = as.integer(out$month),
             precip_mm = round(out$precip_mm, 1), temp_c = round(out$temp_c, 2),
             temp_max = round(out$temp_max, 2), temp_min = round(out$temp_min, 2),
             pet_mm = round(out$pet_mm, 1), wb_mm = round(out$wb_mm, 1), stringsAsFactors = FALSE)
}

# Daily snow water equivalent to one row per water year (October to September, named by the
# year it ends): the peak, the days with snow on the ground, and the snow-free date. The
# snow-free date is the first day after the longest unbroken run of snow cover, so a flurry
# after the pack has gone does not move it. It is NA when that run is shorter than 14 days,
# when the peak is under 10 mm, or when the pack outlasts September. Daymet's snowpack is
# modelled from temperature and precipitation; it is not a snow survey.
climate_snow_from_daily <- function(w, site) {
  stopifnot(all(c("year", "yday", "swe") %in% names(w)))
  w$wy <- ifelse(w$yday >= 274L, w$year + 1L, w$year)            # 1 October is day 274
  w$wy_day <- ifelse(w$yday >= 274L, w$yday - 273L, w$yday + 92L)
  rows <- lapply(split(w, w$wy), function(x) {
    x <- x[order(x$wy_day), ]
    if (nrow(x) < 365L) return(NULL)
    peak <- max(x$swe); on <- x$swe > 0
    melt <- NA_integer_
    if (peak >= 10 && any(on)) {
      runs <- rle(on); ends <- cumsum(runs$lengths)
      k <- which(runs$values & runs$lengths == max(runs$lengths[runs$values]))[1]
      if (runs$lengths[k] >= 14L && ends[k] < nrow(x)) melt <- x$yday[ends[k] + 1L]
      if (!is.na(melt) && melt >= 274L) melt <- NA_integer_      # gone before the new year: not a spring melt
    }
    data.frame(site = site, year = as.integer(x$wy[1]), swe_max_mm = round(peak, 1),
               melt_doy = as.integer(melt), snow_days = sum(on), stringsAsFactors = FALSE)
  })
  do.call(rbind, rows)
}

# Monsoon onset: the first day on or after 15 June (day 166) by which rain since 15 June
# reaches `threshold_mm`. The producer passes 10% of the site's normal July to September rain.
climate_onset_from_daily <- function(d, site, threshold_mm, start_yday = 166L, end_yday = 273L) {
  rows <- lapply(split(d, d$year), function(x) {
    x <- x[x$yday >= start_yday & x$yday <= end_yday, , drop = FALSE]
    x <- x[order(x$yday), ]
    if (nrow(x) < end_yday - start_yday + 1L) return(NULL)
    hit <- which(cumsum(x$prcp) >= threshold_mm)[1]
    data.frame(site = site, year = as.integer(x$year[1]),
               monsoon_onset_doy = if (is.na(hit)) NA_integer_ else as.integer(x$yday[hit]),
               stringsAsFactors = FALSE)
  })
  do.call(rbind, rows)
}

# ---- normals and the climate setting ------------------------------------------------------
# The mean of each calendar month over the normals period.
climate_climatology <- function(monthly) {
  n <- monthly[monthly$year >= CLIMATE_NORMAL_YEARS[1] & monthly$year <= CLIMATE_NORMAL_YEARS[2], ]
  out <- stats::aggregate(cbind(precip_mm, pet_mm, temp_c) ~ site + month, n, mean)
  out$precip_mm <- round(out$precip_mm, 1); out$pet_mm <- round(out$pet_mm, 1)
  out$temp_c <- round(out$temp_c, 2)
  out <- out[order(out$site, out$month), ]; rownames(out) <- NULL
  out
}

# Thirty-year normals behind the climate setting of each site.
climate_normals <- function(monthly, snow = NULL) {
  n <- monthly[monthly$year >= CLIMATE_NORMAL_YEARS[1] & monthly$year <= CLIMATE_NORMAL_YEARS[2], ]
  rows <- lapply(split(n, n$site), function(x) {
    clim <- stats::aggregate(cbind(precip_mm, pet_mm, temp_c) ~ month, x, mean)
    clim <- clim[order(clim$month), ]; p <- clim$precip_mm; tt <- clim$temp_c
    ann <- stats::aggregate(precip_mm ~ year, x, sum)$precip_mm
    map <- sum(p); pet <- sum(clim$pet_mm)
    roll3 <- vapply(1:12, function(k) sum(p[((k - 1 + 0:2) %% 12) + 1]), numeric(1))
    span <- function(k) paste(month.abb[((k - 1 + c(0, 2)) %% 12) + 1], collapse = " to ")
    data.frame(site = x$site[1], map_mm = round(map), mat_c = round(mean(tt), 1), pet_mm = round(pet),
               aridity = round(map / pet, 2), t_cold = round(min(tt), 1), t_warm = round(max(tt), 1),
               months_frozen = sum(tt < 0), deficit_months = sum(p < clim$pet_mm & tt >= 5),
               share_jas = round(sum(p[7:9]) / map, 2), share_oct_mar = round(sum(p[c(10:12, 1:3)]) / map, 2),
               share_apr_sep = round(sum(p[4:9]) / map, 2),
               precip_jas_mm = round(sum(p[7:9])), precip_oct_may_mm = round(sum(p[c(10:12, 1:5)])),
               wettest3 = span(which.max(roll3)), wettest3_share = round(max(roll3) / map, 2),
               driest3 = span(which.min(roll3)), driest3_share = round(min(roll3) / map, 2),
               cv_annual_precip = round(stats::sd(ann) / mean(ann), 2), stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, rows); rownames(out) <- NULL
  if (!is.null(snow)) {
    s <- snow[snow$year >= CLIMATE_NORMAL_YEARS[1] & snow$year <= CLIMATE_NORMAL_YEARS[2], ]
    sn <- stats::aggregate(cbind(swe_max_mm, snow_days) ~ site, s, stats::median)
    names(sn)[2:3] <- c("swe_max_median_mm", "snow_days_median")
    out <- merge(out, sn, all.x = TRUE)
  }
  out
}

# The setting of one site, by rule on its normals. The first rule that matches wins, and the
# order matters: a site frozen for half the year is cold before it is dry, so Utqiagvik
# (rain covers 64% of a small evaporative demand) is not read as water-limited.
.clim_setting_rule <- function(r) {
  f <- function(x) formatC(x, format = "f", digits = 2)
  trange <- r$t_warm - r$t_cold
  if (trange < 8) {
    if (r$aridity < 1) return(c("tropical_dry", sprintf("warmest minus coldest month %.1f °C < 8; aridity %s < 1", trange, f(r$aridity))))
    return(c("tropical_wet", sprintf("warmest minus coldest month %.1f °C < 8; aridity %s >= 1", trange, f(r$aridity))))
  }
  if (r$months_frozen >= 6) return(c("cold_snowbound", sprintf("months below freezing %d >= 6", r$months_frozen)))
  if (r$share_oct_mar >= 0.70 && r$share_jas <= 0.10) {
    base <- sprintf("October to March share %s >= 0.70; July to September share %s <= 0.10", f(r$share_oct_mar), f(r$share_jas))
    if (r$aridity < 1.5) return(c("mediterranean", sprintf("%s; aridity %s < 1.5", base, f(r$aridity))))
    return(c("maritime_forest", sprintf("%s; aridity %s >= 1.5", base, f(r$aridity))))
  }
  if (r$aridity < 0.5 && r$share_jas >= 0.45)
    return(c("monsoon_desert", sprintf("aridity %s < 0.5; July to September share %s >= 0.45", f(r$aridity), f(r$share_jas))))
  if (r$aridity < 0.5 && r$share_oct_mar >= 0.45)
    return(c("cold_desert", sprintf("aridity %s < 0.5; October to March share %s >= 0.45", f(r$aridity), f(r$share_oct_mar))))
  if (r$months_frozen >= 4 && r$t_warm < 17)
    return(c("montane_snowfed", sprintf("months below freezing %d >= 4; warmest month %.1f °C < 17", r$months_frozen, r$t_warm)))
  if (r$t_cold >= 5 && r$aridity >= 0.85)
    return(c("southeast_warm_humid", sprintf("coldest month %.1f °C >= 5; aridity %s >= 0.85", r$t_cold, f(r$aridity))))
  if (r$aridity < 0.9) return(c("grassland_savanna", sprintf("aridity %s < 0.9", f(r$aridity))))
  c("temperate_forest", sprintf("aridity %s >= 0.9; no earlier rule", f(r$aridity)))
}

# One measured sentence for the first line of a driver card.
.clim_setting_fact <- function(setting, r) {
  label <- unname(CLIMATE_SETTING_LABELS[setting])
  times <- function(x) formatC(x, format = "f", digits = 1)
  fact <- switch(setting,
    monsoon_desert = sprintf("%s of the year's rain falls in July to September.", .clim_pct(r$share_jas)),
    cold_desert = sprintf("%s of the year's precipitation falls October to March.", .clim_pct(r$share_oct_mar)),
    mediterranean = sprintf("%s of the year's precipitation falls October to March and %s in July to September.",
                            .clim_pct(r$share_oct_mar), .clim_pct(r$share_jas)),
    maritime_forest = sprintf("precipitation is %s times evaporative demand, %s of it October to March.",
                              times(r$aridity), .clim_pct(r$share_oct_mar)),
    grassland_savanna = sprintf("a year's rain covers %s of evaporative demand.", .clim_pct(r$aridity)),
    temperate_forest = sprintf("a year's precipitation covers %s of evaporative demand.", .clim_pct(r$aridity)),
    southeast_warm_humid = sprintf("the coldest month averages %.0f °C and rain covers %s of evaporative demand.",
                                   r$t_cold, .clim_pct(r$aridity)),
    montane_snowfed = sprintf("%d months of the year average below freezing.", r$months_frozen),
    cold_snowbound = sprintf("%d months of the year average below freezing.", r$months_frozen),
    tropical_dry = sprintf("the warmest and coldest months differ by %.0f °C, and rain covers %s of evaporative demand.",
                           r$t_warm - r$t_cold, .clim_pct(r$aridity)),
    tropical_wet = sprintf("rain is %s times evaporative demand in a year with no cold season.", times(r$aridity)))
  paste0(label, ": ", fact)
}

# The three months that end in the first month whose normal mean temperature reaches 5 °C:
# the weeks in which buds and shoots respond to warmth. Where no month is colder than 5 °C the
# window is December to February; where none reaches 5 °C it ends in the warmest month.
.clim_preseason_months <- function(tt) {
  if (min(tt) >= 5) return(c(12L, 1L, 2L))
  k <- which(tt >= 5 & c(FALSE, tt[-12] < 5))[1]
  if (is.na(k)) k <- which.max(tt)
  as.integer(((k - 3):(k - 1)) %% 12 + 1)
}

# Sites whose normals sit close to a second setting, with what that means for the card.
# Written from the measured normals; the setting itself is never set by hand.
CLIMATE_BETWEEN <- c(
  MOAB = "Two rain seasons: half the year's precipitation falls October to March, and the wettest three months are August to October.",
  YELL = "Sagebrush steppe fed by snow: half the year's precipitation falls October to March.",
  RMNP = "Precipitation nearly meets evaporative demand, so water is not expected to lead here.",
  NIWO = "Alpine: frozen six months, and precipitation is about twice evaporative demand.",
  TEAK = "Winter-wet like the Sierra foothills, but cold enough that the water arrives as snow.",
  CLBJ = "Only a little over half the year's rain falls April to September; autumn and winter rain also count.",
  OAES = "About a third of the year's rain falls October to March.",
  UKFS = "Forest at the prairie edge: precipitation just meets evaporative demand.",
  KONZ = "Wet enough for forest; fire and grazing keep it prairie.",
  DSNY = "Nearly tropical: the coldest month averages 16 °C and rain peaks in summer.")

climate_settings <- function(normals, climatology) {
  rows <- lapply(seq_len(nrow(normals)), function(i) {
    r <- normals[i, ]; s <- r$site
    rule <- .clim_setting_rule(r)
    cl <- climatology[climatology$site == s, ]; cl <- cl[order(cl$month), ]
    pm <- .clim_preseason_months(cl$temp_c)
    sd_days <- if ("snow_days_median" %in% names(r)) r$snow_days_median else NA_real_
    snow <- is.finite(sd_days) && sd_days >= 60                 # snow lies two months or more in a usual year
    data.frame(site = s, setting = rule[1], setting_label = unname(CLIMATE_SETTING_LABELS[rule[1]]),
               rule = rule[2], fact = .clim_setting_fact(rule[1], r),
               preseason_months = paste(pm, collapse = ","), preseason_label = .clim_span(pm),
               snow = snow, between = if (s %in% names(CLIMATE_BETWEEN)) unname(CLIMATE_BETWEEN[s]) else NA_character_,
               stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, rows); rownames(out) <- NULL
  out
}

# ---- the aquatic setting ------------------------------------------------------------------
# The setting of one aquatic site, by rule on NEON's waterbody type and the normals at its own
# pixel; the first rule that matches wins. `snow_ratio` is the median water-year peak of snow
# water as a share of mean annual precipitation. Each cut sits in a gap between the measured
# values of the 34 sites (climate-v2/NOTES.md lists them).
.clim_aquatic_setting_rule <- function(r) {
  f <- function(x) formatC(x, format = "f", digits = 2)
  wb <- r$waterbody
  if (identical(wb, "large river"))
    return(c("aq_large_river", "NEON aquatic site type: non-wadeable river"))
  if (identical(wb, "lake")) {
    if (r$months_frozen >= 6) return(c("aq_arctic_lake", sprintf("lake; months below freezing %d >= 6", r$months_frozen)))
    # A prairie pothole is a cold, dry-climate lake: the cold guard keeps a warm, dry lake out of it.
    if (r$aridity < 0.9 && r$months_frozen >= 4)
      return(c("aq_prairie_lake", sprintf("lake; months below freezing %d >= 4 and < 6; aridity %s < 0.9", r$months_frozen, f(r$aridity))))
    if (r$months_frozen >= 4) return(c("aq_icecovered_lake", sprintf("lake; aridity %s >= 0.9; months below freezing %d >= 4", f(r$aridity), r$months_frozen)))
    return(c("aq_warm_lake", sprintf("lake; aridity %s %s 0.9; months below freezing %d < 4", f(r$aridity),
                                     if (r$aridity >= 0.9) ">=" else "<", r$months_frozen)))
  }
  if (!identical(wb, "wadeable stream")) stop(sprintf("Unknown waterbody type for %s: %s", r$site, wb), call. = FALSE)
  trange <- r$t_warm - r$t_cold
  if (trange < 8)
    return(c("aq_tropical_stream", sprintf("stream; warmest minus coldest month %.1f °C < 8", trange)))
  if (r$months_frozen >= 6)
    return(c("aq_arctic_stream", sprintf("stream; months below freezing %d >= 6", r$months_frozen)))
  if (r$snow_ratio >= 0.15)
    return(c("aq_snowmelt_stream", sprintf("stream; peak snow water %s of annual precipitation >= 0.15", f(r$snow_ratio))))
  if (r$aridity < 0.5 && r$t_cold >= 5 && r$share_oct_mar >= 0.45)
    return(c("aq_desert_stream", sprintf("stream; aridity %s < 0.5; coldest month %.1f °C >= 5; October to March share %s >= 0.45 (July to September %s)",
                                         f(r$aridity), r$t_cold, f(r$share_oct_mar), f(r$share_jas))))
  if (r$aridity < 0.5)
    return(c("aq_dryland_stream", sprintf("stream; aridity %s < 0.5; no earlier rule", f(r$aridity))))
  if (r$share_oct_mar >= 0.70 && r$share_jas <= 0.10) {
    base <- sprintf("stream; October to March share %s >= 0.70; July to September share %s <= 0.10", f(r$share_oct_mar), f(r$share_jas))
    if (r$aridity >= 1.5) return(c("aq_maritime_stream", sprintf("%s; aridity %s >= 1.5", base, f(r$aridity))))
    return(c("aq_winter_wet_stream", sprintf("%s; aridity %s < 1.5", base, f(r$aridity))))
  }
  if (r$aridity < 0.9 && r$share_oct_mar >= 0.55)
    return(c("aq_mountain_dry_stream", sprintf("stream; aridity %s < 0.9; October to March share %s >= 0.55", f(r$aridity), f(r$share_oct_mar))))
  if (r$aridity < 0.9)
    return(c("aq_plains_stream", sprintf("stream; aridity %s < 0.9; October to March share %s < 0.55", f(r$aridity), f(r$share_oct_mar))))
  if (r$t_cold >= 5)
    return(c("aq_southeast_stream", sprintf("stream; aridity %s >= 0.9; coldest month %.1f °C >= 5", f(r$aridity), r$t_cold)))
  c("aq_humid_stream", sprintf("stream; aridity %s >= 0.9; coldest month %.1f °C < 5; no earlier rule", f(r$aridity), r$t_cold))
}

.clim_months_words <- function(x) {          # "May to Jul" to "May to July"
  parts <- strsplit(x, " to ", fixed = TRUE)[[1]]
  paste(month.name[match(parts, month.abb)], collapse = " to ")
}

.clim_aquatic_setting_fact <- function(setting, r) {
  label <- unname(CLIMATE_AQUATIC_SETTING_LABELS[setting])
  times <- function(x) formatC(x, format = "f", digits = 1)
  fact <- switch(setting,
    aq_large_river = "its water comes from a basin far larger than the weather pixel at the sampling point.",
    aq_arctic_lake = sprintf("%d months of the year average below freezing.", r$months_frozen),
    aq_prairie_lake = sprintf("a year's precipitation covers %s of evaporative demand, and %d months average below freezing.",
                              .clim_pct(r$aridity), r$months_frozen),
    aq_icecovered_lake = sprintf("%d months of the year average below freezing.", r$months_frozen),
    aq_warm_lake = sprintf("the coldest month averages %.0f °C, and rain covers %s of evaporative demand.", r$t_cold, .clim_pct(r$aridity)),
    aq_tropical_stream = sprintf("the warmest and coldest months differ by %.0f °C, and rain is %s times evaporative demand.",
                                 r$t_warm - r$t_cold, times(r$aridity)),
    aq_arctic_stream = sprintf("%d months of the year average below freezing.", r$months_frozen),
    aq_snowmelt_stream = sprintf("the modelled peak snowpack holds %s of a year's precipitation.", .clim_pct(r$snow_ratio)),
    aq_desert_stream = sprintf("%s of the year's precipitation falls October to March and %s in July to September.",
                               .clim_pct(r$share_oct_mar), .clim_pct(r$share_jas)),
    aq_dryland_stream = sprintf("a year's rain covers %s of evaporative demand, and the wettest three months are %s.",
                                .clim_pct(r$aridity), .clim_months_words(r$wettest3)),
    aq_maritime_stream = sprintf("precipitation is %s times evaporative demand, %s of it October to March.",
                                 times(r$aridity), .clim_pct(r$share_oct_mar)),
    aq_winter_wet_stream = sprintf("%s of the year's precipitation falls October to March and %s in July to September.",
                                   .clim_pct(r$share_oct_mar), .clim_pct(r$share_jas)),
    aq_mountain_dry_stream = sprintf("%s of the year's precipitation falls October to March, and a year's total covers %s of evaporative demand.",
                                     .clim_pct(r$share_oct_mar), .clim_pct(r$aridity)),
    aq_plains_stream = sprintf("a year's rain covers %s of evaporative demand.", .clim_pct(r$aridity)),
    aq_southeast_stream = sprintf("the coldest month averages %.0f °C and rain covers %s of evaporative demand.",
                                  r$t_cold, .clim_pct(r$aridity)),
    aq_humid_stream = sprintf("a year's precipitation covers %s of evaporative demand.", .clim_pct(r$aridity)))
  paste0(label, ": ", fact)
}

# Aquatic sites near a cut, measured at the sampling point's pixel. Snow is Daymet's modelled
# snow water at that pixel.
CLIMATE_AQUATIC_BETWEEN <- c(
  SYCA = "Two rain seasons: October to March brings two thirds of the year's precipitation and July to September a quarter.",
  BLDE = "The modelled snowpack at the sampling point peaks at about a fifth of the year's precipitation, the least of the three snowmelt streams.",
  HOPB = "The modelled snowpack at the sampling point peaks at 12% of the year's precipitation, close to the 15% that marks a snowmelt stream.",
  REDB = "Most precipitation falls October to March, but the modelled snowpack at the sampling point peaks at only 8% of the year's total.",
  TECR = "Winter-wet like the Sierra foothills; the modelled snowpack at the sampling point peaks at a tenth of the year's precipitation.",
  BLUE = "Close to the humid streams: precipitation covers 87% of evaporative demand, just under the 90% that marks a humid stream.")

# Where the weather at the sampling point is not the weather the stream answers to, the card
# prints one short line (lead decisions, 2026-12-05; column `pixel_caveat`). Two kinds: streams fed
# by snow that falls above the sampling point, and streams that drain a far larger area.
CLIMATE_AQUATIC_PIXEL_CAVEAT <- "Weather is read at the sampling point, so snow that falls higher in the catchment is not counted."
CLIMATE_AQUATIC_BASIN_CAVEAT <- "Weather is read at the sampling point; this stream drains a far larger area."
CLIMATE_AQUATIC_SNOW_CAVEAT_SITES <- c("BLDE", "COMO", "MCRA", "REDB", "TECR", "WLOU")
CLIMATE_AQUATIC_BASIN_CAVEAT_SITES <- c("ARIK", "BLUE", "SYCA")
CLIMATE_AQUATIC_PIXEL_CAVEAT_SITES <- c(CLIMATE_AQUATIC_SNOW_CAVEAT_SITES, CLIMATE_AQUATIC_BASIN_CAVEAT_SITES)
.clim_pixel_caveat <- function(site) {
  if (site %in% CLIMATE_AQUATIC_SNOW_CAVEAT_SITES) CLIMATE_AQUATIC_PIXEL_CAVEAT
  else if (site %in% CLIMATE_AQUATIC_BASIN_CAVEAT_SITES) CLIMATE_AQUATIC_BASIN_CAVEAT else NA_character_
}

# `sites` gives each aquatic site's waterbody type: "lake", "large river" or "wadeable stream".
climate_settings_aquatic <- function(normals, climatology, sites) {
  rows <- lapply(seq_len(nrow(normals)), function(i) {
    r <- normals[i, ]; s <- r$site
    r$waterbody <- sites$waterbody[sites$site == s]
    if (length(r$waterbody) != 1L) stop(sprintf("No waterbody type for %s", s), call. = FALSE)
    r$snow_ratio <- if (is.finite(r$swe_max_median_mm)) round(r$swe_max_median_mm / r$map_mm, 2) else 0
    rule <- .clim_aquatic_setting_rule(r)
    cl <- climatology[climatology$site == s, ]; cl <- cl[order(cl$month), ]
    pm <- .clim_preseason_months(cl$temp_c)
    sd_days <- if ("snow_days_median" %in% names(r)) r$snow_days_median else NA_real_
    snow <- is.finite(sd_days) && sd_days >= 60
    data.frame(site = s, setting = rule[1], setting_label = unname(CLIMATE_AQUATIC_SETTING_LABELS[rule[1]]),
               rule = rule[2], fact = .clim_aquatic_setting_fact(rule[1], r),
               preseason_months = paste(pm, collapse = ","), preseason_label = .clim_span(pm),
               snow = snow, between = if (s %in% names(CLIMATE_AQUATIC_BETWEEN)) unname(CLIMATE_AQUATIC_BETWEEN[s]) else NA_character_,
               waterbody = r$waterbody, snow_ratio = r$snow_ratio,
               pixel_caveat = .clim_pixel_caveat(s),
               stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, rows); rownames(out) <- NULL
  out
}

# ---- one row per site and year, one column per driver ------------------------------------
# A window with a missing month is NA. `settings` adds each site's own pre-season window;
# `snow` and `onset` add the dates and peaks read from the daily record.
climate_seasonal <- function(monthly, snow = NULL, settings = NULL, onset = NULL) {
  monthly$wy <- ifelse(monthly$month >= 10L, monthly$year + 1L, monthly$year)
  agg <- function(x, yr, var, f, need, id) {
    a <- stats::aggregate(x[[var]], list(site = x$site, year = yr), f)
    n <- stats::aggregate(x[[var]], list(site = x$site, year = yr), length)
    a$x[n$x < need] <- NA_real_
    names(a)[3] <- id; a
  }
  one <- function(id) {
    w <- CLIMATE_WINDOWS[CLIMATE_WINDOWS$id == id, ]; mo <- CLIMATE_WINDOW_MONTHS[[id]]
    x <- monthly[monthly$month %in% mo, , drop = FALSE]
    yr <- if (identical(w$year_rule, "water")) x$wy else x$year
    if (identical(id, "temp_winter")) yr <- ifelse(x$month == 12L, x$year + 1L, x$year)
    agg(x, yr, w$var, if (identical(w$stat, "sum")) sum else mean, length(mo), id)
  }
  out <- Reduce(function(a, b) merge(a, b, all = TRUE), lapply(CLIMATE_WINDOWS$id, one))
  if (!is.null(settings)) {
    pre <- lapply(seq_len(nrow(settings)), function(i) {
      mo <- as.integer(strsplit(settings$preseason_months[i], ",")[[1]])
      x <- monthly[monthly$site == settings$site[i] & monthly$month %in% mo, , drop = FALSE]
      last <- mo[length(mo)]
      yr <- ifelse(x$month > last, x$year + 1L, x$year)            # a window that starts in December ends next year
      agg(x, yr, "temp_c", mean, length(mo), "temp_preseason")
    })
    out <- merge(out, do.call(rbind, pre), all.x = TRUE)
  }
  if (!is.null(snow)) {
    # A pixel where the modelled pack rarely clears before August is not telling us when the
    # ground went bare (the alpine pixel at Niwot Ridge holds snow into September).
    ok <- vapply(split(snow, snow$site), function(x) mean(!is.na(x$melt_doy) & x$melt_doy < 213L) >= 0.75, logical(1))
    snow$melt_doy[!snow$site %in% names(ok)[ok]] <- NA_integer_
    out <- merge(out, snow, all.x = TRUE)
  }
  if (!is.null(onset)) out <- merge(out, onset, all.x = TRUE)
  out <- out[out$year <= max(monthly$year), , drop = FALSE]
  whole <- intersect(c("melt_doy", "snow_days", "monsoon_onset_doy"), names(out))
  num <- setdiff(names(out), c("site", "year", whole))
  out[num] <- lapply(out[num], round, 2)
  out <- out[order(out$site, out$year), ]; rownames(out) <- NULL
  out
}

# ---- the drivers stated before any test ---------------------------------------------------
# data/driver_priors.csv: one row per setting and response saying which driver is expected to
# lead (tier "lead"), a second one worth showing ("second"), or that no weather driver is
# stated ("none") and what the card waits for instead. A row with a `site` applies to that
# site only. A row changes only in a new `version`, with a written reason, never after a result.
# `testable` "no" marks a response whose expectation the card states but never tests (no r).
CLIMATE_PRIOR_COLS <- c("version", "setting", "site", "response", "tier", "driver", "sign", "lag_years",
                        "confidence", "reason", "waiting_for", "basis", "source_label", "source_url",
                        "testable")
# Each response, the kind of site it is measured at, and how its yearly number is labelled.
# "water_year" is October to September, labelled by the year it ends in; its weather windows are
# taken inside that water year.
CLIMATE_RESPONSE_INFO <- data.frame(
  response = c("mammal_cpue", "greenup_doy", "plant_richness_m2", "plant_intro_pct", "beetle_activity",
               "mosq_activity", "bird_index", "veg_dbh_increment", "swc_spc", "swc_doc", "inv_density",
               "inv_ept_share"),
  domain = c(rep("terrestrial", 8), rep("aquatic", 4)),
  year_basis = c(rep("calendar", 8), "water_year", "water_year", "calendar", "calendar"),
  stringsAsFactors = FALSE)
CLIMATE_RESPONSES <- CLIMATE_RESPONSE_INFO$response
# Yearly signals from another NEON product that a row may name as the driver. The app passes
# their series to climate_driver_test() as `signals`; the weather bundle does not hold them.
CLIMATE_SIGNAL_DRIVERS <- data.frame(
  id    = c("seed_fall", "herb_peak", "herb_early"),
  unit  = c("g per m² of trap", "g per m²", "g per m²"),
  label = c("seed fall", "peak plant growth", "spring plant growth"),
  more  = c("a larger seed crop", "more plant growth", "more spring plant growth"),
  stringsAsFactors = FALSE)

.clim_setting_domain <- function(setting) {
  ifelse(setting %in% names(CLIMATE_SETTING_LABELS), "terrestrial",
         ifelse(setting %in% names(CLIMATE_AQUATIC_SETTING_LABELS), "aquatic", NA_character_))
}
.clim_domain <- function(b) if (identical(b$meta$domain, "aquatic")) "aquatic" else "terrestrial"
.clim_year_basis <- function(response) {
  v <- CLIMATE_RESPONSE_INFO$year_basis[CLIMATE_RESPONSE_INFO$response == response]
  if (length(v) == 1L) v else "calendar"
}
# A window crosses the water-year boundary when September runs on into October inside it.
.clim_crosses_water_year <- function(months) {
  if (length(months) < 2L) return(FALSE)
  any(utils::head(months, -1L) == 9L & utils::tail(months, -1L) == 10L)
}

climate_read_priors <- function(path) {
  p <- utils::read.csv(path, stringsAsFactors = FALSE, na.strings = "NA", encoding = "UTF-8")
  stopifnot(identical(names(p), CLIMATE_PRIOR_COLS))
  p$site[is.na(p$site)] <- ""; p$driver[is.na(p$driver)] <- ""
  for (col in c("sign", "confidence", "reason", "waiting_for", "basis", "source_label", "source_url", "testable"))
    p[[col]][is.na(p[[col]])] <- ""
  drivers <- c(CLIMATE_WINDOWS$id, CLIMATE_OTHER_DRIVERS$id, CLIMATE_SIGNAL_DRIVERS$id)
  stated <- p$tier != "none"
  info <- CLIMATE_RESPONSE_INFO[match(p$response, CLIMATE_RESPONSE_INFO$response), ]
  dom <- .clim_setting_domain(p$setting)
  stopifnot(!anyNA(dom), all(p$response %in% CLIMATE_RESPONSES), all(dom == info$domain),
            all(p$tier %in% c("lead", "second", "none")), all(p$driver[stated] %in% drivers),
            all(p$sign[stated] %in% c("+", "-")), all(p$lag_years[stated] %in% 0:2),
            all(p$driver[!stated] == ""), all(nzchar(p$reason)),
            all(p$confidence[stated] %in% c("low", "moderate", "strong")),
            all(nzchar(p$source_url) == nzchar(p$source_label)), length(unique(p$version)) == 1L,
            identical(p$version[1], CLIMATE_PRIORS_VERSION),
            all(p$testable %in% c("yes", "no")),
            all(tapply(p$testable, p$response, function(v) length(unique(v)) == 1L)))
  # A water-year response is set against windows inside its water year only.
  wy <- stated & info$year_basis == "water_year"
  stopifnot(!any(p$driver[wy] == "temp_preseason"),
            !any(vapply(p$driver[wy], function(d) .clim_crosses_water_year(CLIMATE_WINDOW_MONTHS[[d]]), logical(1))))
  top <- p[p$tier != "second" & p$site == "", ]
  cells <- paste(top$setting, top$response)
  want <- c(as.vector(outer(names(CLIMATE_SETTING_LABELS), CLIMATE_RESPONSE_INFO$response[CLIMATE_RESPONSE_INFO$domain == "terrestrial"], paste)),
            as.vector(outer(names(CLIMATE_AQUATIC_SETTING_LABELS), CLIMATE_RESPONSE_INFO$response[CLIMATE_RESPONSE_INFO$domain == "aquatic"], paste)))
  stopifnot(!anyDuplicated(cells),                      # exactly one lead-or-none row per cell
            setequal(cells, want))
  # A row written for one site names a site of its own kind. It may lead only where the
  # setting-wide row states no driver, and once per site and response.
  here <- p$site != ""
  stopifnot(all(p$site[here & dom == "terrestrial"] %in% CLIMATE_TERRESTRIAL_SITES),
            all(p$site[here & dom == "aquatic"] %in% CLIMATE_AQUATIC_SITES))
  sl <- p[here & p$tier == "lead", , drop = FALSE]
  if (nrow(sl)) stopifnot(!anyDuplicated(paste(sl$site, sl$response)),
    all(vapply(seq_len(nrow(sl)), function(i) identical(top$tier[top$setting == sl$setting[i] & top$response == sl$response[i]], "none"), logical(1))))
  p
}

# ---- reading the bundle (app) -------------------------------------------------------------
# Loads data/climate.rds or data/climate_aquatic.rds. The stated drivers come from
# data/driver_priors.csv beside it (the rows for this kind of site), so the table can move to a
# new version without rebuilding the weather. The bundle keeps the version it was built with in
# meta$priors_version_built. NULL when the file is missing, unreadable, or the table fails its
# checks. When the table beside it is missing, the copy inside the file is used only if it is
# this layer's version; an older copy would state another release's drivers, so the load fails
# closed with a warning instead. `priors = NULL` reads the file's own copy as it was built.
climate_load <- function(path = "data/climate.rds", priors = file.path(dirname(path), "driver_priors.csv")) {
  if (!file.exists(path)) return(NULL)
  b <- tryCatch(readRDS(path), error = function(e) NULL)
  if (is.null(b) || !identical(b$meta$schema, CLIMATE_SCHEMA)) return(NULL)
  if (!"testable" %in% names(b$priors)) b$priors$testable <- rep("yes", nrow(b$priors))
  if (!is.null(priors) && file.exists(priors)) {
    p <- tryCatch(climate_read_priors(priors), error = function(e) {
      warning(sprintf("%s failed its checks, so no driver card is shown: %s", priors, conditionMessage(e)), call. = FALSE)
      NULL
    })
    if (is.null(p)) return(NULL)
    p <- p[.clim_setting_domain(p$setting) == .clim_domain(b), , drop = FALSE]
    rownames(p) <- NULL
    b$meta$priors_version_built <- b$meta$priors_version
    b$meta$priors_md5_built <- b$meta$priors_md5
    b$meta$priors_version <- p$version[1]
    b$meta$priors_md5 <- unname(tools::md5sum(priors))
    b$priors <- p
  } else if (!is.null(priors) && !identical(b$meta$priors_version, CLIMATE_PRIORS_VERSION)) {
    v <- if (is.null(b$meta$priors_version)) "unknown" else b$meta$priors_version
    warning(sprintf("%s is missing, and the table inside %s is version %s, not %s, so no driver card is shown.",
                    priors, path, v, CLIMATE_PRIORS_VERSION), call. = FALSE)
    return(NULL)
  }
  b
}

# Each file answers for its own kind of site and refuses the other kind by name.
.clim_check_site <- function(b, site) {
  if (length(site) != 1L || is.na(site)) return(invisible(NULL))
  if (.clim_domain(b) == "terrestrial" && site %in% CLIMATE_AQUATIC_SITES)
    stop(sprintf(paste("%s is an aquatic site. Its weather is in data/climate_aquatic.rds, at its own pixel;",
                       "the terrestrial file data/climate.rds does not answer for it."), site), call. = FALSE)
  if (.clim_domain(b) == "aquatic" && site %in% CLIMATE_TERRESTRIAL_SITES)
    stop(sprintf(paste("%s is a terrestrial site. Its weather is in data/climate.rds;",
                       "the aquatic file data/climate_aquatic.rds does not answer for it."), site), call. = FALSE)
  invisible(NULL)
}
.clim_check_response <- function(b, response) {
  d <- CLIMATE_RESPONSE_INFO$domain[CLIMATE_RESPONSE_INFO$response == response]
  if (length(d) == 1L && d != .clim_domain(b))
    stop(sprintf("%s is measured at %s sites; load %s for it.", response, d,
                 if (d == "aquatic") "data/climate_aquatic.rds" else "data/climate.rds"), call. = FALSE)
  invisible(NULL)
}

climate_setting <- function(b, site) {
  .clim_check_site(b, site)
  s <- b$settings[b$settings$site == site, , drop = FALSE]
  if (nrow(s) != 1L) return(NULL)
  as.list(s)
}

# Words for one driver at one site. `more` completes "the year after ..." or "in years with ...".
# A window that includes winter months is "rain and snow" where snow lies two months or more.
climate_driver_words <- function(b, site, driver) {
  st <- climate_setting(b, site)
  g <- CLIMATE_SIGNAL_DRIVERS[CLIMATE_SIGNAL_DRIVERS$id == driver, ]
  if (nrow(g)) return(list(label = g$label, more = g$more, unit = g$unit))
  w <- CLIMATE_WINDOWS[CLIMATE_WINDOWS$id == driver, ]
  if (nrow(w)) {
    winter <- any(CLIMATE_WINDOW_MONTHS[[driver]] %in% c(11:12, 1:3))
    wet <- if (!is.null(st) && isTRUE(st$snow) && winter) "rain and snow" else "rain"
    if (identical(w$var, "precip_mm"))
      return(list(label = sprintf("%s %s", w$months, wet), more = sprintf("a wetter %s", w$months), unit = "mm"))
    if (identical(w$var, "temp_c"))
      return(list(label = sprintf("%s temperature", w$months), more = sprintf("a warmer %s", w$months), unit = "°C"))
    return(list(label = sprintf("%s rain minus evaporative demand", w$months),
                more = sprintf("a wetter %s water balance", w$months), unit = "mm"))
  }
  switch(driver,
    temp_preseason = list(label = sprintf("%s temperature", st$preseason_label),
                          more = sprintf("a warmer %s", st$preseason_label), unit = "°C"),
    swe_max_mm = list(label = "Peak snow water (modelled)", more = "a deeper snowpack", unit = "mm"),
    melt_doy = list(label = "Snow-free date (modelled)", more = "a later snow-free date", unit = "day of year"),
    monsoon_onset_doy = list(label = "Monsoon onset date", more = "a later monsoon onset", unit = "day of year"),
    NULL)
}

climate_driver_series <- function(b, site, driver, signals = NULL) {
  if (driver %in% CLIMATE_SIGNAL_DRIVERS$id) {
    g <- signals[[driver]]
    if (is.null(g) || !nrow(g)) return(data.frame(year = integer(), x = numeric()))
    out <- data.frame(year = suppressWarnings(as.integer(g$year)), x = suppressWarnings(as.numeric(g$x)))
    return(out[is.finite(out$year) & is.finite(out$x), , drop = FALSE])
  }
  x <- b$seasonal[b$seasonal$site == site, , drop = FALSE]
  if (!nrow(x) || !driver %in% names(x)) return(data.frame(year = integer(), x = numeric()))
  out <- data.frame(year = x$year, x = as.numeric(x[[driver]]))
  out[is.finite(out$x), , drop = FALSE]
}

# Where a season sits in the site's own record: rank 1 is the lowest of the years on file and
# rank_high 1 the highest. Years with the same value share a rank, counted from either end, and
# `tied` says so.
climate_rank <- function(b, site, driver, year, signals = NULL) {
  x <- climate_driver_series(b, site, driver, signals)
  if (!nrow(x) || !year %in% x$year) return(NULL)
  v <- x$x[x$year == year][1]
  list(value = v, rank = sum(x$x < v) + 1L, rank_high = sum(x$x > v) + 1L, tied = sum(x$x == v) > 1L, n = nrow(x),
       median = stats::median(x$x), first_year = min(x$year), last_year = max(x$year))
}

# "24 mm, the driest of 35 years" for a season's total; NULL when the year is not on file. Years
# that tie share one wording from whichever end they sit near: "0 mm, tied driest of 35 years".
.clim_driver_kind <- function(driver) {
  w <- CLIMATE_WINDOWS[CLIMATE_WINDOWS$id == driver, ]
  if (nrow(w)) return(if (identical(w$var, "temp_c")) "temp" else "water")
  if (driver %in% CLIMATE_SIGNAL_DRIVERS$id) return("signal")
  switch(driver, temp_preseason = "temp", swe_max_mm = "snow", "date")
}
climate_rank_words <- function(b, site, driver, year, signals = NULL) {
  k <- climate_rank(b, site, driver, year, signals); if (is.null(k)) return(NULL)
  kind <- .clim_driver_kind(driver)
  ends <- switch(kind, temp = c("coldest", "warmest"), water = c("driest", "wettest"),
                 snow = c("smallest", "largest"), signal = c("smallest", "largest"), c("earliest", "latest"))
  ord <- function(i) if (i == 1L) "" else
    paste0(i, if (i %% 100L %in% 11:13) "th" else c("th", "st", "nd", "rd", rep("th", 6))[i %% 10L + 1L], " ")
  the <- if (isTRUE(k$tied)) "tied" else "the"
  place <- if (k$rank <= 5L) sprintf("%s %s%s of %d years", the, ord(k$rank), ends[1], k$n)
           else if (k$rank_high <= 5L) sprintf("%s %s%s of %d years", the, ord(k$rank_high), ends[2], k$n)
           else sprintf("%s than %d of %d years", switch(kind, temp = "warmer", water = "wetter", snow = "more", signal = "more", "later"),
                        k$rank - 1L, k$n)
  val <- switch(kind,
    date = trimws(gsub(" +", " ", format(as.Date(k$value - 1, origin = "2001-01-01"), "%B %e"))),
    temp = sprintf("%.1f °C", k$value),
    signal = sprintf("%s %s", formatC(k$value, format = "fg", digits = 3), climate_driver_words(b, site, driver)$unit),
    sprintf("%.0f mm", k$value))
  sprintf("%s, %s", val, place)
}

# ---- the survey month -----------------------------------------------------------------------
# Which of a setting's two rain seasons a yearly measurement taken in `survey_month` follows.
# Rule of record (lead, 2026-12-05): the season under way at the survey month, otherwise the one
# that ended most recently. Only seasons that pair with the same year count (lag 0): for a
# calendar year that is October to March ending in it and July to September in it, so a
# calendar-year survey in October to December takes the monsoon that just ended (the winter then
# under way belongs to the next year); for a water year it is the winter that opens it and the
# monsoon that closes it, so a survey in October to June takes the winter. Months are counted from
# the start of the response's year (January, or October for a water year), so the answer is the
# season that began latest at or before the survey month. `other_ended` says whether the other
# season ended before the survey month (lead decision H, 2026-12-05).
climate_survey_season <- function(setting, survey_month, year_basis = "calendar") {
  seasons <- CLIMATE_TWO_SEASONS[[setting]]
  if (is.null(seasons) || length(survey_month) != 1L || is.na(survey_month)) return(NULL)
  m <- as.integer(survey_month)
  if (!m %in% 1:12) stop("survey_month must be a month number, 1 to 12", call. = FALSE)
  pos <- function(month) if (identical(year_basis, "water_year")) (month - 10L) %% 12L + 1L else month
  span <- vapply(names(seasons), function(d) {
    mo <- CLIMATE_WINDOW_MONTHS[[d]]
    rule <- CLIMATE_WINDOWS$year_rule[CLIMATE_WINDOWS$id == d]
    s <- pos(mo[1])
    if (!identical(year_basis, "water_year") && identical(rule, "water") && mo[1] >= 10L) s <- mo[1] - 12L
    c(start = s, end = pos(mo[length(mo)]))
  }, numeric(2))
  start <- span["start", ]; end <- span["end", ]
  started <- start <= pos(m)
  want <- names(seasons)[started][which.max(start[started])]
  other <- setdiff(names(seasons), want)
  list(month = m, driver = want, rain = unname(seasons[want]), season = unname(.CLIM_SEASON_NAME[want]),
       under_way = m %in% CLIMATE_WINDOW_MONTHS[[want]], other = other,
       other_ended = unname(end[other] < pos(m)))
}

# The prior rows a survey month leaves standing. At a two-season setting a stated same-year rain
# season matching the survey leads. A same-year row for the other season stays as a second driver,
# counted and tested, when that season ended before the survey, and is not tested when it comes
# after it. Where the response states only the other season, no driver is stated for a survey at
# this time of year. Rows at other lags, and settings or responses where the lead is not a rain
# season, are left as they are. The choice is returned as attribute "survey".
.clim_apply_survey <- function(p, setting, survey_month, year_basis) {
  s <- climate_survey_season(setting, survey_month, year_basis)
  if (is.null(s) || !nrow(p)) return(p)
  seasons <- names(CLIMATE_TWO_SEASONS[[setting]])
  same <- p$tier %in% c("lead", "second") & p$driver %in% seasons & p$lag_years %in% 0L
  if (!any(same) || any(p$tier == "lead" & !same)) return(p)
  both <- all(seasons %in% p$driver[same])
  month <- month.name[s$month]
  yr <- if (identical(year_basis, "water_year")) "water year" else "year"
  if (s$driver %in% p$driver[same]) {
    other <- same & p$driver != s$driver
    p$tier[same & p$driver == s$driver] <- "lead"
    kept <- isTRUE(s$other_ended) && any(other)
    if (kept) p$tier[other] <- "second" else p <- p[!other, , drop = FALSE]
    note <- if (both) {
      if (s$under_way) sprintf("NEON's yearly survey here is usually in %s, so this card uses the %s of the same %s. Rain after the survey is in that total.",
                               month, s$rain, yr)
      else sprintf("NEON's yearly survey here is usually in %s, so this card uses the %s before it.", month, s$rain)
    } else NULL
    attr(p, "survey") <- c(s, list(chosen = both, note = note, stated = TRUE, kept = kept))
    return(p)
  }
  i <- which(same & p$tier == "lead")
  if (length(i)) {
    other <- p$driver[i[1]]
    p$tier[i] <- "none"; p$driver[i] <- ""; p$sign[i] <- ""; p$lag_years[i] <- NA; p$confidence[i] <- ""
    p$reason[i] <- sprintf("A link with %s is expected only in %s; NEON's yearly survey here is usually in %s, %s %s",
                           CLIMATE_TWO_SEASONS[[setting]][[other]], .CLIM_SEASON_SURVEY[[other]], month,
                           if (s$under_way) "during" else "after", s$season)
    p$waiting_for[i] <- .CLIM_SEASON_SURVEY[[other]]
  }
  p <- p[!(same & p$tier != "none"), , drop = FALSE]
  attr(p, "survey") <- c(s, list(chosen = FALSE, note = NULL, stated = FALSE, kept = FALSE))
  p
}

# The prior rows for one site and response: setting-wide rows, plus any written for the site.
# `survey_month` is the month the response's yearly measurement is usually taken at this site;
# it matters only at a setting with two rain seasons (see .clim_apply_survey()).
climate_priors_for <- function(b, site, response, survey_month = NA_integer_) {
  st <- climate_setting(b, site); if (is.null(st)) return(NULL)
  p <- b$priors[b$priors$setting == st$setting & b$priors$response == response &
                  b$priors$site %in% c("", site), , drop = FALSE]
  p <- .clim_apply_survey(p, st$setting, survey_month, .clim_year_basis(response))
  survey <- attr(p, "survey")
  p <- p[order(match(p$tier, c("lead", "none", "second"))), , drop = FALSE]
  attr(p, "survey") <- survey
  p
}

# An app that holds green-up dates sets the pre-season window from them: the month green-up
# usually falls in at this site and the two before it, the window Menzel and others (2006)
# correlated spring phases with. Give the median day of year across the site's years. This
# uses when green-up happens, never how it relates to temperature. Returns the bundle with
# that site's temp_preseason series and label replaced.
climate_with_onset <- function(b, site, onset_doy) {
  if (is.null(b) || !length(onset_doy) || !is.finite(onset_doy)) return(b)
  k <- .CLIM_YDAY_MONTH[min(max(as.integer(round(onset_doy)), 1L), 365L)]
  mo <- as.integer(((k - 3):(k - 1)) %% 12 + 1)
  i <- which(b$settings$site == site); if (length(i) != 1L) return(b)
  b$settings$preseason_months[i] <- paste(mo, collapse = ","); b$settings$preseason_label[i] <- .clim_span(mo)
  x <- b$monthly[b$monthly$site == site & b$monthly$month %in% mo, , drop = FALSE]
  yr <- ifelse(x$month > mo[3], x$year + 1L, x$year)
  v <- tapply(x$temp_c, yr, function(z) if (length(z) == 3L) mean(z) else NA_real_)
  rows <- b$seasonal$site == site
  b$seasonal$temp_preseason[rows] <- round(unname(v[as.character(b$seasonal$year[rows])]), 2)
  b
}

# ---- the test -----------------------------------------------------------------------------
.clim_with_seed <- function(seed, expr) {
  had <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  old <- if (had) get(".Random.seed", envir = .GlobalEnv, inherits = FALSE) else NULL
  on.exit({
    if (had) assign(".Random.seed", old, envir = .GlobalEnv)
    else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) rm(".Random.seed", envir = .GlobalEnv)
  }, add = TRUE)
  set.seed(seed)
  force(expr)
}

# Calendar pairs: the driver in year t with the response in year t + lag. A response year
# that is missing drops its pair; it is never bridged to the next year on file. For a
# water-year response the years are water years and the windows lie inside them.
climate_pairs <- function(x, y, lag) {
  m <- merge(data.frame(year = x$year, x = x$x), data.frame(year = y$year - lag, y = y$value), by = "year")
  m <- m[is.finite(m$x) & is.finite(m$y), , drop = FALSE]
  m$response_year <- m$year + lag
  m[order(m$year), , drop = FALSE]
}

.clim_detrended_r <- function(m) {
  if (nrow(m) < 5) return(NA_real_)
  suppressWarnings(stats::cor(stats::resid(stats::lm(x ~ year, m)), stats::resid(stats::lm(y ~ year, m))))
}

# A p rounded to the three decimals the card prints, so the tier is decided on the printed number
# (lead decision A). A p that would round to zero keeps its value: a permutation p is never zero,
# and the card prints it as "under 0.001".
.clim_round_p <- function(p) {
  r <- round(p, 3)
  ifelse(is.finite(p) & r == 0, p, r)
}

# How strongly a card may speak. A stated lead is judged on its own p. Every other driver is
# judged on the p corrected for all the drivers the card tried, and can never reach "supported".
# "Supported" asks for 10 or more pairs, p under 0.01, an interval clear of zero, and, with the
# trend removed, an r of the same sign that still clears zero (|r| above the 95% cut for a partial
# r on n pairs, tanh(1.96 / sqrt(n - 4))): with 47 sites, a p near 0.05 at one of them is expected
# by chance. A lead stated with low confidence stops at "suggestive" whatever the record shows.
# The p given here is the p the card prints, rounded to three decimals (.clim_round_p()).
climate_evidence_tier <- function(role, n, r, p, p_adj, lo, hi, r_detrended, expected_sign, confidence = "") {
  if (!is.finite(n) || n < 6 || !is.finite(r)) return("too_few")
  use_p <- if (identical(role, "lead")) p else p_adj
  if (!is.finite(use_p) || use_p >= 0.05) return("no_clear_link")
  if (expected_sign %in% c("+", "-") && sign(r) != (if (expected_sign == "+") 1 else -1)) return("opposite")
  if (!identical(role, "lead")) return("suggestive")
  holds <- is.finite(lo) && is.finite(hi) && lo * hi > 0 && is.finite(r_detrended) && sign(r_detrended) == sign(r) &&
    abs(r_detrended) > tanh(1.96 / sqrt(n - 4))          # with the trend removed the link must still clear zero
  if (n >= 10 && use_p < 0.01 && holds && !identical(confidence, "low")) "supported" else "suggestive"
}

# Test the stated drivers for one site and response.
#   y             data.frame(year, value): the app's own yearly number, thin years already removed
#                 (water years for a water-year response)
#   explore       other drivers to show one click away, as a named vector of lags in years
#   signals       yearly series from another product, as a named list of data.frame(year, x) with
#                 thin years already removed; needed only where a row names one as the driver
#   survey_month  the month the yearly measurement is usually taken at this site, or NA; it picks
#                 the rain season at a setting with two (climate_priors_for())
# Returns list(setting, none, links, priors, tried, year_basis, survey, testable, set_aside).
# `none` is the "no weather driver stated" row when the setting has one. `links` has one row per
# driver tried: role, driver, label, lag, expected sign, n, r, p (this driver alone), p_adj
# (corrected for every driver tried here), the 95% interval, r with the trend removed, the tier,
# whether a low-confidence cap set it, the response years used, r_without and year_without (the
# weakest r with one year dropped, and that year), r_need (the |r| this record needs to show a
# link) and flat (a series that never changed). Two values for one year stop the test. A response
# the table marks not testable gets its stated rows with n and no r, tier "not_tested", and no
# other drivers.
climate_driver_test <- function(b, site, response, y, explore = NULL, nperm = 2000L, signals = NULL,
                                survey_month = NA_integer_) {
  .clim_check_response(b, response)
  st <- climate_setting(b, site); pri <- climate_priors_for(b, site, response, survey_month)
  if (is.null(st) || is.null(pri) || !nrow(pri)) return(NULL)
  basis <- .clim_year_basis(response)
  testable <- !any(pri$testable %in% "no")
  y <- data.frame(year = suppressWarnings(as.integer(y$year)), value = suppressWarnings(as.numeric(y$value)))
  y <- y[is.finite(y$year) & is.finite(y$value), , drop = FALSE]
  if (anyDuplicated(y$year))
    stop(sprintf("%s at %s has more than one value for a year (%s); the test needs one value per year.", response, site,
                 paste(sort(unique(y$year[duplicated(y$year)])), collapse = ", ")), call. = FALSE)
  none <- pri[pri$tier == "none", , drop = FALSE]
  stated <- pri[pri$tier != "none", , drop = FALSE]
  fam <- data.frame(role = stated$tier, driver = stated$driver, lag = as.integer(stated$lag_years),
                    expected = stated$sign, confidence = stated$confidence, stringsAsFactors = FALSE)
  set_aside <- character(0)
  if (length(explore) && testable) {
    ex <- explore[!names(explore) %in% fam$driver & names(explore) %in% names(b$seasonal)]
    if (identical(basis, "water_year")) {        # a window that runs across two water years is not offered
      cross <- vapply(names(ex), function(d) identical(d, "temp_preseason") ||
                        .clim_crosses_water_year(CLIMATE_WINDOW_MONTHS[[d]]), logical(1))
      set_aside <- names(ex)[cross]; ex <- ex[!cross]
    }
    # A window that shares three or more months with a stated one is the same driver again.
    months_of <- function(d) CLIMATE_WINDOW_MONTHS[[d]]
    same <- vapply(names(ex), function(d) any(vapply(fam$driver, function(f)
      !is.null(months_of(d)) && !is.null(months_of(f)) && sum(months_of(d) %in% months_of(f)) >= 3L &&
        identical(CLIMATE_WINDOWS$var[CLIMATE_WINDOWS$id == d], CLIMATE_WINDOWS$var[CLIMATE_WINDOWS$id == f]),
      logical(1))), logical(1))
    ex <- ex[!same]
    if (length(ex)) fam <- rbind(fam, data.frame(role = "explore", driver = names(ex), lag = as.integer(ex),
                                                 expected = "", confidence = "", stringsAsFactors = FALSE))
  }
  out <- list(setting = st, none = if (nrow(none)) as.list(none[1, ]) else NULL, links = NULL, priors = pri,
              tried = 0L, year_basis = basis, survey = attr(pri, "survey"), testable = testable,
              set_aside = set_aside)
  if (!nrow(fam)) return(out)
  series <- lapply(fam$driver, function(d) climate_driver_series(b, site, d, signals))
  pairs <- lapply(seq_len(nrow(fam)), function(i) climate_pairs(series[[i]], y, fam$lag[i]))
  k <- nrow(fam)
  if (!testable) {
    rows <- lapply(seq_len(k), function(i) {
      m <- pairs[[i]]; n <- nrow(m); w <- climate_driver_words(b, site, fam$driver[i])
      data.frame(role = fam$role[i], driver = fam$driver[i], label = w$label, more = w$more, lag = fam$lag[i],
                 expected = fam$expected[i], n = n, r = NA_real_, p = NA_real_, p_adj = NA_real_,
                 lo = NA_real_, hi = NA_real_, r_detrended = NA_real_, tier = "not_tested",
                 measured = nrow(series[[i]]) > 0L,
                 first_year = if (n) min(m$response_year) else NA_integer_,
                 last_year = if (n) max(m$response_year) else NA_integer_,
                 years = paste(m$response_year, collapse = ","), confidence = fam$confidence[i], capped = FALSE,
                 r_without = NA_real_, year_without = NA_integer_, r_need = NA_real_, flat = "", stringsAsFactors = FALSE)
    })
    out$links <- do.call(rbind, rows); rownames(out$links) <- NULL
    return(out)
  }
  rr <- vapply(pairs, function(m) if (nrow(m) >= 3) suppressWarnings(stats::cor(m$x, m$y)) else NA_real_, numeric(1))
  # One null for the whole card. Shuffle the response among its years, re-pair every driver,
  # and keep each |r| and the largest. The same shuffles serve every driver, so drivers that
  # move together are not counted as separate chances. A shuffle treats years as
  # interchangeable; a shared trend breaks that, which is why "supported" also asks for the
  # link to hold with the trend removed. p counts the observed arrangement as one of the
  # shuffles, so it is never zero. Each driver's pairs are found once, by year, and a shuffle
  # only moves the response values among them, which gives the same r as pairing afresh.
  # The same shuffles give `r_need`, the |r| that 95% of them stay under: the smallest link this
  # record could show. `r_without` is the weakest r left when one year is dropped (7 or more
  # pairs), and `year_without` that year. `flat` names a series that never changed ("response"
  # or "driver"), where no r exists although there are six or more pairs.
  at <- lapply(seq_len(k), function(i) {
    yi <- data.frame(year = y$year - fam$lag[i], row = seq_len(nrow(y)))
    m <- merge(data.frame(year = series[[i]]$year, x = series[[i]]$x), yi, by = "year")
    m <- m[is.finite(m$x), , drop = FALSE]
    m[order(m$year), , drop = FALSE]
  })
  ny <- nrow(y)
  null_r <- if (ny >= 4 && any(is.finite(rr))) .clim_with_seed(7L, vapply(seq_len(nperm), function(j) {
    v <- sample(y$value)
    vapply(seq_len(k), function(i) {
      m <- at[[i]]
      if (nrow(m) >= 3) abs(suppressWarnings(stats::cor(m$x, v[m$row]))) else NA_real_
    }, numeric(1))
  }, numeric(k))) else NULL
  if (!is.null(null_r) && !is.matrix(null_r)) null_r <- matrix(null_r, nrow = k)
  usable <- vapply(pairs, nrow, integer(1)) >= 6 & is.finite(rr)
  null_max <- if (!is.null(null_r) && any(usable))
    apply(null_r[usable, , drop = FALSE], 2, function(v) if (all(is.na(v))) NA_real_ else max(v, na.rm = TRUE)) else NULL
  rows <- lapply(seq_len(k), function(i) {
    m <- pairs[[i]]; n <- nrow(m); r <- rr[i]
    ok <- usable[i] && !is.null(null_r)
    p <- if (ok) (1 + sum(null_r[i, ] >= abs(r) - 1e-9, na.rm = TRUE)) / (1 + sum(is.finite(null_r[i, ]))) else NA_real_
    p_adj <- if (ok) (1 + sum(null_max >= abs(r) - 1e-9, na.rm = TRUE)) / (1 + sum(is.finite(null_max))) else NA_real_
    p <- .clim_round_p(p); p_adj <- .clim_round_p(p_adj)      # the tier is decided on the p the card prints
    z <- if (ok && n > 3 && abs(r) < 1) atanh(r) + c(-1, 1) * 1.96 / sqrt(n - 3) else c(NA_real_, NA_real_)
    rd <- if (ok) .clim_detrended_r(m) else NA_real_
    loo <- if (ok && n >= 7 && r != 0)
      vapply(seq_len(n), function(j) suppressWarnings(stats::cor(m$x[-j], m$y[-j])), numeric(1)) * sign(r) else NA_real_
    j <- if (any(is.finite(loo))) which.min(loo) else NA_integer_
    r_need <- if (ok) unname(stats::quantile(null_r[i, ], 0.95, na.rm = TRUE, type = 1)) else NA_real_
    flat <- if (n >= 6L && !is.finite(r)) {
      if (length(unique(m$y)) == 1L) "response" else if (length(unique(m$x)) == 1L) "driver" else ""
    } else ""
    w <- climate_driver_words(b, site, fam$driver[i])
    tier <- climate_evidence_tier(fam$role[i], n, r, p, p_adj, tanh(z[1]), tanh(z[2]), rd, fam$expected[i], fam$confidence[i])
    capped <- identical(tier, "suggestive") && identical(fam$confidence[i], "low") &&
      identical(climate_evidence_tier(fam$role[i], n, r, p, p_adj, tanh(z[1]), tanh(z[2]), rd, fam$expected[i]), "supported")
    data.frame(role = fam$role[i], driver = fam$driver[i], label = w$label, more = w$more, lag = fam$lag[i],
               expected = fam$expected[i], n = n, r = round(r, 2), p = p, p_adj = p_adj,
               lo = round(tanh(z[1]), 2), hi = round(tanh(z[2]), 2), r_detrended = round(rd, 2),
               tier = tier, measured = nrow(series[[i]]) > 0L,
               first_year = if (n) min(m$response_year) else NA_integer_,
               last_year = if (n) max(m$response_year) else NA_integer_,
               years = paste(m$response_year, collapse = ","), confidence = fam$confidence[i], capped = capped,
               r_without = if (is.na(j)) NA_real_ else round(loo[j] * sign(r), 2),
               year_without = if (is.na(j)) NA_integer_ else as.integer(m$response_year[j]),
               r_need = round(r_need, 2), flat = flat, stringsAsFactors = FALSE)
  })
  links <- do.call(rbind, rows)
  links <- links[order(match(links$role, c("lead", "second", "explore")), -abs(links$r)), , drop = FALSE]
  links$r[links$n < 6] <- NA_real_                 # no r under six pairs leaves this function
  out$links <- links
  rownames(out$links) <- NULL
  out$tried <- sum(usable)
  out
}

# ---- the card -----------------------------------------------------------------------------
# Three lines for the main card. `noun` names the response ("Catch rate", "Green-up");
# `plural` what the "no driver" sentence calls the animals or plants ("mice and voles");
# `up` and `down` say what a higher and a lower value mean ("was higher", "came later").
# A p-value always prints with a lower-case p and never starts a sentence. Where the survey
# month chose between two stated rain seasons, `note` says which and why. At the aquatic sites
# whose stream is fed by snow above the sampling point, or drains a far larger area than it,
# `pixel_caveat` is one short line saying so.
climate_card_lines <- function(test, noun, plural = tolower(noun), up = "was higher", down = "was lower") {
  if (is.null(test)) return(NULL)
  pixel <- test$setting$pixel_caveat
  pixel <- if (length(pixel) == 1L && !is.na(pixel) && nzchar(pixel)) pixel else NULL
  wy <- identical(test$year_basis, "water_year")
  yr <- if (wy) "water year" else "year"
  fmt_r <- function(r) sprintf("r = %s%.2f", if (r >= 0) "+" else "−", abs(r))
  fmt_p <- function(p) if (!is.finite(p)) "not available" else if (p < 0.001) "under 0.001" else formatC(p, format = "f", digits = if (p < 0.1) 3 else 2)
  p_is <- function(p) if (is.finite(p) && p < 0.001) "p under 0.001" else paste("p =", fmt_p(p))   # never "p = under"
  cap <- function(x) paste0(toupper(substr(x, 1, 1)), substr(x, 2, nchar(x)))
  note <- test$survey$note
  line1 <- test$setting$fact
  lead <- if (!is.null(test$links)) test$links[test$links$role == "lead", , drop = FALSE] else NULL
  if (is.null(lead) || !nrow(lead)) {
    nn <- test$none
    if (is.null(nn)) return(c(list(setting = line1, driver = NULL, caveat = NULL, tier = "none"),
                              if (!is.null(pixel)) list(pixel_caveat = pixel)))
    out <- list(setting = line1,
                driver = sprintf("No weather driver is stated for %s here. %s.", plural, sub("\\.$", "", nn$reason)),
                caveat = if (nzchar(nn$waiting_for)) sprintf("Waiting for %s.", sub("\\.$", "", nn$waiting_for)) else NULL,
                tier = "none")
    if (!is.null(note)) out$note <- note
    if (!is.null(pixel)) out$pixel_caveat <- pixel
    return(out)
  }
  L <- lead[1, ]
  num <- function(x) if (length(x) == 1L && is.finite(x)) x else NA_real_     # a column an older link table lacks
  flat <- if (length(L$flat) == 1L && !is.na(L$flat)) L$flat else ""
  # Mid-sentence a driver's name starts in lower case, unless it starts with a month.
  mid <- function(x) if (grepl(paste0("^(", paste(month.name, collapse = "|"), ")\\b"), x)) x else
    paste0(tolower(substr(x, 1, 1)), substr(x, 2, nchar(x)))
  when <- if (L$lag == 0L) sprintf("in %ss with", yr) else if (L$lag == 1L) sprintf("the %s after", yr) else sprintf("%d %ss after", L$lag, yr)
  expected <- sprintf("Expected main driver: %s%s.", mid(L$label),
                      if (L$lag == 1L) sprintf(", the %s before", yr) else if (L$lag > 1L) sprintf(", %d %ss before", L$lag, yr) else "")
  pairs_word <- if (L$lag == 0L) paste0(yr, "s") else if (wy) "water-year pairs" else "year-pairs"
  # Below six the card counts what the test pairs (lead, 2026-12-05): years for a same-year driver
  # ("4 of 6 years so far"), year-pairs for a lagged one ("4 of 6 year-pairs so far"), water years
  # for a water-year response. Only years with both the response and its driver on file count, so
  # a response year newer than the weather record waits until Daymet adds that year.
  so_far <- if (L$n == 0L) sprintf("0 usable %s so far.", pairs_word) else sprintf("%d of 6 %s so far.", L$n, pairs_word)
  span <- if (is.finite(L$first_year)) sprintf(", %d to %d", L$first_year, L$last_year) else ""
  result <- if (is.finite(L$r))
    sprintf("%s %s %s %s, %s over %d %s%s.", noun, if (L$r >= 0) up else down, when, L$more, fmt_r(L$r), L$n, pairs_word, span)
  else ""
  all_weather <- !any(test$links$driver %in% CLIMATE_SIGNAL_DRIVERS$id)
  counted <- if (test$tried > 1L)
    sprintf("%s for this one stated test and %s when %s %s on this card are counted.",
            p_is(L$p), fmt_p(L$p_adj), if (test$tried == 2L) "both" else sprintf("all %d", test$tried),
            if (all_weather) "seasonal drivers" else "drivers")
  else sprintf("%s for this one stated test.", p_is(L$p))
  # One year can carry a short record. From 7 pairs, when dropping one year leaves less than half
  # the printed r, the card names that year (lead decision G).
  rw <- num(L$r_without)
  one_year <- if (is.finite(L$r) && is.finite(rw) && rw * sign(L$r) < 0.5 * abs(L$r))
    sprintf(" Without %d, %s.", as.integer(L$year_without), fmt_r(rw)) else ""
  rn <- num(L$r_need)
  out <- switch(L$tier,
    too_few = list(driver = expected,
                   caveat = if (isFALSE(L$measured)) sprintf("%s is not measured at this site.", cap(L$label))
                            else if (L$n >= 6L && identical(flat, "driver"))
                              sprintf("%s did not change over these %d %ss, so no link can be measured.", cap(L$label), L$n, yr)
                            else if (L$n >= 6L) sprintf("%s did not change over these %d %ss, so no link can be measured.", noun, L$n, yr)
                            else so_far),
    not_tested = list(driver = expected,
                      caveat = if (L$n == 0L) "Not tested in this release."
                               else sprintf("Not tested in this release: %s", if (L$n < 6L) so_far else sprintf("%d %s on file.", L$n, pairs_word))),
    no_clear_link = list(driver = expected,
                         caveat = paste0(sprintf("No clear link yet in these %d %s%s: %s, %s.", L$n, pairs_word, span, fmt_r(L$r), p_is(L$p)),
                                         if (is.finite(rn)) sprintf(" A record this short can only show one beyond about r = ±%.2f.", rn) else "")),
    opposite = list(driver = paste(expected, result),
                    caveat = paste0("Opposite to what was expected, not settled: ", counted, one_year)),
    suggestive = list(driver = paste(expected, result),
                      caveat = if (isTRUE(L$capped))
                        paste0("Suggestive, not settled, because the expectation was stated with low confidence: ", counted, one_year)
                      else paste0("Suggestive, not settled: ", counted, one_year)),
    supported = list(driver = paste(expected, result),
                     caveat = paste0("Supported at this site: ", counted, " The direction holds with the trend removed.", one_year)))
  out <- c(list(setting = line1), out, list(tier = L$tier))
  if (!is.null(note)) out$note <- note
  if (!is.null(pixel)) out$pixel_caveat <- pixel
  out
}

# ---- card text on a page ----------------------------------------------------------------------
# The card's sentences stay plain text: every export, PDF, copy and test reads them with plain
# spaces. Where an app turns a line into HTML, climate_nbsp(line) keeps a statistic on one line of
# a narrow screen: a no-break space (U+00A0) on each side of the sign in "r = +0.65",
# "p = 0.12", "p < 0.001" and "p ≥ 0.05" (=, <, >, ≤, ≥, or the HTML names &lt; &gt; &le; &ge;),
# and between a number and "°C" ("16 °C"). Nothing else changes, a second call
# changes nothing more, and anything but a character vector comes back as it was. Call it on the
# text a page shows, never on text that is copied, written to a CSV or set in a PDF.
.CLIM_NBSP <- intToUtf8(160L)
.CLIM_STAT_SIGN <- paste0("(=|<|>|", intToUtf8(8804L), "|", intToUtf8(8805L), "|&lt;|&gt;|&le;|&ge;)")
.CLIM_DEG_C <- paste0(intToUtf8(176L), "C")
climate_nbsp <- function(x) {
  if (!is.character(x) || !length(x)) return(x)
  ok <- !is.na(x) & validUTF8(x)
  if (!any(ok)) return(x)
  y <- x[ok]
  Encoding(y)[Encoding(y) == "unknown"] <- "UTF-8"     # source() under LANG=C leaves UTF-8 unmarked
  sp <- paste0("[ ", .CLIM_NBSP, "]")
  y <- gsub(paste0("(?<![[:alnum:]_.])([rp])", sp, .CLIM_STAT_SIGN, sp),
            paste0("\\1", .CLIM_NBSP, "\\2", .CLIM_NBSP), y, perl = TRUE)
  x[ok] <- gsub(paste0("([0-9])", sp, .CLIM_DEG_C), paste0("\\1", .CLIM_NBSP, .CLIM_DEG_C), y, perl = TRUE)
  x
}

# ---- checks -------------------------------------------------------------------------------
climate_validate <- function(b, n_sites) {
  stopifnot(identical(b$meta$schema, CLIMATE_SCHEMA),
            length(unique(b$monthly$site)) == n_sites, length(unique(b$normals$site)) == n_sites,
            nrow(b$settings) == n_sites, nrow(b$climatology) == 12L * n_sites,
            !anyDuplicated(b$monthly[c("site", "year", "month")]),
            !anyDuplicated(b$seasonal[c("site", "year")]),
            all(b$monthly$precip_mm >= 0 & b$monthly$precip_mm < 3000),
            all(b$monthly$temp_c > -60 & b$monthly$temp_c < 50),
            all(table(b$monthly$site) == 12L * (b$meta$years[2] - b$meta$years[1] + 1L)),
            all(b$settings$setting %in% names(CLIMATE_SETTING_LABELS)), !anyNA(b$settings$fact),
            "temp_preseason" %in% names(b$seasonal),
            all(b$priors$site %in% c("", b$settings$site)))
  invisible(TRUE)
}

# The same checks for data/climate_aquatic.rds, plus its own kind of site and setting.
climate_validate_aquatic <- function(b, n_sites) {
  stopifnot(identical(b$meta$schema, CLIMATE_SCHEMA), identical(b$meta$domain, "aquatic"),
            length(unique(b$monthly$site)) == n_sites, length(unique(b$normals$site)) == n_sites,
            nrow(b$settings) == n_sites, nrow(b$climatology) == 12L * n_sites,
            all(b$settings$site %in% CLIMATE_AQUATIC_SITES),
            !anyDuplicated(b$monthly[c("site", "year", "month")]),
            !anyDuplicated(b$seasonal[c("site", "year")]),
            all(b$monthly$precip_mm >= 0 & b$monthly$precip_mm < 3000),
            all(b$monthly$temp_c > -60 & b$monthly$temp_c < 50),
            all(table(b$monthly$site) == 12L * (b$meta$years[2] - b$meta$years[1] + 1L)),
            all(b$settings$setting %in% names(CLIMATE_AQUATIC_SETTING_LABELS)), !anyNA(b$settings$fact),
            all(b$settings$waterbody %in% c("lake", "large river", "wadeable stream")),
            "pixel_caveat" %in% names(b$settings),
            "temp_preseason" %in% names(b$seasonal), "swe_max_mm" %in% names(b$seasonal),
            all(.clim_setting_domain(b$priors$setting) %in% "aquatic"),
            all(b$priors$site %in% c("", b$settings$site)))
  invisible(TRUE)
}

# ---- the release check (each app's CI) ----------------------------------------------------
# The table this layer was released with: the md5 of data/driver_priors.csv, read with "\n"
# line endings. R/climate.R and data/driver_priors.csv travel together, byte-identical in every
# app; a new table changes both files.
CLIMATE_PRIORS_MD5 <- "97cccfda3e046e6c99cd35c8a3fa8a16"

.clim_text_md5 <- function(path) {
  tf <- tempfile(); on.exit(unlink(tf), add = TRUE)
  writeLines(sub("\r$", "", readLines(path, warn = FALSE, encoding = "UTF-8")), tf, useBytes = TRUE)
  unname(tools::md5sum(tf))
}

# Each app calls this in CI. climate_load() fails closed: a table or weather file that is
# missing, fails its checks or does not match this layer hides the driver cards and only logs a
# warning. This check stops instead, naming the file and what is wrong, so a hidden card cannot
# ship silently. `kinds` names the weather files the app ships: "terrestrial" (climate.rds),
# "aquatic" (climate_aquatic.rds), or both. `responses` are the responses its cards show.
# Connect publishes only the files manifest.json lists, so where the app has one (beside the
# data folder) it must list R/climate.R, the table and each weather file checked; an app that
# reads the climate files only while it builds (the Atlas) passes `manifest = NULL`.
# Returns, invisibly, what it checked.
climate_ci_check <- function(data_dir = "data", kinds = "terrestrial", responses = character(0),
                             manifest = file.path(dirname(data_dir), "manifest.json")) {
  fail <- function(fmt, ...) stop(sprintf(paste("Driver cards would not show:", fmt), ...), call. = FALSE)
  if (!length(kinds) || !all(kinds %in% c("terrestrial", "aquatic")))
    fail("kinds must be \"terrestrial\", \"aquatic\" or both.")
  kinds <- unique(kinds)
  pri <- file.path(data_dir, "driver_priors.csv")
  if (!file.exists(pri)) fail("%s is missing.", pri)
  tryCatch(climate_read_priors(pri), error = function(e) fail("%s fails its checks: %s", pri, conditionMessage(e)))
  if (!identical(.clim_text_md5(pri), CLIMATE_PRIORS_MD5))
    fail("%s is not the version %s table this layer was released with. Copy R/climate.R and data/driver_priors.csv from the same release.",
         pri, CLIMATE_PRIORS_VERSION)
  files <- c(terrestrial = "climate.rds", aquatic = "climate_aquatic.rds")
  sites <- list(terrestrial = CLIMATE_TERRESTRIAL_SITES, aquatic = CLIMATE_AQUATIC_SITES)
  out <- list(priors = pri, priors_version = CLIMATE_PRIORS_VERSION, priors_md5 = CLIMATE_PRIORS_MD5)
  for (k in kinds) {
    f <- file.path(data_dir, files[[k]])
    aq <- identical(k, "aquatic")
    if (!file.exists(f)) fail("%s is missing.", f)
    b <- withCallingHandlers(climate_load(f), warning = function(w) fail("%s", conditionMessage(w)))
    if (is.null(b)) fail("%s does not load as a climate file.", f)
    if (!identical(.clim_domain(b), k)) fail("%s holds %s sites, not %s ones.", f, .clim_domain(b), k)
    ok <- tryCatch(if (aq) climate_validate_aquatic(b, length(sites[[k]])) else climate_validate(b, length(sites[[k]])),
                   error = function(e) conditionMessage(e))
    if (!isTRUE(ok)) fail("%s fails its checks: %s", f, ok)
    if (!setequal(b$settings$site, sites[[k]])) fail("%s does not hold the %d %s sites.", f, length(sites[[k]]), k)
    # A weather file built under other setting rules would test other drivers at some sites.
    built <- if (is.null(b$meta$settings_rules)) "no stated version" else b$meta$settings_rules
    if (aq && !identical(built, CLIMATE_AQUATIC_RULES_VERSION))
      fail(paste("%s was built with the aquatic setting rules %s, not %s. Copy it and %s from the same release as R/climate.R",
                 "(where the producer lives: Rscript --vanilla scripts/refresh_climate.R --aquatic --settings-only)."),
           f, built, CLIMATE_AQUATIC_RULES_VERSION, file.path(dirname(f), "aquatic_settings.csv"))
    again <- if (aq) climate_settings_aquatic(b$normals, b$climatology, b$settings[c("site", "waterbody")]) else
      climate_settings(b$normals, b$climatology)
    m <- match(b$settings$site, again$site)
    cols <- intersect(c("setting", "preseason_months", "pixel_caveat"), names(b$settings))
    if (anyNA(m) || !all(vapply(cols, function(cl) identical(again[[cl]][m], b$settings[[cl]]), logical(1))))
      fail("%s holds settings that this layer's rules do not give for its own normals. Rebuild it with scripts/refresh_climate.R%s.",
           f, if (aq) " --aquatic" else "")
    out[[k]] <- list(file = f, md5 = unname(tools::md5sum(f)), years = b$meta$years, sites = nrow(b$settings))
  }
  for (r in responses) {
    d <- CLIMATE_RESPONSE_INFO$domain[CLIMATE_RESPONSE_INFO$response == r]
    if (length(d) != 1L) fail("%s is not a response this layer knows.", r)
    if (!d %in% kinds) fail("%s is measured at %s sites, and %s was not checked.", r, d, file.path(data_dir, files[[d]]))
  }
  if (!is.null(manifest) && file.exists(manifest)) {
    txt <- paste(readLines(manifest, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
    dd <- basename(normalizePath(data_dir, mustWork = FALSE))
    need <- c("R/climate.R", paste0(dd, "/", c("driver_priors.csv", unname(files[kinds]))))
    gone <- need[!vapply(need, function(x) grepl(paste0("\"", x, "\""), txt, fixed = TRUE), logical(1))]
    if (length(gone))
      stop(sprintf(paste("Driver cards may not show on Connect: %s does not list %s, and Connect publishes only the files it lists.",
                         "Add %s to the files the app publishes, then regenerate %s."),
                   manifest, paste(gone, collapse = ", "), if (length(gone) > 1L) "them" else "it", basename(manifest)),
           call. = FALSE)
    out$manifest <- manifest
  }
  invisible(out)
}
