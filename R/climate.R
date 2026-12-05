# climate.R: the suite's complete climate record (data/climate.rds), each site's climate
# setting, the driver stated for it before any test, and the one test that driver gets.
# Sourced by scripts/refresh_climate.R (the producer) and by the app.
#
# One file, the same in every app that reads it. The producer lives in the Small Mammal repo.
# Base R only.

CLIMATE_SCHEMA <- "neon-suite-climate-v1"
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
CLIMATE_PRIOR_COLS <- c("version", "setting", "site", "response", "tier", "driver", "sign", "lag_years",
                        "confidence", "reason", "waiting_for", "basis", "source_label", "source_url")
CLIMATE_RESPONSES <- c("mammal_cpue", "greenup_doy", "plant_richness_m2", "plant_intro_pct",
                       "beetle_activity", "mosq_activity", "bird_index")
# Yearly signals from another NEON product that a row may name as the driver. The app passes
# their series to climate_driver_test() as `signals`; the weather bundle does not hold them.
CLIMATE_SIGNAL_DRIVERS <- data.frame(
  id    = c("seed_fall", "herb_peak", "herb_early"),
  unit  = c("g per m\u00b2 of trap", "g per m\u00b2", "g per m\u00b2"),
  label = c("seed fall", "peak plant growth", "spring plant growth"),
  more  = c("a larger seed crop", "more plant growth", "more spring plant growth"),
  stringsAsFactors = FALSE)

climate_read_priors <- function(path) {
  p <- utils::read.csv(path, stringsAsFactors = FALSE, na.strings = "NA", encoding = "UTF-8")
  stopifnot(identical(names(p), CLIMATE_PRIOR_COLS))
  p$site[is.na(p$site)] <- ""; p$driver[is.na(p$driver)] <- ""
  for (col in c("reason", "waiting_for", "basis", "source_label", "source_url")) p[[col]][is.na(p[[col]])] <- ""
  drivers <- c(CLIMATE_WINDOWS$id, CLIMATE_OTHER_DRIVERS$id, CLIMATE_SIGNAL_DRIVERS$id)
  stated <- p$tier != "none"
  stopifnot(all(p$setting %in% names(CLIMATE_SETTING_LABELS)), all(p$response %in% CLIMATE_RESPONSES),
            all(p$tier %in% c("lead", "second", "none")), all(p$driver[stated] %in% drivers),
            all(p$sign[stated] %in% c("+", "-")), all(p$lag_years[stated] %in% 0:2),
            all(p$driver[!stated] == ""), all(nzchar(p$reason)),
            all(p$confidence[stated] %in% c("low", "moderate", "strong")),
            all(nzchar(p$source_url) == nzchar(p$source_label)), length(unique(p$version)) == 1L)
  top <- p[p$tier != "second" & p$site == "", ]
  cells <- paste(top$setting, top$response)
  stopifnot(!anyDuplicated(cells),                      # exactly one lead-or-none row per cell
            setequal(cells, as.vector(outer(names(CLIMATE_SETTING_LABELS), CLIMATE_RESPONSES, paste))))
  p
}

# ---- reading the bundle (app) -------------------------------------------------------------
climate_load <- function(path = "data/climate.rds") {
  if (!file.exists(path)) return(NULL)
  b <- tryCatch(readRDS(path), error = function(e) NULL)
  if (is.null(b) || !identical(b$meta$schema, CLIMATE_SCHEMA)) return(NULL)
  b
}

climate_setting <- function(b, site) {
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
      return(list(label = sprintf("%s temperature", w$months), more = sprintf("a warmer %s", w$months), unit = "\u00b0C"))
    return(list(label = sprintf("%s rain minus evaporative demand", w$months),
                more = sprintf("a wetter %s water balance", w$months), unit = "mm"))
  }
  switch(driver,
    temp_preseason = list(label = sprintf("%s temperature", st$preseason_label),
                          more = sprintf("a warmer %s", st$preseason_label), unit = "\u00b0C"),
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

# Where a season sits in the site's own record: rank 1 is the lowest of the years on file.
climate_rank <- function(b, site, driver, year, signals = NULL) {
  x <- climate_driver_series(b, site, driver, signals)
  if (!nrow(x) || !year %in% x$year) return(NULL)
  list(value = x$x[x$year == year], rank = unname(rank(x$x, ties.method = "min")[x$year == year]), n = nrow(x),
       median = stats::median(x$x), first_year = min(x$year), last_year = max(x$year))
}

# "24 mm, the driest of 35 years" for a season's total; NULL when the year is not on file.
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
  place <- if (k$rank <= 5L) sprintf("the %s%s of %d years", ord(k$rank), ends[1], k$n)
           else if (k$rank > k$n - 5L) sprintf("the %s%s of %d years", ord(k$n - k$rank + 1L), ends[2], k$n)
           else sprintf("%s than %d of %d years", switch(kind, temp = "warmer", water = "wetter", snow = "more", signal = "more", "later"),
                        k$rank - 1L, k$n)
  val <- switch(kind,
    date = trimws(gsub(" +", " ", format(as.Date(k$value - 1, origin = "2001-01-01"), "%B %e"))),
    temp = sprintf("%.1f \u00b0C", k$value),
    signal = sprintf("%s %s", formatC(k$value, format = "fg", digits = 3), climate_driver_words(b, site, driver)$unit),
    sprintf("%.0f mm", k$value))
  sprintf("%s, %s", val, place)
}

# The prior rows for one site and response: setting-wide rows, plus any written for the site.
climate_priors_for <- function(b, site, response) {
  st <- climate_setting(b, site); if (is.null(st)) return(NULL)
  p <- b$priors[b$priors$setting == st$setting & b$priors$response == response &
                  b$priors$site %in% c("", site), , drop = FALSE]
  p[order(match(p$tier, c("lead", "none", "second"))), , drop = FALSE]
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
# that is missing drops its pair; it is never bridged to the next year on file.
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

# How strongly a card may speak. A stated lead is judged on its own p. Every other driver is
# judged on the p corrected for all the drivers the card tried, and can never reach "supported".
# "Supported" asks for 10 or more pairs, p under 0.01, an interval clear of zero, and the same
# direction with the trend removed: with 47 sites, a p near 0.05 at one of them is expected by
# chance.
climate_evidence_tier <- function(role, n, r, p, p_adj, lo, hi, r_detrended, expected_sign) {
  if (!is.finite(n) || n < 6 || !is.finite(r)) return("too_few")
  use_p <- if (identical(role, "lead")) p else p_adj
  if (!is.finite(use_p) || use_p >= 0.05) return("no_clear_link")
  if (expected_sign %in% c("+", "-") && sign(r) != (if (expected_sign == "+") 1 else -1)) return("opposite")
  if (!identical(role, "lead")) return("suggestive")
  holds <- is.finite(lo) && is.finite(hi) && lo * hi > 0 && is.finite(r_detrended) && sign(r_detrended) == sign(r)
  if (n >= 10 && use_p < 0.01 && holds) "supported" else "suggestive"
}

# Test the stated drivers for one site and response.
#   y        data.frame(year, value): the app's own yearly number, thin years already removed
#   explore  other drivers to show one click away, as a named vector of lags in years
#   signals  yearly series from another product, as a named list of data.frame(year, x) with
#            thin years already removed; needed only where a row names one as the driver
# Returns list(setting, none, links). `none` is the "no weather driver stated" row when the
# setting has one. `links` has one row per driver tried: role, driver, label, lag, expected
# sign, n, r, p (this driver alone), p_adj (corrected for every driver tried here), the 95%
# interval, r with the trend removed, the tier, and the response years used.
climate_driver_test <- function(b, site, response, y, explore = NULL, nperm = 2000L, signals = NULL) {
  st <- climate_setting(b, site); pri <- climate_priors_for(b, site, response)
  if (is.null(st) || is.null(pri) || !nrow(pri)) return(NULL)
  y <- data.frame(year = suppressWarnings(as.integer(y$year)), value = suppressWarnings(as.numeric(y$value)))
  y <- y[is.finite(y$year) & is.finite(y$value), , drop = FALSE]
  none <- pri[pri$tier == "none", , drop = FALSE]
  stated <- pri[pri$tier != "none", , drop = FALSE]
  fam <- data.frame(role = stated$tier, driver = stated$driver, lag = as.integer(stated$lag_years),
                    expected = stated$sign, stringsAsFactors = FALSE)
  if (length(explore)) {
    ex <- explore[!names(explore) %in% fam$driver & names(explore) %in% names(b$seasonal)]
    # A window that shares three or more months with a stated one is the same driver again.
    months_of <- function(d) CLIMATE_WINDOW_MONTHS[[d]]
    same <- vapply(names(ex), function(d) any(vapply(fam$driver, function(f)
      !is.null(months_of(d)) && !is.null(months_of(f)) && sum(months_of(d) %in% months_of(f)) >= 3L &&
        identical(CLIMATE_WINDOWS$var[CLIMATE_WINDOWS$id == d], CLIMATE_WINDOWS$var[CLIMATE_WINDOWS$id == f]),
      logical(1))), logical(1))
    ex <- ex[!same]
    if (length(ex)) fam <- rbind(fam, data.frame(role = "explore", driver = names(ex), lag = as.integer(ex),
                                                 expected = "", stringsAsFactors = FALSE))
  }
  out <- list(setting = st, none = if (nrow(none)) as.list(none[1, ]) else NULL, links = NULL, priors = pri)
  if (!nrow(fam)) return(out)
  series <- lapply(fam$driver, function(d) climate_driver_series(b, site, d, signals))
  pairs <- lapply(seq_len(nrow(fam)), function(i) climate_pairs(series[[i]], y, fam$lag[i]))
  rr <- vapply(pairs, function(m) if (nrow(m) >= 3) suppressWarnings(stats::cor(m$x, m$y)) else NA_real_, numeric(1))
  # One null for the whole card. Shuffle the response among its years, re-pair every driver,
  # and keep each |r| and the largest. The same shuffles serve every driver, so drivers that
  # move together are not counted as separate chances. A shuffle treats years as
  # interchangeable; a shared trend breaks that, which is why "supported" also asks for the
  # direction to hold with the trend removed. p counts the observed arrangement as one of the
  # shuffles, so it is never zero.
  ny <- nrow(y); k <- nrow(fam)
  null_r <- if (ny >= 4 && any(is.finite(rr))) .clim_with_seed(7L, vapply(seq_len(nperm), function(j) {
    y2 <- y; y2$value <- sample(y$value)
    vapply(seq_len(k), function(i) {
      m <- climate_pairs(series[[i]], y2, fam$lag[i])
      if (nrow(m) >= 3) abs(suppressWarnings(stats::cor(m$x, m$y))) else NA_real_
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
    z <- if (ok && n > 3 && abs(r) < 1) atanh(r) + c(-1, 1) * 1.96 / sqrt(n - 3) else c(NA_real_, NA_real_)
    rd <- if (ok) .clim_detrended_r(m) else NA_real_
    w <- climate_driver_words(b, site, fam$driver[i])
    data.frame(role = fam$role[i], driver = fam$driver[i], label = w$label, more = w$more, lag = fam$lag[i],
               expected = fam$expected[i], n = n, r = round(r, 2), p = round(p, 3), p_adj = round(p_adj, 3),
               lo = round(tanh(z[1]), 2), hi = round(tanh(z[2]), 2), r_detrended = round(rd, 2),
               tier = climate_evidence_tier(fam$role[i], n, r, p, p_adj, tanh(z[1]), tanh(z[2]), rd, fam$expected[i]),
               measured = nrow(series[[i]]) > 0L,
               first_year = if (n) min(m$response_year) else NA_integer_,
               last_year = if (n) max(m$response_year) else NA_integer_,
               years = paste(m$response_year, collapse = ","), stringsAsFactors = FALSE)
  })
  links <- do.call(rbind, rows)
  out$links <- links[order(match(links$role, c("lead", "second", "explore")), -abs(links$r)), , drop = FALSE]
  rownames(out$links) <- NULL
  out$tried <- sum(usable)
  out
}

# ---- the card -----------------------------------------------------------------------------
# Three lines for the main card. `noun` names the response ("Catch rate", "Green-up");
# `plural` what the "no driver" sentence calls the animals or plants ("mice and voles");
# `up` and `down` say what a higher and a lower value mean ("was higher", "came later").
climate_card_lines <- function(test, noun, plural = tolower(noun), up = "was higher", down = "was lower") {
  if (is.null(test)) return(NULL)
  fmt_r <- function(r) sprintf("r = %s%.2f", if (r >= 0) "+" else "−", abs(r))
  fmt_p <- function(p) if (!is.finite(p)) "not available" else if (p < 0.001) "under 0.001" else formatC(p, format = "f", digits = if (p < 0.1) 3 else 2)
  p_is <- function(p) if (is.finite(p) && p < 0.001) "p under 0.001" else paste("p =", fmt_p(p))   # never "p = under"
  cap <- function(x) paste0(toupper(substr(x, 1, 1)), substr(x, 2, nchar(x)))
  line1 <- test$setting$fact
  lead <- if (!is.null(test$links)) test$links[test$links$role == "lead", , drop = FALSE] else NULL
  if (is.null(lead) || !nrow(lead)) {
    nn <- test$none
    if (is.null(nn)) return(list(setting = line1, driver = NULL, caveat = NULL, tier = "none"))
    return(list(setting = line1,
                driver = sprintf("No weather driver is stated for %s here. %s.", plural, sub("\\.$", "", nn$reason)),
                caveat = if (nzchar(nn$waiting_for)) sprintf("Waiting for %s.", sub("\\.$", "", nn$waiting_for)) else NULL,
                tier = "none"))
  }
  L <- lead[1, ]
  when <- if (L$lag == 0L) "in years with" else if (L$lag == 1L) "the year after" else sprintf("%d years after", L$lag)
  expected <- sprintf("Expected main driver: %s%s.", L$label,
                      if (L$lag == 1L) ", the year before" else if (L$lag > 1L) sprintf(", %d years before", L$lag) else "")
  pairs_word <- if (L$lag == 0L) "years" else "year-pairs"
  span <- if (is.finite(L$first_year)) sprintf(", %d to %d", L$first_year, L$last_year) else ""
  result <- if (is.finite(L$r))
    sprintf("%s %s %s %s, %s over %d %s%s.", noun, if (L$r >= 0) up else down, when, L$more, fmt_r(L$r), L$n, pairs_word, span)
  else ""
  all_weather <- !any(test$links$driver %in% CLIMATE_SIGNAL_DRIVERS$id)
  out <- switch(L$tier,
    too_few = list(driver = expected,
                   caveat = if (isFALSE(L$measured)) sprintf("%s is not measured at this site.", cap(L$label))
                            else sprintf("%d usable %s so far. Six are needed before a direction is stated.", L$n, pairs_word)),
    no_clear_link = list(driver = expected,
                         caveat = sprintf("No clear link in these %d %s%s: %s, %s.", L$n, pairs_word, span, fmt_r(L$r), p_is(L$p))),
    opposite = list(driver = paste(expected, result),
                    caveat = sprintf("Opposite to what was expected here (%s).", p_is(L$p))),
    suggestive = list(driver = paste(expected, result),
                      caveat = if (test$tried > 1L)
                        sprintf("Suggestive, not settled. %s for this one stated test and %s when all %d %s on this card are counted.",
                                p_is(L$p), fmt_p(L$p_adj), test$tried, if (all_weather) "seasonal drivers" else "drivers")
                      else sprintf("Suggestive, not settled. %s.", cap(p_is(L$p)))),
    supported = list(driver = paste(expected, result),
                     caveat = sprintf("Supported at this site: %s, and the direction holds with the trend removed.", p_is(L$p))))
  c(list(setting = line1), out, list(tier = L$tier))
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
