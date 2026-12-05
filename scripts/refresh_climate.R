# refresh_climate.R: build data/climate.rds, the suite's complete climate record.
#
# NEON's own gauges have rain at 19 of the 46 terrestrial sites and long gaps where they do
# (at SRER, July 2017 has 14 valid days and the 2020 monsoon is missing). A seasonal driver
# needs every season, so the seasonal series come from Daymet v4 R1: daily 1 km gridded rain,
# temperature and snow water equivalent, 1991 to the last complete calendar year, for the
# pixel that holds each site's coordinates. NEON's measurements stay in data/env/ for the
# monthly overlays and as the on-site check.
#
# Thornton, M.M., R. Shrestha, Y. Wei, P.E. Thornton, S-C. Kao, and B.E. Wilson. 2022. Daymet:
# Daily Surface Weather Data on a 1-km Grid for North America, Version 4 R1. ORNL DAAC.
# https://doi.org/10.3334/ORNLDAAC/2129
#
# The drivers each setting is expected to respond to are in data/driver_priors.csv; the bundle
# carries a copy and its checksum.
#
# Usage, from the project root (public data, no token, one request per site and variable set):
#   Rscript --vanilla scripts/refresh_climate.R            # fetch, build, validate, write
#   Rscript --vanilla scripts/refresh_climate.R --cache DIR  # reuse daily files already in DIR
# Daymet adds a year each spring. Rerun then; nothing else changes month to month.

source("R/site_metadata.R")          # neon_sites: site, lat, lng
source("R/climate.R")                # window table and the functions shared with the app

args <- commandArgs(trailingOnly = TRUE)
cache <- if ("--cache" %in% args) args[which(args == "--cache") + 1L] else file.path(tempdir(), "daymet")
dir.create(cache, recursive = TRUE, showWarnings = FALSE)
OUT <- Sys.getenv("CLIMATE_OUT", "data/climate.rds")
FIRST_YEAR <- 1991L
last_year <- as.integer(format(Sys.Date(), "%Y")) - 1L

daymet_get <- function(site, lat, lng, vars, tag) {
  f <- file.path(cache, sprintf("%s_%s.csv", site, tag))
  if (file.exists(f) && file.size(f) > 1e5) return(f)
  url <- sprintf("https://daymet.ornl.gov/single-pixel/api/data?lat=%s&lon=%s&vars=%s&start=%d-01-01&end=%d-12-31",
                 format(lat, nsmall = 4), format(lng, nsmall = 4), vars, FIRST_YEAR, last_year)
  for (try in 1:4) {
    ok <- tryCatch(utils::download.file(url, f, quiet = TRUE, mode = "wb") == 0L, error = function(e) FALSE,
                   warning = function(w) FALSE)
    if (ok && file.exists(f) && file.size(f) > 1e5) { Sys.sleep(2); return(f) }
    Sys.sleep(8 * try)
  }
  stop(sprintf("Daymet request failed for %s (%s)", site, vars), call. = FALSE)
}
daymet_read <- function(f, cols) {
  head <- readLines(f, n = 12L)
  skip <- which(grepl("^year,yday", head))[1] - 1L
  if (is.na(skip)) stop("Unexpected Daymet file layout: ", f, call. = FALSE)
  d <- utils::read.csv(f, skip = skip, check.names = FALSE)
  if (ncol(d) != length(cols) + 2L) stop("Unexpected Daymet columns in ", f, call. = FALSE)
  names(d) <- c("year", "yday", cols)
  elev <- suppressWarnings(as.numeric(sub("^Elevation: *([0-9.-]+).*$", "\\1", grep("^Elevation", head, value = TRUE)[1])))
  attr(d, "elevation_m") <- elev
  d
}

sites <- as.data.frame(neon_sites)[, c("site", "lat", "lng")]
# The other apps read this file too, so it covers every terrestrial site, including the one
# with no small-mammal trapping.
EXTRA_SITES <- data.frame(site = "PUUM", lat = 19.568416, lng = -155.326382, stringsAsFactors = FALSE)
sites <- rbind(sites, EXTRA_SITES[!EXTRA_SITES$site %in% sites$site, ])
PRIORS <- Sys.getenv("CLIMATE_PRIORS", "data/driver_priors.csv")
priors <- climate_read_priors(PRIORS)

monthly <- list(); snow <- list(); pixel <- list(); daily <- list()
for (i in seq_len(nrow(sites))) {
  s <- sites$site[i]
  d <- daymet_read(daymet_get(s, sites$lat[i], sites$lng[i], "prcp,tmax,tmin", "ptt"), c("prcp", "tmax", "tmin"))
  w <- daymet_read(daymet_get(s, sites$lat[i], sites$lng[i], "swe", "swe"), "swe")
  monthly[[s]] <- climate_monthly_from_daily(d, s, sites$lat[i])
  snow[[s]] <- climate_snow_from_daily(w, s)
  daily[[s]] <- d[, c("year", "yday", "prcp")]
  pixel[[s]] <- data.frame(site = s, lat = sites$lat[i], lng = sites$lng[i],
                           pixel_elevation_m = attr(d, "elevation_m"), stringsAsFactors = FALSE)
  cat(sprintf("%s ok (%d days)\n", s, nrow(d)))
}
monthly <- do.call(rbind, monthly); snow <- do.call(rbind, snow); pixel <- do.call(rbind, pixel)
rownames(monthly) <- rownames(snow) <- rownames(pixel) <- NULL

climatology <- climate_climatology(monthly)
normals <- climate_normals(monthly, snow)
settings <- climate_settings(normals, climatology)

# Monsoon onset at the monsoon-desert sites: the day rain since 15 June reaches a tenth of the
# site's normal July to September total.
onset <- do.call(rbind, lapply(settings$site[settings$setting == "monsoon_desert"], function(s)
  climate_onset_from_daily(daily[[s]], s, 0.10 * normals$precip_jas_mm[normals$site == s])))
rownames(onset) <- NULL
seasonal <- climate_seasonal(monthly, snow, settings, onset)

bundle <- list(
  meta = list(
    source = "Daymet v4 R1, daily 1 km, single pixel at the site coordinates",
    doi = "https://doi.org/10.3334/ORNLDAAC/2129",
    years = c(FIRST_YEAR, last_year), normals_period = CLIMATE_NORMAL_YEARS,
    built = format(Sys.Date()), schema = CLIMATE_SCHEMA, windows = CLIMATE_WINDOWS,
    priors_version = priors$version[1], priors_md5 = unname(tools::md5sum(PRIORS))),
  pixel = pixel, monthly = monthly, climatology = climatology, seasonal = seasonal,
  normals = normals, settings = settings, priors = priors)
climate_validate(bundle, n_sites = nrow(sites))

if (file.exists(OUT)) {                       # older years must not move: Daymet releases only add a year
  old <- readRDS(OUT)
  m <- merge(old$monthly, monthly, by = c("site", "year", "month"), suffixes = c(".old", ""))
  moved <- sum(abs(m$precip_mm.old - m$precip_mm) > 0.5, na.rm = TRUE)
  if (moved) cat(sprintf("NOTE: %d site-months of rain differ from the committed bundle by more than 0.5 mm.\n", moved))
}
saveRDS(bundle, OUT, compress = "xz")
cat(sprintf("Wrote %s: %d sites, %d to %d, %.0f KB\n", OUT, nrow(sites), FIRST_YEAR, last_year, file.size(OUT) / 1024))
