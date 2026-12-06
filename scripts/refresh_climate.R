# refresh_climate.R: build the suite's complete climate record, one file per kind of site.
#
#   data/climate.rds          the 47 terrestrial sites (the default)
#   data/climate_aquatic.rds  the 34 aquatic sites (--aquatic): lakes, large rivers and wadeable
#                             streams, each at its own pixel, never a neighbouring site's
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
# Terrestrial coordinates come from R/site_metadata.R. Aquatic coordinates and waterbody types
# come from scripts/aquatic_sites.csv (NEON's public site table and aquaticSiteType, copied from
# the two aquatic apps by scripts/make_aquatic_sites.R). The drivers each setting is expected to
# respond to are in data/driver_priors.csv; each bundle carries the rows for its own kind of
# site and the checksum of the whole table.
#
# Usage, from the project root (public data, no token, one request per site and variable set;
# the request carries the coordinates and a generic client name, nothing else):
#   Rscript --vanilla scripts/refresh_climate.R                     # terrestrial: fetch, build, validate, write
#   Rscript --vanilla scripts/refresh_climate.R --aquatic           # aquatic
#   Rscript --vanilla scripts/refresh_climate.R --cache DIR         # reuse daily files already in DIR
#   Rscript --vanilla scripts/refresh_climate.R --fetch-only ...    # download into the cache and stop
#   Rscript --vanilla scripts/refresh_climate.R --aquatic --settings-only
#       # no download: rebuild the aquatic settings, the table rows the file carries and
#       # data/aquatic_settings.csv from the normals already in data/climate_aquatic.rds, after a
#       # new table or new setting rules. It stops if any site would change setting or
#       # pre-season window, since those series need the daily record.
# Daymet adds a year each spring. Rerun then; nothing else changes month to month.

args <- commandArgs(trailingOnly = TRUE)
AQUATIC <- "--aquatic" %in% args
cache <- if ("--cache" %in% args) args[which(args == "--cache") + 1L] else file.path(tempdir(), "daymet")
dir.create(cache, recursive = TRUE, showWarnings = FALSE)
OUT <- Sys.getenv("CLIMATE_OUT", if (AQUATIC) "data/climate_aquatic.rds" else "data/climate.rds")
FIRST_YEAR <- 1991L
last_year <- as.integer(Sys.getenv("CLIMATE_LAST_YEAR", as.integer(format(Sys.Date(), "%Y")) - 1L))
options(HTTPUserAgent = "generic-client/1.0")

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
  if (!is.numeric(d$year) || !all(d$yday %in% 1:365)) stop("Unexpected Daymet values in ", f, call. = FALSE)
  elev <- suppressWarnings(as.numeric(sub("^Elevation: *([0-9.-]+).*$", "\\1", grep("^Elevation", head, value = TRUE)[1])))
  attr(d, "elevation_m") <- elev
  d
}

if (AQUATIC) {
  sites <- utils::read.csv("scripts/aquatic_sites.csv", stringsAsFactors = FALSE)[, c("site", "lat", "lng", "waterbody")]
} else {
  source("R/site_metadata.R")          # neon_sites: site, lat, lng
  sites <- as.data.frame(neon_sites)[, c("site", "lat", "lng")]
  # The other apps read this file too, so it covers every terrestrial site, including the one
  # with no small-mammal trapping.
  EXTRA_SITES <- data.frame(site = "PUUM", lat = 19.568416, lng = -155.326382, stringsAsFactors = FALSE)
  sites <- rbind(sites, EXTRA_SITES[!EXTRA_SITES$site %in% sites$site, ])
}

if ("--fetch-only" %in% args) {
  for (i in seq_len(nrow(sites))) {
    daymet_get(sites$site[i], sites$lat[i], sites$lng[i], "prcp,tmax,tmin", "ptt")
    daymet_get(sites$site[i], sites$lat[i], sites$lng[i], "swe", "swe")
    cat(sprintf("%s fetched\n", sites$site[i]))
  }
  quit(save = "no")
}

source("R/climate.R")                # window table and the functions shared with the app
PRIORS <- Sys.getenv("CLIMATE_PRIORS", "data/driver_priors.csv")
priors <- climate_read_priors(PRIORS)
domain <- if (AQUATIC) "aquatic" else "terrestrial"

# The aquatic settings as a table anyone can read: the setting, the rule and the measured
# values that chose it, the coordinates the pixel was pulled at, and the one-line pixel caveat
# where the weather at the sampling point is not the weather the stream answers to.
write_settings_csv <- function(settings, pixel, normals) {
  meta_sites <- utils::read.csv("scripts/aquatic_sites.csv", stringsAsFactors = FALSE)
  tab <- merge(settings[, c("site", "waterbody", "setting", "setting_label", "rule", "fact", "between", "pixel_caveat", "snow_ratio")],
               meta_sites[, c("site", "lat", "lng", "coord_source", "type_source")], by = "site")
  tab <- merge(tab, pixel[, c("site", "pixel_elevation_m")], by = "site")
  tab <- merge(tab, normals[, c("site", "map_mm", "pet_mm", "aridity", "t_cold", "t_warm", "months_frozen", "share_jas",
                                "share_oct_mar", "wettest3", "swe_max_median_mm")], by = "site")
  tab$t_range <- round(tab$t_warm - tab$t_cold, 1)
  tab$rules_version <- CLIMATE_AQUATIC_RULES_VERSION
  keep <- c("site", "waterbody", "setting", "setting_label", "rule", "lat", "lng", "pixel_elevation_m", "map_mm", "pet_mm",
            "aridity", "t_cold", "t_warm", "t_range", "months_frozen", "share_jas", "share_oct_mar", "wettest3",
            "swe_max_median_mm", "snow_ratio", "fact", "between", "pixel_caveat", "coord_source", "type_source",
            "rules_version")
  tab <- tab[order(match(tab$setting, names(CLIMATE_AQUATIC_SETTING_LABELS)), tab$site), keep]
  SETTINGS_CSV <- Sys.getenv("CLIMATE_AQUATIC_SETTINGS_CSV", file.path(dirname(OUT), "aquatic_settings.csv"))
  utils::write.csv(tab, SETTINGS_CSV, row.names = FALSE, na = "", fileEncoding = "UTF-8")
  cat(sprintf("Wrote %s: %d sites in %d settings\n", SETTINGS_CSV, nrow(tab), length(unique(tab$setting))))
}

if ("--settings-only" %in% args) {
  if (!AQUATIC) stop("--settings-only rebuilds the aquatic file; the terrestrial file is rebuilt from Daymet.", call. = FALSE)
  bundle <- readRDS(OUT)
  if (!setequal(bundle$settings$site, sites$site)) stop(sprintf("%s does not hold the sites in scripts/aquatic_sites.csv", OUT), call. = FALSE)
  settings <- climate_settings_aquatic(bundle$normals, bundle$climatology, sites)
  m <- match(bundle$settings$site, settings$site)
  moved <- bundle$settings$site[bundle$settings$setting != settings$setting[m] |
                                  bundle$settings$preseason_months != settings$preseason_months[m]]
  if (length(moved))
    stop(sprintf("%s would change setting or pre-season window under these rules; rebuild them from Daymet without --settings-only.",
                 paste(moved, collapse = ", ")), call. = FALSE)
  own <- priors[.clim_setting_domain(priors$setting) == domain, , drop = FALSE]
  rownames(own) <- NULL
  bundle$settings <- settings[match(bundle$settings$site, settings$site), , drop = FALSE]
  rownames(bundle$settings) <- NULL
  bundle$priors <- own
  bundle$meta$priors_version <- priors$version[1]
  bundle$meta$priors_md5 <- unname(tools::md5sum(PRIORS))
  bundle$meta$settings_rules <- CLIMATE_AQUATIC_RULES_VERSION
  bundle$meta$settings_built <- format(Sys.Date())
  climate_validate_aquatic(bundle, n_sites = nrow(sites))
  saveRDS(bundle, OUT, compress = "xz")
  cat(sprintf("Rewrote %s from its own normals: %d sites, settings rules %s, table %s; no site changed setting\n",
              OUT, nrow(sites), CLIMATE_AQUATIC_RULES_VERSION, priors$version[1]))
  write_settings_csv(bundle$settings, bundle$pixel, bundle$normals)
  quit(save = "no")
}

monthly <- list(); snow <- list(); pixel <- list(); daily <- list()
for (i in seq_len(nrow(sites))) {
  s <- sites$site[i]
  d <- daymet_read(daymet_get(s, sites$lat[i], sites$lng[i], "prcp,tmax,tmin", "ptt"), c("prcp", "tmax", "tmin"))
  w <- daymet_read(daymet_get(s, sites$lat[i], sites$lng[i], "swe", "swe"), "swe")
  d <- d[d$year >= FIRST_YEAR & d$year <= last_year, , drop = FALSE]
  w <- w[w$year >= FIRST_YEAR & w$year <= last_year, , drop = FALSE]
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
settings <- if (AQUATIC) climate_settings_aquatic(normals, climatology, sites) else climate_settings(normals, climatology)

# Monsoon onset where the setting has a summer rain season: the day rain since 15 June reaches a
# tenth of the site's normal July to September total.
onset_settings <- if (AQUATIC) names(CLIMATE_TWO_SEASONS)[names(CLIMATE_TWO_SEASONS) %in% names(CLIMATE_AQUATIC_SETTING_LABELS)] else "monsoon_desert"
onset <- do.call(rbind, lapply(settings$site[settings$setting %in% onset_settings], function(s)
  climate_onset_from_daily(daily[[s]], s, 0.10 * normals$precip_jas_mm[normals$site == s])))
if (!is.null(onset)) rownames(onset) <- NULL
seasonal <- climate_seasonal(monthly, snow, settings, onset)

own <- priors[.clim_setting_domain(priors$setting) == domain, , drop = FALSE]
rownames(own) <- NULL
meta <- list(
  source = "Daymet v4 R1, daily 1 km, single pixel at the site coordinates",
  doi = "https://doi.org/10.3334/ORNLDAAC/2129",
  years = c(FIRST_YEAR, last_year), normals_period = CLIMATE_NORMAL_YEARS,
  built = format(Sys.Date()), schema = CLIMATE_SCHEMA, windows = CLIMATE_WINDOWS,
  priors_version = priors$version[1], priors_md5 = unname(tools::md5sum(PRIORS)))
if (AQUATIC) meta <- c(meta, list(domain = "aquatic",
  coordinates = "NEON's public site coordinates (siteLatitude, siteLongitude) for each aquatic site",
  settings_rules = CLIMATE_AQUATIC_RULES_VERSION))
bundle <- list(meta = meta, pixel = pixel, monthly = monthly, climatology = climatology, seasonal = seasonal,
               normals = normals, settings = settings, priors = own)
if (AQUATIC) climate_validate_aquatic(bundle, n_sites = nrow(sites)) else climate_validate(bundle, n_sites = nrow(sites))

if (file.exists(OUT)) {                       # older years must not move: Daymet releases only add a year
  old <- readRDS(OUT)
  m <- merge(old$monthly, monthly, by = c("site", "year", "month"), suffixes = c(".old", ""))
  moved <- sum(abs(m$precip_mm.old - m$precip_mm) > 0.5, na.rm = TRUE)
  if (moved) cat(sprintf("NOTE: %d site-months of rain differ from the committed bundle by more than 0.5 mm.\n", moved))
}
saveRDS(bundle, OUT, compress = "xz")
cat(sprintf("Wrote %s: %d sites, %d to %d, %.0f KB\n", OUT, nrow(sites), FIRST_YEAR, last_year, file.size(OUT) / 1024))

if (AQUATIC) write_settings_csv(settings, pixel, normals)
