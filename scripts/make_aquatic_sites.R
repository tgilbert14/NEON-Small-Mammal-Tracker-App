# make_aquatic_sites.R: write scripts/aquatic_sites.csv, the 34 NEON aquatic sites the climate
# producer pulls (refresh_climate.R --aquatic).
#
# Both inputs are files already committed in the two aquatic apps; nothing is fetched.
#   1. Coordinates: NEON's public site table (siteLatitude, siteLongitude), as stored in the Water
#      Chemistry bundle's sites_meta (NEON-WaterChemistry-Analyte-Viewer-App, data/neon_swc.rds,
#      written by scripts/precompute_neon_data.R from the public sites endpoint).
#   2. Waterbody type: NEON's aquaticSiteType (lake, river, stream), as recorded in the Inverts
#      app's site table (NEON-My-Little-Inverts, R/site_metadata.R, column `type`). "river" is
#      NEON's non-wadeable river; "stream" is a wadeable stream.
# The Inverts bundle also stores a reach position (the median of its sampling locations); it is
# kept beside the public coordinates as a check, never used for the pull.
#
# Usage (paths to the two committed files, then the output):
#   Rscript --vanilla scripts/make_aquatic_sites.R <neon_swc.rds> <site_metadata.R> <inv_site_index.rds> scripts/aquatic_sites.csv

args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 4L)
swc <- readRDS(args[1])
env <- new.env(); sys.source(args[2], envir = env)
inv_idx <- readRDS(args[3])

meta <- as.data.frame(swc$sites_meta)[, c("site", "lat", "long")]
type <- as.data.frame(env$neon_sites)[, c("site", "type")]
reach <- inv_idx[, c("site", "lat", "lng")]
names(reach) <- c("site", "reach_lat", "reach_lng")

out <- merge(merge(meta, type, by = "site"), reach, by = "site")
stopifnot(nrow(out) == 34L, !anyNA(out$lat), !anyNA(out$long), all(out$type %in% c("lake", "river", "stream")))
names(out)[names(out) == "long"] <- "lng"
names(out)[names(out) == "type"] <- "waterbody"
out$waterbody <- c(lake = "lake", river = "large river", stream = "wadeable stream")[out$waterbody]
# Distance between the public site point and the reach median, for the record (km).
rad <- pi / 180
out$reach_offset_km <- round(6371 * acos(pmin(1, sin(out$lat * rad) * sin(out$reach_lat * rad) +
  cos(out$lat * rad) * cos(out$reach_lat * rad) * cos((out$lng - out$reach_lng) * rad))), 2)
out$coord_source <- "NEON public site table (siteLatitude, siteLongitude), via the Water Chemistry bundle sites_meta"
out$type_source <- "NEON aquaticSiteType, via the Inverts app R/site_metadata.R"
out <- out[order(out$site), c("site", "lat", "lng", "waterbody", "reach_lat", "reach_lng", "reach_offset_km",
                              "coord_source", "type_source")]
utils::write.csv(out, args[4], row.names = FALSE)
cat(sprintf("Wrote %s: %d sites (%s)\n", args[4], nrow(out), paste(names(table(out$waterbody)), table(out$waterbody), collapse = ", ")))
