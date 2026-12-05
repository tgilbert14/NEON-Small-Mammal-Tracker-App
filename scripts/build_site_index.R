# ===========================================================================
# build_site_index.R — precompute the national site-picker map's data.
#
# Reads every bundled site (data/sites/<SITE>.rds), computes the headline
# numbers the picker map needs (captures, individuals, trap-nights, captures per
# 100 trap-nights, species richness, the most-caught species + its ecological
# group/emoji, year span, and any grid-size break), and writes one tidy table to
# data/site_index.rds. The app loads THAT at startup — instant, no per-bundle
# scan on boot.
#
# Re-run after refresh_data.R changes the bundles:
#   "C:\Program Files\R\R-4.3.1\bin\Rscript.exe" scripts/build_site_index.R
# ===========================================================================

suppressMessages({
  library(dplyr)
  library(tibble)
})
source("R/site_metadata.R")
source("R/helpers.R")

SITE_DIR <- "data/sites"
files <- list.files(SITE_DIR, pattern = "\\.rds$", full.names = TRUE)
if (length(files) == 0) stop("No bundles in ", SITE_DIR, " — run scripts/refresh_data.R first.")

cat(sprintf("Indexing %d bundled sites...\n", length(files)))

rows <- lapply(files, function(f) {
  code <- sub("\\.rds$", "", basename(f))
  d <- tryCatch(tibble::as_tibble(readRDS(f)), error = function(e) NULL)
  if (is.null(d) || !"tagID" %in% names(d)) return(NULL)

  caps <- d[!is.na(d$tagID), , drop = FALSE]
  n_cap <- nrow(caps)
  if (n_cap == 0) return(NULL)
  cl <- tryCatch(clean_mam(d), error = function(e) NULL)

  # effort over the whole bundled record: trap-nights (clean_mam's trap_effort,
  # the same sum community_stats() shows) and captures per 100 trap-nights, the
  # rate the picker sizes its dots by
  tn <- if (is.null(cl)) NA_real_ else sum(cl$trap_effort, na.rm = TRUE)
  # a grid-size change found in the records (grid_design_breaks(): traps set per
  # grid-night; SRER's 100 -> 49 in May 2017). The app marks it and keeps the
  # per-grid averages on one design; NA where the grid never changed.
  gb <- if (is.null(cl)) grid_design_breaks(NULL) else
    tryCatch(grid_design_breaks(cl), error = function(e) grid_design_breaks(NULL))
  gb_last <- if (nrow(gb)) gb[nrow(gb), , drop = FALSE] else NULL

  # mean per-night detection probability (p̂) across this site's estimable
  # closed-capture bouts — the SAME number the detection card shows as
  # cc$mean_p. Built from the cleaned bundle through the same machinery the app
  # runs (clean_mam -> closed_capture_series), so the picker can promote
  # cross-site detection completeness without re-scanning a bundle on boot.
  # NA where no bout is estimable (all single-night / too few recaptures).
  mean_p <- if (is.null(cl)) NA_real_ else
    tryCatch(closed_capture_series(cl, grid_breaks = gb$date)$mean_p,
             error = function(e) NA_real_)
  if (is.null(mean_p) || length(mean_p) != 1) mean_p <- NA_real_

  # species-level only (drop genus-only "X sp." / ambiguous "A/B") so richness
  # and the dominant-species color match the rest of the app (helpers.R)
  caps_sp  <- species_level_only(caps[!is.na(caps$scientificName), , drop = FALSE])
  sp_tab   <- sort(table(caps_sp$scientificName), decreasing = TRUE)
  top_sp   <- if (length(sp_tab)) names(sp_tab)[1] else NA_character_
  grp      <- genus_group(top_sp)
  yrs      <- suppressWarnings(as.integer(format(
                as.Date(substr(as.character(caps$collectDate), 1, 10)), "%Y")))
  yrs      <- yrs[is.finite(yrs)]

  meta <- neon_sites[neon_sites$site == code, ]
  tibble::tibble(
    site        = code,
    name        = if (nrow(meta)) meta$name[1]   else code,
    state       = if (nrow(meta)) meta$state[1]  else NA_character_,
    domain      = if (nrow(meta)) meta$domain[1] else NA_character_,
    lat         = if (nrow(meta)) meta$lat[1]    else NA_real_,
    lng         = if (nrow(meta)) meta$lng[1]    else NA_real_,
    bio         = if (nrow(meta)) meta$bio[1]    else NA_character_,
    captures    = n_cap,
    individuals = length(unique(caps$tagID[mam_tag_marked(caps$tagID)])),  # real ear tags only
    trap_nights = tn,
    cpue        = if (is.finite(tn) && tn > 0) round(100 * n_cap / tn, 2) else NA_real_,
    species     = length(unique(caps_sp$scientificName)),
    mean_p      = mean_p,
    grid_break  = if (is.null(gb_last)) NA_character_ else gb_last$ym,
    traps_before = if (is.null(gb_last)) NA_real_ else as.numeric(gb_last$traps_before),
    traps_after  = if (is.null(gb_last)) NA_real_ else as.numeric(gb_last$traps_after),
    top_species = top_sp %||% NA_character_,
    top_caps    = if (length(sp_tab)) as.integer(sp_tab[1]) else NA_integer_,
    nickname    = species_nickname(top_sp) %||% NA_character_,
    emoji       = genus_emoji(top_sp),
    group_key   = grp$key,
    group_label = grp$label,
    group_color = grp$color,
    year_min    = if (length(yrs)) min(yrs) else NA_integer_,
    year_max    = if (length(yrs)) max(yrs) else NA_integer_
  )
})

idx <- dplyr::bind_rows(rows)
idx <- idx[order(-idx$captures), ]
saveRDS(idx, "data/site_index.rds", compress = "xz")

cat(sprintf("Wrote data/site_index.rds: %d sites, %s captures total, %d species groups.\n",
            nrow(idx), format(sum(idx$captures), big.mark = ","),
            length(unique(idx$group_key))))
print(idx[, c("site","captures","trap_nights","cpue","species","mean_p","grid_break","top_species")], n = nrow(idx))

# ---------------------------------------------------------------------------
# species_ranges.rds — the national "where does each species live?" map data.
# One row per (scientificName × site) with captures > 0: site coords + per-site
# abundance + the species' family group. Tiny (~1k rows); the range explorer on
# the landing reads it directly. trap_nights is the site's whole bundled record
# (the same value site_index carries), and ind_per_1k_tn = individuals per 1,000
# of those trap-nights: the rate the range map sizes and ranks sites by, since a
# site trapped more often catches more of every species.
# ---------------------------------------------------------------------------
cat("\nBuilding species ranges...\n")
site_tn <- stats::setNames(idx$trap_nights, idx$site)
rng_rows <- lapply(files, function(f) {
  code <- sub("\\.rds$", "", basename(f))
  d <- tryCatch(tibble::as_tibble(readRDS(f)), error = function(e) NULL)
  if (is.null(d) || !"tagID" %in% names(d)) return(NULL)
  caps <- d[!is.na(d$tagID) & !is.na(d$scientificName), , drop = FALSE]
  caps <- species_level_only(caps)               # species-level IDs only (shared helper)
  if (nrow(caps) == 0) return(NULL)
  meta <- neon_sites[neon_sites$site == code, ]
  tn <- if (code %in% names(site_tn)) unname(site_tn[[code]]) else NA_real_
  caps %>%
    dplyr::group_by(scientificName) %>%
    dplyr::summarise(individuals = dplyr::n_distinct(tagID[mam_tag_marked(tagID)]),  # real ear tags
                     captures = dplyr::n(), .groups = "drop") %>%
    dplyr::mutate(trap_nights = tn,
                  ind_per_1k_tn = if (is.finite(tn) && tn > 0) round(1000 * .data$individuals / tn, 2) else NA_real_,
                  site = code,
                  name  = if (nrow(meta)) meta$name[1]  else code,
                  state = if (nrow(meta)) meta$state[1] else NA_character_,
                  lat   = if (nrow(meta)) meta$lat[1]   else NA_real_,
                  lng   = if (nrow(meta)) meta$lng[1]   else NA_real_)
})
rng <- dplyr::bind_rows(rng_rows)
# drop blank/genus-only "sp." rows that aren't a real species pick
rng <- rng[!is.na(rng$scientificName) & nzchar(rng$scientificName) &
           !grepl("\\bsp\\.?$", rng$scientificName), , drop = FALSE]
# attach family group + flair per species
grp <- lapply(rng$scientificName, genus_group)
rng$group_key   <- vapply(grp, function(g) g$key,   character(1))
rng$group_label <- vapply(grp, function(g) g$label, character(1))
rng$group_color <- vapply(grp, function(g) g$color, character(1))
rng$emoji       <- genus_emoji(rng$scientificName)
rng$nickname    <- vapply(rng$scientificName, function(s) species_nickname(s) %||% NA_character_, character(1))
rng <- rng[order(rng$scientificName, -rng$individuals), ]
saveRDS(tibble::as_tibble(rng), "data/species_ranges.rds", compress = "xz")

n_sp <- length(unique(rng$scientificName))
cat(sprintf("Wrote data/species_ranges.rds: %d species × site rows, %d distinct species.\n",
            nrow(rng), n_sp))
# show the 10 most widespread species
top <- rng %>% dplyr::group_by(scientificName) %>%
  dplyr::summarise(sites = dplyr::n(), inds = sum(individuals), .groups = "drop") %>%
  dplyr::arrange(-sites, -inds) %>% utils::head(10)
print(as.data.frame(top))
