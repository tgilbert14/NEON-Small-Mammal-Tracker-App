# ===========================================================================
# build_search_index.R — precompute the "Search the network" index.
#
# Reads every COMMITTED site bundle (data/sites/<SITE>.rds) — no live NEON
# fetch — and writes one small tidy table to data/search_index.rds: one row per
# (species x site) with the display name, the site, a within-site MNKA index per
# trapped grid, total captures/individuals, the site's trap-nights, individuals
# per 1,000 trap-nights, and the year span at that site.
#
# MNKA here is the SAME honest unit the app's Population tab reports: Minimum
# Number Known Alive (Krebs 1966), computed per species by running the app's own
# mnka_series() with a species capture filter while retaining the FULL site's
# trap-opportunity denominator. mnka_per_grid is the PEAK month's MNKA per
# trapped grid (mnka_per_grid(): that month's summed per-plot MNKA divided by the
# plots trapped that month), so a month that trapped more grids does not read as
# more animals. It is a within-site index of how many of that species were known
# alive at once on an average grid, NOT an absolute population.
#
# ind_per_1k_tn = distinct ear-tagged individuals of the species per 1,000 of
# the site's trap-nights over its whole record (clean_mam()'s trap_effort, the
# same sum the app shows): the Search tab ranks sites by it, because a site
# trapped more often catches more of every species.
#
# The search tab loads THIS at startup (like site_index.rds) and filters it in
# memory — instant, no per-bundle scan on boot.
#
# Re-run after refresh_data.R changes the bundles:
#   "C:\Program Files\R\R-4.5.2\bin\Rscript.exe" scripts/build_search_index.R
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

cat(sprintf("Indexing %d bundled sites for the search index...\n", length(files)))

# Peak MNKA per trapped grid for ONE species at a site: run the shared
# mnka_series() on the full cleaned bundle with a species capture filter, take
# each month's MNKA per trapped grid (mnka_per_grid()), and keep the largest
# month, to one decimal. NA -> 0 (no estimable month).
species_peak_mnka <- function(clean_d, sci) {
  ser <- tryCatch(mnka_series(clean_d, scientific_name = sci),
                  error = function(e) NULL)
  if (is.null(ser) || nrow(ser) == 0) return(0)
  by_month <- mnka_per_grid(ser)
  v <- suppressWarnings(max(by_month$mnka_per_grid, na.rm = TRUE))
  if (!is.finite(v)) 0 else round(v, 1)
}

rows <- lapply(files, function(f) {
  code <- sub("\\.rds$", "", basename(f))
  d <- tryCatch(tibble::as_tibble(readRDS(f)), error = function(e) NULL)
  if (is.null(d) || !"tagID" %in% names(d)) return(NULL)

  cl <- tryCatch(clean_mam(d), error = function(e) NULL)
  if (is.null(cl) || nrow(cl) == 0) return(NULL)

  # species-level IDs only (drop genus-only "X sp." / "A/B") — same filter the
  # rest of the app uses, so the search list matches the richness counts.
  caps <- cl[!is.na(cl$tagID) & !is.na(cl$scientificName), , drop = FALSE]
  caps <- species_level_only(caps)
  if (nrow(caps) == 0) return(NULL)

  meta <- neon_sites[neon_sites$site == code, ]
  tn <- sum(cl$trap_effort, na.rm = TRUE)

  per_sp <- caps %>%
    dplyr::group_by(.data$scientificName) %>%
    dplyr::summarise(
      captures    = dplyr::n(),
      individuals = dplyr::n_distinct(.data$tagID[mam_tag_marked(.data$tagID)]),  # real ear tags only
      year_min    = suppressWarnings(min(.data$year, na.rm = TRUE)),
      year_max    = suppressWarnings(max(.data$year, na.rm = TRUE)),
      .groups = "drop")

  per_sp$mnka_per_grid <- vapply(per_sp$scientificName,
                                 function(s) species_peak_mnka(cl, s), numeric(1))
  per_sp$trap_nights <- tn
  per_sp$ind_per_1k_tn <- if (tn > 0) round(1000 * per_sp$individuals / tn, 2) else NA_real_

  per_sp %>%
    dplyr::mutate(
      site        = code,
      name        = if (nrow(meta)) meta$name[1]   else code,
      state       = if (nrow(meta)) meta$state[1]  else NA_character_,
      domain      = if (nrow(meta)) meta$domain[1] else NA_character_,
      group_label = vapply(.data$scientificName, function(s) genus_group(s)$label, character(1)),
      emoji       = genus_emoji(.data$scientificName),
      nickname    = vapply(.data$scientificName,
                           function(s) species_nickname(s) %||% NA_character_, character(1)),
      year_min    = ifelse(is.finite(.data$year_min), as.integer(.data$year_min), NA_integer_),
      year_max    = ifelse(is.finite(.data$year_max), as.integer(.data$year_max), NA_integer_))
})

idx <- dplyr::bind_rows(rows)
# drop blank / genus-only "sp." rows (belt-and-suspenders; species_level_only
# already filters, but guard against any stray name)
idx <- idx[!is.na(idx$scientificName) & nzchar(idx$scientificName) &
           !grepl("\\bsp\\.?$", idx$scientificName), , drop = FALSE]
idx <- idx[order(idx$scientificName, -idx$ind_per_1k_tn, -idx$individuals), ,  drop = FALSE]

# keep a tidy column order
idx <- idx[, c("scientificName", "nickname", "emoji", "group_label",
               "site", "name", "state", "domain",
               "mnka_per_grid", "captures", "individuals", "trap_nights", "ind_per_1k_tn",
               "year_min", "year_max")]

saveRDS(tibble::as_tibble(idx), "data/search_index.rds", compress = "xz")

n_sp <- length(unique(idx$scientificName))
sz   <- file.info("data/search_index.rds")$size
cat(sprintf("Wrote data/search_index.rds: %d (species x site) rows, %d species, %d sites, %.1f KB.\n",
            nrow(idx), n_sp, length(unique(idx$site)), sz / 1024))

# the 10 most widespread species (recorded at the most sites) — sanity check
top <- idx %>% dplyr::group_by(.data$scientificName) %>%
  dplyr::summarise(sites = dplyr::n(), inds = sum(.data$individuals),
                   peak_mnka_per_grid = max(.data$mnka_per_grid), .groups = "drop") %>%
  dplyr::arrange(-sites, -inds) %>% utils::head(10)
print(as.data.frame(top))
