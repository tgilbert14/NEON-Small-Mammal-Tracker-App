# NEON Small Mammal Tracker

A Shiny web app for exploring the [National Ecological Observatory Network's](https://data.neonscience.org/)
small-mammal box-trapping data (NEON data product DP1.10072.001). It rebuilds each captured animal's
history from its ear tag and turns 46 field sites of capture records into maps, charts, and
individual profiles.

[![Shiny](https://img.shields.io/badge/built%20with-Shiny-1f9bcf?logo=rstudio)](https://shiny.posit.co/)
[![R](https://img.shields.io/badge/R-4.5.2-276DC3?logo=r)](https://www.r-project.org/)
[![Data](https://img.shields.io/badge/data-NEON%20DP1.10072.001-1a7f37)](https://data.neonscience.org/data-products/DP1.10072.001)

**Live:** the [Posit Connect Cloud app](https://019ec337-7100-317e-5052-c3bf32ffcb79.share.connect.posit.cloud/)
and the [Pages cover](https://tgilbert14.github.io/NEON-Small-Mammal-Tracker-App/). After each merge the
post-deploy smoke waits until Connect serves the merged revision (the `ddl-build` meta) and checks the
page title and language; `docs/project-status.md` records the last verified state.

Connect's source points at `main`, but automation never writes there directly. Validated monthly
refreshes are published to `automation/small-mammal-data-refresh` for review; a person opens and
merges the PR, and that merge is the production decision.

![The app's first screen: the Small Mammal Tracker poster ("Who moves after dark?") above the national site picker](assets/readme-first-screen.jpg)

---

## Use it in a minute

1. **Pick a site.** Scroll to the national map, tap a dot, and press **Explore this site**. Dot size is
   the number of animals caught there and colour is the most-caught mammal family. The panel under the
   map picks a site by name and narrows the date window; Santa Rita Experimental Range (SRER, Arizona)
   is selected to start.

   ![The national picker map with the Santa Rita Experimental Range popup open, offering Explore this site and About this site](assets/walkthrough-01-site-map.jpg)

2. **Read the site at a glance.** The dark band names the site and its sampled dates, with links to
   change site or save the report card. The six cards count captures, individuals, species, the
   recapture rate, trap-nights, and animals caught ten or more times. The tabs below hold every view.

   ![SRER loaded: the site band, six stat cards, the Track an individual picker, the tab bar and the overview buttons](assets/walkthrough-02-site-overview.png)

3. **Tap a card for its ranking.** Every stat card opens a ranked breakdown. Individuals lists the
   most-caught animals; tap one to open its dossier.

   ![The Most-caught individuals ranking at SRER, led by kangaroo rat 256363 with 32 captures](assets/walkthrough-03-stat-ranking.png)

4. **Follow one animal.** The dossier shows its rarity tier, captures, career span, roam and weight,
   a trading card you can save as a PNG, its weight and hind foot over time, and every capture.

   ![The dossier for kangaroo rat 256363: summary tiles, the Legendary trading card, and the start of its measurement charts](assets/walkthrough-04-dossier.png)

5. **Check a record.** In Size Lab, tap a dot on the body-size map to pin its card, then **Open QC
   history card**. It lists every capture's measurements with ranked data-quality flags, worded as
   "verify against the datasheet", not "wrong". Save it as a PNG or the capture history as a CSV.

   ![A QC history card for Bailey's pocket mouse 796415: summary tiles, a flag that sex was recorded as both M and F, and the capture table](assets/walkthrough-05-qc-card.png)

6. **Watch the population.** Population plots MNKA (minimum number known alive) per plot with the
   site's catch per 100 trap-nights on its own axis; shaded bands mark long stretches with no sampling.
   Every chart that spans years plots captures per 100 trap-nights, never a raw total, with a dashed
   line where the design changed (Santa Rita's grids went from 100 traps to 49 in May 2017) and a
   link to "How this site was sampled": trap-nights and traps per grid by year, with NEON's sources.
   Beside it, species accumulation shows how close sampling is to the full species list, and the driver
   panel ranks which co-located NEON measurement tracks the catch best.

   ![The MNKA and catch-per-effort chart for SRER with labelled no-sampling bands, next to the species accumulation curve](assets/walkthrough-06-population.png)

7. **Take the data with you.** About has the site's capture table, the QC report, the monthly
   MNKA / CPUE / N-hat series and the column codebook as CSVs, plus the NEON citation and licence.
   The **report card** link in the site band saves a PDF summary.

   ![The About tab's download card with four CSV buttons and the codebook, above the suite directory](assets/walkthrough-07-downloads.png)

The same flow works at phone width:

<img src="assets/readme-first-screen-phone.jpg" width="300" alt="The first screen on a 390-pixel-wide phone: the poster and its Meet the mammals button">

## What it does

The app opens to a **national map of every NEON site**: tap a dot to dive in, or flip to **"by
species"** to map where a single animal turns up across the country. Each site loads from a per-site
data bundle that ships with the app (no network round-trip). From there it reconstructs each animal's
capture history from its ear-tag ID, ranks the regulars, profiles individuals, estimates abundance,
and maps where they were caught. Once a site is open, **change site** in the site band takes you back
to the map.

It is built for two audiences: anyone curious about NEON small-mammal sampling, and new field
technicians getting to know the species at their site.

## Highlights

**Select-your-site map.** A national Leaflet map of all 46 bundled sites, sized by total captures and
coloured by the most-caught mammal family, with a "by site / by species" toggle, an accessible list
fallback, and a one-tap load. A 30-second guided tour points out the rest.

**Explore by species.** Pick any species caught at two or more sites and the map redraws to just the
sites where it's caught, sized by local abundance: a national range map.

**Detection-corrected abundance.** Closed-capture estimates per trapping bout (Schnabel for ≥3 nights,
Chapman for 2) with a per-night detection probability, shown alongside MNKA, gated when recaptures are
too few, and clamped to the minimum known alive, with the caveats shown on the chart.

**Diversity profile.** Hill numbers (q0 richness, q1 effective-common, q2 effective-dominant) plus an
evenness read, computed over distinct individuals.

**Shareable trading cards, compare, and report cards.** Export any individual's dossier as a
holographic PNG trading card, put two sites head-to-head, or save a site report card as a PDF.

**Overview: the story of a site.** Species ranked by abundance, an automatically written plain-English
summary, and quick-jump buttons to every view.

**Hall of Fame: rank every individual.** A top-3 **podium** over a leaderboard of every animal,
re-sortable by captures, weight, career length, roaming, or weight-for-its-species, with rarity tiers
and a Legendary shimmer. Each **dossier** opens with a computed one-line "story" (the animal's standout
stat ranked against its peers, such as "the most-caught individual at this site") and count-up stats.

![The SRER capture leaderboard: category buttons, the rarity key, the top-3 podium and the ranked table](assets/highlight-hall-of-fame.png)

**Plot map.** Species diversity by plot on a satellite basemap; the selected individual's plots are
highlighted. An optional **recapture-movement** layer draws curved arcs between grids where the same
tagged animals were recaptured (thicker = more individuals made the move). That is the between-grid
connectivity the dots can't show, framed as mark-recapture, not telemetry.

![The SRER plot map on satellite imagery, with plot markers sized by captures and coloured by species](assets/highlight-plot-map.jpg)

**Measurements over time and the body-size map.** An individual's weight and hind-foot length across
captures against the species' typical adult range, and where it sits in its species' weight-by-length
cloud, with a fitted size-mass line drawn only where the relationship is statistically real.

**Size Lab: an interactive QC workbench.** Every individual at the site on one **body-size map**
(hind-foot length × weight, coloured by species). **Pick a species** (and plot) to add its median
crosshairs and an adult size-mass fit line, drawn *only* where length really predicts mass. **Tap any
dot to pin its card**, drag it around, and open the **QC history card** for that animal (step 5 above):
every capture's measurements plus **automatic, ranked data-quality flags** phrased *"verify, not
wrong"* (a same-tag-at-two-plots impossibility, a backward life stage, an implausible weight jump, a
sex flip). Then **download** the whole map with the pins baked in, the QC card as a PNG, or the
animal's full capture history as a CSV. It is a *QC and morphometric map, not a body-condition index*:
a dot far from its species' cloud flags an unusual or mistyped record, not "fitness."

![Size Lab at SRER: the body-size scatter coloured by species with one pinned card offering Open QC history card](assets/highlight-size-lab.png)

**Community body-size profile.** The weight distribution of every species at a site, lightest to
heaviest, with the selected animal marked.

![The SRER body-size profile: one weight violin per species on a log scale, lightest to heaviest](assets/highlight-community.png)

**Population signals.** Minimum Number Known Alive (MNKA), catch-per-unit-effort, and a
species-accumulation curve with a Chao1 richness estimate (step 6 above).

It also includes a trap-grid home-range heatmap with an animated capture replay, a breeding-phenology
chart, and tap-any-statistic ranked breakdowns.

![The home range tab for one pocket mouse: a capture heatmap on its trap grid beside the capture replay](assets/highlight-home-range.png)

## How the numbers work

| Metric | Definition |
| --- | --- |
| Captures | Times an animal was caught and handled in the window. Per-animal counts (leaderboard, rarity tiers) use the ear-tag ID. |
| Individuals | Distinct ear-tagged animals. NEON logs some captures without a lasting tag ID (mostly shrews at eastern sites); those count as captures, not individuals. |
| Species | Distinct species with a species-level identification, including cf. species; genus-only "X sp." and ambiguous "A/B" records are excluded, so this matches the richness used by Hill numbers, Chao1 and the map. The card's tooltip also gives how many have a confirmed (not cf. or aff.) identification. |
| Trap-nights | Total trapping effort: one trap set for one night is one trap-night. |
| Legends (10+) | Individuals caught 10 or more times. The rarity tier called Legendary starts at 15 captures. |
| Career span | Days between an individual's first and last capture. These desert rodents genuinely live 1–3.5 yr, so long careers are kept as real; only a history that can't be one animal (the same tag at two plots on a single day, or a span beyond any wild lifespan) is flagged `verify tag`. |
| Roam radius / Max move | Mean displacement from, and maximum distance between, capture locations (traps are 10 m apart). A grid-bounded dispersion index, not a true home-range area. |
| Chonk Index | Adult weight percentile within species. NEON rarely records body length and hind-foot barely scales with mass in these taxa, so a Scaled Mass Index would mostly rank noise; the body-size map shows the real relationship where it exists. |
| MNKA / CPUE | Minimum Number Known Alive (Krebs 1966) and captures per 100 trap-nights: transparent abundance indices, not detection-corrected abundance, and CPUE is a within-site index, not a cross-site density. |
| Recapture rate | Share of handling events flagged as recaptures. |
| Detection-corrected abundance | Closed-capture estimate (Schnabel for ≥3-night bouts, Chapman for 2; Otis et al. 1978) with a per-night detection probability, which corrects the count for animals never caught. Gated to ≥3 within-bout recaptures and floored at MNKA. |
| Species richness / Chao1 | Cumulative species vs trapping bouts (Gotelli & Colwell 2001). Chao1 is a **bias-corrected minimum** estimate of total richness, S_obs + f1(f1−1)/(2(f2+1)) (Chao 1987; Chao & Chiu 2016), shown with a 95% CI and flagged as a lower bound when doubletons are scarce. Counts **confirmed species-level IDs only**: genus-only "X sp." and ambiguous "A/B" records are excluded (matching the range map and the diversity profile), so an unidentified catch isn't counted as its own species. |
| Hill numbers | Effective number of species at q = 0 (richness), 1 (exp-Shannon, common species), 2 (inverse-Simpson, dominant species), over distinct individuals per species (Hill 1973; Jost 2006). |

Methods reviewed against Peig & Green (2009), Krebs (1966), Gotelli & Colwell (2001), Chao (1987),
Chao & Chiu (2016), and Otis et al. (1978). Chao1 is a lower-bound estimator, not a prediction of true
richness; genus-only and ambiguous identifications are excluded from richness and diversity. NEON
keeps a tag on one animal for life and does not recycle tag numbers (a number is unique within a
site), so a multi-year career is a real long-lived individual; we flag only the rare impossible
history (e.g. the same tag at two plots on a single day), not long careers. An empty trap means
"not detected," not "absent."

## Data

All records come from NEON data product
[DP1.10072.001, Small Mammal Box Trapping](https://data.neonscience.org/data-products/DP1.10072.001),
pre-downloaded with [`neonUtilities::loadByProduct()`](https://www.neonscience.org/neonUtilities).

- **Release:** pinned to NEON `RELEASE-2026` (DOI [10.48443/a83h-tb34](https://doi.org/10.48443/a83h-tb34)),
  set by `NEON_RELEASE_PIN` in `scripts/producer_lib.R` and stamped into `data/bundle_meta.json`.
- **Coverage:** 46 sites, records from 2013-06-19 through 2024-11-12. NEON publishes newer records only
  as provisional data, which the app does not bundle.
- **Last refreshed:** the current bundles were built by refresh run 40346798927 and merged on
  2026-10-28 (PR #101).
- **Cite NEON:** NEON (National Ecological Observatory Network). Small mammal box trapping
  (DP1.10072.001), RELEASE-2026. https://doi.org/10.48443/a83h-tb34. Dataset accessed from
  https://data.neonscience.org. Licensed CC BY 4.0. The app prints the same line in its footer and
  About tab.

Each site's full record is pre-downloaded into `data/sites/<SITE>.rds` (trimmed and compressed), and
three national indexes (`data/site_index.rds`, `data/species_ranges.rds`, `data/search_index.rds`) power
the picker, the range maps and the network search, so the app runs **entirely from the bundle, with no
`neonUtilities` dependency at runtime.** `neonUtilities` is optional: it's loaded lazily only for the
live-fetch toggle, which appears only where the package is installed (set `SMT_LIVE=0` to force
bundle-only). The refresh approach is documented in
[docs/data-bundling-pattern.md](docs/data-bundling-pattern.md).

### This site's climate driver

The Population tab opens with one card of three lines: the site's climate setting with one measured
fact, the driver stated for that setting before any test, and how far this site's record goes toward
it. At Santa Rita: "Monsoon desert: 52% of the year's rain falls in July to September. Expected main
driver: July to September rain, the year before. Catch rate was higher the year after a wetter July
to September, r = +0.73 over 8 year-pairs, 2016 to 2024. Suggestive, not settled: p = 0.042 for this
one stated test and 0.11 when all 3 seasonal drivers on this card are counted."

![The climate driver card at SRER: the monsoon-desert setting, July to September rain the year before as the expected main driver, and the result marked suggestive](assets/highlight-climate-driver.png)

The link under the card opens the reasoning, the year-pairs and every driver tried:

![The detail view at SRER: why this driver, a scatter of catch rate against the previous year's July to September rain with each year labelled, and the table of drivers tried](assets/highlight-climate-driver-detail.png)

- The driver comes from a table (`data/driver_priors.csv`) through the site's setting, which is set
  by rule from 30-year normals. Nothing on the card is chosen by its correlation.
- The response is the yearly catch-rate index per 100 trap-nights, adjusted for which months were
  trapped, with thin years left out (the series in `data/annual_signals.rds`). A calendar month
  trapped in only one year at a site is left out, because there is no usual level to compare it
  with; a year trapped only in such months has no index, and a year left with fewer than 3 compared
  months, or under 300 trap-nights in them, is thin.
- The weather is Daymet v4 R1 at the site's coordinates, 1991 to 2025 (`data/climate.rds`). NEON's
  gauge has rain at 19 of 46 sites and missed the 2020 monsoon at Santa Rita, so it stays on the
  monthly overlay only.
- Under 6 year-pairs no correlation is shown. Where the table states no weather driver (forest mice
  follow the seed crop), the card says so and says what it waits for.
- "Why this driver, and the years behind it" opens the source, a scatter with each year labelled,
  the season in context, every driver tried with its corrected p, and the years left out.

The monthly scan below it is titled **Explore other timings**. It never names the main driver.

### Compare with environment (co-located NEON overlays)

On the Population tab, the **Compare with environment** picker overlays a *co-located* NEON data
product, measured at the **same site**, behind the population and seasonality charts (MNKA,
detection-corrected abundance, breeding phenology). A **lead-time (lag) slider** shifts a driver forward
so you can watch, say, a rain pulse line up under the rodent boom it feeds months later. Available
layers:

| Layer | NEON product | Aggregation | Site coverage |
| --- | --- | --- | --- |
| Precipitation | `DP1.00044.001` (weighing gauge) | monthly sum (mm) | 19 / 46 |
| Air temperature | `DP1.00002.001` (single-aspirated) | monthly mean/min/max (°C) | 46 / 46 |
| Plants flowering | `DP1.10055.001` (phenology) | monthly % of individuals in "Open flowers" | 46 / 46 |
| Green-up (leaf-out) | `DP1.10055.001` (phenology) | monthly % of individuals in early leaf-out | 46 / 46 |
| Plants fruiting | `DP1.10055.001` (phenology) | monthly % of individuals in "Fruits" | 36 / 46 |

Each layer is pre-aggregated to **one value per site-month** and bundled as a small `data/env/<SITE>.rds`
by `scripts/refresh_env_data.R`, mirroring the mammal bundle and shipped with the app, so the overlays
are **real NEON data**. The picker only offers a layer when that site has data for it
(`env_layer_choices()`), and it stays hidden at a site with no environmental bundle, so the feature
never shows an empty overlay.

**Phenology: three signals, not one.** NEON's phenology product tracks many phenophases, not just
fruiting. We derive three: **flowering** (`Open flowers`), **green-up** (early leaf-out: young
leaves/needles, breaking buds, increasing leaf size, initial growth), and **fruiting** (`Fruits`).
Flowering and green-up are the *lead drivers at arid sites*: the desert and grassland sites the app
centres on (SRER, JORN) have **no fruiting phenophase at all** but rich flowering and green-up, and
green-up doubles as a precipitation-pulse proxy where NEON has no rain gauge. Fruiting is the
*mast/forest* lead (autumn acorn, then next-summer mice). Each is a **monthly status yes-share** (the
share of monitored individuals in that phenophase) computed at the individual×month grain, with
`'uncertain'`/blank excluded and months backed by fewer than 5 individuals suppressed to `NA` (a
companion `_n` column carries the count). This is the metric NEON's own R tutorial uses; binned
*intensity* is deliberately **not** averaged (its bins are ordinal and incommensurable across
phenophases).

Coverage varies by product: NEON publishes precipitation at only ~24 sites observatory-wide (19 of our
46), so precip is genuinely absent at the rest; flowering and green-up are recorded at all 46. Air
temperature is pulled with `timeIndex = 30` (30-minute table only). Relative humidity and **soil
moisture** are deliberately not built (soil water is a very-high-volume product). The full multi-year
history is built **offline** once (run `scripts/refresh_env_data.R`, then commit `data/env/`); the
monthly Action then runs a **light top-up** (`SMT_ENV_RECENT_MONTHS=14`) that re-pulls only the last
~14 months and merges them into the committed bundle, so the overlays stay current without a full
13-year re-pull. The top-up is time-boxed and non-fatal: if it fails, the mammal bundle and index
candidate can still proceed to review, and the run logs a loud warning that the overlays were not
topped up.

**Honest lag correlations.** The "Explore other timings" panel scans 0–12-month lags
for the strongest correlation with catch-per-effort. To keep that defensible, both series are
**deseasonalized** (calendar-month anomalies) before correlating, so a match reflects year-to-year
covariation, not a shared "both peak in summer" cycle; the overlap floor is **n ≥ 8 months**; and the
panel labels the search ("best of N drivers × ≤13 lags"), gives a shuffle-null p for the top bar, and
flags that the bars are correlated stages of one seasonal cascade, *not* independent evidence. The
result is stated as a plain-English **answer** ("a moderate link with air temperature, r = −0.50"),
with a popover that explains *r* in lay terms: it's the correlation, **not** the percentage of the
population explained (that's r²). The driver bars use a colour-blind-safe palette: warm/cool for a
positive/inverse temperature link, green/brown for vegetation.

## Run it locally

With R 4.5.2 (the version the Connect manifest pins), from a clone of this repository:

```sh
git clone https://github.com/tgilbert14/NEON-Small-Mammal-Tracker-App.git
cd NEON-Small-Mammal-Tracker-App
Rscript -e 'install.packages(c("shiny", "bslib", "bsicons", "shinyjs", "shinycssloaders", "plotly", "dplyr", "tidyr", "stringr", "tibble", "RColorBrewer", "leaflet", "DT", "htmltools", "ggplot2"), repos = "https://cloud.r-project.org")'
Rscript -e 'shiny::runApp(port = 8188, launch.browser = TRUE)'
```

ggplot2 (with grid and grDevices, which ship with R) draws the PDF report card. `neonUtilities` is
optional and only needed for the live-fetch toggle (`install.packages("neonUtilities")`); without it the
app runs from the committed bundles. The app opens to the national site-picker map; pick a site to
load it.

Before you push, run the same checks CI runs:

```sh
bash ci/local.sh
```

If you changed a file the app publishes, `node ci/manifest.mjs fix` updates its checksum in
`manifest.json`. [`ci/README.md`](ci/README.md) explains each step.

## How it refreshes and deploys

Posit Connect Cloud is git-backed and watches `main`, so a reviewed merge republishes the app. The
refresh workflow (`.github/workflows/refresh-data.yml`) runs every Saturday at 06:17 Arizona time and
proceeds in the first week of each month. It follows a producer, validator, restricted-publisher
model: it builds in an empty stage, verifies the exact 46-site bundle, indexes, manifest and offline app
source, then publishes the `automation/small-mammal-data-refresh` review branch and opens or updates one
`data-refresh` issue. A person opens and merges the PR; no workflow pushes to `main`. Because the
bundle is pinned to RELEASE-2026, scheduled runs skip the long pull until the pin changes, and a
release watch opens a `neon-release` issue when NEON publishes a newer release.

The Connect manifest is generated under pinned R 4.5.2 with a dated Posit snapshot plus an exact
eight-package CRAN geospatial closure (terra stays at 1.8-50 so it compiles on Connect's GDAL). The
writer verifies the versions and repository lanes; it never fabricates versions after generation.
Heavy live-fetch packages (`neonUtilities`, `arrow`) stay out of the runtime manifest. Publication to
`main` runs the `live` workflow, which waits until the Connect app serves that commit and checks the
Pages landing; a failure opens or updates a production-outage issue. Every pull request has to pass
one workflow, `check` ([`ci/README.md`](ci/README.md)). No workflow reads shinyapps secrets; the three legacy `SHINYAPPS_*`
repository secrets are unused and are for the owner to delete. See **[DEPLOY.md](DEPLOY.md)** and
**[the evidence handoff](docs/BUILD-TEST-HANDOFF.md)**.

## Project layout

```
global.R                    libraries, theme, data loaders, suite registry, lazy NEON fetch
ui.R                        bslib page (map-picker splash, site band, tabs, footer)
server.R                    data flow and all outputs (picker and range maps included)
R/helpers.R                 analytical engine (leaderboards, indices, closed capture, Hill, QC flags)
R/report_pdf.R              the PDF site report card and the compare report
R/climate.R                 each site's climate setting and stated driver (shared across the suite)
R/seasonal_env.R            the yearly catch-rate index the driver card and the Atlas feed read
R/site_metadata.R           site code to name, state, domain and description
www/                        theme CSS and JS (counters, loader, tour, pin cards, card export)
data/sites/                 per-site .rds bundles ("the database")
data/env/                   per-site monthly environmental overlays
data/site_index.rds         national picker-map index (per-site stats)
data/species_ranges.rds     per-species national ranges (the "by species" map)
data/search_index.rds       network search index
data/bundle_meta.json       release, DOI, data-through date
data-sample/                a small JORN sample for offline checks
scripts/refresh_data.R      rebuild the per-site data bundle
scripts/refresh_env_data.R  build the per-site environmental overlays
scripts/build_site_index.R  rebuild the picker and species-range indexes
scripts/write_manifest.R    regenerate manifest.json for Connect Cloud (lean, bundle-only)
scripts/verify_bundle.R     exact site, schema, index, checksum and package release gates
scripts/test_*.R            fail-closed contract tests (helpers, server, provenance, producer)
scripts/check_*.mjs         cover, landing and message-handler contracts
ci/                         what the check and live workflows run (see ci/README.md)
assets/                     README screenshots
docs/                       Pages cover, social card, playbook, status and evidence records
DEPLOY.md                   deploy runbook (Connect Cloud, shinylive notes, Pages)
```

## The rest of the suite

Small Mammal Tracker is one of ten NEON explorers from Desert Data Labs:

| App | NEON product | Live app | Cover |
| --- | --- | --- | --- |
| Plant Diversity Explorer | DP1.10058.001 | [app](https://019ee109-30ae-006e-cb3b-143afeac57e3.share.connect.posit.cloud/) | [cover](https://tgilbert14.github.io/NEON-Plant-Diversity/) |
| Breeding Bird Explorer | DP1.10003.001 | [app](https://019ee116-75d9-5940-8ccd-9b8c7afabce4.share.connect.posit.cloud/) | [cover](https://tgilbert14.github.io/NEON-Breeding-Birds/) |
| Plant Phenology Explorer | DP1.10055.001 | [app](https://019ee118-bf17-1622-bd5d-e59cab3b36a7.share.connect.posit.cloud/) | [cover](https://tgilbert14.github.io/NEON-Plant-Phenology-Explorer/) |
| Vegetation Structure Explorer | DP1.10098.001 | [app](https://019ee110-8fd3-abae-aee3-02ea8e4274c8.share.connect.posit.cloud/) | [cover](https://tgilbert14.github.io/NEON-Vegetation-Structure-Explorer/) |
| Ground Beetle Tracker | DP1.10022.001 | [app](https://019ec8ff-2a4b-e0e9-871d-07a047a571d3.share.connect.posit.cloud/) | [cover](https://tgilbert14.github.io/NEON-Ground-Beetle-Tracker/) |
| Water Chemistry Analyte Viewer | DP1.20093.001 | [app](https://019ebf59-b2ff-a20a-cb35-6d227ca6261a.share.connect.posit.cloud/) | [cover](https://tgilbert14.github.io/NEON-WaterChemistry-Analyte-Viewer-App/) |
| Mosquito Pulse | DP1.10043.001 | [app](https://019ef0b1-0099-c999-1edc-4d47826044cc.share.connect.posit.cloud/) | [cover](https://tgilbert14.github.io/NEON-Mosquito-Pulse/) |
| My Little Inverts | DP1.20120.001 | [app](https://019ef4fb-c6c4-7ddf-2667-7e1021b2ef10.share.connect.posit.cloud/) | [cover](https://tgilbert14.github.io/NEON-My-Little-Inverts/) |
| NEON Cross-Product Response Atlas | several products | [app](https://019ee1cf-a484-44eb-a181-cd495df24b3b.share.connect.posit.cloud/) | [cover](https://tgilbert14.github.io/NEON-Driver-Cascade/) |

The static [NEON Site Explorer](https://tgilbert14.github.io/NEON-Site-Explorer/) is a companion page
for browsing the sites themselves.

## Built by Desert Data Labs

Custom data apps, dashboards, and analytics for science, sports, and beyond. Want one for your
project? **desertdatalabs@gmail.com** · [desertdatalabs.com](https://desertdatalabs.com)

Not affiliated with NEON, Battelle, or the NSF. An educational data-exploration tool.

## License

The code in this repository is released under the [MIT License](LICENSE): use it, change it and share it, and keep the copyright and license notice with any copy. Copyright (c) 2026 Desert Data Labs LLC.

The NEON data shown here is not covered by that license. It belongs to the National Ecological Observatory Network and is used under [NEON's data policy](https://www.neonscience.org/data-samples/data-policies-citation), which asks that you cite the data product and release you use.
