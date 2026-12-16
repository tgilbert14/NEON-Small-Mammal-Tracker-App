# The monthly scan's p, counted over every shift (2026-12-15)

`env_corr_pvalue()` (R/helpers.R) tests the best |r| of the monthly environment
scan (every driver at lags 0 to 12) against the same scan on the catch series
rotated in time. A series of ny compared months has ny - 1 rotations. Until this
change the app drew 500 of them with replacement, so the p was a sampled share:
it could be 0 (STEI and KONA printed 0.00), and the 0.02 gate mostly meant "no
rotation beat it".

Now each rotation runs once. If n_beat rotations reach the observed best |r|
(to 1e-9) among the rotations that could be scored, the p is
(n_beat + 1) / (scored + 1), with the observed order counted as one. It needs no
seed or draw count, repeat calls give the same p, and it is never 0: its
smallest value is 1 / ny when every rotation scores (0.025 for 40 months). The
page prints it to three decimals and, where no rotation reaches the observed
link, says so: "p = 0.025, the smallest 40 months allow".

The gate moves from 0.02 to 0.05 (`ENV_P_GATE` in server.R), chosen on the
calibration below, not on which sites pass. At 0.02 no series under 51
compared months could ever pass, since its smallest p is 1 / ny.

## Calibration

Command: `Rscript --vanilla scripts/measure_env_null_calibration.R 400` (branch
`fix/exact-scan-p`, R 4.5.2, macOS arm64, 2026-12-15; 1 min 57 s).

Setup, as on 2026-10-22: the response is a synthetic series with no link to any
driver, Gaussian white noise (rho 0) or AR(1) with rho 0.8, generated on the full
monthly calendar between the site's first and last sampled month and kept only
on the months the site sampled (its real gap pattern). The drivers are the
site's real monthly env bundle. Each run is the app's test. 400 runs per cell;
the binomial SE of a true 0.05 rate is 0.011. The same responses as the small
mammal specialist's run, and the same rates.

| site | sampled months (of span) | compared months | smallest p | rho | P(p < 0.05) | P(p < 0.02) |
|---|---|---|---|---|---|---|
| SRER | 41 of 103 | 40 | 0.025 | 0.0 | 0.0125 | 0 |
| SRER | 41 of 103 | 40 | 0.025 | 0.8 | 0.0475 | 0 |
| HARV | 64 of 136 | 64 | 0.016 | 0.0 | 0.0725 | 0.0275 |
| HARV | 64 of 136 | 64 | 0.016 | 0.8 | 0.0400 | 0.0125 |
| JORN | 36 of 114 | 36 | 0.028 | 0.0 | 0.0475 | 0 |
| JORN | 36 of 114 | 36 | 0.028 | 0.8 | 0.0550 | 0 |
| STEI | 41 of 111 | 40 | 0.025 | 0.0 | 0.0175 | 0 |
| STEI | 41 of 111 | 40 | 0.025 | 0.8 | 0.0400 | 0 |
| KONA | 32 of 87 | 31 | 0.032 | 0.0 | 0.0325 | 0 |
| KONA | 32 of 87 | 31 | 0.032 | 0.8 | 0.0500 | 0 |

Pooled at 0.05: 4.58% over SRER, HARV and JORN (2,400 runs), 4.15% over all
five sites (4,000 runs); cells run from 1.25% to 7.25%. HARV with white noise is
the one cell more than 2 SE above 5%. On the sampled p the same three sites
rejected 5 to 12% of the time at 0.05 (2026-10-22-env-null-calibration.md).

The p moves in steps of 1 / ny, so at 0.05 a series of 24 to 40 months (the
shortest that gets a p is 24) passes only when no rotation reaches it, and
HARV's 64 months pass with up to two.

## What the change does at the 46 sites

Every bundle, both trees run on the same data (`2dcc9e3` and the branch). 44
sites have a scan card; 37 have a series long enough for a p (24 compared months
or more). No card word changes in the default view, none of the 193 driver picks
a reader can make (149 of them show a card) changes its word from the count and
the gate alone (the next section changes two of them), the detection
overlay is drawn at the same two sites, and no p is 0. STEI stays Strong and KONA stays Moderate; both read
0.00 before and now print their smallest p.

| site | months | top driver, lead | r | p before | p after | shifts reaching it | card word |
|---|---|---|---|---|---|---|---|
| ABBY | 27 | plants flowering, 8 mo | +0.45 | 0.80 | 0.778 | 20 of 26 | Apparent |
| BART | 43 | air temperature, 4 mo | +0.54 | 0.33 | 0.372 | 15 of 42 | Apparent |
| BLAN | 39 | air temperature, 6 mo | -0.39 | 0.57 | 0.564 | 21 of 38 | Apparent |
| BONA | 24 | precipitation, 8 mo | -0.71 | 0.51 | 0.500 | 11 of 23 | Apparent |
| CLBJ | 33 | precipitation, 6 mo | -0.52 | 0.78 | 0.758 | 24 of 32 | Apparent |
| CPER | 57 | precipitation, 11 mo | +0.58 | 0.17 | 0.175 | 9 of 56 | Apparent |
| DCFS | 28 | air temperature, 7 mo | -0.61 | 0.15 | 0.179 | 4 of 27 | Apparent |
| DEJU | 26 | plants flowering, 1 mo | +0.40 | 1.00 | 1.000 | 25 of 25 | Apparent |
| DELA | 36 | green-up, 12 mo | +0.56 | 0.60 | 0.639 | 22 of 35 | Apparent |
| DSNY | 30 | plants flowering, 6 mo | -0.47 | 0.76 | 0.767 | 22 of 29 | Apparent |
| GRSM | 28 | air temperature, 1 mo | -0.59 | 0.30 | 0.321 | 8 of 27 | Apparent |
| HARV | 64 | air temperature, 9 mo | +0.51 | 0.18 | 0.172 | 10 of 63 | Apparent |
| HEAL | 25 | plants flowering, 10 mo | +0.69 | 0.52 | 0.560 | 13 of 24 | Apparent |
| JERC | 34 | air temperature, 7 mo | -0.43 | 0.50 | 0.500 | 16 of 33 | Apparent |
| JORN | 36 | air temperature, 9 mo | -0.50 | 0.32 | 0.361 | 12 of 35 | Apparent |
| KONA | 31 | air temperature, 11 mo | +0.48 | 0.00 | 0.032 | 0 of 30 | Moderate |
| KONZ | 48 | precipitation, 12 mo | +0.47 | 0.45 | 0.458 | 21 of 47 | Apparent |
| MOAB | 36 | plants flowering, 10 mo | +0.65 | 0.08 | 0.111 | 3 of 35 | Apparent |
| NIWO | 32 | precipitation, 12 mo | -0.65 | 0.36 | 0.375 | 11 of 31 | Apparent |
| NOGP | 32 | air temperature, 6 mo | -0.53 | 0.67 | 0.688 | 21 of 31 | Apparent |
| OAES | 35 | plants flowering, 4 mo | +0.60 | 0.10 | 0.143 | 4 of 34 | Apparent |
| ONAQ | 48 | plants flowering, 3 mo | +0.65 | 0.21 | 0.250 | 11 of 47 | Apparent |
| ORNL | 55 | precipitation, 6 mo | +0.45 | 0.81 | 0.782 | 42 of 54 | Apparent |
| OSBS | 61 | plants flowering, 1 mo | +0.56 | 0.07 | 0.082 | 4 of 60 | Apparent |
| RMNP | 29 | green-up, 5 mo | +0.46 | 0.68 | 0.655 | 18 of 28 | Apparent |
| SCBI | 60 | green-up, 8 mo | -0.40 | 0.55 | 0.550 | 32 of 59 | Apparent |
| SERC | 37 | green-up, 8 mo | +0.66 | 0.04 | 0.054 | 1 of 36 | Apparent |
| SJER | 36 | air temperature, 10 mo | -0.53 | 0.58 | 0.611 | 21 of 35 | Apparent |
| SRER | 40 | air temperature, 3 mo | -0.48 | 0.67 | 0.675 | 26 of 39 | Apparent |
| STEI | 40 | green-up, 12 mo | +0.84 | 0.00 | 0.025 | 0 of 39 | Strong |
| STER | 43 | plants flowering, 10 mo | -0.50 | 0.70 | 0.698 | 29 of 42 | Apparent |
| TALL | 54 | precipitation, 10 mo | +0.70 | 0.06 | 0.074 | 3 of 53 | Apparent |
| TREE | 39 | green-up, 5 mo | +0.75 | 0.06 | 0.077 | 2 of 38 | Apparent |
| UKFS | 37 | plants flowering, 1 mo | +0.71 | 0.03 | 0.054 | 1 of 36 | Apparent |
| UNDE | 47 | green-up, 4 mo | -0.50 | 0.51 | 0.532 | 24 of 46 | Apparent |
| WOOD | 54 | precipitation, 4 mo | +0.60 | 0.11 | 0.130 | 6 of 53 | Apparent |
| WREF | 31 | green-up, 9 mo | +0.68 | 0.22 | 0.226 | 6 of 30 | Apparent |

## A picked driver's own p

Until this change every card printed the p of the search's best driver, so a
reader who picked another driver saw that driver's own |r| beside the top
driver's p: at STEI, air temperature (r +0.50) and plants flowering (r +0.41)
read Moderate on green-up's p of 0.025. Each card now carries its own driver's
p, counted from the same rotations (`env_driver_pvalue()`): n_beat is the
rotations whose best |r| over the whole search reaches that driver's unrounded
|r| at the lag its card shows (to 1e-9), and the p is (n_beat + 1) / (scored +
1). It is corrected for the search, it is the search's p for the top driver,
and it is never smaller than the top driver's. The rotations still run once
per site; a pick only counts them again. The card's word, its printed p, the
"smallest N months allow" words and its faded rail follow that p. The ranking
caption reads the top bar's own p and the detection overlay the top driver's,
which is the search's p at every site.

Over the 46 bundles all 149 picked cards show a driver and lag inside the
search, with the same rounded r and months as the search. No default card
changes: at 44 of 44 sites the top bar is the search's best driver and lag, and
its own p is the search's p. Two picked cards change their word, both at STEI:

| site | picked driver, lead | r | p before (green-up's) | own p | shifts reaching it | word before | word now |
|---|---|---|---|---|---|---|---|
| STEI | air temperature, 6 mo | +0.50 | 0.025 | 0.975 | 38 of 39 | Moderate | Apparent |
| STEI | plants flowering, 2 mo | +0.41 | 0.025 | 1.000 | 39 of 39 | Moderate | Apparent |

The other 103 cards of a driver that is not the top one read Apparent before
and still do; the 89 of them with a series long enough for a p have their
own p between 0.351 (SERC, plants flowering) and 1.000. One card shows a lag that
is not its driver's largest |r|: at DELA, air temperature is shown at lag 7 (r
+0.233) while lag 6 has r -0.234, because `env_corr_scan()` compares each lag's
r with the best so far rounded to two decimals. Its own p (1.000) is counted at
lag 7, the lag the card shows; the choice of lag is not changed here.

## Limits

- The rotations run over the sampled months, not calendar time: a rotation
  carries values across the seasonal gaps between trapping bouts, so it does
  not keep the series' real-time autocorrelation. A null that rotates in
  calendar time (or a block bootstrap) is still the open item in
  docs/project-status.md.
- Power was not measured: these runs say how often the test passes with no link,
  not how often it finds a real one.
- Five sites' gap patterns and two kinds of synthetic response. Other sites
  have other gaps and lengths, and the p's step of 1 / ny differs with them.
- A card's p is for the driver and lag it shows, corrected for the whole
  search; the detection overlay reads the top driver's. The lag a card shows
  comes from `env_corr_scan()`'s rounded comparison (see DELA above).
