# Project status: NEON Small Mammal Tracker

> Read this before flagging anything. Maintained by `triage` and by the app's owner session after every
> review or ship. The **Deliberately deferred** section is binding: a cold-boot agent does not re-flag what it
> lists. Suite doctrine: https://github.com/tgilbert14/NEON-Driver-Cascade/blob/master/docs/neonize-playbook.md
> App authority: `docs/BUILD-TEST-HANDOFF.md`, `DEPLOY.md`, `docs/audit-fixes/`.

As of: 2026-12-05 (UTC) · Version: `main` @ `10d2018` (2026-12-05, PR #102) · Stage: live; the polish PR #103 (branch `polish/2026-12-cleanup`) is in review

## Release and data state

| Item | Value | How to check |
|---|---|---|
| Live app | https://019ec337-7100-317e-5052-c3bf32ffcb79.share.connect.posit.cloud/ | TG-Data-Apps `monitoring/sites.tsv` |
| Cover | https://tgilbert14.github.io/NEON-Small-Mammal-Tracker-App/ | |
| Deployed revision | `10d2018`, whose app files equal `1dea916`'s (#102 changed CI files and one manifest `Built` stamp). The live `ddl-build` `m-44795b276508675998dc9ab3a890838a` equals main's file digest (checked 2026-12-05); title, lang and the SRER stat cards checked 2026-12-04 | `post-deploy.yml` on each merge waits for the live `ddl-build` meta to match the merged tree |
| NEON product | `DP1.10072.001` · `RELEASE-2026` · DOI https://doi.org/10.48443/a83h-tb34 | `data/bundle_meta.json` (written by the producer from the finish PR on) |
| Data through | `2024-11-12` (records 2013-06-19 to 2024-11-12, 46 sites) | the landing view; NEON publishes newer data only as PROVISIONAL, which the app does not bundle |
| Review branch | `automation/small-mammal-data-refresh` was merged as PR #101 and holds no candidate (0 ahead, 1 behind `main`, 2026-12-04) | `gh api repos/tgilbert14/NEON-Small-Mammal-Tracker-App/compare/main...automation/small-mammal-data-refresh` |
| Last executed refresh | run 40346798927, 2026-10-26 (full pull plus the one-time precipitation history rebuild). The first-week scheduled run on 2026-11-07 (42376400985) failed in its pull-plan step; PR #102 fixed it (merged 2026-12-05T01:33:47Z), and the 2026-12-05 13:17 UTC run is the first test | TG-Data-Apps `node .claude/scripts/neon-suite-probe.mjs --app small-mammal` |
| 60-day schedule cutoff | 2027-02-03: 60 days from `main`'s head commit and the last push, both 2026-12-05T01:33:47Z (the probe uses the earlier of the two) | the probe |
| Suite lint | 1 red, 0 yellow on the polish tree, 2026-12-04: L16, the playbook stub, which PR #99 fixes once NEON-Driver-Cascade #82 lands | TG-Data-Apps `node .claude/scripts/neon-suite-lint.mjs --app small-mammal` |
| Open PRs, in merge order | #103, the polish PR (the picker fix, phone layout, README); #99 after NEON-Driver-Cascade #82 | `gh pr list --repo tgilbert14/NEON-Small-Mammal-Tracker-App` |

## Now (P1: blocks a ship, a refresh, a demo or a user)

- [ ] Confirm the first-week scheduled refresh at 2026-12-05 13:17 UTC passes its pull-plan step, the first run with #102's fix (it should skip the pull because the bundles already carry `RELEASE-2026`, schema 2, and still rebuild the indexes). If it fails, dispatch one full refresh (`skip_download` false) so December is not a missed month. Then rerun the suite probe: the maintainer queue (TG-Data-Apps #143, updated 2026-11-30) lists October and November as missed months for this app, because the 2026-10-26 full run (40346798927) was dispatched on the `finish/small-mammal-2026-10` branch, not on `main`. If those rows remain, dispatch one full refresh on `main` · owner `Tim` · evidence: the run list for `refresh-data.yml` and the probe
- [ ] Merge the polish PR #103 once CI is green on its head: it fixes a live defect (after any earlier pick, an animal past the picker's first 1000 options opens an empty dossier or QC card at 31 of 46 sites). Then confirm `post-deploy.yml` passes on the merged revision · owner `Tim` · evidence: the PR's CI and the post-deploy run

## Next (P2: real, not urgent)

- [ ] Replace the circular-shift null for the monthly driver scan with one that rotates in calendar time (or a block bootstrap); until then the verdict gate is p < 0.02, calibrated in `docs/audit-fixes/2026-10-22-env-null-calibration.md` · owner `hk` (hutch, fisher)
- [ ] Bump `NEON_RELEASE_PIN` in `scripts/producer_lib.R` when RELEASE-2027 lands (late January); `release_watch` opens a `neon-release` issue · owner `Tim` or `neonize`
- [ ] Add a failure-notify job to `refresh-data.yml` (`issues: write` only) that opens or updates one "Refresh failed: small-mammal" issue on a failed scheduled run. The 2026-11-07 failure sat for four weeks: only the fleet's weekly maintainer queue (TG-Data-Apps #143) listed it, and nothing in this repository did · owner `neonize` with `caravan` · evidence: run 42376400985, an empty issue list here, and #143
- [ ] One definition of "individuals" across the app, or a label on each: at SRER the stat card says 3,563 (real ear tags), Community Pulse's Hill note says 3,683 individuals across 28 species (`server.R` `hillNote`), and the sex donut and plot-map line say 3,976 (any tagID, placeholders included); the stat card and Population say 29 species · owner `hk` with `mara` · evidence: the 2026-12-04 handoff entry

## Later (P3: polish)

- [ ] Browser end-to-end coverage (Playwright) for the picker, Back/Forward and downloads; today `scripts/test_server.R` covers the server side of those flows and the suite lint covers keepInView. The 2026-12-04 polish pass drove these flows headless (three sites, Chromium at 1440 and 390 px, WebKit at 375 px); its scripts are a starting point, not yet in the repo
- [ ] The "Legends (10+)" stat card counts animals with 10 or more captures (160 at SRER), while the Legendary rarity tier starts at 15 (52 at SRER); rename the card or align the threshold · owner `Tim` (copy) · evidence: `build_leaderboard()` rarity table at SRER
- [ ] Replace the vendored sweetalert2 11.10.0 with a library without the upstream region-triggered block, or the native `<dialog>` element

## Deliberately deferred (DO NOT re-flag: decided, with the reason)

- **HK plan items 2, 5 (iNEXT), 6 (N-mixture), 7 (trend GLMM), 8 (Bayesian driver model), 9 (precompute bundle), 10 (cache keys), 12 and the editorial pass (PR #65)**: deferred because each adds packages or offline fits that touch the terra/manifest closure, and none is a defect; the compare-panel richness gate shipped with base-R Hurlbert rarefaction instead of iNEXT, and cache keys are moot because Connect restarts the app on every bundle change. Decided by the owner session on 2026-10-26. Reopen when a model upgrade is scheduled with HK sign-off.
- **NEON's `trapsSet` cross-check (HK plan item 0, gap 3)**: RELEASE-2026's `mam_perplotnight` does not publish `trapsSet` or `mammalGridSamplingType` (refresh run 40346798927). Decided by the owner session on 2026-10-26. Reopen when a release carries them; the producer already joins them when present.
- **MNKA counts each placeholder capture event once, including the few flagged recapture Y**, while the closed-capture estimator drops the recapture-Y ones (SRER 42 of 9,962 captures). Deferred because the effect is under 1% and both definitions are documented. Decided by the owner session on 2026-10-26. Reopen if a site's share exceeds 2%.
- **canvas-confetti CDN fallback**: jsDelivr regenerates that minified file, so its bytes differ from the vendored copy and it carries no SRI hash; the vendored file serves, and the unhashed fallback is skipped by design. Decided by the owner session on 2026-10-26. Reopen if the vendored file is ever removed.
- **The cover tagline "Meet the tiny lives reshaping the landscape."**: kept as owner-approved copy; the meta sentence apologising for it was removed. Decided by Tim (the audit left the tagline to him). Reopen only on Tim's word.
- **Suite decisions already settled (never re-flag in this repo):** the review-branch refresh contract (a person's merge of the review branch is the deploy; no workflow pushes the watched branch); `skip_download` runs may publish to the review branch; terra pinned at 1.8-50; `neonUtilities` out of `manifest.json`; SRER as the default site; no visible AI-art badges; the copy voice (no em dashes, no pitch, no hype, no sincerity labels, never state what the reader can already see).

## Owner decisions pending

- Delete the `SHINYAPPS_NAME`, `SHINYAPPS_SECRET` and `SHINYAPPS_TOKEN` repository secrets and revoke the shinyapps.io token (no workflow reads them) · asked on 2026-10-26 in `DEPLOY.md`
- Set `CARTO_BASEMAP_KEY` on the Connect content and republish (without it the maps use Esri's grey canvas) · asked on 2026-10-26 in `DEPLOY.md`
- Turn on secret scanning, push protection and Dependabot security updates, and add a `main` ruleset (PR required, no force-push or deletion) · options: settings now / later · recommendation now
- `.claude/launch.json` is tracked and holds Windows paths with a user name (the same exposure the audit found in `.vs/`): untrack it, or keep it as the owner's local preview config · recommendation untrack
- The repository has no LICENSE file, so the code carries no reuse grant (the bundled NEON data are CC BY 4.0 and the app says so): choose a licence or keep all rights reserved · asked on 2026-12-04 in the polish PR
- GitHub About box: the description reads "Shiny app that that uses NEON data ..." (a doubled word) and the topics include `climate-change`, a claim the app does not make · proposed text in the polish PR · options: apply / keep

## Recently shipped (so cold-boot agents do not re-open it)

- 2026-10-28 · audit finish: RELEASE-2026 pin and DOI stamp, issue log, precipitation history, indexes and manifest from the review branch · PR #101 · merge `1dea916` · live `ddl-build` matches the merged tree (checked 2026-12-04); PR #65 closed the same day
- 2026-10-21 · indexes rebuilt on the real-tag estimator · PR #98 · merge `c1a229d` · live individuals and p-hat checked 2026-10-20 on the preceding merges
- 2026-10-21 · k from trapped nights, marked-only individuals · PR #97 · merge `2441fd0`
- 2026-10-21 · refresh cron and calendar gate off the midnight edge, token probe · PR #94 · merge `ba0ea9b`
- 2026-10-20 · real-tag closed-capture estimator, mean-per-grid roll-up, Poisson and log-normal intervals · PR #96 · merge `cf6902b`
- 2026-10-20 · exact reproductive-state tokens, QC card crash, page title and lang · PR #95 · merge `33b4716` · live SRER breeding curve Mar 41 / May 76 / Nov 22

## Keeping this file true

- "As of" and "Version" come from git, never from memory or from this file.
- An item moves to Recently shipped only with a merge SHA and a live check.
- When a deferral's reopen condition is met, move it back to Now or Next with the evidence.
