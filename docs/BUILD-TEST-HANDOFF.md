# Small Mammal Tracker build/test handoff

This is the durable current-state and chronological evidence record for this app.
Read it completely before work and reread the latest entry immediately before
editing it.

## Current state

- Repository: `tgilbert14/NEON-Small-Mammal-Tracker-App`
- Watched branch: `main`
- Audit baseline commit: `39dca56c69ef11188333effefd4b2d5bc28948ee`
- Product: NEON DP1.10072.001, small mammal box trapping
- Public cover: `https://tgilbert14.github.io/NEON-Small-Mammal-Tracker-App/`
- Public app: `https://019ec337-7100-317e-5052-c3bf32ffcb79.share.connect.posit.cloud/`
- Release state (checked 2026-12-05 UTC): **LIVE ON `main`; PICKER DEFECT FIXED IN REVIEW**.
  `main` is `10d2018` (PR #102, the refresh hotfix, merged 2026-12-05T01:33:47Z) on
  `1dea916` (PR #101, the audit finish refresh, merged 2026-10-28T22:00:05Z). #102
  changed CI files and one `Built` stamp in the manifest, not the app's files, so the
  live page's `ddl-build` meta is still `m-44795b276508675998dc9ab3a890838a` (the
  digest of the manifest's file list), and the live SRER stat cards equal a local run
  of `1dea916`. #102 fixed the first-week scheduled refresh's pull-plan step (run
  42376400985, 2026-11-07, failed with no issue opened); the 2026-12-05 13:17 UTC run
  is its first real test. One defect is live and fixed in PR #103 (branch
  `polish/2026-12-cleanup`, see the 2026-12-04 entry): after any earlier pick, picking
  an animal past the picker's first 1000 options empties the dossier or QC card.
- Driver disposition: accepted `CONTEXT`; central suite receipt merged with no Driver
  generation or scientific-artifact byte change

Do not replace this section with optimistic intent. Update it only from verified
evidence and keep the dated entries below.

## Required closeout fields

Every entry records starting state, changed files/classification, learned facts,
commands/environment, expected/actual results, PASS/FAIL/BLOCKED/N/A, artifacts and
hashes, invalidated evidence, failures/cleanup, residual risks, ownership/status,
Driver implication, and next action.

## Chronological evidence

### 2026-07-18 07:30 MST - pass 1 baseline and outage audit / root

- **Starting state:** clean `main` at
  `39dca56c69ef11188333effefd4b2d5bc28948ee`. No app-local instructions or durable
  handoff existed. The repository contains a stray tracked `12` output file and
  tracked editor state under `.vs/` plus `.vscode/`.
- **Objective:** establish the app-local evidence contract, characterize the public
  outage and release path, then correct the source-app/Driver trap-effort parity
  failure without publishing unverified bytes.
- **Public result (FAIL):** the direct Connect Cloud URL rendered Posit's `Startup
  Error` page after reload on 2026-07-18. The GitHub Pages cover rendered, so cover
  availability is not app availability.
- **Manifest result (FAIL):** ten tracked runtime files disagree with their
  manifest MD5 entries: `global.R`, `R/helpers.R`, `R/report_pdf.R`,
  `R/site_metadata.R`, `server.R`, `ui.R`, `www/app.js`, `www/confirm.js`,
  `www/pincards.js`, and `www/styles.css`. The manifest file list has no missing
  paths, but checksum coherence is a release blocker.
- **Workflow result (FAIL):** the refresh workflow uses moving action tags and a
  moving package snapshot, deletes all site bundles before validating their
  replacements, gives write permission to the combined build/validate/publish job,
  and pushes directly to watched `main`. The optional environment overlay is
  visible but can remain stale. The post-deploy smoke is HTTP-oriented and did not
  prevent the current semantic startup failure. Short successful scheduled gate
  runs are skips, not fresh health evidence.
- **Bundle gate result (FAIL):** `scripts/verify_bundle.R` checks only that at least
  one site bundle has rows. It does not require the expected 46-site set, exact
  manifest checksums, package provenance, or boot integrity. A partial pull could
  delete valid sites and publish a subset.
- **Scientific parity result (FAIL):** `clean_mam()` derives effort from the first
  trap-status digit independently on every row. Driver's pinned source audit found
  exact physical-event rules that require multi-capture collapse, reviewed
  double-trap summation, placeholder uncertainty, and fail-closed duplicate/key
  handling. Current source-app CPUE and exports can therefore disagree with Driver.
- **Pinned source facts:** across the Driver's 46-site input snapshot there are 376
  placeholder-coordinate rows, 392 reviewed one-trap multi-capture events, two
  reviewed double-trap events, 79 same-night repeated-tag groups at distinct
  coordinates, zero same-event repeated-tag groups, zero coordinate conflicts, ten
  tagged half-effort rows, and one untagged status-5 row. These are parity targets,
  not yet app-local test results.
- **Documentation result (FAIL):** `docs/project-status.md` is stale relative to
  the completed Connect migration and still lists old deployment concerns.
  Expert/data reviews are useful history but do not carry finding IDs with
  `OPEN/FIXED/VERIFIED` current status.
- **Export result (FAIL):** the captures export actually contains all trap-event
  rows, including empty/not-set rows, while comments call it a capture table. The
  monthly export emits `Nhat_lo` and `Nhat_hi`, but its codebook omits both.
- **Test environment:** repository/workflow/static audit and public in-app-browser
  check only. `Rscript` is unavailable in the current local environment, so no R
  helper, bundle, boot, or manifest test is claimed.
- **Classification/Driver implication:** `suite-platform` plus
  `scientific-contract` and `Driver-impacting`. Driver implication is `HOLD CURRENT
  OUTPUT`: do not alter Driver from this app until parity and pinned knowledge-package
  gates pass; its current consumer links remain context-only.
- **Changed:** added `AGENTS.md`, this handoff, and the initial
  `docs/DRIVER-KNOWLEDGE-PACKAGE.md` scaffold. No production bundle, manifest,
  workflow, app code, public state, or generated artifact changed in this baseline
  entry.
- **Residual risk:** the manifest drift is not proven to be the sole outage cause;
  public diagnostic logs are unavailable. Any code fix remains unverified until a
  matching pinned R/runtime gate runs.
- **Next action:** add the app-local physical-event effort resolver and adversarial
  fixtures; make exports/codebook event-grain-correct; then add exact manifest,
  expected-site, offline-boot, content-aware health, and restricted-publisher gates
  before regenerating or publishing anything.

### 2026-07-18 07:45 MST - source parity and fail-closed release foundation / root

- **Starting state:** continued the uncommitted pass-1 work above from clean-base
  commit `39dca56c69ef11188333effefd4b2d5bc28948ee`; no upstream, bundle,
  manifest, or public deployment was changed.
- **Objective/result:** implemented the app-side physical trap-event contract and
  converted the unsafe release path into a staged, evidence-producing candidate
  flow. This is a working-tree tranche, not a release or an outage-resolution
  claim.
- **Scientific-contract changes:** `R/helpers.R` now requires the seven raw effort
  fields, exact six status tokens, canonical A-J x 1-10 coordinates, the reviewed
  multi-capture and two exact double-trap-marker rules, row-level placeholder
  uncertainty, complete event keys, and fail-closed handling for every unreviewed
  duplicate. Capture identity is nonblank `tagID`. It emits event ID, effort,
  rule, source-row count, and effort-owner audit fields. CPUE uses `is_capture`;
  species search/MNKA uses species capture rows with the full site/month effort
  denominator instead of outcome-conditioned effort.
- **Fixture changes:** added `scripts/test_helpers.R` with exact-token, multi-capture,
  double-trap, placeholder, repeated-tag, incomplete-key, invalid-coordinate,
  invalid-marker, CPUE, and species-denominator contracts. These fixtures are
  authored but **BLOCKED / NOT EXECUTED** locally because `Rscript` is unavailable.
- **Export/docs changes:** server-side export descriptions and the generated
  codebook now identify the event/handling-row grain and include the trap-event
  audit fields plus monthly `Nhat_lo`/`Nhat_hi`. The Driver knowledge package now
  records the working-tree parity state while retaining `HOLD`.
- **Release architecture changes:** added read-only pinned CI; changed refresh to
  build all 46 sites in an empty `SMT_SITE_OUT_DIR`, require the exact site set,
  replace the ephemeral worktree copy only after that gate, run fixtures/bundle/
  manifest/offline-source checks, upload an immutable candidate, and give write
  permission only to a final job that updates a review branch/PR. Automated code
  no longer pushes refreshed bytes to watched `main`. Added a separate main-push
  semantic-health workflow that requires the app-specific ready marker and opens
  or updates an outage issue on failure.
- **Manifest/integrity changes:** exact 46-site/schema/index/loadability/file-MD5
  checks replace the partial-bundle floor. Package checks now require R 4.5.2, the
  dated jammy RSPM snapshot `2026-07-15`, all runtime roots, the explicit
  geospatial closure, CRAN provenance, and absence of `neonUtilities`/`arrow`.
  `write_manifest.R` now writes that dated snapshot instead of `latest`. The
  committed manifest was intentionally not hand-regenerated and remains a known
  blocker until pinned CI produces and verifies a candidate.
- **Health changes:** `ui.R` emits
  `ddl-app-ready=small-mammal-tracker-v1`; `post_deploy_smoke.sh` downloads the
  response body, rejects common Posit startup/error language, and requires that
  marker for the app endpoint rather than trusting HTTP 200 alone.
- **Static verification (PASS):** Ruby parsed `.github/workflows/ci.yml`,
  `refresh-data.yml`, and `post-deploy.yml`; `bash -n` parsed
  `scripts/post_deploy_smoke.sh`; `git diff --check` passed. The pinned official
  action commits used are checkout `de0fac2...`, r-lib/actions `d3c5be...`,
  upload-artifact `043fb46...`, and download-artifact `3e5f45b...`.
- **Runtime verification (BLOCKED):** there is no local R, Docker, or Podman
  runtime. No helper, raw-bundle parity, manifest regeneration, offline app boot,
  Shiny interaction, or Connect build test is claimed. Public app state remains
  the previously observed Posit `Startup Error`; semantic smoke has not been run
  against a restored deployment.
- **Changed/classification:** modified `.github/workflows/refresh-data.yml`,
  `R/helpers.R`, `scripts/build_search_index.R`, `scripts/post_deploy_smoke.sh`,
  `scripts/refresh_data.R`, `scripts/verify_bundle.R`, `scripts/write_manifest.R`,
  `server.R`, and `ui.R`; added `.github/workflows/ci.yml`,
  `.github/workflows/post-deploy.yml`, `AGENTS.md`, this handoff,
  `docs/DRIVER-KNOWLEDGE-PACKAGE.md`, and `scripts/test_helpers.R`.
  Classification is `app-local`, `suite-platform`, `scientific-contract`, and
  `Driver-impacting`.
- **Failures/cleanup:** the first local Ruby command used an unsupported
  `YAML.load_file(..., aliases:)` keyword on system Ruby 2.6; reran with
  `YAML.safe_load` successfully. The required publish preflight then found the
  saved `tgilbert14` GitHub CLI token invalid; no branch, commit, push, PR, or
  workflow run was created. No temporary artifact or partial production data was
  created. No tracked bundle/index/manifest bytes were modified.
- **Ownership/status:** all listed changes are current-session work owned by
  `root`; they are uncommitted and unpublished. The pass remains **IN PROGRESS / P0
  OUTAGE / RELEASE UNSAFE**.
- **Driver implication:** `HOLD CURRENT OUTPUT`. The source definition now mirrors
  Driver in code, but Driver inputs/claims must not change until pinned fixture and
  46-site parity evidence pass and the knowledge package is promoted from draft.
- **Residual risks:** workflow syntax has not yet been accepted by GitHub Actions;
  package-version availability/build compatibility on Connect remains unproven;
  the current public outage cause is not isolated; `docs/project-status.md` and
  finding-state documentation are still stale; UI funnels, accessibility, mobile,
  cover imagery, and visual retheme remain for the product pass after release
  restoration.
- **Next action:** reauthenticate with `gh auth login -h github.com`, publish this
  tranche to a non-watched review branch, let pinned PR CI produce the manifest/
  runtime evidence, address failures without merging, then restore and semantically
  verify production before completing the product/UI pass or reintegrating any
  metric into Driver.

### 2026-07-18 08:19 MST - draft PR and first pinned CI result / root

- **Starting/published review state:** macOS-keyring authentication passed outside
  the sandbox. Created branch `agent/small-mammal-release-foundation`, committed the
  exact 15-file pass-1 scope as
  `5a0aa46f972c16f608e0ff08ff138182a1709688`, pushed only that non-watched branch,
  and opened draft PR #73. Watched `main`, production data, manifest, refresh, and
  Connect deployment remain untouched.
- **PR creation path:** the GitHub connector returned `403 Resource not accessible
  by integration`; the authenticated `gh pr create` fallback opened
  `https://github.com/tgilbert14/NEON-Small-Mammal-Tracker-App/pull/73` as a draft.
  The local publish-body file is outside this repository and is not a release
  artifact.
- **Static pre-push result (PASS):** Ruby 2.6 `YAML.safe_load` parsed all three
  workflows, `bash -n scripts/post_deploy_smoke.sh` passed, and staged
  `git diff --check` passed after removing two Markdown trailing-space markers and
  one extra EOF blank line. No R result is included in this PASS.
- **Pinned CI result (FAIL):** Actions run `29649574212`, job `88093462881`, on
  exact head `5a0aa46f...` passed checkout and R 4.5.2 setup, then failed the
  dependency-install step. All later source, helper, manifest, bundle, offline-boot,
  artifact, and committed-match steps were skipped and remain untested.
- **Observed root cause:** setup-r-dependencies resolved and source-built
  `terra 1.9-34` even though the later manifest policy expects `terra 1.8-50`.
  Terra 1.9-34 called the three-argument `GDALMDArray::AsClassicDataset`, but the
  pinned Ubuntu 22.04 runner exposes GDAL 3.4.1's two-argument API; compilation
  stopped in `gdal_multidimensional.cpp`. This proves the dated repository alone
  does not install the declared known-good geospatial closure, and the current
  manifest writer's post-hoc version rewrite is not adequate package provenance.
- **Focused proposed fix (approval pending):** install the declared geospatial
  closure as actual version-pinned CRAN package sources in both CI and refresh,
  stop mutating package versions/RemoteSha after manifest generation, and retain
  fail-closed checks that the installed versions and dated repository metadata
  match policy. Rerun PR CI before touching any later gate or production.
- **Classification/Driver implication:** `suite-platform` and
  `scientific-contract`; Driver implication remains `HOLD CURRENT OUTPUT` with no
  Driver byte change.
- **Failures/cleanup/ownership:** the bundled CI-inspection script first failed
  because `python` is absent; rerunning it with available `python3` retrieved the
  exact log. The completed watch process was closed. Repository worktree now has
  only this required handoff update beyond pushed head `5a0aa46`; no generated
  data, manifest, cache, lock, stage, backup, or production state changed.
- **Residual risk:** the exact archive/reference syntax and full closure still need
  a green pinned run; helper/R syntax, raw 46-site parity, manifest semantics,
  offline boot, UI, and public health remain unverified. The app remains a P0
  outage and PR #73 must stay draft/unmerged.
- **Next action:** after explicit approval, pin the real geospatial install inputs,
  remove post-hoc manifest version mutation, statically verify, commit/push the
  focused fix plus this handoff, and inspect the next PR run without weakening any
  downstream gate.

### 2026-07-18 09:28 MST - real closure passes; isolated helper pipe fails

- **Approved/published fix:** explicit approval was received. Commit
  `1bd1e24b088ebf8b7a953b9f4afb5bddbaccf850` installs the declared geospatial
  versions from exact CRAN source URLs in both CI and refresh, removes post-hoc
  manifest platform/version/RemoteSha mutation, and retains fail-closed checks of
  generated manifest truth. It was pushed only to draft PR #73; `main`, production,
  the watched refresh path, and the user's separate idea branch remain untouched.
- **Pinned CI evidence (partial PASS / terminal FAIL):** Actions run
  `29650640599`, job `88096273438`, on exact head `1bd1e24...` completed the full
  native dependency build in 16m40s. Dependency installation, pinned R 4.5.2,
  deterministic Haswell/single-thread OpenBLAS, complete R/JS/shell parsing, and
  scientific helper contracts 01-10 passed. This closes the prior terra/GDAL
  compile failure. Manifest generation, bundle/index/checksum verification,
  offline app source, artifact upload, and committed-match remained skipped.
- **Observed next root cause:** `scripts/test_helpers.R` intentionally sources
  `R/helpers.R` without `global.R`. `mnka_series()` then reached an unqualified
  `%>%` and failed because the pipe existed only as an ambient effect of
  `global.R` attaching dplyr. Production startup attaches dplyr first, but the
  analytical module was not independently sourceable as its fixture contract
  requires.
- **Approved focused repair:** bind `%>%` explicitly from the already-declared
  dplyr dependency at the top of `R/helpers.R`; do not weaken the isolated fixture
  by attaching packages in the test. The user approved completing the whole app,
  including continued release/science gates followed by product/UI work.
- **Classification/Driver implication:** `app-local` and `scientific-contract`;
  Driver implication remains `HOLD CURRENT OUTPUT`. This binding has no intended
  metric-semantic change and no Driver bytes change.
- **Cleanup/residual risk:** the completed watcher exited normally on the failed
  check and the bundled inspector retrieved the exact log. No data, manifest,
  cache, lock, artifact, or deployment state changed. The rest of the fixture and
  every later CI gate remain unverified until the next exact-head run.
- **Next action:** statically verify the explicit pipe binding, commit/push it plus
  this evidence to the existing draft branch, and watch CI through the remaining
  gates without relaxing their contracts.

### 2026-07-18 09:47 MST - all helper contracts pass; repository-lane gate next

- **Published repair:** commit
  `587b15747f322ea4b161ee954e63b0b4fa9a1b77` explicitly binds the dplyr pipe in
  `R/helpers.R` and was pushed only to draft PR #73.
- **Pinned CI evidence (partial PASS / terminal FAIL):** Actions run
  `29652072343`, job `88099991390`, on exact head `587b157...` rebuilt the native
  closure, passed R 4.5.2, deterministic OpenBLAS, complete source/static parsing,
  and **all 11 scientific helper contracts**. It then generated a 91-package
  manifest candidate before the repository-provenance gate stopped the run.
  Bundle/index/checksum verification, offline source, artifact upload, and
  committed-match remained skipped.
- **Observed root cause:** exact `url::` CRAN tarball installs truthfully record
  top-level manifest `Repository: CRAN`, while ordinary dependencies record the
  dated Posit snapshot URL. The gate required one repository string for all 91
  packages and therefore rejected the honest two-lane result
  (`[dated snapshot, CRAN]`). This is a gate-model bug, not package drift.
- **Focused repair:** retain exact version checks for all eight geospatial pins;
  require `CRAN` only for those eight URL-installed packages; require the dated
  Posit snapshot for every other package; reject blank, crossed, or third
  repository values. Do not rewrite repository provenance after generation.
- **Classification/Driver implication:** `suite-platform`; Driver implication
  remains `HOLD CURRENT OUTPUT`. No metric or Driver byte changes.
- **Cleanup/residual risk:** no generated manifest candidate was uploaded because
  the gate failed before the artifact step. No data, cache, lock, branch, main,
  deployment, or separate idea-branch state changed. Exact manifest semantics,
  bundle parity, offline source, and public restoration remain unverified.
- **Next action:** statically verify and push the repository-lane gate, then rerun
  the same draft CI through the first still-unreached bundle/offline gates.

### 2026-07-18 10:08 MST - exact bundle passes; downstream provenance gate aligned

- **Published input:** commit `e02361c2a6e19d0cf822a1730f93928791056be0`
  implemented the honest two-lane manifest writer gate and was pushed only to draft
  PR #73. It did not touch `main`, Connect, production data, or the user's separate
  idea branch.
- **Pinned CI evidence (partial PASS / terminal FAIL):** Actions run
  `29652716146`, job `88101660852`, passed the actual source-built eight-package
  geospatial closure, pinned R 4.5.2, deterministic Haswell/single-thread OpenBLAS,
  complete R/JS/shell parsing, all 11 scientific helper contracts, and manifest
  generation. The exact bundle gate loaded all **46/46** expected sites with rows
  and required effort schema; `site_index.rds` passed with 46 rows and both
  `search_index.rds` and `species_ranges.rds` passed with 604 rows. The generated
  manifest listed 117 runtime files.
- **Observed next root cause:** `scripts/verify_bundle.R`, downstream of the corrected
  writer, still demanded the dated Posit snapshot for every package. It therefore
  rejected the same eight exact-URL packages whose truthful `Repository: CRAN`
  provenance the writer had just accepted. This is a duplicated-policy mismatch,
  not package, site, schema, checksum, or scientific drift.
- **Focused repair:** the bundle gate now requires `CRAN` for exactly the eight
  pinned geospatial packages and the dated snapshot for every ordinary package,
  while retaining package-name, nonblank-version, `Source: CRAN`, exact pin, R,
  runtime-root, forbidden-package, file-existence, and MD5 checks. No manifest field
  is rewritten to satisfy the validator.
- **Product/UI/documentation pass:** the previously blank 849-byte social image was
  replaced with a reviewed 1200x630 desert-night habitat card, retaining its
  1774x887 source as `docs/og-habitat-v2.png`. The landing page no longer turns an
  opaque no-CORS pre-warm response into a false “ready” status and now has explicit
  keyboard focus rings. README, deploy, project-status, data-takeaway, agent-context,
  and playbook authority now state the verified outage and restricted review-merge
  release contract. The in-app About panel now links all nine companions in the
  ten-app suite and describes bundle-only production plus reviewed monthly updates.
- **Visual verification (PASS, cover only):** the revised Pages source rendered in
  the in-app browser at desktop width with no horizontal overflow or console errors;
  title, social meta, launch/repository links, and neutral cold-start copy matched
  source. The browser runtime did not honor attempted mobile viewport overrides, so
  no visual mobile PASS is claimed. Static CSS retains responsive, reduced-motion,
  keyboard, and 44px link-target contracts. The public Connect endpoint remains the
  previously verified `Startup Error` because this draft has not been merged.
- **Local verification:** `git diff --check`, shell syntax, image dimensions, and
  the local browser checks passed. There is still no local R, Docker, or Podman; all
  R parse/helper/bundle/offline claims come only from the cited pinned GitHub job.
- **Classification/Driver implication:** `app-local`, `suite-platform`,
  `scientific-contract`, `product/UI`, and `Driver-impacting`. Driver remains `HOLD`
  until the committed validator-generated manifest matches and an exact-head offline
  source passes; production health remains a separate post-merge requirement.
- **Next action:** commit/push this coherent validator + product tranche, let pinned
  CI reach offline source and upload its exact manifest candidate, commit only that
  artifact, then require one green exact-head PR run. Do not merge or claim the
  outage restored without explicit production authority and semantic smoke.

### 2026-07-18 10:25 MST - URL-origin provenance made exact and diagnosable

- **Published input:** product/provenance commit
  `c92158716953f9f1a8d5d329d0d6f95fd8e966bc` was pushed only to draft PR #73.
  GitHub evaluated its pull-request merge revision
  `7b0df673ee2d82510b06530bc3c53dfef57dbbfa` against unchanged `main`.
- **Pinned CI evidence (partial PASS / terminal FAIL):** Actions run
  `29653368059`, job `88103373049`, passed the source-built geospatial closure,
  R 4.5.2, loaded OpenBLAS 0.3.20 Haswell/one thread, complete R/JS/shell parsing
  (including the revised About panel and cover fallback), all 11 helper contracts,
  and 91-package/117-file manifest generation. The bundle gate again loaded 46/46
  sites with rows and effort schema plus the 46/604/604 index rows. It failed only
  the broad package-provenance predicate for the eight URL-installed packages;
  offline source, validated artifact upload, and committed match remained skipped.
- **Observed root cause:** repository-lane alignment was necessary but insufficient.
  The verifier still required the ordinary `Source: CRAN` tuple for URL-origin
  packages. Official rsconnect source confirms URL-installed records are a distinct
  reproducible source type. This is the same eight-record model mismatch, not data,
  package-version, checksum, or scientific drift.
- **Focused repair:** both writer and bundle gates now require, for each of the eight
  packages, the exact installed version, symbolic `Repository: CRAN`, a recognized
  CRAN/URL source record, `RemoteType: url`, and the exact declared CRAN tarball URL.
  Ordinary packages remain strictly `Source: CRAN` on the dated Posit snapshot. CI
  now retains an explicitly **UNVALIDATED**, one-day diagnostic manifest after a
  failed downstream gate so future provenance failures can be inspected without
  repository write access or gate relaxation.
- **Additional release/docs hardening:** refresh runs are serialized; review-branch
  replacement uses an explicit remote-head lease; recovered semantic health closes
  the matching outage issue; stale direct-redeploy wording was removed from the
  refresh script, README, data-bundling pattern, smoke comments, and finding ledger.
  These changes do not alter runtime manifest contents beyond the still-pending
  validator artifact.
- **Driver implication:** `HOLD CURRENT OUTPUT`; no Driver artifact change. The
  source-app definition now remains aligned with Driver's physical-event resolver,
  but package promotion waits for offline source, exact committed manifest, merge,
  and semantic public health.
- **Observed diagnostic result:** exact-head run `29654014025` (branch head
  `a700ae0587c765ad8672f49049a781e8a303f745`, pull-request merge revision
  `eadd5cf7f1f52fb32925f049baaef2a448ae9bee`) again passed dependency installation,
  deterministic OpenBLAS, complete parsing, and all 11 helper contracts. Its writer
  then rejected the still-assumed `RemoteUrl` shape. The one-day UNVALIDATED artifact
  showed the authoritative installed tuple for every geospatial pin:
  `Source: URL`, `Repository: CRAN`, `RemoteType: url`, and
  `RemotePkgRef: url::<exact tarball URL>`. No diagnostic bytes were promoted.
- **Focused correction:** writer and verifier now require that observed four-field
  tuple exactly, including the `url::` prefix and full declared tarball URL; ordinary
  packages remain `Source: CRAN` on the dated snapshot lane.
- **Next action:** statically verify this observed-shape correction, push it to the
  existing draft branch, and require the next pinned run to pass bundle/offline gates
  before its validated manifest artifact can be considered for promotion.

### 2026-07-18 11:04 MST - validated runtime manifest promoted exactly

- **Published input:** observed-provenance commit
  `ebf833937dbf19a864e4d2e1f2500ca298409895` was pushed only to draft PR #73.
  GitHub evaluated pull-request merge revision
  `45b5c82640a20b8c181b6b60949e20ebbeb9c5b0` in Actions run `29654547344`, job
  `88106432853`.
- **Pinned evidence (candidate PASS / equality FAIL):** R 4.5.2 and the complete exact
  geospatial source closure installed; OpenBLAS loaded as Haswell/one thread; all R,
  JavaScript, and shell source parsed; all 11 helper contracts passed; the writer
  emitted 91 packages and 117 files; bundle verification loaded all 46/46 expected
  sites with rows and effort schema plus exact 46/604/604 index rows; package origins,
  file checksums, and complete offline app source passed.
- **Designed terminal gate:** the validated candidate uploaded successfully, and only
  then did the final committed-manifest equality check fail against the obsolete
  repository manifest. Generated data remained unchanged.
- **Promoted artifact:** only validated artifact
  `small-mammal-manifest-45b5c82640a20b8c181b6b60949e20ebbeb9c5b0`
  was copied byte-for-byte to `manifest.json`; SHA-256
  `3fba04eb885b3cb6a9437b8c8b25ade25d44d47f6dcb50add025e754a6de04d7`.
  Independent inspection confirmed R 4.5.2, 91 packages, 117 files, exact source
  tuples/versions for all eight URL pins, and every app-file checksum against this
  checkout. The earlier UNVALIDATED diagnostic was not promoted.
- **Knowledge disposition:** the app-local Driver package is now explicit: `CONTEXT`,
  no current Driver byte change; physical-event parity is closed, mixed-community
  CPUE remains a qualified within-site index, and current-source site/year join parity
  remains `UNKNOWN / HELD` until suite synthesis.
- **Next action:** commit the exact manifest and knowledge package, obtain one green
  exact-head PR run, then merge intentionally and require semantic public health before
  the production receipt can be promoted to the central suite ledger.

### 2026-07-18 11:26 MST - source-build clock noise canonicalized

- **Published input:** exact-manifest commit
  `1066cd30d486e03c4ffd6f220b2ba0195246476c` was pushed only to draft PR #73.
  Actions run `29655286162`, job `88108361222`, evaluated that immutable head.
- **Pinned evidence (substantive PASS / byte equality FAIL):** the run passed the same
  R 4.5.2/package installation, deterministic OpenBLAS, complete parse, 11 helper,
  package provenance, 46-site/schema/index/checksum, and offline-source ladder. The
  final diff contained exactly eight changes: each exact URL-built package's DESCRIPTION
  `Built` field recorded the new source-compilation wall clock. Versions, origins,
  repositories, remote refs/etags, R/platform, app checksums, data, and indexes matched.
- **Root cause:** `Built` is emitted from local source-compilation time, not package
  identity or an install input. Requiring that timestamp to match makes a fresh source
  build inherently non-reproducible.
- **Focused correction:** `scripts/write_manifest.R` now removes only `description.Built`
  for the named eight-package URL closure, then gates its absence alongside exact
  version/source/repository/remote-type/ref. `scripts/verify_bundle.R` independently
  requires the same. Ordinary snapshot-package records are untouched.
- **Canonical release candidate:** R 4.5.2, 91 packages, 117 files; SHA-256
  `395fc36faa11f408a3ef4483f6c6ff2da13c09ab1f5d2498f2744bddbee0606c`.
  Independent JSON/file-checksum inspection passed with all eight clock fields absent.
- **Driver/suite learning:** promote deterministic removal of non-semantic build clocks
  to later app/subagent release briefs, but never remove identity, origin, platform,
  compatibility, or checksum evidence.
- **Next action:** statically verify and push this exact canonicalization, then require
  one green exact-head run before readying PR #73.

### 2026-07-18 15:08 MST - production exposed a manifest network-contract gap

- **Merged evidence:** PR #73 merged as
  `6df138c316a1dc71ac9ee3960120c7716a53e92d`. Exact-head run `29655948807`
  and merge run `29656583272` both passed the complete pinned validator ladder.
- **Semantic evidence (FAIL):** post-deploy run `29656583275` correctly opened outage
  issue #74 after the public endpoint continued to serve `Startup Error`. Signed-in
  Connect inspection showed the content was still on July 8 commit `39dca56`; an
  authorized republish fetched exact merged commit `6df138c` and then failed dependency
  resolution with `Get "CRAN/src/contrib/Archive/wk/wk_0.9.5.tar.gz": unsupported
  protocol scheme ""`.
- **Root cause:** the installed package DESCRIPTION truthfully labels its repository
  `CRAN`, but Connect treats the manifest package's top-level `Repository` value as a
  network location. The validator proved package identity and origin but did not prove
  that this field was a usable absolute URL. The result was reproducible in production;
  it is not a data, application-runtime, R-version, or package-version failure.
- **Focused correction:** canonicalization now changes only the eight exact URL
  packages' top-level deployable lane to `Source: CRAN` and repository location to
  `https://cran.r-project.org`; each exact installation tarball remains hard-gated in
  `RemotePkgRef`, and DESCRIPTION's own provenance is preserved. This matches the last
  healthy Connect manifest shape for the same package versions and lets Connect choose
  current versus archive paths correctly. Writer and independent verifier both require
  that deployable shape.
  Canonical manifest SHA-256 is
  `e619343d1d6404f52260481ec611ccbd1c9f5cd349657c0799f6d535a7bc0b11`.
- **Learning promoted:** release validation must distinguish installed-record truth
  from the deployment platform's network contract. Future app/subagent briefs must
  require absolute manifest repository URLs and a real Connect dependency-resolution
  receipt before a package strategy becomes suite-standard.
- **Next action:** require an exact-head green run for this focused correction, merge
  through review, republish the resulting `main`, and rerun semantic health. Do not
  close issue #74 or promote the production receipt until the public app exposes its
  semantic ready marker.

### 2026-07-18 15:13 MST - production restored; final console contract follow-up

- **Merged/runtime evidence:** corrective PR #75 passed Actions run `29662807227`,
  job `88128209497`, on exact head
  `ff55d6bccdbb7f2c11d5c2bea8b066ae818515f6` and merged to `main` as
  `9f86b13e65d333b1f911a880ab987b5b37f48a72`. Connect republished that exact
  commit at 15:08 MST. The public app exposed
  `ddl-app-ready=small-mammal-tracker-v1`, and the JORN exploration funnel loaded
  6,093 captures, 2,252 individuals, 21 species, 31,584 reviewed trap-nights, and
  the complete Overview navigation without a Startup Error.
- **Pages evidence:** the public cover rendered the expected Small Mammal title,
  live/repository controls, all nine companion links, exact 46-site/145-species
  framing, and the reviewed `og-image.png` social reference.
- **Final browser finding:** the console contained one first-party Shiny 1.14 error,
  `handler must be a function that takes one argument.` Four no-payload custom
  handlers used zero-argument functions. This can make counter, loading-overlay,
  map-refit, and QC-reveal registration brittle even though the tested JORN flow
  succeeded. Five bootstrap-datepicker language deprecation warnings are upstream
  dependency noise, not application failures.
- **Focused repair:** every one of the six custom message handlers now accepts
  exactly one payload argument. A new static contract enumerates all six handlers
  across `app.js` and `pincards.js`, fails on zero/multiple parameters or inventory
  drift, and runs in CI after JavaScript parsing.
- **Artifact boundary:** `app.js` and `pincards.js` are manifest-tracked runtime
  files, so this follow-up must obtain and promote a fresh validator-generated
  manifest before merge. No hand-authored manifest checksum is allowed.
- **Validated artifact:** PR #76 run `29663094833`, job `88128953998`, passed the
  handler inventory, complete pinned dependency/runtime/science/bundle/checksum and
  offline ladder, uploaded validated artifact
  `small-mammal-manifest-254517e3b071d71a947638a6f7f4beebe11cb1a8`, and stopped
  only at designed committed-manifest equality. The candidate differs from the
  previous manifest only in exact MD5 values for `www/app.js` and
  `www/pincards.js`; SHA-256
  `f6c4a5ff74053b95e22fac7394f1930d2fe2329663737031b1c32f7a1f70bc54`.
- **Next action:** publish the focused console-contract branch, promote only its
  validated manifest artifact, require an exact-head green run, merge, republish,
  and repeat semantic marker, interaction, and first-party-console verification.

### 2026-07-18 15:27 MST - pass 1 production closeout / root

- **Changed/classification:** merged fully green PR #76 into `main` as
  `1615ab4e74fd16a2698de8431acb862d6cc4cebf`, deleted the remote release branch,
  republished that exact revision in Connect, and completed final browser/runtime
  QA. This closeout is `app-local`, `suite-platform`, `scientific-contract`,
  `product/UI`, and `Driver-impacting`; the Driver artifact decision remains
  **NONE / HOLD CURRENT BYTES** with learning disposition **CONTEXT**.
- **Pinned evidence:** exact-head run `29663236510`, job `88129323716`, and final
  main run `29663335706`, job `88129588478`, passed R 4.5.2, the exact eight-package
  source closure, Haswell/one-thread OpenBLAS, complete parse, six-handler arity,
  all 11 scientific fixtures, exact 46-site/schema/index/checksum gates, offline
  source, and committed manifest/data equality. Final manifest SHA-256 is
  `f6c4a5ff74053b95e22fac7394f1930d2fe2329663737031b1c32f7a1f70bc54`.
- **Publication evidence:** Connect **Last deployed** reports commit `1615ab4` at
  15:23 MST. Semantic run `29663335708`, job `88129588525`, and Pages run
  `29663335341` passed on that merge. Outage issue #74 is closed.
- **Public browser result:** a fresh public session exposed
  `ddl-app-ready=small-mammal-tracker-v1`, restored saved JORN state, and rendered
  6,093 captures, 2,252 individuals, 21 species, 31,584 reviewed trap-nights, the
  Overview, and all ten app tabs without Startup Error. The first-party handler
  error is gone; the only warning/error-level entries were five upstream
  bootstrap-datepicker language deprecations. Pages rendered the reviewed Small
  Mammal cover, launch/repository controls, all nine companion links, exact
  46-site/145-species framing, and `og-image.png` metadata.
- **Expected versus actual:** expected the final PR head, merge, manifest, deployed
  revision, semantic marker, interaction output, console, and Pages cover to agree;
  actual matched.
- **Evidence invalidated:** every earlier `release candidate`, `draft PR`, `outage`,
  `republish pending`, and `first-party console error pending` statement is
  superseded. Historical failures remain factual diagnostics.
- **Artifacts/non-impact:** no Driver generation or scientific artifact changed.
  Small Mammal bundled data and all derived indexes reproduced exactly. The separate
  idea branch remained untouched.
- **Residual risk:** visual mobile QA remains unclaimed because the browser harness
  did not expose a reliable viewport override; static responsive, reduced-motion,
  focus, and touch-target contracts passed. Five upstream datepicker deprecations
  remain non-blocking. Exact current-source Driver site/year join parity remains
  held for the later suite synthesis.
- **Next action:** publish this documentation-only app closeout, then vendor its
  exact `CONTEXT` receipt into the Driver suite ledger/playbook with Driver artifact
  hashes unchanged. Do not begin Phenology before that Driver documentation merge.

### 2026-07-18 16:23 MST - habitat-led cover V3 release candidate / root

- **Starting state:** clean synchronized `main` at
  `957e56cc3af15d62387bfefbd37ee31623ae682b`; production runtime remains the
  verified `1615ab4e74fd16a2698de8431acb862d6cc4cebf`. The central Driver `CONTEXT`
  receipt is already merged, so this tranche does not block or alter Driver bytes.
- **Changed/classification:** this `product/UI`, `suite-platform`, documentation-only
  candidate completely replaces the visible Pages experience. It adds a full-bleed
  habitat journey, a dedicated portrait mobile composition, one outcome-led H1,
  explicit can/cannot claims, dated data and runtime facts, method-denominator
  guidance, grouped suite navigation, current-product state, and a purpose-built
  1200×630 social card. All three live-app controls open safely in a new tab.
- **Evidence/claims:** visible cover facts remain pinned to 46 sites, 93,169 tagged
  individuals, 145 represented species, 2013–2024 bundled vintage, 178,216
  capture/handling rows, NEON `DP1.10072.001`, R 4.5.2, runtime `1615ab4`, and
  Driver disposition `CONTEXT`. CPUE, abundance, richness, detection, and causation
  limits are stated rather than implied.
- **Asset provenance:** `docs/IMAGE-PROVENANCE.md` identifies every AI-illustrated
  asset as non-documentary. Delivery SHA-256 values are desktop habitat
  `28f78aaf2b02c1907a1ea2762c8b5a7068d50c718aa09d2ffa422a2c9c5294dc`,
  portrait mobile JPEG
  `14e447c12b60f1b1adf0e2cfe3985ad25e310ae0fdeddc3428f08b86a083b410`,
  and exact 1200×630 social card
  `d089443e74cedb2d8b9f1f02dde6bd4c5358a7d05c94ec66a9124ca79bdad0bd`.
- **Local gates (PASS):** `node --check scripts/check_cover.mjs`,
  `node scripts/check_cover.mjs`, and `git diff --check` pass. The new CI contract
  enforces one main/H1, skip/navigation names, dated facts, can/cannot language,
  canonical/social metadata and dimensions, safe suite registry, no insecure
  source links, no unsolicited `fetch`, unique IDs, and both responsive assets.
- **Browser QA (PASS):** the in-app browser rendered the local cover at desktop,
  390×844, and the 320px reflow boundary. DOM reads confirmed one H1/main/current
  marker, no horizontal overflow at 390px or 320px, 44px minimum mobile launch
  control and 57px primary actions, correct `_blank`/`noopener` controls, and no
  warning/error console entries. Review found and fixed the prior 42px nav target
  and a forced `min-width: 320px` that clipped the scrollbar-adjusted 320px layout.
  Reduced-motion and increased-contrast alternatives remain explicit CSS contracts.
- **Published validator (PASS):** draft PR #78 evaluated exact candidate
  `4d7c8b0c58b16479918d858fc6afeed6e3337e8e` in Actions run `29665245800`,
  job `88134486578`. In 2m04s the job passed pinned R 4.5.2 dependency
  installation, deterministic OpenBLAS, source parsing, the new cover and existing
  message-handler contracts, all scientific fixtures, manifest regeneration,
  exact bundle/index/file checksums, complete offline source, validated-manifest
  upload, and committed manifest/data equality. This evidence-only handoff edit
  now requires one final exact-head rerun before merge.
- **Expected versus actual:** expected the cover to explain the app before listing
  features, preserve measurement boundaries, keep Driver as integrator, and reflow
  without cropping; local and first published validator actuals match. Public Pages
  and final evidence-pinned-head CI are **PENDING**, so this entry is not a
  publication claim.
- **Artifacts/non-impact:** no Shiny runtime file, bundled datum, `manifest.json`,
  scientific helper, Connect deployment, or Driver artifact changes. Connect does
  not need republishing for this Pages-only release.
- **Next action:** commit this immutable validator receipt to draft PR #78, require
  one green exact evidence-pinned head, merge intentionally, verify the public Pages
  cover and metadata at desktop/mobile widths, then append the publication closeout
  before beginning the Plant Phenology pass.

### 2026-07-18 16:38 MST - cover V3 publication closeout / root

- **Changed/classification:** PR #78 merged the two-commit Pages release to `main`
  as `2492056ee62f21b5581de69d6da6d46f2fd37b34`. This is `product/UI` and
  `suite-platform`; Driver implication is **NONE / HOLD CURRENT BYTES** and the
  existing learning disposition remains accepted `CONTEXT`.
- **Pinned PR evidence (PASS):** final evidence-pinned head
  `506c4513d815adb584ed2f4740900d4e994bd5ce` passed run `29665334021`, job
  `88134713870`, in 2m08s after the earlier design-head pass. The exact final head
  therefore passed the complete pinned R, OpenBLAS, parse/static, scientific,
  bundle/index/checksum, offline-source, validated-manifest, and manifest/data
  equality ladder before merge.
- **Post-merge evidence (PASS):** main validator run `29665434677`, job
  `88134964949`, passed in 1m45s. Semantic production run `29665434664`, job
  `88134965010`, passed in 52s. Pages run `29665434190` passed build job
  `88134966473`, report job `88134997115`, and deploy job `88134997089` in 41s;
  the published Pages artifact digest is
  `61a841fc7986304648e995ea56f50d06cefa2c233d4cba14e60a6e4e30e74243`.
- **Public browser result (PASS):** the live Pages URL rendered the full habitat-led
  desktop composition and the 390px portrait source `hero-mobile-v1.jpg`, one H1,
  the current-suite marker, production receipt, and all companion groups. At 390px
  the DOM reported client/scroll width 375/375, no horizontal overflow, 44px nav
  launch and 57px primary actions, and no warning/error console entries. Desktop
  and mobile both loaded their declared image sources without asset failures.
- **Expected versus actual:** expected PR head, merge SHA, main validator, semantic
  health, Pages artifact, desktop layout, mobile source selection, responsive
  geometry, and metadata to agree; actual matched. The prior mobile-QA and cover-
  publication residuals are superseded.
- **Artifacts/non-impact:** the Shiny runtime, bundled data, manifest SHA-256
  `f6c4a5ff74053b95e22fac7394f1930d2fe2329663737031b1c32f7a1f70bc54`,
  Connect deployment `1615ab4`, and Driver generation/scientific artifacts did not
  change. No Connect republish was needed or performed.
- **Residual risk:** GitHub's platform-owned Pages workflow reports a non-blocking
  Node.js 20 deprecation warning for its internal `actions/checkout@v4` and
  `actions/upload-artifact@v4`; the deploy succeeds and repository-authored pinned
  validation actions are already current. Five upstream runtime datepicker
  deprecations and the held current-source Driver join remain unchanged.
- **Next action:** publish this documentation-only closeout, delete the merged cover
  branches after the final green main receipt, then begin Plant Phenology from its
  clean pinned baseline while carrying forward the responsive-asset, image-
  provenance, semantic-cover, and evidence-pinned release contracts.

### 2026-07-18 18:06 MST - documentary cover V4 release candidate / root

- **Starting state:** clean synchronized `main` at
  `56de0436e7846154b5109aadd45703f420509842`; production runtime and Connect
  deployment remain the verified
  `1615ab4e74fd16a2698de8431acb862d6cc4cebf`.
- **Changed/classification:** this `product/UI`, `suite-platform`, Pages-only
  candidate replaces the rejected generated-habitat pitch with a documentary,
  question-led product story. The first viewport now gives the Sherman trap and
  animal equal billing with one promise (“One trap night. A whole population
  story.”), then offers three real tasks: follow a returning animal, test a supported
  population signal, or explore the nocturnal community. Repetitive feature prose
  was removed; the field logic, scientific boundary, release receipt, and suite
  continuation now each use a distinct editorial rhythm.
- **Documentary provenance:** the hero/evidence source is Cheryl Brehme's USGS
  “Pacific pocket mouse in Sherman trap,” public domain, stored unmodified at
  4000×3000 with SHA-256
  `b678af26331a98747eba64c382f1ee7e2e1f7c1f77baecbd81dd46622a9e950a`.
  The visible cover states that it is real field equipment, credits the source,
  and does not present the photograph as a NEON observation. The project-owned
  HTML/CSS social source renders the same documentary asset at exact 1200×630;
  delivery JPEG SHA-256 is
  `b36c62094270bf1598f38c6162ea6fda1b5c607f513a3faeea4ed62819fdf19a`.
- **Claims and evidence:** visible facts remain pinned to 46 sites, 178,216 reviewed
  capture/handling rows, 93,169 tagged individuals, 145 species, 2013–2024, and
  NEON `DP1.10072.001`. CPUE remains a within-site catch-per-effort index, MNKA a
  conservative floor, and N-hat a gated estimate. CAN/CANNOT claims and the dated
  July 18, 2026 production receipt remain present without dominating the pitch.
- **Local gates (PASS):** `node --check scripts/check_cover.mjs`,
  `node scripts/check_cover.mjs`, and `git diff --check` pass. The contract now pins
  the documentary and social-card hashes and dimensions, requires the promise and
  three question-led entries, all nine suite destinations, six safe purposeful app
  controls, claim boundaries, verified facts, social metadata, visible credit,
  unique IDs, and no insecure source, generated V3 hero reference, or unsolicited
  prewarm.
- **Browser QA (PASS):** local desktop and 390×844 review loaded both 4000×3000
  documentary image instances, one H1/main/current marker, six `_blank`/`noopener`
  app controls, and no horizontal overflow. At 390px the launch control is 44px,
  the primary action 50px, and question targets 172–197px. A separate 320×800 pass
  found a 39px navigation overflow, collapsed the brand wordmark below 360px, and
  then passed exact 305/305 client/scroll widths while retaining the 44px launch
  target.
- **Reusable suite learning:** the app-local Driver package now records documentary
  media, persuasion-first information architecture, question-to-task mapping,
  product-specific visual theses, progressive evidence receipts, and 320px QA as
  defaults for later companions. Driver disposition remains **CONTEXT / HOLD
  CURRENT OUTPUT**.
- **Expected versus actual:** expected a cover that earns curiosity before teaching
  method, makes the trap unmistakable, and is more credible because every visual
  claim is inspectable; local visual, semantic, asset, and responsive actuals match.
  GitHub validation and public Pages publication are **PENDING**.
- **Artifacts/non-impact:** no Shiny runtime file, bundled datum, index,
  `manifest.json`, scientific helper, Connect deployment, or Driver generated
  artifact changed. Connect does not need republishing for this Pages-only release.
- **Next action:** commit and push the V4 candidate, require a green exact-head
  validator, merge intentionally, verify public Pages at desktop/390/320 and social
  metadata, then append the immutable publication closeout before resuming the
  in-flight Plant Phenology release.

### 2026-07-18 18:14 MST - documentary cover V4 publication closeout / root

- **Changed/classification:** PR #80 merged the documentary Pages release to `main`
  as `dd72d518e53b5b8fa421ead831486a02c53c056a`. This is `product/UI` and
  `suite-platform`; Driver disposition remains accepted **CONTEXT / HOLD CURRENT
  OUTPUT**.
- **Pinned PR evidence (PASS):** exact design/head
  `37d9f6050e3275cb4f09fc0547de40e69ed5d2a3` passed run `29668112141`, job
  `88142131181`, in 2m06s and uploaded validated artifact
  `small-mammal-manifest-f2cefbb30ebbd2f8c0c3b1d99fc6c6bb7d66ebc7`.
  The run passed pinned R/package/OpenBLAS closure, static cover and handler
  contracts, scientific fixtures, exact 46-site bundle/index/file checksums,
  offline source, and committed manifest/data equality.
- **Post-merge evidence (PASS):** main validator run `29668199348`, job
  `88142357580`, passed in 1m59s and uploaded
  `small-mammal-manifest-dd72d518e53b5b8fa421ead831486a02c53c056a`.
  Semantic production run `29668199351`, job `88142357582`, passed in 53s. Pages
  run `29668199127` passed build job `88142358474`, deploy job `88142395878`, and
  report job `88142395897` in 47s.
- **Public browser result (PASS):** the live Pages URL renders the exact headline,
  full-width documentary mouse/trap photograph, visible USGS/public-domain credit,
  six live-app controls, nine companion destinations, one current-product marker,
  and the evidence receipt. Both 4000×3000 image instances loaded successfully;
  Open Graph metadata points to the published `og-image.jpg`. Desktop matched the
  reviewed split composition. At 390×844 the client/scroll widths were 375/375 and
  the nav launch remained 44px. At 320×800 they were 305/305, the compact DDL mark
  replaced the wordmark, and the launch remained 44px. No responsive overflow or
  missing asset remained.
- **Runtime confirmation:** a fresh public Connect session still exposed the
  verified JORN baseline (6,093 captures, 2,252 individuals, 21 species, 64.8%
  recapture rate, 31,584 trap-nights, and 92 legends) without Startup Error. The
  Pages-only release required and performed no Connect republish.
- **Expected versus actual:** expected exact PR head, merge SHA, main validator,
  semantic health, Pages deployment, social metadata, documentary assets, desktop
  composition, and both mobile boundaries to agree; actual matched. The rejected
  V3 cover remains only in history and its generated assets are not referenced by
  V4.
- **Artifacts/non-impact:** the Shiny runtime, bundled data, indexes, scientific
  helpers, manifest SHA-256
  `f6c4a5ff74053b95e22fac7394f1930d2fe2329663737031b1c32f7a1f70bc54`,
  Connect deployment `1615ab4`, and Driver generated/scientific artifacts did not
  change.
- **Residual risk:** GitHub's platform-owned Pages workflow reports the same
  non-blocking Node.js 20 deprecation for internal `actions/checkout@v4` and
  `actions/upload-artifact@v4`; deployment succeeds. Five upstream runtime
  datepicker deprecations and the held current-source Driver join remain unchanged.
- **Next action:** publish this documentation-only closeout, delete the merged
  cover branch, and resume Plant Phenology at its first validator finding:
  `data/sites/KONA.rds` carries an empty `trend` object that must normalize to
  `NULL` or a non-empty data frame before artifact promotion.

### 2026-07-19 17:04 MST - in-app Living Poster working-tree candidate / small_mammal_inapp_living_poster

- **Starting state:** clean synchronized `main` at
  `b05cecc832790b05912a1732626a768b31a0665d`; created local branch
  `agent/small-mammal-inapp-living-poster`. Public Pages remains documentary V4
  from merge `dd72d518e53b5b8fa421ead831486a02c53c056a`; Connect remains the
  verified scientific runtime `1615ab4e74fd16a2698de8431acb862d6cc4cebf`.
- **Observed mismatch:** Pages opens with the concise “One trap night. A whole
  population story.” documentary composition and a prominent real Sherman trap,
  while Connect still opened with a generic blue title banner, a long explanatory
  paragraph, and the control stack. The two surfaces did not feel like one product.
- **Changed/classification:** `ui.R` and `www/styles.css` now give the unchanged
  site-picker a brief Living Poster face: one seven-word hook, one nine-word
  promise, one `Pick a place` anchor, the same real field photograph and visible
  source boundary, then the existing map. The persistent bar now uses the DDL/suite
  wordmark and its mobile Help label collapses visually while retaining an explicit
  accessible name. The old fixed splash mascot/bubble was removed so it cannot
  overlay or visually compete with the documentary invitation; loader and result
  celebration mascots remain unchanged. The documentary credit now sits on a
  high-contrast dark scrim instead of relying on a text shadow over the photograph.
  Added the optimized runtime derivative, provenance record,
  `scripts/check_in_app_landing.mjs`, and its CI invocation. Classification is
  `product/UI` plus `suite-platform`; Driver implication is **NONE / NO DRIVER BYTE
  CHANGE**.
- **Behavior/science boundary:** existing picker IDs and paths are retained:
  `pickerMap`, `pickMode`, `rangeSpecies`, `stateSel`, `site`, `dateRange`,
  `provisional`, `loadBtn`, and `compareBtn`. No server, bundle, index, helper,
  estimator, export, scientific claim, Pages cover, or Driver file changed. The
  photo is visibly labeled documentary and not a NEON observation.
- **Asset receipt:** `www/assets/small-mammal-field-usgs.jpg` is a non-generative
  1800 x 1350, quality-82 resize of the provenance-pinned USGS public-domain source;
  SHA-256 is
  `e9d0158ac56f95437f0958c5aa4037701c95f2b616e87bb54440ab08e3a50f55`.
  It is approximately 605 KB instead of transferring the 2.5 MB archival source.
- **Local static gates (PASS):** `git diff --check`; Node syntax and the new in-app
  landing contract; the existing documentary cover contract; Ruby safe YAML parse
  of CI; `bash -n scripts/post_deploy_smoke.sh`; and tree-sitter parse of all 16 R
  files passed. A headless structural mock at exact CDP-emulated 390 x 844 and
  320 x 800 reported client/scroll widths 390/390 and 320/320, a 59 px single-row
  top bar, 44 px Help control, and 48 px full-width poster CTA. Desktop composition
  also rendered as the intended split poster. This is not a live Shiny/Leaflet or
  screen-reader result.
- **Runtime/manifest status (BLOCKED by design):** local `Rscript` is unavailable,
  so no R runtime, helper, offline boot, Shiny interaction, or manifest generation
  is claimed. The current manifest correctly remains unedited and is now stale:
  `ui.R` MD5 changed from `db1f5cf3469e11da3f383bf759bec9a5` to
  `388d9bae920a3e6631b796a4ccc156a1`; `www/styles.css` changed from
  `48466260299d0818ad41bb79d929299e` to
  `3c7622a4cc3ae6baa12d34ca598f407e`; `www/app.js` changed from
  `b2d4f27f0935a7a73a145499ef37b622` to
  `4fab7f639eafc7839bd929dafcd32fb0`; and the new image MD5
  `23dab12d5ed9283b0ad10c199277116c` is absent. A pinned validator-generated
  manifest must be promoted before merge or Connect deployment.
- **Expected versus actual:** expected a short, artistic, immediately recognizable
  bridge from Pages into the functional picker without inventing imagery or
  changing control behavior; static copy, visual, responsive, provenance, and ID
  contract actuals match.
- **Failures/cleanup:** Chrome's command-line `--window-size=390` retained a
  500-pixel layout viewport and only cropped the screenshot; this was rejected and
  rerun with CDP device metrics at exact 390 and 320 CSS pixels. No generated V3
  asset was reintroduced. No commit, push, PR, manifest edit, Connect republish, or
  public state change was made.
- **Ownership/status/residual risk:** all current changes on
  `agent/small-mammal-inapp-living-poster` belong to this focused candidate; no
  unrelated user changes were present. Actual Shiny binding, Leaflet behavior,
  light/dark browser rendering, keyboard/screen-reader use, manifest equality, and
  deployed mobile geometry remain unverified until the pinned candidate path runs.
- **Next action:** review the working-tree poster, then intentionally commit/push
  the focused branch; require the pinned validator to emit the exact manifest,
  promote only that artifact, rerun exact-head CI, merge, republish Connect, and
  verify semantic readiness plus the unchanged site-selection funnel at desktop,
  390, and 320 pixels.

### 2026-07-19 17:20 MST - exact manifest candidate promoted / root

- **Exact source revision:** PR #82 head
  `22b18e751bd33d8ec5295ffae5354eb1a03ef464`; GitHub evaluated immutable PR merge
  revision `66229ecca3c9a7ec374b527bbf89f895657b01b2` in run `29709248008`, job
  `88250818109`.
- **Visual follow-up before validation:** independent review caught a mobile CTA
  border box clipped against the card edge, cramped label/arrow spacing, a legacy
  fixed mascot/bubble competing with the documentary poster, and photo-credit
  contrast that depended on the image. Commit `22b18e7` fixed all four: border-box
  containment plus gap, removal of the old splash ornament/listener, and opaque
  white credit text on a 90%-dark scrim. Loader and result-celebration mascots remain.
- **Pinned candidate evidence (PASS):** R 4.5.2, the complete exact dependency
  closure, deterministic one-thread Haswell OpenBLAS, all static and scientific
  contracts, exact bundle/index/checksum verification, and complete offline app
  source passed. The validated manifest uploaded successfully; only the designed
  committed-manifest equality check failed against the obsolete repository copy.
- **Artifact receipt:** promoted only
  `small-mammal-manifest-66229ecca3c9a7ec374b527bbf89f895657b01b2/manifest.json`;
  SHA-256 is
  `0e9ed990c44cda902d66428e45a6765aee7abcd98d8324f97b3248cecf7aecb9`.
  It records 91 installed packages and 118 runtime files. Semantic comparison with
  the prior manifest found unchanged package and metadata records, one new exact
  runtime photograph, and only the expected checksum changes for `ui.R`,
  `www/app.js`, and `www/styles.css`. All four checksums match the exact PR-head
  files.
- **Production status:** manifest promotion is a reviewed candidate action only;
  `main`, Connect, Pages, scientific bundles, and Driver artifacts remain unchanged.
  Require one green equality run from the new exact PR head before merge or publish.

### 2026-07-19 17:35 MST - production poster QA found a 320 px chrome wrap / root

- **Published revision (PASS):** PR #82 merged as
  `22e7b9489677c1bddfc869e2854e97b298160538`; exact-head run `29709380251` and
  main run `29709445267` passed the complete validator. Connect deployment #120
  successfully published exact commit `22e7b94` with R 4.5.2 in five seconds.
- **Live functional QA (PASS):** the documentary poster, 1800 x 1350 image,
  source boundary/scrim, concise hook and promise, CTA-to-picker anchor, Help
  dialog, dark-mode control, JORN picker-to-dashboard funnel, loading completion,
  and no-disconnect state all passed. Desktop and 390 px had no horizontal
  overflow; the 390 px card and CTA retained symmetric insets, the Help target
  was 44 px, and the CTA was 48 px tall. No legacy floating mascot remained.
- **Narrow defect (FAIL, release-polish):** at an exact 320 x 800 viewport the
  app was functionally usable with no horizontal overflow, but the 184 px brand
  plus 101 px action cluster wrapped the persistent top bar to 97 px. The static
  mock missed this because it did not reproduce bslib's 24 px body gutters or the
  complete dark-mode control.
- **Focused correction:** at 420 px and below, bslib page gutters contract to
  12 px; at 390 px and below, the top bar is one non-wrapping row and the
  redundant decorative theme glyph is hidden while the functional 44 px theme
  control remains. The poster gains useful image/copy width at the same
  breakpoint; the final compact wordmark scale and gaps apply only at 340 px and
  below. CI now contracts these rules.
- **Exact local correction check (PASS):** a 320 x 800 browser viewport with the
  complete 29 px theme-control surrogate measured client/scroll widths 305/305,
  12 px bslib gutters, a single-row 59 px top bar, a 44 px Help target, a 257 px
  poster card, and a 48 px CTA with symmetric 21 px card insets.
- **Release boundary:** this is CSS plus its static contract and evidence only;
  no app behavior, data, science, picker ID, image, public Pages cover, or Driver
  artifact changes. Because `www/styles.css` is manifest-tracked, a fresh pinned
  manifest candidate and exact-head green run are still required before the
  320 px fix may replace deployment #120.

### 2026-07-19 17:52 MST - 320 px manifest candidate promoted / root

- **Exact source revision:** PR #83 head
  `517482fa4751bbe45d1fd413fdfb739e6a56df99`; GitHub evaluated immutable PR merge
  revision `64e026f1b07dd0fa11b997059e47bcc2234c2c2d` in run `29709950504`, job
  `88252416500`.
- **Pinned candidate evidence (PASS):** R 4.5.2 setup, deterministic OpenBLAS,
  source/static parsing, scientific helper contracts, exact bundle/index/file
  verification, and complete offline app source all passed. The validated
  manifest uploaded successfully; only the designed equality checkpoint failed
  because the repository still contained the pre-fix stylesheet checksum.
- **Artifact receipt:** promoted only
  `small-mammal-manifest-64e026f1b07dd0fa11b997059e47bcc2234c2c2d/manifest.json`;
  manifest SHA-256 is
  `90c1366fcd51c507cb786a45a60dd59607a6980f97fc2e4d2e21b29af326d28e` and the
  artifact archive digest reported by GitHub is
  `sha256:1fc493a8a7d0a555a59f7df3123fd43447b9e1c06a392c71140a29f0f1692e22`.
  Semantic comparison found identical top-level metadata, 91-package closure,
  and 118-file inventory; the sole change is `www/styles.css` MD5 from
  `3c7622a4cc3ae6baa12d34ca598f407e` to
  `1f7eeeecf91ef0e805a2df6318c9dcfe`. All 118 manifest checksums independently
  match the exact branch files.
- **Production status:** this promotion changes no app behavior, science, data,
  photograph, Pages cover, Connect deployment, or Driver artifact. Require an
  exact-head green run before merge and republish.

### 2026-07-19 18:08 MST - artistic Living Poster production closeout / root

- **Exact release:** PR #83 merged as
  `bdf56b0482ac76364e7055107361d58d8728d782`. Exact-head run `29710106316`,
  job `88252772796`, and post-merge run `29710189453`, job `88252947859`,
  passed every pinned runtime, science, bundle, offline-source, and manifest
  equality gate. Semantic production run `29710189426` also passed.
- **Connect receipt:** deployment #122 successfully published exact commit
  `bdf56b0` at 18:00 MST with R 4.5.2, all 91 manifest packages provided, and a
  four-second publish duration. The live app served the documentary Living
  Poster and completed the saved JORN load without a disconnect.
- **Responsive live QA (PASS):** at 320 x 800 the viewport/client/scroll widths
  were 320/305/305 with 12 px bslib gutters, a single-row 59 px top bar, 169 px
  brand, 77 px action cluster, 44 px Help target, 257 px poster card, and 48 px
  CTA. At 390 x 844, client/scroll widths were 375/375 with the same 59 px bar,
  a 327 px poster, and 48 px CTA. At 1280 x 720, client/scroll widths were
  1265/1265 and the split poster was 1072 px wide. The 1800 x 1350 app image
  loaded at every viewport, its credit scrim remained readable, and no legacy
  floating mascot or horizontal overflow appeared.
- **Interaction/browser QA (PASS):** Help opened its dialog; the functional
  theme control changed the document to dark mode and back; the poster-to-picker
  transition, JORN dashboard, and loading overlay completed. Browser logs held
  no error-level entries. Remaining messages were upstream datepicker
  deprecations and Leaflet's benign conditional-output lookup logs.
- **Pages receipt (PASS after platform recovery):** Pages run `29710189059`
  initially failed when GitHub's own Pages API returned HTTP 503 during Jekyll
  metadata and deployment creation. Attempt 3 passed build job `88253461931`
  and deploy job `88253454825` for exact merge `bdf56b0`. The public desktop and
  390 px cover both rendered “One trap night. A whole population story.” with
  the 4000 x 3000 rights-cleared source photograph and no horizontal overflow.
- **Driver/suite disposition:** **NONE / NO DRIVER BYTE CHANGE**. Reusable suite
  learning is the dual-surface convergence rule: a public cover is not complete
  when the functional app still opens generically; carry the same concise promise
  into the app, verify the real deploy commit, and gate 320 px utility chrome in
  addition to the cover itself.

### 2026-07-19 19:01 MST - public Pages Living Poster correction candidate / small_mammal_live_recheck

- **Starting state:** fetched clean `origin/main` at documentation closeout
  `8d650b787075bb548d17f8380060597f5a8ff7f9` and created local branch
  `agent/small-mammal-pages-living-poster`. Connect remains production deployment
  #122 at runtime merge `bdf56b0`; GitHub Pages is configured from `main:/docs`.
- **Observed mismatch/root cause:** the owner correctly reported that the artistic
  public cover was not up. A cache-busted Pages response was byte-for-byte equal to
  current `docs/index.html` (SHA-256
  `4ca381e05d792761db77ac5fe105dd0ac69f88ef01839d276f9bda14e5d952e2`), and the
  latest Pages build API reported `built` with no error on exact closeout merge
  `8d650b7`. The file's last content commit was documentary V4 `37d9f60`; later
  Living Poster PRs #82/#83 intentionally changed only the Connect landing. Connect
  independently served the exact concise hook/promise/CTA and runtime image hash
  `e9d0158a...`. This was a missing Pages implementation, not cache or publication
  drift.
- **Changed/classification:** replaced the long documentary V4 Pages experience
  with a `product/UI` plus `suite-platform` Living Poster: one dominant real
  Sherman-trap photograph, hook “One trap night. A whole population story.”,
  promise “Follow tagged small mammals across years of return visits.”, and one
  `Pick a place` CTA. Metric bands, methods blocks, repeated task cards, secondary
  actions, and the full companion directory no longer compete above or below the
  poster. A short below-fold Driver bridge, photo/data attribution, project links,
  canonical/social metadata, skip link, focus states, reduced-motion behavior, and
  52 px CTA remain. The static cover contract now enforces that concise boundary.
- **Media/provenance:** no image bytes changed. Pages still uses the reviewed
  4000 x 3000 USGS public-domain photograph with SHA-256
  `b678af26331a98747eba64c382f1ee7e2e1f7c1f77baecbd81dd46622a9e950a` and the
  independently composed 1200 x 630 social card with SHA-256
  `b36c62094270bf1598f38c6162ea6fda1b5c607f513a3faeea4ed62819fdf19a`.
- **Local static result (PASS):** `git diff --check`; Node parse and execution of
  `scripts/check_cover.mjs`; the unchanged in-app poster contract; all six custom
  message-handler arities; `node --check www/app.js`; safe CI YAML parse; shell
  syntax; exact local HTTP byte serving; and photo/social hash/dimension gates
  passed. The candidate contains one H1, one main, one safe live CTA, unique IDs,
  no insecure asset, no unsolicited fetch, and no synthetic metric/method band.
- **Accessibility result (PASS, static):** computed contrast ratios are acid/ink
  15.77:1, paper/ink 18.50:1, below-fold eyebrow/paper 6.12:1, bridge text/paper
  8.13:1, footer/paper 6.84:1, muted poster copy/ink 8.88:1, and product label/ink
  5.98:1. The skip link, visible focus, semantic landmarks/headings, meaningful
  image alt, 52 px CTA, 44 px footer controls, reduced-motion, increased-contrast,
  and forced-colors alternatives are present.
- **Independent root-owner browser result (PASS, visual/layout):** the local
  preview passed desktop, 390 px, and 320 px review with zero horizontal overflow.
  Desktop gives the real trap dominant visual weight and preserves the exact
  hook/promise/CTA. At 320 x 720 the photograph measured 310 x 263, the headline
  265 x 215, and the CTA 265 x 52; the full CTA remained visible by y=683 and all
  substantive links were at least 44 px high. The subagent backend itself exposed
  no browser, so console, full keyboard, and screen-reader interaction are not
  separately claimed. No R/runtime, scientific fixture, manifest, Connect
  interaction, or deployment result is required or claimed because only Pages
  HTML and its static test changed.
- **Failures/cleanup:** the first Ruby YAML probe omitted `require "date"` and was
  rerun successfully with the class loaded. An old system HTML4 `tidy`/libxml
  parser rejected standard HTML5 landmarks (`nav`, `main`, `section`, `figure`), so
  it is not used as evidence. No generated asset, temporary repository file, or
  production state was created.
- **Ownership/status/Driver implication:** current working-tree edits to
  `docs/index.html`, `scripts/check_cover.mjs`, and this evidence entry belong to
  this focused candidate. They are uncommitted and unpublished. Driver implication
  is **NONE / NO DRIVER BYTE CHANGE**; only the previously accepted artistic-poster
  suite pattern is corrected.
- **Next action:** commit/push the focused Pages branch, require exact-head CI,
  merge intentionally, and bind the resulting Pages build plus cache-busted public
  desktop/390/320 response before calling the dual-surface release complete.

### 2026-07-20 08:05 MST - owner-selected Small Mammal Living Poster V5 candidate / root

- **Starting state:** fetched clean `origin/main` at Pages merge
  `eb9e1a3e9e91096a1c1a82ebf116bf85d33405e3` and created focused branch
  `agent/small-mammal-living-poster-v5`. Production still serves the Cover V4
  documentary page from `eb9e1a3`; Connect remains deployment #122 at runtime
  `bdf56b0`.
- **Root cause:** the owner-approved “Who moves after dark?” / “Meet the tiny lives
  reshaping the landscape.” artistic direction was never promoted. Its exact
  900 x 600 screenprint existed only as the `living` concept embedded in the local
  suite direction board, while PR #85 changed the Pages layout but intentionally
  kept the USGS photograph, old copy, and validators that required both. The live
  result was therefore current source, not a cache or Pages failure.
- **Changed/classification:** Pages now uses the Vegetation-derived **Suite Living
  Poster V1** frame: focusable skip target; DDL topline plus one Driver route;
  app/unofficial eyebrow; two-line approved hook; one seven-word promise; one
  `Meet the mammals` CTA; responsive editorial art; visible illustration boundary;
  and a compact scope/honesty/Source/Feedback footer. The second marketing bridge,
  documentary credit, photo seam, metric/method bands, and full suite directory are
  absent. Connect carries a compact echo of the same hook, promise, art, boundary,
  Driver route, and CTA into the unchanged site picker. Classification is
  `product/UI` plus `suite-platform`; Driver scientific implication is **NONE**.
- **Art/provenance receipt:** preserved the exact approved concept as
  `docs/assets/small-mammal-living-poster-concept.jpg`, SHA-256
  `9fd6cd3d5e4fe2d54156aadb373bae94f8acc0cd526f963a94ae53de25cdd42a`.
  OpenAI image generation faithfully expanded it to a 1672 x 941 production
  screenprint with the metal box trap dominant and visibly much larger than the mouse;
  production PNG SHA-256 is
  `b414540c6ec0172ee586ef016fc204cb2aef7bc60ad73f7dc6f8f0ea27372ef1`.
  Responsive 1672 x 941 and 840 x 473 WebPs are 542,556 and 105,152 bytes with
  SHA-256 `7a1f9c78895868d0e540ad3126cf5af6b46a25ed4d02b8cf9113fa613cf2fe29`
  and `5fc560601bbb0146ffdfc03e2cf662bc7a8e20dce790f52f218ea1bdba8904a5`.
  Pages and Connect copies are byte-identical. The separately composed 1200 x 630
  social card is 1,162,569 bytes with SHA-256
  `8001d35b5e905570773a1fb4916ec8ac78ce101e6de0f8c7eb3f0a552951f8b4`.
- **Science/data boundary:** the art contains no text, logo, UI, data value, species
  assertion, injury, handling, or implied NEON observation. Both covers visibly say
  it is editorial illustration, and the footer states that sampled capture and
  recapture records do not alone measure total population size, complete movement,
  landscape-wide abundance, causal change, landscape effects, or ecosystem
  engineering. The Connect first frame carries the same measured-effect boundary.
  Picker IDs, server logic, helpers,
  bundles, indexes, estimators, exports, and Driver generated/scientific artifacts
  are unchanged.
- **Static gates (PASS):** `scripts/check_cover.mjs` and
  `scripts/check_in_app_landing.mjs`; syntax checks for all browser JavaScript and
  both cover validators; all six Shiny custom-message arities; safe YAML parse of
  all workflows; `bash -n scripts/post_deploy_smoke.sh`; asset hash/dimension/budget
  gates; and `git diff --check`. The public contract requires the shared frame,
  exact approved copy, one CTA, responsive `picture`, 44/52 px controls, high
  contrast disclosure, 700/420/340 seams, reduced-motion/high-contrast/forced-color
  handling, unique IDs, no external fonts, no prewarm, and one same-tab app link.
- **Visual evidence:** the production art and rendered social card were inspected at
  their original sizes; both preserve the selected analog screenprint, recognizable
  mouse, and oversized trap. The in-app browser security boundary correctly refused
  a local `file:` URL, and its isolated backend could not reach the temporary local
  server, so no local full-page browser or live Shiny claim is made. Deployed
  desktop/390/320 focal crops, keyboard order, Connect binding, and console remain
  release gates.
- **Pinned runtime/manifest receipt (PASS 1 / candidate promoted):** draft PR #86
  opened from head `016c7792e5b361ba2a377fe258ea42b5b3284c26`. Pinned R 4.5.2
  run #40 (`29754771218`, PR merge revision
  `93d426787312fb02925ccbee92f6277a721389eb`) passed dependency installation,
  deterministic OpenBLAS, R parsing and static assets, scientific helper
  contracts, manifest generation, exact bundle/index/checksum verification, and
  complete offline app sourcing. As designed, only the committed-manifest
  equality step failed on the first pass.
- **Manifest artifact:** validated artifact `8466215095`,
  `small-mammal-manifest-93d426787312fb02925ccbee92f6277a721389eb`, had
  ZIP digest SHA-256
  `3196a5e4388c8b6f488f5490992899f1f32fbfc9b0e1d8437dc8065fba855d34`.
  Its sole file, `manifest.json` (292,684 bytes), had SHA-256
  `3fdf334febde34f93f75430bd5ef7daa61cc36f1d6ef7f540578051bee24d3fc`
  and was promoted byte-for-byte. Package records are unchanged. The file
  inventory diff is exactly `ui.R` MD5
  `0269b7c678d0e22f55efae8e69095010`, `www/styles.css` MD5
  `7a854fe0d93704c0b3f8b7753e433a6a`, removal of the retired runtime photo,
  and addition of PNG/full-WebP/compact-WebP MD5s
  `c99f9ea9bde20941cf7e51fff38e0af6`,
  `eef94d4022f688e42fe2791cf38195b5`, and
  `e78e20a1ffd7915e15deb8e8047dbc72`. The `wk` 0.9.5 package remains pinned
  to repository `https://cran.r-project.org` with full `RemotePkgRef`
  `url::https://cran.r-project.org/src/contrib/wk_0.9.5.tar.gz`, closing the
  previously observed missing-protocol failure mode. Exact-head equality is the
  remaining pre-merge gate.
- **Documentation/learning:** corrected the app-local Driver knowledge package,
  project status, data takeaway, provenance, and neonize playbook. The reusable
  rule is now explicit: every companion cover shares the Living Poster structural
  frame while keeping app-native art, palette, copy, crop, and scientific boundary;
  Driver is the suite ambassador and companion covers link there instead of
  repeating the directory. The unused 619,324-byte Cover V4 runtime photo
  derivative was removed from `www/`; its source and release evidence remain in
  `docs/` and git history, so Connect no longer bundles dead cover media.
- **Ownership/status/residual risk:** all working-tree changes belong to this focused
  correction; no unrelated user or idea-branch bytes were touched. Production,
  data, and Driver repositories remain unchanged; only the reviewed CI artifact
  changed `manifest.json`. Historical Cover V4
  and rejected V3 source/social media stay versioned but unreferenced as release
  evidence; the unused V4 runtime derivative is recoverable from git history.
- **Next action:** commit and push the promoted manifest, require the next exact-head
  run to be fully green, merge PR #86, republish Connect, and verify both live
  entrances at desktop, 390, and 320 pixels before writing the final closeout and
  central Driver learning receipt.

### 2026-07-20 09:02 MST - Cover V5 publication closeout / root

- **Starting state:** clean release branch at `3e66ddcab6119b4ab0cace85a64616cb19cf766b`
  with the validator-made manifest promoted. Production still exposed Cover V4
  before the intentional merge; no data, estimator, export, picker, or Driver
  scientific artifact changed in this release.
- **Publication result (PASS):** exact-head pinned R 4.5.2 run #41
  (`29755133857`) passed R parsing, helper contracts, static cover contracts,
  bundle/index/checksum integrity, offline app sourcing, and committed-manifest
  equality. PR #86 merged as `c4c46fce3725126231504d8f9610f52e8f929ef8`.
  Main CI `29755368217`, semantic production smoke `29755368297`, and Pages
  build/deploy `29755366998` all completed successfully.
- **Manifest/runtime receipt (PASS):** the promoted `manifest.json` SHA-256 is
  `3fdf334febde34f93f75430bd5ef7daa61cc36f1d6ef7f540578051bee24d3fc`.
  Connect deployment #125, history
  `019f8025-2682-eb5d-2ee6-84b1f3872a6b`, published exact commit `c4c46fce`
  in five seconds using R 4.5.2 and 91 packages supplied by Connect. Its log
  resolved `wk@0.9.5` from the complete pinned CRAN URL and the worker reached its
  listening state; the earlier unsupported empty-protocol failure did not recur.
- **Pages visual receipt (PASS):** the cache-busted live page was inspected at
  1200 x 630, 390 x 844, 320 x 568, 320 x 720, and both sides of the 700 and 980 px
  responsive seams. It showed the exact hook, promise, CTA, Driver route, visible
  illustration boundary, dominant large trap and recognizable mouse, with no old
  photograph or horizontal overflow. Live full/compact WebPs matched the versioned
  SHA-256 hashes `7a1f9c78895868d0e540ad3126cf5af6b46a25ed4d02b8cf9113fa613cf2fe29`
  and `5fc560601bbb0146ffdfc03e2cf662bc7a8e20dce790f52f218ea1bdba8904a5`.
- **Connect visual/funnel receipt (PASS):** the same poster rendered in the live app
  at desktop, 390 x 844, 320 x 568, and 320 x 720 with zero horizontal overflow.
  On short 320 px devices the persistent app chrome correctly puts the CTA below
  the first viewport rather than clipping it. Clicking `Meet the mammals` focused
  `DIV#site-picker-start`; the 46-site picker loaded; JORN opened with all ten tabs,
  headline metrics, report route, and exploration controls present.
- **Interaction receipt (PASS):** clicking a species-composition bar opened the
  full ranked-species modal. Clicking the live population environmental-driver bar
  changed the overlay from `None` to `Plants flowering (% in flower)` at its
  selected nine-month lead. The two startup-time Plotly registration warnings are
  therefore non-blocking initialization noise, not broken click funnels. Browser
  logs contained only vendor datepicker deprecations and Leaflet hidden-map lookup
  messages during dynamic view changes; there was no JavaScript exception or
  Shiny disconnect.
- **Documentation/classification:** this closeout corrects stale V4/candidate status
  in README, deploy, project-status, provenance, handoff, and the app-local Driver
  knowledge package. Classification is `product/UI` plus `suite-platform` and
  documentation; scientific Driver implication remains **NONE / CONTEXT / HOLD
  CURRENT OUTPUT**.
- **Evidence invalidated:** PR #85 / `eb9e1a3` and Connect deployment #122 remain
  historical Cover V4 receipts, not evidence for the owner-selected artistic
  poster. The canonical dual-surface Living Poster release is PR #86 / `c4c46fce`
  plus Connect deployment #125.
- **Failures/cleanup:** GitHub connector writes returned 403, so authenticated `gh`
  CLI was used for the draft PR and merge. A temporary Connect history-tab URL
  failed to load, but the signed-in content dashboard supplied the exact deployment
  receipt. No generated candidate, failed asset, stale runtime photo, or temporary
  repository file remains.
- **Residual risk/ownership:** historical Cover V4 and rejected V3 source media stay
  versioned and unreferenced as provenance evidence. Connect may emit harmless
  package-build-minor and Plotly initialization warnings; both primary chart click
  paths are proven live. The separate owner idea branch was not touched.
- **Next action:** merge this docs-only closeout, publish the corrected Small Mammal
  receipt and Suite Living Poster V1 frame contract to the central Driver learning
  loop, then pause before selecting the next companion app.

### 2026-07-20 14:45 MST - manifest merge-loop fix + cross-agent working / [Claude] Claude Code

- **Starting state:** clean `main` at `047204e`. Branch
  `claude/chatgpt-merge-issues-workflow-dmur4d` opened for this work; draft PR #88.
  No local R/GDAL runtime in this session, so `manifest.json` cannot be regenerated here.
- **Objective:** diagnose why the ChatGPT/Codex cover rework repeatedly "failed merges,"
  fix the workflow, capture reusable lessons, and let Claude + Codex collaborate through
  durable artifacts (owner switches between the two sessions).
- **Root cause (confirmed):** the self-referential manifest/derived-bytes CI gate
  (`ci.yml` regenerates `manifest.json` then `git diff --exit-code` with
  `permissions: contents: read`) plus no local R and `cancel-in-progress` forces a
  manual push -> CI-red-by-design -> promote-artifact -> re-run loop on every runtime
  change. Not a git error; every affected PR merged. Evidence: veg PR #4 = 13/30 CI
  runs; small-mammal cover = ~10 PRs. Codex was following its own `AGENTS.md` rule
  ("generate only in the pinned validator; promote the exact artifact").
- **Changed files / classification (suite-platform; docs + one additive workflow):**
  `.github/workflows/regenerate-manifest.yml` (NEW, Option A); `AGENTS.md`; `CLAUDE.md`;
  `docs/neonize-playbook.md` (§6 merge-loop + byte-determinism recipe, §7 Cover Contract,
  §8 working-across-agents); `.claude/agents/LESSONS.md` (2 entries: connor determinism,
  neonize CI-only loop); `docs/project-status.md`; this handoff. NO runtime, data,
  manifest, or scientific-artifact byte changed; `ci.yml` stays read-only.
- **New workflow:** `Regenerate manifest (manual)`: `workflow_dispatch`, job-scoped
  `contents: write`, refuses `main`, reuses the pinned R 4.5.2 + terra-1.8-50 closure,
  regenerate-twice determinism guard, `verify_bundle.R`, commits `manifest.json` back to
  the dispatched review/PR branch under `neon-data-bot`. Removes the manual artifact
  round-trip while keeping "write only to the final restricted publisher."
- **Results:** `python3 yaml.safe_load` PASS on all four workflows; `git diff --check`
  PASS; PR #88 exact-head CI in progress (docs/workflow only -> manifest gate expected
  GREEN, no manifest-tracked file changed). A cross-vendor code review of the Codex cover
  system (Claude reviewing Codex, adversarial verification) ran as a background workflow;
  findings are a follow-up, not applied here.
- **Residual risk:** the regenerate workflow is unexercised until it is on `main` (a
  `workflow_dispatch` file must be on the default branch to be triggerable). Cover-review
  fixes were deliberately NOT applied in this PR because they touch runtime files and
  would re-trigger the very manifest loop being fixed.
- **Ownership/status:** current-session work, owner `root`, pushed to
  `claude/chatgpt-merge-issues-workflow-dmur4d`, PR #88 (draft). Merge pending CI green.
- **Driver implication:** NONE; no Driver artifact byte changed.
- **Next action:** (1) merge PR #88 once exact-head CI is green (docs/workflow only, so
  Connect re-serves unchanged runtime); (2) after merge, dispatch `Regenerate manifest
  (manual)` once on a scratch branch to smoke-test it; (3) mirror the `AGENTS.md`
  escape-hatch, `CLAUDE.md` front-door note, `regenerate-manifest.yml`, and playbook §8 to
  Vegetation and Driver-Cascade (veg lacks `CLAUDE.md`/`LESSONS.md`; Driver default is
  `master`; consider renaming to `main`); (4) triage the cover cross-review findings,
  recorded in `docs/cover-cross-review-2026-07-20.md` (8 confirmed; 7 are manifest-neutral
  scripts/docs, only the `ui.R` `<html lang>` fix touches runtime, so land that one via the
  new regenerate flow); (5) promote the two
  new LESSONS + playbook §6/§8 to the canonical `TG-Data-Apps` playbook via `curator`.

### 2026-08-03 08:45 EDT - scheduled refresh retention and publisher repair / [Codex]

- **Starting state:** fetched current `origin/main` and created isolated worktree
  branch `codex/small-refresh-retention-fix` at exact default head
  `2b4993c291763d0893b6849441fe5572cebc3e63`. The watched branch remains `main`;
  public targets remain the Pages cover and Connect content recorded above. The
  source checkout was clean, and the existing local closeout branch was not changed.
- **Failure diagnosis/objective:** the scheduled validator reached dependency setup
  through moving CRAN-main source paths that do not retain historical tarballs; the
  suite audit observed missing historical `sf`/`sp` inputs before the publisher could
  run. Repair every active install/provenance lane without weakening exact versions,
  changing data, or publishing to production.
- **Dependency repair:** `sf 1.1-1`, `s2 1.1.11`, `units 1.0-1`, `wk 0.9.5`,
  `classInt 0.4-11`, `raster 3.6-32`, and `sp 2.2-1` now resolve from the immutable
  `https://packagemanager.posit.co/cran/2026-07-15/src/contrib/` source snapshot in
  CI, scheduled refresh, manual manifest regeneration, the manifest writer, and the
  independent bundle verifier. `terra 1.8-50` remains on its exact CRAN archive URL.
  All affected dependency caches moved from v2 to v3 so no stale failed closure can
  mask the repair.
- **Publisher repair:** the restricted refresh publisher now refuses a producer SHA
  that does not contain current `main`, detects untracked scoped candidate files,
  requires the promotion commit to be a direct child of the validated SHA, verifies
  the remote review branch resolves to that exact commit, and fails on ambiguous PRs.
  It no longer invokes `gh pr create`. With no open PR it emits a reviewer-action
  notice; with one exact `main <- automation/small-mammal-data-refresh` PR it verifies
  base/head/OID and records that a write user must approve the held exact-head checks.
- **Static/source results (PASS):** `git diff --check`; Ruby/Psych parsing of CI,
  refresh, and regeneration YAML; Bash syntax of the publisher block; parse of all
  16 R files under local R 4.5.3; both cover contracts; stale-URL/cache/`gh pr create`
  scans; and exact checks that `manifest.json` was not modified all passed. HTTPS HEAD
  probes returned 200 for the retained terra archive and all seven dated Posit source
  tarballs.
- **Runtime results (expected BLOCKED):** `scripts/verify_bundle.R` loaded the exact
  46-site family and 46/604/604 indexes, then rejected exactly the seven old
  `RemotePkgRef` values in the intentionally unchanged committed manifest. This is the
  required pre-promotion state, not a relaxed gate. `scripts/test_helpers.R` could not
  run because this local R library lacks `dplyr`; the pinned R 4.5.2 dependency build,
  helper fixtures, regenerated-manifest equality, and complete offline source remain
  unclaimed until CI.
- **Changed/classification:** modified `.github/workflows/ci.yml`,
  `.github/workflows/refresh-data.yml`, `.github/workflows/regenerate-manifest.yml`,
  `scripts/write_manifest.R`, `scripts/verify_bundle.R`, and this handoff. Classification
  is `suite-platform` plus `app-local` release maintenance. `manifest.json`, all data,
  indexes, app/runtime/scientific code, Pages, Connect, and Driver artifacts are unchanged.
- **Failures/cleanup/ownership:** sandboxed URL probes initially failed DNS and were
  rerun read-only with network access; all eight returned 200. At audit time no
  temporary repository artifact, cache, candidate, commit, push, PR, dispatch, or
  deployment had been created. Publication still requires the exact receipts below.
- **Driver implication:** **NONE / NO DRIVER BYTE CHANGE**. Existing Small Mammal
  `CONTEXT` semantics and scientific outputs are unchanged.
- **Residual risk:** only pinned Ubuntu 22.04/R 4.5.2 can prove source compilation and
  validator-made manifest bytes. The scheduled publisher behavior also remains
  unexecuted until this repair is reviewed and merged.
- **Next action:** review and publish this focused branch, run pinned CI, use the manual
  regeneration workflow to commit its exact new `manifest.json`, require green checks
  on that exact head, then merge. On the next validated refresh, a signed-in reviewer
  opens the `main` PR (or approves the held checks on the exact updated existing PR).

### 2026-08-03 10:10 EDT - moving Plotly provenance blocked before merge / [Codex]

- **Exact evidence:** manual manifest promotion run `30818827839` committed direct
  child `a34b25221ef1ba29970b8a5e749f6054fbf251b6`; explicitly dispatched exact-head
  validator run `30820291958` passed. A semantic inspection then found the promoted
  Plotly record came from moving `https://cran.rstudio.com` at version `4.12.1`, while
  its top-level repository had been canonicalized to the July 15 Posit snapshot.
- **Why green was insufficient:** the independent verifier checked only top-level
  repository lanes for ordinary packages, so it did not compare `RemoteRepos` or
  prove that the version existed in the declared snapshot. Direct HTTP checks proved
  `plotly_4.12.1.tar.gz` is absent from that snapshot (404) and retained
  `plotly_4.12.0.tar.gz` is available (200). Rewriting the moving URL would therefore
  create false provenance and risk a Connect restore failure.
- **Focused correction:** CI, scheduled refresh, and manual regeneration now install
  exact retained Plotly 4.12.0 from the July 15 source snapshot and use fresh v4 caches.
  The writer rejects `cran.rstudio.com` before canonicalization, pins Plotly's exact
  version/source URL, removes only its non-semantic `Built` clock, and requires the
  dated top-level lane. The independent verifier repeats that exact-source check and
  rejects any standard package whose `RemoteRepos` is not the dated snapshot.
- **Boundary/status:** the green `a34b252` run remains valuable diagnostic evidence
  but is not merge authorization. No runtime, scientific, data, Pages, Connect, or
  Driver byte changed in this follow-up. Its promoted manifest remains intentionally
  superseded until the restricted workflow regenerates it from the corrected closure.
- **Next action:** validate and publish this additive correction, rerun manual manifest
  regeneration on the review branch, inspect the bot commit byte-for-byte, and require
  one green validator on that exact final head before merging PR #91.

### 2026-08-03 11:18 EDT - cold-runner dependency budget repair / [Codex]

- **Starting state:** created isolated worktree branch
  `codex/small-ci-timeout-cache-fix` from exact PR #91 head
  `a897e6cba991982b491b85c092efbccc9f7de6da`. That head already contains the
  validator-published manifest with R 4.5.2, exact Plotly 4.12.0 and geospatial
  source URLs, no moving repository, 91 packages, and 120 runtime files. Watched
  `main`, production Pages/Connect, data, science, and Driver bytes were untouched.
- **Failure evidence:** literal-head workflow-dispatch run `30822859106`, job
  `91716905320`, checked out and proved exact head `a897e6c...`, then hit the
  `contracts` job's 45-minute timeout inside `Install runtime and verification
  dependencies`. Logs show the action planned 109 MB of Ubuntu archives and 100
  new Jammy system packages; unusually slow Azure mirror transfers consumed the
  budget before the system dependency install completed. At `15:13:33Z` the step
  ended `Execution halted` / `The operation was canceled`. Every OpenBLAS,
  source/static, helper, bundle, offline boot, regenerated-manifest, artifact, and
  equality gate was skipped. This is infrastructure-latency evidence, not a package,
  manifest, data, or scientific-contract failure, and the cancelled run is not merge
  authorization.
- **Focused repair:** `.github/workflows/ci.yml` and the read-only `generate` job in
  `.github/workflows/regenerate-manifest.yml` now share a 100-minute cold-build
  budget. Their identical exact runtime closures use the same v4 cache identity and
  explicitly set `cache: always`; the separate 120-minute refresh build retains its
  own v4 cache identity and now also persists/restores it explicitly. Cache reuse is
  an optimization only: all jobs still have enough time to validate from a cold
  runner and no dependency, version, provenance, science, or release gate was
  weakened.
- **Regression contract:** new zero-dependency
  `scripts/check_workflow_runtime_budget.mjs`, invoked by PR CI, requires the pinned
  setup-r-dependencies action, equal 100-minute CI/regeneration budgets, at least a
  100-minute refresh budget, the intended cache identities, and `cache: always` on
  all three exact-closure install steps. It fails closed if a future cleanup restores
  the 45-minute timeout or makes cache behavior implicit.
- **Changed/classification:** modified `.github/workflows/ci.yml`,
  `.github/workflows/regenerate-manifest.yml`, `.github/workflows/refresh-data.yml`,
  `.claude/agents/LESSONS.md`, and this handoff; added
  `scripts/check_workflow_runtime_budget.mjs`. Classification is `suite-platform`
  plus `app-local` release maintenance. None of these paths appears in the manifest
  runtime file map, so `manifest.json`, app/runtime code, data, indexes, scientific
  outputs, Pages, Connect, and Driver artifacts are unchanged.
- **Local evidence (PASS):** Node syntax and execution of the new runtime-budget
  contract passed; Ruby/Psych parsed the three edited workflows; existing cover,
  in-app landing, and custom-message contracts passed; `git diff --check` and the
  no-manifest-runtime-path check passed. Pinned Ubuntu 22.04/R 4.5.2 validation is
  pending after push; no local dependency-build PASS is claimed.
- **Expected versus actual:** expected a surgical resilience change that preserves
  every scientific and manifest invariant while making a cold mirror path survivable;
  the local workflow/static actuals match. The exact-head CI runtime result remains
  pending and must be bound to the final pushed SHA.
- **Failures/cleanup/ownership:** no retry, workflow dispatch, manifest promotion,
  refresh candidate, production write, or merge was performed while diagnosing the
  timeout. The isolated worktree owns only the six paths above. Temporary worktree
  cleanup remains after the pushed branch is handed off.
- **Driver implication:** **NONE / NO DRIVER BYTE CHANGE**. The Small Mammal
  scientific `CONTEXT` package and all Driver generation inputs are unchanged.
- **Residual risk/improvement:** `cache: always` does not cache operating-system APT
  mirrors, so the longer budget is the correctness boundary and the cache only lowers
  common-path latency. This budget/cache contract should be mirrored to any sibling
  that source-builds the same Jammy closure instead of relying on recent warm runs.
- **Next action:** push this exact commit to the existing PR #91 review branch and
  require one green literal-head validator. Because no manifest-tracked path changed,
  do **not** regenerate or promote another manifest for this timeout-only commit. If
  that exact head is green and PR head/base remain unchanged and mergeable, merge #91,
  require post-merge main CI plus Connect semantic health, then exercise the repaired
  review publisher with a no-download refresh before the next full scheduled data pull.

### 2026-08-05 19:31 MST - visible illustration-badge removal candidate / [Codex]

- **Outcome/source:** implemented on isolated branch `codex/remove-visible-art-badge`
  from GitHub-verified default `main` commit
  `86a94bcf53037fa693781b005d90c89349c746c6`. No historical receipt was rewritten.
  Classification is `product/UI` plus `suite-platform`; science, data, and Driver
  disposition remain `CONTEXT / NO DRIVER BYTE CHANGE`.
- **Scope:** removed only the visible illustration `figcaption` from the Pages and
  in-app Living Posters and deleted the now-dead `.art-note` /
  `.smt-poster-art figcaption` rules. The approved hook, promise, CTA, responsive
  image family and hashes, exact descriptive alt text, provenance receipt, DPID,
  sampled-capture honesty disclosure, and all scientific claim limits are unchanged.
  The cover contracts now fail if the badge markup, sentence, or retired CSS returns.
- **Normative closeout:** current provenance, Cover Kit, Driver package, project
  status, and app-local playbook now place editorial-art status in meaningful alt
  text and durable provenance without spending poster space on an ornamental badge.
  This does not alter the factual Cover V5 publication history above.
- **Static/local results (PASS):** all R files parsed under local R 4.5.3; Node
  syntax, `check_custom_message_handlers.mjs`, `check_cover.mjs`,
  `check_in_app_landing.mjs`, `check_workflow_runtime_budget.mjs`, shell syntax for
  `post_deploy_smoke.sh`, and `git diff --check` passed. The local library lacks
  `dplyr`, so helper/offline-source tests remain the pinned validator's job.
- **Focused visual/accessibility result (PASS):** a read-only local Pages render was
  inspected at 1280×900, 390×844, and 320×720. At both compact widths the art leads,
  the 52 px CTA stays inside the first viewport, the root widths are exactly
  375/375 and 305/305 (client/scroll), the badge count is zero, the image loads with
  the unchanged alt, and the console has no warning/error. Keyboard order is Skip →
  Driver → CTA, each with a 3 px visible outline. This is Pages source evidence, not
  a Connect publication receipt.
- **Expected manifest gate (BLOCKED pending pinned regeneration):**
  `Rscript --vanilla scripts/verify_bundle.R` loaded all 46 bundles and indexes,
  then failed closed on exactly `ui.R` and `www/styles.css`. Their committed/new
  MD5 values are `0269b7c678d0e22f55efae8e69095010` →
  `378a4e69dec6606007fdfdf6e4c08709` and
  `7a854fe0d93704c0b3f8b7753e433a6a` →
  `3649840101086fbc7264011193595240`. Do not hand-edit the manifest or generate it
  from this noncanonical macOS/R 4.5.3 library.
- **Exact derived-byte route:** after this source commit is pushed to a review
  branch, dispatch **`Regenerate manifest (manual)`** on that branch (no custom
  inputs). Its pinned Ubuntu 22.04/R 4.5.2 validator uploads
  `small-mammal-manifest-promotion-<source-sha>` and its restricted publisher
  commits the verified `manifest.json` only if the branch still equals that source
  SHA. Ordinary PR CI also exposes `small-mammal-manifest-<source-sha>` after all
  preceding gates pass.
- **Post-merge publication/health route:** Connect is git-backed and watches
  `main`; the reviewed merge is the automatic publication trigger. Confirm Connect
  **Last deployed** and use the signed-in **Republish** control only if it lags.
  Main push also runs **`Verify production after main publication`** / job
  `semantic_health`; `scripts/post_deploy_smoke.sh` rejects host error text and
  requires marker name `ddl-app-ready` (the UI emits content
  `small-mammal-tracker-v1`) on the Connect surface.
- **Writes/cleanup/residual risk:** no push, PR, workflow dispatch, manifest edit,
  Connect action, Pages deployment, production probe, data change, or Driver write
  occurred. Temporary local preview servers were stopped and their agent browser
  tab was closed. Exact manifest bytes, full R fixtures/offline boot, in-app runtime
  geometry, merge identity, Connect restore, and semantic production health remain
  unclaimed until the review/publish ladder runs.
- **Next action:** commit this source candidate locally; then publish it only when
  authorized, run the exact manual manifest workflow, inspect and retain its direct-
  child bot commit, require literal-head CI, merge intentionally, confirm the exact
  Connect-deployed commit, and close with live Pages/Connect 1280/390/320 plus picker
  interaction evidence.

### 2026-08-05 19:50 MST - bslib moving-repository repair / [Codex]

- **Failed-run evidence (FAIL, production unchanged):** manual **Regenerate
  manifest (manual)** run
  [`31066379084`](https://github.com/tgilbert14/NEON-Small-Mammal-Tracker-App/actions/runs/31066379084),
  generate job
  [`92504852729`](https://github.com/tgilbert14/NEON-Small-Mammal-Tracker-App/actions/runs/31066379084/job/92504852729),
  passed every prior dispatch, checkout, pinned-R, dependency-setup, numeric, and
  source/static gate. Its first manifest generation then failed closed: the
  versionless `bslib` request had resolved `0.12.0` from moving repository
  `https://cran.rstudio.com`, while committed `manifest.json` records reviewed
  `bslib` `0.11.0` from the dated Jammy snapshot.
- **Root cause and repair:** the CI `contracts`, scheduled/manual refresh
  `build_candidate`, and manual regeneration `generate` dependency lanes all left
  `bslib` versionless. Each now requests `bslib@0.11.0`. CI and manual regeneration
  move `small-mammal-geo-closure-v4` → `small-mammal-geo-closure-v5`; refresh moves
  `small-mammal-refresh-geo-closure-v4` →
  `small-mammal-refresh-geo-closure-v5`. The cache rollover prevents any earlier
  versionless closure from satisfying the new run.
- **Executable boundary:** `scripts/check_workflow_runtime_budget.mjs` now requires
  the `bslib@0.11.0` request and exact new cache namespace in all three
  manifest-producing jobs, in addition to the existing action pins, cold-build
  budgets, and `cache: always` contract. `scripts/write_manifest.R` and its
  moving-repository gate are unchanged; the repair changes installation inputs,
  not provenance after the fact.
- **Local result (PASS):** Ruby/Psych parsed all three workflows; the enhanced
  workflow runtime/cache contract and an independent exact-count audit passed;
  cover and in-app landing contracts passed; `git diff --check` passed. This local
  macOS/R 4.5.3 library cannot reproduce the authoritative Ubuntu 22.04/R 4.5.2
  dependency installation, so no regenerated manifest or full bundle PASS is
  claimed.
- **Writes/classification:** workflow, executable workflow-contract, and this
  append-only receipt only; classification `suite-platform / release
  determinism`. No app/science/data/manifest/Driver byte, push, dispatch,
  publisher, Connect, Pages, or production state changed.
- **Next action:** commit this repair locally, then push only when authorized and
  redispatch **Regenerate manifest (manual)** from the exact new review head. Treat
  the rolled cache as a cold closure, require generated `bslib` `0.11.0` with dated
  snapshot provenance and no moving `RemoteRepos`, inspect the immutable promotion
  artifact/direct-child bot commit, and require literal-head CI before merge.

### 2026-10-18 - audit items 4, 5, 21, 23: repro tokens, QC card, title/lang, real-tag estimator / [Claude]

- **Source:** TG-Data-Apps `docs/audits/neon-suite-audit-2026-10-18.md` items 4 (P0), 5, 21, 23 and the
  Small Mammal appendix. Lead on Fable 5.1, two Opus 5.5 workers, HK review on Fable.
- **PR #95** `fix/repro-tokens-qc-card-title`: `flag_repro()` exact tokens (SRER reproductive females
  Mar 100 -> 41, May 100 -> 76, Nov 98 -> 22), `unname()` in `individual_qc_flags()` plus a tryCatch
  backstop on the QC card, `page_fillable(title=, lang="en")` with a landing-contract check.
  20 helper checks.
- **PR 2** `fix/closed-capture-real-tags`: marks are real ear tags only (`mam_is_placeholder_tag`),
  dead animals leave M_t, untagged captures added once as known-alive, p-hat on N_marked, Krebs
  Poisson bout limits (1/N inversion only for sumR >= 50), mean-per-grid monthly roll-up with Chao
  log-normal interval and a line break where nights per bout change. Sum N-hat over estimable bouts:
  SRER 5734 -> 5277, ABBY 3411 -> 2598, HARV 11151 -> 7713, JORN 2606 -> 2534; HARV peak month
  2,160 (summed) -> 268 per grid; HARV_001#3 116 -> 42.7. Copy recomputed (HARV ~81% vs JORN ~96%
  completeness, p-hat 0.43 vs 0.66, about 1.5x, with the clamp and add-on caveats). 28 helper checks.
  Numbers and commands: `docs/audit-fixes/2026-10-18-*`.
- **Manifest:** md5 checksums of the changed app files refreshed by text edit; terra 1.8-50, no
  neonUtilities. CI's regenerate-and-compare gate is the authority.
- **Not done:** `data/site_index.rds` still carries the old `mean_p` (picker chips show HARV 0.30);
  k counts capture nights not trapped nights (HK item 5); Individuals tile still counts placeholder
  IDs (tooltip now says so); PR #65 (HK plan) does not cover these items and stays open.
- **Next action:** Tim merges #95 then PR 2 (resolve the trivial `R/helpers.R` / manifest overlap by
  taking PR 2's manifest and re-running the checksum refresh), then dispatches `refresh-data.yml`
  with `skip_download=true` so the indexes rebuild on the new estimator, and curls the live page
  for `<title>` and `<html lang="en">`.

### 2026-10-26 - audit finish round (FINISH-LEDGER small-mammal) / [Claude]

- **Scope:** every Small Mammal finding in `neon-suite-audit-2026-10-18-appendix.md`, the cross-cutting list and
  the ledger items (leaderboard first stage, keepInView, PR #65). Planned and reviewed on Opus 5.5 at max
  (Fable capped); workers on Opus 5.5 at medium. Status file:
  `neon-audit-2026-10-18/reports/status/small-mammal.md`.
- **Route:** one integration branch `finish/small-mammal-2026-10`; full refresh run 40346798927 from it
  (RELEASE-2026 pin and DOI stamp, gridCompletion/samplingImpractical/eventID joined, remarks scrubbed,
  rows sorted, issue log, precipitation day coverage rebuilt); a final skip_download run regenerates
  indexes and manifest; the single PR is `automation/small-mammal-data-refresh` -> `main`.
- **Checks on the finish tree:** helper 63, server 53, provenance, producer 35, app smoke, cover, landing,
  handlers, workflow budget; suite lint 0 red, 0 yellow; local browser walk of the picker, Back/Forward and
  the HARV detection card.
- **Next action:** Tim merges the finish PR; then `post-deploy.yml` must go green on the merged revision
  (it waits for the live `ddl-build` digest). Owner items are in `docs/project-status.md`.

### 2026-12-04 - polish pass: refresh pull plan, individual pickers, phone layout, README / [Claude]

- **Starting state:** branch `polish/2026-12-cleanup` cut from `origin/main` `1dea916` (PR #101,
  merged 2026-10-28T22:00:05Z) in a separate worktree; the owner's checkout was not touched. Live
  `ddl-build` `m-44795b276508675998dc9ab3a890838a` equals main's manifest digest, and the live
  SRER stat cards (9,962 captures, 3,563 individuals, 29 species, 61.5% recapture, 23,963
  trap-nights, 160 legends) equal a local run of `1dea916`. Scheduled refresh run 42376400985
  (2026-11-07) had failed; the 14, 21 and 28 November runs were green calendar-gate skips. No
  open issues; PR #99 open.
- **Changed files and classification:** no statistic, estimator, QC rule, schema, index or
  `data/` byte changed.
  - `8419757` workflow fix, `.github/workflows/refresh-data.yml`: the pull-plan step read the
    release pin with `read -r pin schema < <(Rscript ... cat(...))`; `cat()` prints no newline,
    `read` returns 1 at EOF and `set -e` ends the step silently. The lead's hotfix, PR #102,
    fixed the same line with `cat(..., "\n")` and merged first. The merge of `main` into this
    branch (`45b6419`) kept #102's line and dropped this commit's capture, here-string and
    empty-field `::error::`. What remains of `8419757` is the unused loop variables renamed, so
    actionlint is clean on `refresh-data.yml`.
  - `391036f` product fix, `server.R` + `scripts/test_server.R`: the two individual pickers are
    server-side selectize inputs holding the first 1000 options; `pick_individual()` moved them
    with `selected =` only, so for any animal past rank 999 selectize dropped the old value,
    could not add the new one, and the "" reset `rv$tag`. After any earlier pick, a Size Lab QC
    chip blanked its card within 0.5 s and a QC drill or rank-list pick opened an empty dossier.
    Now the choices are re-sent with `server = TRUE` (Shiny ships the selected row) and each
    observer skips the reload echoes ("" then the tag) of an update made in code. Four new
    server checks fail on `1dea916` at the empty echo and pass now.
  - `a18b989` chrome, `www/app.js`: vibrate only after a real user gesture
    (`navigator.userActivation.hasBeenActive`), which removes Chrome's console error on `?site=`
    deep links.
  - `e69903c`, `ee3f562`, `79a44f5`, `af622e6`, `88bf031`, `83d7bca` UI, copy and a11y: vertical
    MNKA gap labels; phone-width notes for MNKA and the driver ranking (desktop unchanged);
    "captures" not "males and females" in the site summary; thousands separators in the map
    insight; the About refresh sentence; the seasonal card no longer repeats its year count
    ("4 years · 4 yrs, too few for a p" now reads "4 years · too few for a p-value"); stat
    cards keyboard-operable (`role="button"`, `tabindex="0"`, focus ring);
    phone hero and overview doors (Shiny 1.8+ wraps button labels in `span.action-label`); the
    select panel on one line; the species table hidden until a species is picked; one licence
    line in the footer; plotly click sources registered once per session (plotly 4.12.1 warned
    from `onFlushed`, where `suppressWarnings` cannot reach).
  - `383f530`, `d8773a2` removal: the unreachable demo path (`load_demo()`, `DEMO_META`,
    `rv$is_demo`, the demo pill and PDF banner; `DEMO_PATH` kept for offline checks) and three
    unreferenced files (`www/rat-57.gif`, `www/images/nyan-cat.gif`,
    `assets/NEON-SmallMammal-QC_299915_20260619.csv`), each confirmed unreferenced by `git grep`
    including dynamic paths.
  - `8c75ca5`, `f2af39e` docs: README refreshed in the same shape with a seven-step "Use it in a
    minute" walkthrough, 14 new images (1.8 MB total, each under 270 KB; ten old ones removed),
    exact run commands and the suite table; `DEPLOY.md` stale `rsconnect/` step removed;
    `.gitignore` adds `.DS_Store`, `scratch/`, `*.tmp`.
  - `0941069` docs: this entry and the current-state block, `docs/project-status.md`, three
    `.claude/agents/LESSONS.md` lines, and punctuation only in nine older lines of this file
    (em dashes became commas, colons or parentheses; no words changed).
  - After #102 merged: `45b6419` merges `main` (the conflict resolved as above); two docs commits
    update this entry, the current-state block, `docs/project-status.md` and the lessons (two
    new, one corrected). The manifest is CI's validated artifact
    `small-mammal-manifest-6e847d075de5ac730621157cf68d044adb7ae4ce` (run 47462540411, every
    gate green before the expected final diff), copied unedited. Against the committed file it
    drops the two deleted GIFs (122 to 120 files) and changes the seven edited files' checksums.
    The 91 packages are unchanged, terra stays 1.8-50, neonUtilities stays absent, and every
    checksum matches the file on disk. With it, `verify_bundle.R` passes 49 of 49.
- **Learned facts:** 31 of 46 sites have more than 999 individuals (38,903 of 77,939 animals sit
  past the picker's first page). Three "individuals" counts are on screen at SRER: 3,563 on the
  stat card (real ear tags), 3,683 across 28 species in Community Pulse's Hill note
  (`hill_numbers()`), and 3,976 in the sex donut and the plot-map line (any tagID, 413
  placeholders included). "Legends (10+)" counts 160 animals caught 10+ times, while the
  Legendary tier starts at 15 captures (52 animals, `R/helpers.R` rarity case). WebKit sometimes
  reports a benign "ResizeObserver loop completed with undelivered notifications" at a varying
  step: once in a walk of `1dea916`, never in a solo walk of `0941069`, and three times when that
  walk shared the local R process with another browser session. Suite lint on this tree: one red,
  L16 (the playbook stub, owned by PR #99 after NEON-Driver-Cascade #82). CI on `0941069` (run
  47456989979) failed only at the moving-repository gate in "Regenerate a pinned-runtime manifest
  candidate": setup-r added `cran.rstudio.com` beside the 2026-07-15 snapshot, and pak took
  shiny 1.15.0, ggplot2 4.0.5 and rsconnect 1.12.0 from it. Every earlier step passed. #102 set
  `cran:` to the snapshot. The dated snapshot is not byte-stable either: Posit rebuilt glue's
  binary on 2026-12-01, which changed only its `Built` stamp and failed #102's byte-exact manifest
  diff until its validated artifact was promoted (`265fa24`). The 2026-11-07 failure was not
  invisible: the fleet's weekly maintainer queue (TG-Data-Apps #143, updated 2026-11-30) listed
  it, plus October and November as missed months. The probe counts only dispatches on `main`, and
  the 2026-10-26 full run (40346798927) ran on `finish/small-mammal-2026-10`. Nothing in this
  repository reported it.
- **Commands and environment:** macOS 27.2.1 arm64, R 4.5.2 (2025-10-31), Node 24.20.0,
  Playwright 1.62.1 (Chromium and WebKit), ImageMagick 7.1.2, actionlint 1.7.12. Gates as in
  `ci.yml`: parse-all; `test_helpers.R`; `test_provenance.R`; `test_server.R`;
  `test_producer.R`; the index-drift rebuild in a scratch copy; the four `node scripts/check_*`
  contracts; offline source; `verify_bundle.R`. The app ran with `shiny::runApp(port = 8188)`;
  `git archive 1dea916` ran on port 8189 for side-by-side comparisons. The README package list
  installed into an empty library (88 packages) and the app sourced offline from it.
- **Expected/actual:** helper 63, server 57, producer 35, provenance, offline source, indexes
  (3 equal), node contracts and actionlint all PASS. `verify_bundle.R` FAILS only on the
  manifest (two deleted GIFs still listed, seven stale checksums), as expected before the
  pinned CI regeneration. Headless walks on `0941069`, the final source tree (the merge of
  `main` after it changed no app file): SRER, HARV and BARR on every tab in Chromium at 1440
  and 390 px, and SRER, JORN and BARR in WebKit at 375 px. Run one at a time, every walk had 0
  console errors, 0 page errors, 0 output errors, 0 zero-width widgets and 0 overflow; the phone
  walk on `1dea916` had 2 console errors (the vibrate call). Downloads: captures CSV
  9,588,371 B, QC report CSV 294,508 B, series CSV 2,497 B, codebook 6,738 B, report PDF 64,960 B, the trading-card PNG
  717,385 B (decodes), the QC history CSV 493 B (now also after an earlier pick) and the
  compare PDF 49,724 B. Interaction checks (keyboard stat cards, dossier, home range, the env
  overlay, Size Lab pin to QC card to CSV, compare, an unknown `?site=`): 15 of 15 PASS on
  desktop and on phone; before the picker fix the QC card and CSV checks failed in this flow.
  One desktop run made beside the WebKit walk failed "modal pick opens the dossier tab": the
  check waits for 1.5 s without `shiny-busy`, and the shared R process had not yet taken the
  click. Run alone on the same tree it passed 15 of 15.
- **Artifacts:** before/after screenshots (desktop and phone, the first screen and every changed
  region, plus the picker before/after) in the polish workspace's `shots/small-mammal/` folder,
  outside the repo. README images under `assets/`.
- **Invalidated evidence:** the README's old screenshots and its sidebar, `env_demo.csv` and
  one-page report-card claims. My own first reading of the failing QC-card and QC-CSV checks as
  probe timing artifacts was wrong: a fresh session lacked the precondition, an earlier pick.
- **Failures and cleanup:** none outstanding locally. Local servers stopped; scratch files are
  outside the repo.
- **Residual risks:** a pick made in code now reloads up to 1000 picker options per picker (a
  small JSON request); an echo that never arrives would make the next user clear of the picker
  a no-op once. The manifest must come from CI's validated artifact before merge. #102's
  one-line `read` fix keeps no guard of its own: if `producer_lib.R` ever fails to source, the
  step still ends without an `::error::`, though R's own error prints above it. The 2026-12-05
  13:17 UTC scheduled run is the first real test of #102's fix.
- **Ownership/status:** PR #103, a draft; a person merges. No workflow was dispatched and nothing
  was pushed to `main`.
- **Driver implication:** `CONTEXT` / NO DRIVER BYTE CHANGE: no bundle, index, estimator or
  exported column changed.
- **Next action:** require green CI on the manifest commit, merge PR #103 (it no longer races the
  scheduled run), then confirm `post-deploy.yml` and the live `ddl-build`. Check that the
  2026-12-05 13:17 UTC scheduled refresh passes its pull-plan step; if it fails, dispatch one
  full refresh. Proposals not done are in `docs/project-status.md` (failure-notify job, one
  "individuals" definition, the Legends label).

### 2026-12-05 - shared climate layer 2026-12-3 / [Claude]

- **Starting state:** branch `drivers/2026-12-3` cut from `origin/main` `58f9373` (PR #111
  merged) in a separate worktree. The live `ddl-build` is `m-e2b74b157225e27571e8795ed51240f9`,
  the digest of `58f9373`'s manifest, so live runs the 2026-12-1 layer (measured 2026-12-05).
- **Changed files and classification:** card text and one tier; no bundle, index, estimator or
  exported column changed.
  - Release copies, checked by md5: `R/climate.R` (bb8fc3a7), `data/driver_priors.csv`
    (1d82047d), `scripts/test_climate.R` (bd4ad47a); `data/climate.rds` already the release file
    (7996ccc3). The producer: `scripts/refresh_climate.R` (8f24ff05), new
    `scripts/aquatic_sites.csv` (da828f26) and `scripts/make_aquatic_sites.R` (ce81d263).
  - Publish list: `data/driver_priors.csv` joins `APP_FILES` (`ci/app.conf`) and the manifest
    writer; `manifest.json` from `node ci/manifest.mjs fix`. The layer now reads the table beside
    `climate.rds` and hides the cards when it is missing; before the fix `climate_ci_check`
    stopped with "manifest.json does not list data/driver_priors.csv".
  - `ci/test.sh`: `climate_ci_check("data", "terrestrial", "mammal_cpue")` after the climate
    test, and a stop when `data/climate_aquatic.rds` or `data/aquatic_settings.csv` is in this
    app (the aquatic build runs here; `data/*.rds` would publish it).
  - `server.R` one-click scatter note and `scripts/test_server.R` SOAP pin: "5 of 6 year-pairs so
    far." (years for a same-year driver), the card's own sentence.
- **Card changes against live (all 46 sites, committed feed; equal to the release's
  `golden_2026-12-3.rds`):** STER supported to suggestive, "Suggestive, not settled, because the
  expectation was stated with low confidence: p = 0.002 for this one stated test and 0.004 when
  all 3 seasonal drivers on this card are counted."; eight no-driver reasons reworded (ABBY, WREF,
  DELA, DSNY, JERC, LENO, OSBS, TALL); eleven "No clear link yet ... A record this short can only
  show one beyond about r = ..." lines; SRER and KONZ "Suggestive, not settled: p = ..." (was a
  full stop before p); SOAP and TEAK "n of 6 year-pairs so far."
- **Refresh:** the producer packs all of `data/` from the checkout and the publisher unpacks it
  after its wipe, so `climate.rds` and `driver_priors.csv` survive; the regenerated manifest now
  lists both.
- **Commands and environment:** macOS 27.2.1 arm64, R 4.5.2, Node 24.20.0, Playwright 1.62.1,
  actionlint 1.7.12. `BOOT_PORT=7411 bash ci/local.sh` PASS (climate 86 passed, 5 skipped;
  server 72; helpers 80; `verify_bundle.R` 62 passed, 0 failed). Headless Chromium at 1440 and
  390 px, SRER, STER, SOAP, HARV: the card and its detail show the lines above, 0 console errors,
  0 zero-width widgets. PUUM has no bundle here, so no card. Screens in the polish workspace's
  `shots/drivers-v3/small-mammal/`, outside the repo.
- **Residual risks:** `assets/highlight-climate-driver*.png` still show the 2026-12-1 SRER
  caveat ("Suggestive, not settled. p = ..."). On a phone the card can wrap between "r" and
  "= +0.84", and between "p" and "= 0.002" (shared layer spacing).
- **Driver implication:** `CONTEXT` / NO DRIVER BYTE CHANGE: the Atlas feed is unchanged; the
  Atlas takes the same layer in its own sync.
- **Next action:** green CI on the pull request head, a person merges, then confirm the live
  `ddl-build` moves to this branch's manifest digest and the STER card reads suggestive.

### 2026-12-05 - ready after the flush; README driver shots retaken / [Claude]

- **Starting state:** branch `fix/ready-after-flush` cut from `origin/main` `8ae6355` (PR #112
  merged) in its own worktree, per the polish workspace's `TAB-READY-FIX-BRIEF.md`.
- **Defect (measured on `8ae6355`):** `ingest()` queued `nav_select("tabs", land)` for the end of
  its flush but sent `countUp` and `loadDone` at once, so the overlay lifted before the tab switch
  arrived and a tab chosen in that moment was switched back 385 to 795 ms later (cold) or 407 to
  455 ms later (change site). The search tab's "Go to this site" queues
  `nav_select("tabs", "overview")` before `load_site_full()`; for a site already open,
  `load_site()` sent `loadDone` at once with that switch still queued.
- **Changed files and classification:** runtime behavior and tests; no bundle, index, feed or
  number changed.
  - `server.R`: `ingest()` sends `countUp` and `loadDone` from `session$onFlushed(..., once =
    TRUE)`; `load_site()`'s already-open branch sends `loadDone` the same way. The early
    `loadDone` on refused, empty and failed loads is unchanged (no tab switch is queued there).
  - `www/app.js`: `animateCount()` no longer calls `smtLoadDone()`; it renders partway through the
    same flush (values are applied before input updates).
  - New `scripts/test_ready_signal.R` (8 static checks over `server.R` and `www/app.js`, run by
    `ci/test.sh`; the 7 after the first fail on `8ae6355`, and each of three mutations fails its own
    check) and `scripts/check_tab_after_load.mjs` (browser check against a started app: 4 cold
    loads, a change of site that carries Community, "Go to this site" for another site and for
    the open one; exit 0 kept, 1 switched back, 2 could not run).
  - `manifest.json`: checksums for `server.R` and `www/app.js` (`node ci/manifest.mjs fix`).
  - `assets/highlight-climate-driver.png` and `-detail.png` retaken from the running branch with
    the original framing (1280 x 1500 at 2x, `?site=SRER`, Population, the card, then its detail
    dialog; 2396 x 300 and 1600 x 2078 as before). They now show "Suggestive, not settled: p =
    0.046 ..." and the detail's two sources; the README quote of the card ends with that line.
- **Measured (headless Chromium 151, no NEON requests, port 7431; the lead's tab probe and the
  new browser check; "before" is a `git archive` of `8ae6355`, "after" of `ffff907`):**

  | | `8ae6355` | branch |
  |---|---|---|
  | cold `?site=` SRER, HARV, KONZ, 3 runs each: tab kept at ready | 0 of 9 | 9 of 9 |
  | change site in one session, 3 times (the carried tab included): kept | 0 of 3 | 3 of 3 |
  | ready before the hero names the site | 9 of 9, 3 of 3 | 0 of 9, 0 of 3 |
  | hero count-ups at their targets | 12 of 12 | 12 of 12 |
  | `?site=` kept in the address | 12 of 12 | 12 of 12 |
  | console errors at 1440 px, 390 px | 0, not run | 0, 0 (9 of 9 and 3 of 3 kept at 390) |
  | `check_tab_after_load.mjs` | 7 of 7 switched back, exit 1 | 7 of 7 kept, exit 0 |

  Focus: this app moves no focus after a load (the active element is `body` at ready on
  `8ae6355` and on the branch), so there was nothing to keep. The post-deploy smoke reads the
  static `ddl-app-ready` meta, title and `lang` in the first page, which the change does not touch.
- **Learned:** Shiny's `flushOutput()` runs `onFlushed` callbacks in `on.exit`, after the values and
  input messages are sent and even when nothing was pending, and every incoming client message
  calls `requestFlush()`, so a callback registered in an observer fires at the end of that cycle.
- **Commands and environment:** macOS 27.2.1 arm64, R 4.5.2 (shiny 1.14.0, bslib 0.12.0, leaflet
  2.2.3, htmlwidgets 1.6.4), Node 24.20.0, Playwright 1.62.1. `BOOT_PORT=7431 bash ci/local.sh`
  PASS (ready signal 8, helpers 80, server 72, climate 86 passed and 5 skipped, `verify_bundle.R`
  62 passed and 0 failed, boot ok, manifest 125 files match).
- **Residual risks:** the static check finds `load_site()`'s already-open branch by its
  `rv$loaded_key` condition, so a rename fails the check rather than passing it. "Go to this site"
  for a refused or failed site would still switch to Overview after the refusal's immediate
  `loadDone`; the search index and the site index come from the same bundles, so it is not
  reachable in this build, and it is unchanged.
- **Driver implication:** NONE / NO DRIVER BYTE CHANGE.
- **Next action:** green CI on the draft pull request, then a person merges when no refresh run is
  in progress, and the live `ddl-build` moves to this branch's manifest digest.

### 2026-12-06 - dialog header contrast in both themes / [Claude]

- **Starting state:** branch `fix/dialog-header-contrast` cut from `origin/main` `07065bc` (PR #113
  merged) in its own worktree, on the lead's request after the PR #113 report.
- **Defect (measured on `07065bc`):** every dialog's title sits on the `--pine` header bar. In light
  mode the titles read 4.62:1, but the site code beside the title (About, the climate detail) carried
  `opacity: .8` and read 3.55:1. In dark mode the bar brightens to `#38a8e8`, and white text read
  2.65:1 for every title and 2.20:1 for the site code.
- **Changed files and classification:** runtime styling and a test; no bundle, index, feed or number
  changed.
  - `www/styles.css`: `.modal-header .si-code` drops its opacity. In dark mode the header text takes
    the dark-mode page colour `#070d1f` (`--bg`), and a header close button stays dark
    (`filter: none`), as in Vegetation. This file is the suite's canonical chrome, so sibling apps
    that copy it take the change.
  - New `scripts/check_dialog_header.mjs`, run by `ci/test.sh`: reads the header colours and
    `--pine` for both themes from `styles.css`, requires 4.5:1, and requires the site code to carry
    no opacity and a dark-mode header close button to stay dark. It fails on `07065bc`.
  - `manifest.json`: checksum for `www/styles.css` (`node ci/manifest.mjs fix`).
- **Measured (headless Chromium 151, port 7431, `?site=SRER`, no NEON requests):** all 14 dialogs the
  app opens (How SRER was sampled; the climate detail; About SRER; About for an unknown code; Compare
  two sites; Detection is not abundance; the six stat breakdowns; Individuals caught at 2+ grids;
  Possible measurement errors from the Community table's first flag), in light and in dark (through
  the app's own toggle), at 1440 x 900 and 390 x 844: 56 openings on `07065bc` and 56 on the branch,
  all opened. Colours come from the rendered dialog's computed styles, composited over the bar.

  | | `07065bc` light | `07065bc` dark | branch light | branch dark |
  |---|---|---|---|---|
  | title, all 14 dialogs | 4.62:1 | 2.65:1 | 4.62:1 | 7.30:1 |
  | site code (About, climate detail) | 3.55:1 | 2.20:1 | 4.62:1 | 7.30:1 |
  | footer close button text (unchanged) | 3.33:1 | 6.10:1 | 3.33:1 | 6.10:1 |

  No dialog has a close button in its header; each closes from its footer ("Close", or "Got it" on
  Detection is not abundance), visible in every opening. The title icons take the title colour. No
  title overflows its header at 390 px, every header is in view, and the console has 0 errors in all
  eight passes.
- **Open item for the lead:** the footer close button reads 3.33:1 in light mode (`#e0685a` text and
  border on white, 15 px, weight 500): visible, but under 4.5:1 for its text. Its colour is the
  theme's `secondary` (`global.R:515`), which other buttons share, so it is left for a separate
  decision.
- **Commands and environment:** macOS 27.2.1 arm64, R 4.5.2 (shiny 1.14.0, bslib 0.12.0), Node
  24.20.0, Playwright 1.62.1. `BOOT_PORT=7431 bash ci/local.sh` PASS (dialog header light 4.62:1
  and dark 7.30:1, ready signal 8, helpers 80, server 72, climate 86 passed and 5 skipped,
  `verify_bundle.R` 62 passed and 0 failed, boot ok, manifest 125 files match).
- **Residual risks:** 4.62:1 in light mode is close to the 4.5:1 line; a lighter `--pine` would cross
  it, and `scripts/check_dialog_header.mjs` would fail first.
- **Driver implication:** NONE / NO DRIVER BYTE CHANGE.
- **Next action:** green CI on the draft pull request, then a person merges when no refresh run is in
  progress.

### 2026-12-06 - leaderboard setter priority, the overlay's 5 s lift, the Species dialog title / [Claude]

- **Starting state:** branch `fix/setter-priority` cut from `origin/main` `2f0087c` (PR #114 merged) in
  its own worktree, a bounded worker for the lead after the 2026-12-06 phone-flush review (Water
  Chemistry PR #40). No refresh run in progress when pushed.
- **Changed files and classification:** runtime behaviour and copy, plus checks; no bundle, index, feed
  or number changed.
  - `server.R`: the `observe()` that sets `rv$lb_view` runs at `priority = 100`. The leaderboard, its
    banner and the podium read `rv$lb_view` beside `input$leaderCat`; at priority 0 a category change
    could run them first and invalidate them again in the same flush, which Shiny 1.14's browser refuses
    when the output was reported hidden in that message. Latent: no session fails on `main`.
  - `www/app.js`: the 5 s lift inside the 90 s safety net is stored in `smtSafetyTimer`
    (`smtSafetyTimer = setTimeout(smtLoadDone, 5000)`), as in Vegetation, so `smtLoadDone()` and the next
    `smtLoadStart()` clear it.
  - `R/helpers.R` and `server.R`: the Species stat dialog reads "Species, ranked by captures" / "Every
    species caught here, most captures first" (it lists `species_summary()` order, which is by captures),
    and the Species card's tooltip says "Click for species ranked by captures."
  - New `scripts/test_setter_priority.R` (run by `ci/test.sh`); new checks in
    `scripts/test_ready_signal.R` and `scripts/test_helpers.R`; a clock check in
    `scripts/check_tab_after_load.mjs`. Every new check fails on `2f0087c`: "the rv$lb_view observer
    runs before the outputs (priority 0 by default, needs above 0)"; "every timer smtLoadStart() sets is
    stored in smtSafetyTimer (1 of 2)"; "the Species stat dialog says it ranks by captures"; and the
    browser check's fourth safety-net case (below).
  - `manifest.json`: checksums for `server.R`, `R/helpers.R`, `www/app.js` (`node ci/manifest.mjs fix`).
- **Measured (the app run with `SMT_LIVE=0`, no NEON token, every non-local request refused):**
  - Phone probe, six sessions (four at 390 px, two at 1440 px; a picker load or a cold `?site=SRER`,
    then a switch to HARV), on `2f0087c` and on the branch: 6 of 6 sessions pass both times, 12 of 12
    loads name the site, 0 console errors at 390 and 1440 px, 0 refused flushes, 0 flushes with an
    output run twice.
  - Hall of Fame, Heaviest then Most caught, at 1440 and 390 px: the leaderboard, its banner and the
    podium run once each, in one flush, on `2f0087c` and on the branch. The priority removes the order
    dependence; no double run was seen before it.
  - The Species dialog at SRER reads "Species, ranked by abundance" / "Every species caught here, most
    common first" on `2f0087c` and "Species, ranked by captures" / "Every species caught here, most
    captures first" on the branch, at 1440 and 390 px; the first row is Dipodomys merriami, 3,148
    captures, both times.
  - `scripts/check_tab_after_load.mjs`: 7 of 7 loads keep the chosen tab on both. The safety net passes
    4 of 4 on the branch and fails 1 of 4 on `2f0087c`: after a start right after a loadDone at 92 s,
    the earlier load's 5 s lift closes the new overlay ("the overlay is down (expected up)").
- **Commands and environment:** macOS 27.2.1 arm64, R 4.5.2 (shiny 1.14.0, bslib 0.12.0), Node
  24.20.0, Playwright 1.62.1 (Chromium 151). `BOOT_PORT=7490 bash ci/local.sh` PASS (ready signal 11,
  setter priority 3, helpers 81, server 72, climate 86 passed and 5 skipped, `verify_bundle.R` 62
  passed and 0 failed, boot ok, manifest 125 files match).
- **Open items for the lead:** the Species dialog's insight line still says the top species "dominates"
  and that "the bottom of the list is where the rare finds hide"; both read captures as abundance. The
  overlay's note is not reset at a new start, so after one 90 s note every later load in that session
  shows "Still working..." from its first second (the fourth safety-net case shows it). This app moves
  no focus after a load (12 of 12 loads in the lead's probe end on `<body>`).
- **Driver implication:** NONE / NO DRIVER BYTE CHANGE.
- **Next action:** green CI on the draft pull request, then a person merges when no refresh run is in
  progress.

### 2026-12-06 - focus moves to the hero band after a load that opened a site / [Claude]

- **Starting state:** branch `fix/focus-after-load` cut from `origin/main` `5cee743` (PR #115 merged)
  in its own worktree, a bounded worker for the lead. The lead's decision on items 4 and 5 (option c):
  Mosquito's focus after a load with Water Chemistry's guard, in Inverts, Phenology and this app.
  Before: the app moved no focus after a load; 12 of 12 loads in the lead's probe ended on `<body>`.
- **Changed files and classification:** runtime behaviour, one CSS rule pair, checks; no bundle,
  index, feed or number changed.
  - `server.R`: `ingest()`'s `loadDone`, sent from `session$onFlushed()`, now carries `list(ok = TRUE)`.
    Every other `loadDone` still sends `list()`: no captures, a refused code, an empty site, the
    bundle-only build, a failed fetch, and a site that is already open (`load_site()`, "Already open,
    so nothing loads"). The hero's outer div is now `div(class = "hero-band", ...)`; the band had no
    class, so there was nothing to focus.
  - `www/app.js`: `smtFocusHeroBand()` and `smtFocusHeroOnNextRender()` from Mosquito `aa0426a`, the
    guard from Water Chemistry `0adbb69` (`wcFocusBand`). The `loadDone` handler lifts the overlay,
    then on ok focuses `#heroStats .hero-band` (`tabindex="-1"`) unless the person is on a visible
    control outside the splash and the map popup. It focuses with `preventScroll`; when the band's
    top is off screen (a picker load leaves the page where the map was) the page goes to the top. A
    scroll still running at ready is stopped first (an instant `scrollTo` to the current position): in
    My Little Inverts, whose `html` has `scroll-behavior: smooth`, a running scroll carried a band that
    took focus in view off screen. If the band is not in place at ready, focus waits for the hero's
    next render (15 s limit).
  - `www/styles.css`: the picker's ring (`.picker-start:focus-visible`, 3 px `var(--sky)`, offset
    6 px, radius 8 px) on the band for keyboard focus; none for pointer focus. `--sky` #2f8fc4 on the
    light page `--bg` #eef3fb is 3.2:1; #5cc6f5 on the dark `--bg` #070d1f is about 10:1 (computed).
  - `scripts/test_ready_signal.R`: five new checks (16, was 11): `ingest()`'s flushed `loadDone` is the
    one that carries `ok = TRUE`; the hero renders `div(class = "hero-band")`; the handler lifts the
    overlay, then focuses only on ok, and nothing else calls `smtFocusHeroBand()`; the focus keeps the
    guard, stops a running scroll, sets `tabindex -1`, uses `preventScroll` and scrolls to the top only
    when the band is off screen; the ring. The `smtLoadDone()` check reads the multi-line handler. On
    `5cee743` the first new check fails ("server.R: ingest()'s loadDone from session$onFlushed()
    carries ok = TRUE; ..."), and each of 14 mutants fails the matching check (the ok moved to a
    refused, an already-open or no send; no class; no ok gate; no guard; no splash and popup in the
    guard; no `preventScroll`; always to the top; no `tabindex`; no scroll stop; no ring; an extra
    focus caller; an extra `smtLoadDone()` caller).
  - `manifest.json`: checksums for `server.R`, `www/app.js`, `www/styles.css` (`node ci/manifest.mjs fix`).
- **Measured** (`git archive` of `5cee743` and of the branch, the app run with `SMT_LIVE=0`, no NEON
  token, every non-local request refused; one session per width: cold `?site=SRER`, then picker
  switches; a second session for the cold case with the help button focused before ready):

  | at 1440 and 390 px | `5cee743` | branch |
  | --- | --- | --- |
  | cold `?site=SRER` | `<body>` (no band element) | band focused, ring shown, in view, scrollY 0 |
  | switch by key (Enter on HARV's Explore) | `<body>`, page left 725 / 917 px down | band focused, ring shown, in view, scrollY 0 |
  | switch by mouse (SRER's Explore) | `<body>`, page left 962 / 1096 px down | band focused, no ring (pointer), in view, scrollY 0 |
  | help button focused before ready, switch | help button, page left 905 / 1108 px down | help button, page left 905 / 1108 px down |
  | help button focused before ready, cold `?site=SRER` | help button | help button |
  | a smooth scroll from 0 to 700 px running at ready | `<body>`, page at 700 px | band focused, in view, scrollY 0 |
  | refused (`siteExplore` ZZZZ, focus on `<body>`) | `<body>`, `loadDone` `[]` | `<body>`, `loadDone` `[]` |
  | console errors | 0 | 0 |

  The band's computed outline on keyboard focus is `solid 3px rgb(47, 143, 196) offset 6px`; screenshots
  at 1440 and 390 px show the whole ring, and no ancestor clips it. `scripts/check_tab_after_load.mjs`
  on the branch: 7 of 7 loads keep the chosen tab (cold SRER, JORN, HARV, KONZ; change site; search,
  including "Go to this site" for the site already open) and 4 of 4 safety-net checks pass (exit 0).
- **Commands and environment:** macOS 27.2.1 arm64, R 4.5.2 (shiny 1.14.0), Node 24.20.0, Playwright
  1.62.1 (Chromium 151). `BOOT_PORT=7499 bash ci/local.sh` PASS (ready signal 16, setter priority 3,
  helpers 81, server 72, climate 86 passed and 5 skipped, `verify_bundle.R` 62 passed and 0 failed,
  boot ok, manifest 125 files match). No refresh run in progress when pushed.
- **Not verified:** WebKit and Firefox (Chromium only), a screen reader's reading of the focused band,
  a real phone, the deployed app, and the next-render fallback (in every measured load the band was in
  place at ready).
- **Open items for the lead:** a site that is already open sends `loadDone` without ok, so it moves no
  focus. The Search tab's "Go to this site" for that site switches to Overview and hides the button
  that had focus; sending ok there too would put focus on the band (the guard still leaves a person on
  a visible control). One line in `load_site()` and the first new check, if wanted.
- **Driver implication:** NONE / NO DRIVER BYTE CHANGE.
- **Next action:** green CI on the draft pull request, then a person merges when no refresh run is in
  progress.

### 2026-12-06 - the overlay's note is reset at each start; the Species dialog's insight line / [Claude]

- **Starting state:** branch `fix/overlay-timer` cut from `origin/main` `dd8eb38` (PR #116 merged) in
  its own worktree, a bounded worker for the lead. The two open items from the setter-priority entry
  above: the overlay's note was not reset at a new start, and the Species dialog's insight line read
  captures as abundance.
- **Changed files and classification:** runtime behaviour, one dialog sentence, checks; no bundle,
  index, feed or number changed.
  - `www/app.js`: `smtLoadStart()` keeps the overlay note's own text (from `ui.R`, "Building the
    leaderboard, maps, and charts.") in `data-base` on its first run and puts it back at every start,
    before it sets the safety timer, as Plant Phenology's `smtLoadStart()` does (`75086d6`). The 90 s
    step writes to that same element. Before, after one 90 s note every later load in the session
    opened with "Still working..." from its first second.
  - `R/helpers.R`: `stat_breakdown(..., "species")` insight. Was "The *X* dominates; the bottom of the
    list is where the rare finds hide."; now "*X* has the most captures: N, recaptures included." When
    more than one species shares the top count (a short date window can tie), it names each one and
    says "have the most captures: N each". Over the full record no committed site ties at the top
    (46 of 46 bundles, R 4.5.2 on this Mac), so every site's line names one species there.
  - `scripts/test_ready_signal.R`: one new check (17, was 16), "smtLoadStart() puts the overlay's first
    note back before it sets the safety timer". It fails on `dd8eb38` (the new script run in a
    `git archive` of `dd8eb38`).
  - `scripts/test_helpers.R`: one new check (82, was 81) on the fixture already there (5 captures of
    one Neotoma albigula, 3 of three Dipodomys merriami) and a tie made from it (3 and 3). It fails on
    `dd8eb38`.
  - `scripts/check_tab_after_load.mjs`: the safety net runs at 1440 and 390 px and reads the note at
    every start: the 90 s note 92 s into a first start, then the page's own note at a start right after
    a loadDone and 10 s later, and the same for a second start with no loadDone between (new case).
    8 checks per width, 16 in all (was 4).
  - `manifest.json`: checksums for `R/helpers.R` and `www/app.js` (`node ci/manifest.mjs fix`).
- **Measured** (`git archive` of `dd8eb38` and the branch, each run with `SMT_LIVE=0`, no NEON token,
  every request to neonscience.org refused):

  | | `dd8eb38` | branch |
  | --- | --- | --- |
  | `check_tab_after_load.mjs`, loads that keep the chosen tab | 7 of 7 | 7 of 7 |
  | safety net, checks passed (1440 and 390 px) | 8 of 16 | 16 of 16 |
  | a second start 92 s into a first, with or without a loadDone between | up, note "Still working. A large site or a slow NEON Portal..." | up, note "Building the leaderboard, maps, and charts." |
  | the same start 10 s later | up, the 90 s note | up, the page's note |
  | Species dialog insight at SRER, 1440 and 390 px | "The Dipodomys merriami dominates; the bottom of the list is where the rare finds hide." | "Dipodomys merriami has the most captures: 3,148, recaptures included." |
  | console errors (both pages, both widths) | 0 | 0 |

  The overlay stayed up 10 s after a second start on both trees: the 5 s lift has been stored in
  `smtSafetyTimer` since PR #115. The dialog's first row is the same on both (Dipodomys merriami, 3,148
  captures, 1,062 ear-tagged individuals, 59 untagged captures); the insight wraps to two lines at
  390 px with no overflow.
- **Commands and environment:** macOS 27.2.1 arm64, R 4.5.2 (shiny 1.14.0, bslib 0.12.0), Node 24.20.0,
  Playwright 1.62.1 (Chromium 151). `BOOT_PORT=7703 bash ci/local.sh` PASS (ready signal 17, setter
  priority 3, helpers 82, server 72, climate 86 passed and 5 skipped, `verify_bundle.R` 62 passed and
  0 failed, boot ok, manifest 125 files match).
- **Not verified:** WebKit and Firefox (Chromium only), a real phone, the deployed app, and a real slow
  load (the check calls `smtLoadStart()` with no load behind it on Playwright's clock).
- **Open items for the lead:** the 90 s note says "You can close this and try again.", but this
  overlay has no close control (`ui.R` `loadOverlay`: title, site, bar and note only); Plant Phenology's
  overlay has one (`load-close`). Either add a close button or drop that sentence.
- **Driver implication:** NONE / NO DRIVER BYTE CHANGE.
- **Next action:** green CI on the draft pull request, then a person merges when no refresh run is in
  progress.

### 2026-12-06 - climate layer 2026-12-4, card statistics on one line, the overlay note, the CI template / [Claude]

- **Starting state:** branch `layer/2026-12-4` cut from `origin/main` `3bfea15` (PR #117 merged) in its
  own worktree, a bounded worker for the lead (the rollout of climate layer 2026-12-4 and the suite CI
  guard). It closes the open item above: the lead chose to drop the 90 s note's offer to close the
  overlay.
- **Changed files and classification:** shared layer (wording only), page text, checks, CI template; no
  bundle, index, feed or number changed.
  - `R/climate.R`, `data/driver_priors.csv`, `scripts/test_climate.R`: copied byte for byte from the
    2026-12-4 release (md5 `e30e92d5…`, `97cccfda…`, `14b198e3…`, each equal to the release table).
    `data/climate.rds` is unchanged (`7996ccc3…`). The producer files already match the release
    (`scripts/refresh_climate.R` `8f24ff05…`, `scripts/aquatic_sites.csv` `da828f26…`,
    `scripts/make_aquatic_sites.R` `ce81d263…`; unchanged since 2026-12-3), so they were not copied.
    What a reader sees change: the reason under "Why this driver" at JORN and SRER; SJER, SOAP and
    TEAK; and CLBJ, CPER, DCFS, KONA, KONZ, NOGP, OAES, STER and WOOD. No card line.
  - `server.R`: `climate_nbsp()` on the card's setting, driver and caveat lines (441 to 443), the "in
    context" line (500), the modal's setting line (519) and the association scan's "shuffle-null p"
    (407, `output$envCorrNote`, page only). Not the "Why this driver" line (520) and not the scan
    chart's own note (616, a plotly annotation).
  - `scripts/test_climate_card.R` (new, run by `ci/test.sh`): two static checks over `server.R`. Both
    fail on `3bfea15`, and one-line mutations of this branch fail them one at a time (the "in context"
    line unwrapped; the shuffle-null p unwrapped).
  - `www/app.js`: the 90 s note. Was "Still working. A large site or a slow NEON Portal can take a bit.
    You can close this and try again."; now "Still working. A large site or a slow NEON Portal can take
    a bit." The overlay has no control that closes it; it lifts by itself 5 s after the note.
  - `scripts/test_ready_signal.R`: one new check (18, was 17): the 90 s note offers no way to close the
    overlay while the overlay in `ui.R` holds no button or link. It fails on `3bfea15`, and it passes
    on `3bfea15` once a button is added to the overlay, so it reads the control, not only the words.
  - `scripts/check_tab_after_load.mjs`: at 91 s and 92 s the safety net also checks that the note offers
    no way to close an overlay with no control. 10 checks per width, 20 in all (was 16).
  - The CI template from TG-Data-Apps `990deec` (`neon-ci-sync.mjs --write`): `.github/workflows/check.yml`,
    `ci/README.md`, `ci/local.sh`, `ci/parse.R`, `ci/phone.mjs`, `ci/setter-priority.R` and
    `ci/setter-priority.allow` (no entry); the 15 shared files equal the template byte for byte.
    `ci/app.conf` gains `PHONE_SITES="SRER HARV"`, `PHONE_PICKER="map #pickerMap"` and
    `PHONE_ENV="SMT_LIVE=0"`.
  - `manifest.json`: checksums for `R/climate.R`, `data/driver_priors.csv`, `server.R` and `www/app.js`
    (`node ci/manifest.mjs fix`).
- **Measured** (`git archive` of `3bfea15` and the branch, each run with `SMT_LIVE=0`, no NEON token,
  outside HTTP refused). Each statistic is a DOM Range from its letter to the end of its value;
  `getClientRects()` tops more than 2 px apart are separate lines.

  | | `3bfea15` | branch |
  | --- | --- | --- |
  | statistics split at 375 and 1440 px (SRER and JORN: r and p; DSNY: 16 °C; card, modal and the scan's p; 18 measured) | 1: JORN at 375 px, "about r =" ends one line and "±0.67." starts the next | 0 |
  | the same card and scan at every width from 320 to 440 px, step 2 (488 statistic-widths) | 44 split, at 42 widths | 0 |
  | the 90 s note on Playwright's clock at 390 px (0 controls in the overlay; down by 96 s on both) | "Still working. A large site or a slow NEON Portal can take a bit. You can close this and try again." | "Still working. A large site or a slow NEON Portal can take a bit." |
  | this branch's `check_tab_after_load.mjs`, SRER and JORN: loads that keep the chosen tab | 5 of 5 | 5 of 5 |
  | the same run, safety-net checks passed (1440 and 390 px) | 16 of 20 (the four new note checks fail) | 20 of 20 |
  | console errors | 0 | 0 |

- **Commands and environment:** macOS 27.2.1 arm64, R 4.5.2 (shiny 1.14.0, bslib 0.12.0), Node 24.20.0,
  Playwright 1.62.1 (Chromium). `BOOT_PORT=8901 bash ci/local.sh` PASS with Playwright (215 s; "setters
  ok: 44 observers in 9 R files", ready signal 18, setter priority 3, helpers 82, server 72, climate 90
  passed and 6 skipped, climate card 2, `verify_bundle.R` 62 passed and 0 failed, boot ok, "phone ok:
  ?site=SRER, then HARV through the picker, at 390 px ... no update refused", manifest 125 files match).
  `NODE_PATH=/nonexistent BOOT_PORT=8911 bash ci/local.sh` PASS with one skip line for the phone
  session (197 s).
- **Not verified:** WebKit and Firefox (Chromium only), a real phone, the deployed app, and a real slow
  load.
- **Open item for the lead:** the note's "or a slow NEON Portal" is true only where the app fetches
  live. On Connect `manifest.json` lists no neonUtilities, so `LIVE_FETCH` is FALSE (`global.R:108`) and a
  site load reads the bundles only. "Still working. A large site can take a bit." would be a one-line
  change in `www/app.js`; both new note checks pass either way.
- **Driver implication:** NONE / NO DRIVER BYTE CHANGE (the Atlas takes the layer in its own sync).
- **Next action:** green CI on the draft pull request, then a person merges when no refresh run is in
  progress.

### 2026-12-09 - the catch index and the monthly scan leave out calendar months trapped in one year only / [Claude]

- **Starting state:** branch `fix/index-month-contrast` cut from `origin/main` `2ebff84` (PR #118
  merged) in its own worktree, a bounded worker for the lead (batch 2026-12-09, the index brief). A
  calendar month trapped in only one year at a site read exactly 0 against its own mean, which pulled
  the month-adjusted index toward 0 and added a point with no year-to-year signal to the monthly scan.
- **Changed files and classification:** index method, feed bytes, scan method, page text, checks, README
  shots. The pooled rate, the effort tables and the contract name do not change.
  - `R/helpers.R`: `month_has_comparison()`, the one rule (a calendar month counts when 2 or more years
    at the site trapped it), and `.keep_compared_months()`; `env_corr_scan()`, `env_corr_pvalue()` and
    `env_response_points()` keep only those months.
  - `R/seasonal_env.R`: `annual_cpue_index()` averages compared plot-months only; `n_months` and
    `trap_nights` count them, `n_months_all` and `trap_nights_all` keep the year's own; a year with none
    has `index` NA and `ok` FALSE.
  - `R/sampling_notes.R`: `effort_by_year()` reads the `_all` columns; `annual_signals()` gives the index
    row its own thin flag and note (`index_thin_reason()`, `INDEX_NO_COMPARISON_NOTE`), the pooled row
    as before; the thin rule and the index text carry the new sentence.
  - `data/annual_signals.rds` rebuilt (`scripts/build_annual_signals.R`; md5 `31b68125...`, the same
    bytes twice); `scripts/build_annual_signals.R` prints the index-thin count.
  - `scripts/verify_bundle.R`: an oracle from raw trapStatus codes 2 to 6 (the years with no compared
    month are exactly the rows with no value), and every effort-thin year is index-thin.
  - `scripts/test_helpers.R`: 7 new checks and 2 anchors changed on purpose (item 9's fixture; SRER
    2016 -3.92 to -4.55); 89 in all.
  - `ui.R`, `server.R`, `README.md`: the sentence where the index and the scan are defined; the README
    quote p 0.046 to 0.042; the driver detail's "Years left out for thin sampling." reads "Years left
    out." (it now lists index-thin years too).
  - `assets/highlight-climate-driver.png` and `-detail.png` retaken at the documented framing (1280 x 1500
    at 2x, `?site=SRER`; 2396 x 300 and 1600 x 2116).
  - `manifest.json`: checksums (`node ci/manifest.mjs fix`).
- **Measured** (46 sites, a `git archive` of `2ebff84` beside the branch; full tables in the pull request):

  | | `2ebff84` | branch |
  | --- | --- | --- |
  | index rows that move (more than 1e-6) | | 26 (14 by more than 0.5, 6 by more than 1) |
  | index rows with no value (thin, with the note) | 0 | 3: LAJA 2016, MLBS 2017, MLBS 2020 |
  | thin index rows; index years that pass the floor | 46; 364 | 53; 357 |
  | pooled rows (410), all 9 columns | | identical |
  | `effort_by_year()`; the PDF sampling page (`pdftotext`); the in-app sampling dialog HTML | | identical at 46 of 46, each |
  | driver card rows that move (16 sites state a lead); tier moves | | 9 rows; 0 (SRER p 0.046 to 0.042, CPER 11 to 10 pairs and p 0.061 to 0.086, TEAK 3 to 2 pairs) |
  | monthly scan points | 1,617 | 1,580 (37 left at 24 sites); GUAN under the 8-point floor; STEI's card word Apparent to Strong (p 0.020 to 0.000) |
  | browser, SRER, LAJA, CPER, GUAN at 390 and 1440 px: console errors; page wider than the viewport | 0; no | 0; no |

- **Commands and environment:** macOS 27.2.1 arm64, R 4.5.2 (shiny 1.14.0, bslib 0.12.0), Node 24.20.0,
  Playwright 1.62.1 (Chromium 151.0.7922.34), pdftotext 26.08.0; apps run with `SMT_LIVE=0`, no NEON
  token, outside HTTP refused. `BOOT_PORT=7921 bash ci/local.sh` PASS (12:55 to 12:59: setters 44, ready
  signal 18, setter priority 3, helpers 89, server 72, climate 90 passed and 6 skipped, climate card 2,
  `verify_bundle.R` 64 passed and 0 failed, boot ok, phone ok, manifest 125 files match).
- **Not verified:** WebKit and Firefox, a real phone, the deployed app, the Atlas reading the rows with no
  value (each has a note, which its adapter requires), and the scan's null calibration after the change.
- **Open items for the lead:** `204c407` (the response scatter reads the scan's months) is beyond the
  brief's list and can be dropped on its own. STEI's scan card moves from Apparent to Strong: its p comes
  from a 40-month circular-shift null that steps by about 0.025, and 0.020 sat on the 0.02 gate. The feed
  note is the brief's sentence as a lower-case fragment, like every feed note. Older, not from this change:
  `docs/DATA-TAKEAWAYS.md:65` says best-lag |r| "never exceeds ~0.5" beside ONAQ's +0.65, and
  `scripts/measure_science_finish.R` calls `seasonal_driver_links()`, which `2ebff84` no longer has.
- **Driver implication:** DRIVER BYTE CHANGE: `data/annual_signals.rds` (neon-annual-signals-v1; index
  rows only). The Atlas takes it in its own sync; not touched here.
- **Dialog focus (the last commit):** `www/dialog-focus.js`, the shared block version 4 (md5 `8f62d373fa194fc91c31a124a2ef33ed`), loaded in the `ui.R` head right after `www/pincards.js` with the same `asset_url()` cache-buster; `ci/phone.mjs` and `ci/README.md` are the suite template's, the openers are in `ci/app.conf`, and the Compare chain is `scripts/check_dialog_chain.mjs`.
- **Next action:** the lead reviews the numbers and the open items on the draft pull request; a person
  merges when no refresh run is in progress.

### 2026-12-15 - climate layer 2026-12-15, the monthly scan's exact p and 0.05 gate, the help popup's padding / [Claude]

- **Starting state:** branch `fix/exact-scan-p` cut from `origin/main` `2dcc9e3` (PR #119 merged) in its
  own worktree, a bounded worker for the lead (batch 2026-12-15: the every-app layer item first, then
  the scan p and the help popup). The small mammal specialist's ruling on the p, accepted by the lead,
  set the method and the gate.
- **Changed files and classification:** shared layer (copy), page text, scan method and gate, checks,
  docs. `data/` and the Atlas feed do not change.
  - `R/climate.R`, `scripts/test_climate.R`: the 2026-12-15 release byte for byte (md5 `846fe21e...`,
    `7d518b0a...`); `climate_nbsp()` also binds <, >, the two or-equal signs and their HTML names.
  - `ui.R`: the Population tab's "Driver comparison" popover sentence holding "r = -0.50" goes through
    `climate_nbsp()`; `scripts/test_climate_card.R` check 3 reads every statistic typed into `ui.R`.
  - `R/helpers.R`: `env_corr_pvalue()` runs each of the ny - 1 circular shifts once, p =
    (n_beat + 1) / (scored + 1); `nperm` and `seed` are removed (no caller needs them; every caller is
    updated); it also returns `n_shifts`, `n_beat` and `p_floor`. `env_p_words()` and
    `env_p_floor_words()` print it.
  - `server.R`: `ENV_P_GATE` 0.05 with its reason; the card reads "shuffle-null p = 0.025 (best of 39;
    the smallest 40 months allow)" and the ranking caption "top bar shuffle-null p = 0.025, the
    smallest 40 months allow"; three decimals everywhere the p is shown, never 0.000.
  - `scripts/test_helpers.R` (94, 5 new), `scripts/test_server.R` (73, 1 new; the literal 0.02 values
    read `ENV_P_GATE`, and one check pins it at 0.05).
  - `scripts/measure_env_null_calibration.R` (exact p, five sites, pooled rows),
    `docs/audit-fixes/2026-12-15-env-null-calibration.md` (new; calibration, the 37-site table, limits),
    the 2026-10-22 doc marked superseded, `docs/project-status.md`.
  - `www/app.js`: `smtSwal()`; the "How it works" dialog (`www/confirm.js`) and the two "Couldn't save
    the card" errors open through it. `scripts/check_popup_padding.mjs` (new, run by `ci/test.sh`).
    `www/dialog-focus.js` is not touched.
  - `manifest.json`: checksums (`node ci/manifest.mjs fix`).
- **Measured** (`git archive` of `2dcc9e3` and of the branch, `SMT_LIVE=0`, no NEON token, outside
  HTTP refused):

  | | `2dcc9e3` | branch |
  | --- | --- | --- |
  | r or p statistics split across lines at 320, 375 and 390 px, SRER, JORN and STEI (every tab, the stat-card and climate dialogs, the five Population popovers) | 3 of 33: the popover's "r = -0.50" at 320 px at each site | 0 of 33 (0 of 48 with KONA) |
  | scan p over the 46 bundles: sites with a p; a p of 0 | 37; 2 (STEI, KONA, printed 0.00) | 37; 0 (STEI 0.025, KONA 0.032) |
  | P(p < gate) with no real link | gate 0.02 on the sampled p: 1.8 to 5.5% per cell, three sites (2026-10-22) | gate 0.05 on the exact p: 4.58% pooled over SRER, HARV, JORN; 4.15% over five sites (cells 1.25 to 7.25%) |
  | `<body>` inline right padding after "How it works" closes, 1440 and 390 px | 24px and 12px; after 1440 to 390 px, 24 px right and 12 px left | none and none; after either resize, equal sides |
  | scan p, seconds per site (median) | 0.21 | 0.03 |
  | ranking caption at 320 px | its first characters cut off, 25 to 27 px left of the chart | the same, 25 to 33 px (SRER's "p = 0.675" is one digit longer); none at 390 px |
  | console errors in these runs | 0 | 0 |

  Card words against `2dcc9e3`: none change in the default view, none for any of the 193 driver picks
  (149 show a card), and the auto overlay stays at the same 2 sites. STEI stays Strong, KONA Moderate.
  The before and after p for the 37 sites is in the 2026-12-15 calibration doc.
- **Commands and environment:** macOS 27.2.1 arm64, R 4.5.2 (shiny 1.14.0, bslib 0.12.0), Node
  24.20.0, Playwright 1.62.1 (Chromium 151.0.7922.34). `Rscript --vanilla
  scripts/measure_env_null_calibration.R 400` (1 min 57 s). `BOOT_PORT=8817 bash ci/local.sh` PASS
  (popup padding 4, ready signal 18, setter priority 3, helpers 94, server 73, climate 91 passed and 6
  skipped, climate card 3, `verify_bundle.R` 64 passed and 0 failed, boot ok, phone ok, manifest 126
  files match). Each new check fails on `2dcc9e3`, run from a copy of the old files beside the new
  scripts: the gate pin and the three-decimal card (p 0.666 printed 0.67), the count over every shift
  (0.110 against 5/36), exactly 1/36 (0), identical under another generator (0.110 then 0.116), never
  0, the popover statistic, and the popup check (three direct `Swal.fire()` popups).
- **Not verified:** WebKit and Firefox, a real phone, the deployed app, the two save-card error
  popups in a browser (their path needs html-to-image to fail; the static check covers them), and
  the scan's power.
- **A picked driver's own p (the lead's addition, same day):** `env_driver_pvalue()` counts, from the
  rotations `env_corr_pvalue()` already ran (now kept as `shift_best`, with the search's unrounded r
  per driver and lag as `grid`), the rotations whose best |r| over the whole search reaches the
  picked driver's own unrounded |r| at the lag its card shows; p = (n_beat + 1) / (scored + 1). A
  pick reruns no rotation. The card's word, printed p, "smallest N months allow" words and faded
  rail use it; the ranking caption uses the top bar's own p; the auto overlay keeps the top driver's
  (`env_pval()`). Over the 46 bundles: all 149 picked cards are inside the search with the same
  rounded r and months; no default card changes (44 of 44 top bars are the search's best, same p);
  two picked words change, both at STEI, Moderate to Apparent: air temperature (lag 6, r +0.50, p
  0.025 to 0.975) and plants flowering (lag 2, r +0.41, p 0.025 to 1.000). Tests that fail on
  4724d1d: the hand count for a non-top driver on a two-driver fixture (0.333 against the top's
  0.167) in `test_helpers.R`, and STEI with air temperature picked in `test_server.R` (the head
  printed 0.025; with only the new helper added it still fails, so the card is what is tested).
  The calibration doc has the section and table.
- **The ranking's phone caption (the lead's addition, `www/styles.css` only):** it ends at the bars'
  right edge and runs left; its longest line needs about 230 px, and at 320 px the chart was 228 px
  wide, so 25 to 33 px were cut. Under 421 px the chart takes its card's side padding; under 361 px
  the tab holding it keeps 12 px of side padding instead of 16 (taking the card padding alone gave
  260 px, and SRER's line still started 2 px outside). Chromium, SRER, STEI and KONA: at 320 px the
  chart is 268 px and the caption starts 6 to 14 px inside it; at 375 and 390 px, 53 to 76 px
  inside; at 1440 px nothing moves; the page never scrolls sideways; no console errors. No CI check
  guards it (the phone check is a suite copy).
- **Open items for the lead:** (1) DELA's air temperature card is shown at lag 7 (r +0.233)
  although lag 6 has r -0.234: `env_corr_scan()` compares each lag with the best so far rounded to
  two decimals. Not changed. (2) Ground Beetle keeps its own `env_corr_pvalue()` (99 draws, gate
  0.05), not touched here. (3) SRER's caption keeps 6 px to spare at 320 px in Rubik; a wider
  fallback font would eat into it.
- **Driver implication:** NONE / NO DRIVER BYTE CHANGE.
- **Next action:** green CI on the draft pull request, then the lead reviews; a person merges when no
  refresh run is in progress.
