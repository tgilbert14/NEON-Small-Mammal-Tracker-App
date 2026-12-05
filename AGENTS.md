# Repository instructions

This repository publishes the NEON Small Mammal Tracker and supplies a source
product used by the separate Driver Response Atlas. Treat scientific definitions,
bundles, manifests, and the watched `main` branch as release-critical.

This repository is worked by more than one agent — ChatGPT/Codex via this file and
Claude Code via `CLAUDE.md`. The tool-neutral source of truth is the suite playbook
(canonical home `../NEON-Driver-Cascade/docs/neonize-playbook.md`; the local
`docs/neonize-playbook.md` is only a pointer), `.claude/agents/LESSONS.md`, `docs/BUILD-TEST-HANDOFF.md`,
and `docs/project-status.md`; read those first and keep tool-specific notes to this
file. Close every session with a dated `BUILD-TEST-HANDOFF.md` entry tagged with your
tool (`[Codex]` / `[Claude]`) and a one-line next action, so the other agent can pick up
cold. See the canonical playbook §8 (https://github.com/tgilbert14/NEON-Driver-Cascade/blob/master/docs/neonize-playbook.md).

Before coding: plan, question, and challenge the work, and always surface at least one
improvement you notice; see the canonical playbook §9.

## Required reading

Before any repository work:

1. read this file completely;
2. read `docs/BUILD-TEST-HANDOFF.md` completely; and
3. for suite or Driver work, read the canonical
   `NEON-Driver-Cascade/docs/NEON-SUITE-LEARNING-LOOP.md` and
   `docs/NEON-SUITE-REVAMP-PLAN.md` when that repository is available.

Immediately before editing the handoff, reread its latest entry. Every session,
including a read-only audit, closes with an app-local handoff update.

## Start and close state

- Start with `git status --short`, branch, exact commit, and public/deployed target.
- Preserve unrelated work and known line-ending-only changes.
- End with `git diff --check`, an explicit status/ownership report, failed-attempt
  cleanup, residual risks, and the next action.
- Never claim a test passed if the required R/browser/deployment environment was not
  available.

## Scientific contract

- DP1.10072.001 rows are trap-event/handling records, not independent animals or
  population counts.
- CPUE is a within-site catch-per-effort index, not density or abundance.
- MNKA is a minimum-known-alive index, not detection-corrected population size.
- Detection-corrected estimates are withheld when capture support is inadequate.
- Trap effort is resolved at the physical-event level. Exact trap-status tokens,
  canonical A-J x 1-10 coordinates, reviewed multi-capture events, two exact
  documented double-trap markers, and placeholder coordinates are a fail-closed
  contract. Unknown duplicate/key/status patterns abort rather than guess.
- A source-app metric that disagrees with the independently implemented Driver
  adapter is a parity failure; fix it here and verify both sides.

## Data and generated surfaces

- App boot must remain bundle-only and network-independent.
- Do not delete the committed site set before a replacement set is validated in a
  staging directory.
- A refresh must prove the expected site set, schema, support, freshness, and bundle
  portability before promotion.
- Generated indexes, data bundles, social images, and `manifest.json` change only
  through their supported builders in a pinned runtime.
- A manifest is valid only when its runtime file checksums and package provenance
  pass semantic verification.

## Verification and publication

Run applicable gates in this order: static syntax/format, helper fixtures,
raw-source/scientific contracts, bundle/index integrity, deterministic build,
manifest semantics, offline boot/mutation tests, primary UI funnels,
desktop/mobile/accessibility, then publication.

The `main` branch is watched by Posit Connect Cloud; pushing to it is a publication
action. Do not push, dispatch a write-enabled refresh, regenerate production data,
or publish merely to diagnose. Prefer read-only producer/validator evidence and give
write permission only to the final restricted publisher.

HTTP 200 is not app health. Public verification must reject Posit startup/error
pages and require an app-specific ready marker after a real render.

## Landing a change

One workflow, `check`, has to pass (`.github/workflows/check.yml`; `ci/README.md` explains each
step). Run `bash ci/local.sh` before you push: it runs the same steps.

`manifest.json` is checked in two parts, so a code change never needs a manifest from CI:

- **File checksums.** After changing, adding or removing a published file, run
  `node ci/manifest.mjs fix` and commit `manifest.json` with the change. No R is needed.
- **Package records.** CI compares package names, versions and sources with what it installs from
  the dated snapshot. Build stamps are ignored. This fails only when a dependency really changed;
  the failed step prints the two commands that fetch the manifest that run built.

One PR per change: do not open separate "closeout/receipt" PRs; fold evidence into the feature PR
or the handoff. A cover/art change is a coordinated multi-file commit (the images + their
`www/assets` and `docs/assets` copies + the SHA-256 pins in `scripts/check_cover.mjs` /
`check_in_app_landing.mjs` + `docs/IMAGE-PROVENANCE.md`); binaries cannot auto-merge, so rebase
(do not merge) when the base moved.

## Suite learning

Each completed app pass must update:

- `docs/BUILD-TEST-HANDOFF.md`;
- `docs/DRIVER-KNOWLEDGE-PACKAGE.md`;
- current finding status in data/review documentation;
- the Driver suite evidence register and implication backlog; and
- any reusable playbook rule that actually passed here.

Classify changes as `app-local`, `suite-platform`, `scientific-contract`, and/or
`Driver-impacting`. State the Driver implication explicitly, including `NONE`.
