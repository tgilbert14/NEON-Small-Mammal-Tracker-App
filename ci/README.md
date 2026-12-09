# How this repo is checked

Three workflows, with the same names in every NEON Shiny app.

| Workflow | Runs on | What it answers |
| --- | --- | --- |
| `check` | every pull request, every push to the watched branch | Is this change safe to merge? |
| `live` | every push to the watched branch | Is the published app serving that commit? |
| `refresh-data` | its monthly schedule, or by hand | Is there newer NEON data to review? |

`check` is the only one a pull request has to pass.

## Before you push

```sh
bash ci/local.sh
```

It runs the steps `check` runs, in the same order, and stops at the first failure. It needs R with
the app's packages, Node, and (optionally) `actionlint`. After the app starts it also runs the
phone first session, when Playwright is installed (see below).

## What `check` does

1. **Lint workflows and scripts** (`ci/static.sh`). The workflow files are valid, and every shell
   and JavaScript file parses.
2. **Parse every R file and check observer priorities** (`ci/parse.R`, which runs
   `ci/setter-priority.R`). See below.
3. **Run the app's tests** (`ci/test.sh`). This is the part that belongs to this app: its
   calculations, its data bundles, its server.
4. **Start the app and load its first page** (`ci/boot.sh`), the way Connect starts it.
5. **Check `manifest.json`** (`ci/manifest.sh`). See below.

A pull request that changes only Markdown, the `LICENSE` or files under `assets/` skips steps 2 to 5,
because it cannot change what the app does. After the packages install, a failed step does not stop
the later ones, so one run shows everything that is wrong.

## `manifest.json`

Connect publishes the files and installs the package versions that `manifest.json` lists. The check
asks two separate questions.

**Do the file checksums match the files?** If you changed, added or removed a file the app
publishes, they will not. Fix it yourself, with no R needed:

```sh
node ci/manifest.mjs fix
git add -u
```

If this app keeps a release receipt or stamp, `fix` rewrites that first (the `PRE_FIX` line in
`ci/app.conf`), so it is still one command. That first step can need R; the comment above the line
says what it runs.

**Do the package records match what CI installs?** CI installs the packages in `ci/packages.txt`
from the dated snapshot in `ci/app.conf`, builds a manifest from them, and compares package names,
versions and sources with the committed one. Build timestamps and installer notes are ignored, so
this fails only when a dependency really changed.

- If you did not mean to change a dependency, something upstream moved. Do not commit the new
  versions. Look at what the failed step lists and at `ci/packages.txt`.
- If you did mean to, the failed step prints two commands that fetch the manifest the run built.
  Commit that file.

## Observer priorities

Every output runs at priority 0. When an observer at priority 0 sets a value that an output reads
beside the observer's own trigger, the output can run first and then be invalidated again by the
set. If that output was hidden in the same message, Shiny's browser refuses the whole update ("the
output is in an unexpected state of: 'invalidated'") and the page keeps the old site. Water Chemistry
shipped this: 4 of 4 phone first sessions kept the old site on screen.

`ci/setter-priority.R` reads the R files the app publishes and fails on such an observer. It prints
the file and line, the trigger, the value, the outputs that read both, and the fix: add
`priority = 100` to the observer. An observer at 100 runs before every output. Run the check alone
with `Rscript --vanilla ci/setter-priority.R`; the comment at its top says how far it follows
reactives and functions and what it cannot see.

A real exception goes in `ci/setter-priority.allow`, which belongs to the app: one line each,
`<file> | <trigger> | <reason>`, with the file and trigger copied from what the check prints. An
entry without a reason, or one that no longer matches anything, fails the check.

## The phone first session

`ci/local.sh` runs `ci/phone.mjs` after the app starts, when Playwright can be imported
(`npm install -g playwright`, then `npx playwright install chromium`); without it, it prints one
line and goes on. It starts a fresh copy of the app, opens `?site=` the first site at 390 px with
touch, switches to the second site with the app's own picker, and fails when Shiny's browser refuses
an update or the hero band does not name the second site. `check` and `live` do not run it. Its
settings are in `ci/app.conf`:

| Setting | What it holds |
| --- | --- |
| `PHONE_SITES` | two site codes the bundles hold: the first is opened, then the second |
| `PHONE_PICKER` | `map <selector of the Leaflet picker>` or `select <id of the site select>` |
| `PHONE_BAND` | the band that names the loaded site (default `#heroStats`) |
| `PHONE_CHANGE` | what brings a map picker back (default `#changeSite`) |
| `PHONE_ENV` | `NAME=value` pairs the app starts with, for example `SMT_LIVE=0` |
| `DIALOG_OPENERS` | controls that open a dialog, as CSS selectors; `<tab value>@<selector>` shows that tab first |

The app runs on `BOOT_PORT` + 1 (or `PHONE_PORT`) from its bundles alone: `NEON_TOKEN` is removed
and outside requests are refused.

With `DIALOG_OPENERS` set, it also checks that keyboard focus goes back to the control that opened a
dialog (`www/dialog-focus.js`, the same file in every app). At 1440 px each opener is focused, Enter
opens its dialog, and focus must be on the opener again after Escape and after the dialog's Close
button; one Tab from there must reach the next control, not the top of the page. At 390 px the first
opener gets the Escape pass once.

## Settings

| File | What it holds |
| --- | --- |
| `ci/app.conf` | R version, package snapshot, the files Connect publishes, the app's URLs, the phone check's sites and dialog openers |
| `ci/packages.txt` | the R packages CI installs |
| `ci/test.sh` | this app's tests |
| `ci/live.sh` | how to tell that Connect serves a given commit |
| `ci/setter-priority.allow` | observers allowed to stay at priority 0, each with its reason (starts empty) |

Everything else under `ci/`, and `check.yml` and `live.yml`, is the same in every app. Change those in
the suite template and sync them; do not edit one repo's copy.

## When `live` fails

`live` runs only after a push, and neither it nor `check` has a schedule: GitHub switches off a
workflow that has a schedule after 60 days without repository activity, and the push runs would stop
with it. Between merges the suite's uptime monitor watches the published app.

It opens an issue named in `ci/app.conf` and comments on it for each later failure. The usual causes
are a Connect build that is still running (re-run the workflow) or a build that failed (open the
content's logs in Connect Cloud). The issue closes itself on the next pass.
