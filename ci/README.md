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
the app's packages, Node, and (optionally) `actionlint`.

## What `check` does

1. **Lint workflows and scripts** (`ci/static.sh`). The workflow files are valid, and every shell
   and JavaScript file parses.
2. **Parse every R file** (`ci/parse.R`).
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

## Settings

| File | What it holds |
| --- | --- |
| `ci/app.conf` | R version, package snapshot, the files Connect publishes, the app's URLs |
| `ci/packages.txt` | the R packages CI installs |
| `ci/test.sh` | this app's tests |
| `ci/live.sh` | how to tell that Connect serves a given commit |

Everything else under `ci/`, and `check.yml` and `live.yml`, is the same in every app. Change those in
the suite template and sync them; do not edit one repo's copy.

## When `live` fails

`live` runs only after a push, and neither it nor `check` has a schedule: GitHub switches off a
workflow that has a schedule after 60 days without repository activity, and the push runs would stop
with it. Between merges the suite's uptime monitor watches the published app.

It opens an issue named in `ci/app.conf` and comments on it for each later failure. The usual causes
are a Connect build that is still running (re-run the workflow) or a build that failed (open the
content's logs in Connect Cloud). The issue closes itself on the next pass.
