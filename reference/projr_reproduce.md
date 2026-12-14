# Rebuild an analysis and compare its files with a completed build

Clone a trusted analysis, restore its recorded inputs and run its
production scripts from empty output folders. projr compares the
resulting files with the build's recorded filenames and hashes. The
scripts and hooks run with your usual R permissions. The replay itself
creates no version or release.

## Usage

``` r
projr_reproduce(
  repo,
  branch = NULL,
  version = NULL,
  commit = NULL,
  path = tempfile("projr-reproduce-"),
  destination = NULL,
  cache = "none"
)
```

## Arguments

- repo:

  A GitHub repository in `owner/repo` form, optionally followed by
  `@branch`, or a local Git repository.

- branch:

  Branch to search. Defaults to the repository's default branch.

- version:

  Exact completed build version, with or without a leading v.

- commit:

  Full or abbreviated commit SHA on the selected branch. Alone, it
  selects the last completed build at or before this commit and runs
  that build's code. With `version`, it selects the code to run against
  that version's inputs and expected outputs.

- path:

  New or empty directory for the clone. By default it is created in the
  R session's temporary directory. Supply a path to keep the results.

- destination:

  Registered archive title for missing output manifests, raw inputs and
  requested caches. As in
  [`projr_restore()`](https://satvilab.github.io/projr/reference/projr_restore.md),
  the title must be unique across the checkout and selected build's
  configurations or qualified by type, for example `"local:reports"`.
  Omit for automatic discovery, including the GitHub release `archive`.
  Register any custom release tag under `remotes.github` and pass its
  title.

- cache:

  Character vector of cache directory labels to restore from
  `destination` for the selected build. By default (`"none"`), replay
  clears caches before running the production scripts. Every requested
  label must be available in the archive and pass filename and hash
  verification before the replay runs. Cache-assisted reproduction can
  reuse results from earlier steps. An exact output match in this mode
  establishes agreement with those cached results available.

## Value

A list with `exact` for the whole comparison, a `directories` data frame
with one row per output or documentation directory and counts of
identical, changed, missing and extra files, and a `files` data frame
with each label, relative path and status. The result also identifies
the checkout path, version, code commit, build record commit, archive
metadata commit and dependency method. `dependencies$packages` lists
package names and versions, `dependencies$pinned` indicates whether the
R dependencies used a lockfile, and `dependencies$renv_profile` records
any renv profile used. `dependencies$python_environment` identifies any
verified Python lockfile. A missing baseline cannot produce an exact
match. `replay_mode` is `"cold"` or `"cache-assisted"`. `restored_cache`
has one row per restored cache, with columns `label` and `snapshot` (the
verified manifest snapshot ID or CAS tree ID, or `NA` if unavailable).
Cold results have zero rows. `exact` describes the output comparison in
either mode.

## Details

With neither selector, reproduce the latest completed build on the
branch. A version on its own selects that build and its code. Replay
verifies the recorded R snapshot and restores it with renv or pak. A
failed snapshot cannot select a stale lockfile. For older builds projr
checks the active renv lockfile, including a recorded profile under
`renv/profiles/<name>/renv.lock`. With only a DESCRIPTION, pak installs
its dependencies and their versions are unpinned. With neither file, the
analysis uses the available R libraries. When the build recorded a
Python environment, replay verifies the lockfile and restores its
dependencies into the clone's `.venv` before running hooks or scripts.
The input, output and cache paths used during replay must be inside the
clone. Archives can be stored elsewhere.

## Examples

``` r
if (FALSE) { # \dontrun{
# Needs Git and network access to GitHub
result <- projr_reproduce("owner/study", branch = "analysis", version = "1.2.3")
result$exact
subset(result$files, status != "identical")
} # }
```
