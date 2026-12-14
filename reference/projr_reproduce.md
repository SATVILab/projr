# Rebuild an analysis and compare its files with a completed build

Run every selected production stage and compare raw inputs, analytical
outputs and documents with one completed build. By default use the
current working files, including uncommitted edits. Supply `repo`,
`path` or `commit` for a fresh clone with restored inputs and
dependencies. Use only trusted analyses. Scripts and hooks run with your
usual permissions. The replay creates no version, commit or release.

## Usage

``` r
projr_reproduce(
  repo = NULL,
  branch = NULL,
  version = NULL,
  commit = NULL,
  path = NULL,
  destination = NULL,
  cache = "none",
  project = NULL
)
```

## Arguments

- repo:

  A GitHub repository in `owner/repo` form, optionally followed by
  `@branch`, or a local Git repository. Previously required. Even
  `repo = "."` makes a fresh clone.

- branch:

  Branch to search in a clone. Defaults to the repository's default
  branch. A local replay uses the current branch.

- version:

  Exact completed build version, with or without a leading v. Defaults
  to the latest completed production build. On its own this changes only
  the reference for the current working files.

- commit:

  Full or abbreviated commit SHA on the selected branch. Alone, it
  selects the last completed build at or before this commit and runs
  that build's code. With `version`, it selects the code to run against
  that version's inputs and expected outputs.

- path:

  New or empty directory for the clone. With `path` or `commit` alone,
  clone the current repository. Omit `path` to make any requested clone
  in the R session's temporary directory.

- destination:

  Registered archive title for missing reference manifests, a clone's
  raw inputs and requested caches. As in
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

- project:

  Explicit checkout root for one unattended local run without saved
  build approval, as in
  [`projr_build()`](https://satvilab.github.io/projr/reference/projr_build.md).
  Omit for clones.

## Value

A list with overall `exact` and separate `inputs`, `outputs` and
`documents` comparisons. Each has `exact` (`NA` when no labels apply),
`directories` with counts per label and `files` with statuses
`identical`, `changed`, `missing` or `extra` per path. An `unrecorded`
label lacks reference evidence. Differences return a result. Failures to
restore required files or run the analysis raise errors. Top-level
`directories` and `files` cover outputs and documents together.
`checkout` is `"current"` or `"clone"`. `path` identifies that checkout,
`version` the reference, and `code_commit` the code revision (the base
HEAD for working files when available). A clone also reports the build
and metadata commits. `dependencies$method` identifies the environment,
`dependencies$interpreter_versions` the runtimes and
`dependencies$r_analysis` the packages observed in R steps.
`dependencies$packages` lists available versions, `dependencies$pinned`
indicates whether the R dependencies used a lockfile, and
`dependencies$renv_profile` records any renv profile used.
`dependencies$python_environment` identifies any verified Python
lockfile. A missing baseline cannot produce an exact match.
`replay_mode` is `"cold"` or `"cache-assisted"`. `restored_cache` has
one row per restored cache, with columns `label` and `snapshot` (the
verified manifest snapshot ID or CAS tree ID, or `NA` if unavailable).
Cold results have zero rows. Overall `exact` requires recorded results
and matching inputs and results.

## Details

A local replay reads the active project configuration, uses the study
library selected by `settings.r.library` or the usual installed R
libraries, and honours any managed Python environment. It leaves the
current version in place. It runs on a private temporary copy of the
working files and local inputs. The copy excludes Git history,
production outputs, caches, archive directories and installed project
libraries. The working copy size is subject to
`PROJR_MAX_DOWNLOAD_SIZE`. Use project-relative directories and regular
files. A replay cannot protect you from code that explicitly writes
outside its working directory.

A fresh clone runs the reference build's code unless both `commit` and
`version` select different code. It restores the recorded inputs,
verifies the recorded R snapshot and restores it with renv or pak. A
failed snapshot cannot select a stale lockfile. For older builds projr
checks the active renv lockfile, including a recorded profile under
`renv/profiles/<name>/renv.lock`. With only a DESCRIPTION, pak installs
its dependencies and their versions are unpinned. With neither file, the
analysis uses the available R libraries. When the build recorded a
Python environment, replay verifies the lockfile and restores its
dependencies into the clone's `.venv` before running hooks or scripts.
Input, output and cache paths must stay inside the replay directory.
Archives can be stored elsewhere. When cloning a local repository,
resolve relative local archive paths from that repository.

For a comparison of recorded files without running scripts, use
[`projr_manifest_changes()`](https://satvilab.github.io/projr/reference/projr_manifest_query.md)
or
[`projr_manifest_file_changed()`](https://satvilab.github.io/projr/reference/projr_manifest_file_query.md).

## Examples

``` r
if (FALSE) { # \dontrun{
# Runs project code and needs a completed build for comparison
edited <- projr_reproduce()
subset(edited$inputs$files, status != "identical")
edited$outputs$exact
edited$documents$exact
clean <- projr_reproduce(repo = ".")
# Needs Git and network access to GitHub
result <- projr_reproduce("owner/study", branch = "analysis", version = "1.2.3")
result$exact
subset(result$files, status != "identical")
} # }
```
