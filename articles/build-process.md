# Build Process

## The projr Build Process

This article describes the three stages of a projr build and what
happens at each step.

### Preview the build

Run the preview from the checkout before approving a build. It reads the
active configuration and local files. It leaves the checkout unchanged,
even when the first build would create a starter configuration.

``` r

projr_build_plan("dev")
plan <- projr_build_plan()
plan$directories
plan$sources
plan$destinations
```

Use the same profile, steps and renderer options you will pass to the
build. For example, `projr_build_plan("minor", profile = "paper")`
previews a minor release under the paper profile. Without a component,
the preview selects the smallest release increment in the configured
version format.

Check the staging area and the final paths separately. Development never
clears final outputs, but scripts can still overwrite individual files.
A wildcard can match more files after a fetch or a script. The preview
lists current matches. Reuse depends on verifying inputs and outputs
after earlier stages. Remote comparisons and package resolution also
wait for the build. Scripts and hooks can make changes that projr cannot
predict.

The returned list is intended for inspection. Its fields may change. If
recovery is pending, inspect
[`projr_build_recover()`](https://satvilab.github.io/projr/reference/projr_build_recover.md)
before deciding whether to continue. A pending publication belongs to an
already completed build.

### Overview

projr has two build types:

Production builds create versioned releases:

``` r

projr_build_patch(msg = "Fix analysis bug")   # 0.0.X
projr_build_minor(msg = "Add new section")    # 0.X.0
projr_build_major(msg = "Complete rewrite")   # X.0.0
```

Development builds iterate without incrementing the version:

``` r

projr_build_dev()
projr_build_dev(steps = "analysis.qmd")
```

[`projr_build()`](https://satvilab.github.io/projr/reference/projr_build.md)
is a wrapper that accepts a `bump_component` argument:

``` r

projr_build(bump_component = "patch", msg = "Release")
```

Both builds use the same phase names in the console and detailed log.

| Phase | What happens |
|----|----|
| Pre-execution | Validate settings, prepare inputs and set the version. |
| Execution | Run the selected scripts, documents and pipelines. |
| Post-execution | Finalize results and, for production builds, record and distribute them. |

------------------------------------------------------------------------

### Files a build can change

By default the first interactive build shows the checkout path and asks
for approval before writing files. To approve just this run, use
`approve = TRUE` from the checkout root or specify the root as `project`
alongside `approve = TRUE`. Selected scripts and hooks can write files
as they do when run directly. The build can create a starter
configuration, update versions and ignore rules, clear previous results,
or write to configured external directories. Production builds can also
commit, push, and publish archives.

In an unattended job, supply the checkout root as `project`. For
example, when the job starts at the root,
`projr_build(project = ".", archive_github = TRUE)` authorizes that
build. See the [configuration
reference](https://satvilab.github.io/projr/articles/configuration.html#choosing-the-checkout-for-a-build)
for how interactive approval is remembered.

Interactive builds settle checkout approval, installation of build
tools, external directory access and source conflicts during
preparation. After preparation, scripts, renderers and hooks run without
console input. This includes post-build hooks and parallel branches.
Pass answers through files or environment variables. Set up credentials
before starting a long job. Projr does not install a package discovered
during execution or automatically rerun a failed step. Install the
missing package in the analysis library and check the failure message
before deciding whether to rerun the build.

If a production build fails before its post-build Git commit, projr puts
back what it manages as it was before the build: `VERSION` and
`DESCRIPTION`, the final output and docs directories inside the project,
package `data/` and `R/sysdata.rda`, and the records the build writes
(the build record, `CHANGELOG.md`, the directory histories in
`.projr/manifests/`, citation files, R and Python lockfiles, `NAMESPACE`
and `man/`). It removes any of those files and directories the build
created. If Git rejects a commit, projr restores staging to its state
just before that attempt, including partially staged edits. If you used
`git add -N`, stage or unstage those files before building. Projr cannot
restore their intent-to-add flag from the saved index entries.

Projr checks each managed path separately. If a link, an unexpected
directory or a later edit to the index prevents recovery, projr reports
the affected paths and keeps the backup. Inspect those paths and run
`git diff --cached` before committing again.

Projr keeps a temporary copy in `.projr/recovery/` while the build runs,
so a build needs free disk space for its final outputs. Raw inputs stay
in place with their fetch records during rollback, including raw inputs
nested in a final output directory. Projr keeps the pre-build commit it
made before setting the build version. Once the final commit succeeds, a
failure during publication or a post hook leaves the completed build in
place. The same applies when commits are disabled and the build reaches
that step. Scripts and hooks can write anywhere, and those other writes
are not undone.

A build holds the Git-ignored `.projr/build.lock` in its checkout. A
second development or production build in the same checkout stops with
`projr_build_locked`, even from a script, hook, README or parallel
worker. Changing the profile or pipeline does not create a separate
checkout. For example, if `analysis.R` calls
`projr_build_dev(steps = "summary.R")`, remove that call and set
`steps: [analysis.R, summary.R]` under `build` in `_projr.yml` (or put
both steps in a named pipeline). Separate worktrees can build
independently, but a shared archive still allows only one publisher at a
time.

On success or error, the outer build removes the lock if it still holds
its original contents. If a killed or crashed process leaves the lock
behind, preview it from the checkout root and confirm that the build and
its child processes have stopped before using the returned token.

``` r

token <- projr_build_unlock(project = ".")
# After checking the writer and any checkout recovery snapshots:
projr_build_unlock(project = ".", confirm = token)
```

The preview shows available owner information and any recovery
directories. A live local owner or a change detected during confirmation
prevents removal. Coordinate with anyone else using the checkout before
confirming. A client that bypasses the unlock guard can replace the lock
between the final check and deletion.

#### Recover an interrupted build

Unlocking leaves files, staging and recovery status untouched. After the
writer and its children stop, inspect the checkout from its root.

``` r

preview <- projr_build_recover()
# For several attempts, pass the attempt shown in the report.
# preview <- projr_build_recover(attempt = "attempt-...")
```

For multiple attempts, supply the same `attempt` on confirmation. The
preview reports the intended version, last recorded phase and evidence
for completion. A commit can land before the old backup is removed. Keep
completed builds. If the outcome is unknown, compare Git history, the
build record, version and results before resolving the attempt manually.
An interrupted or damaged snapshot cannot be applied automatically. With
commits disabled, the completion checkpoint is written before cleanup.
Recovery relies on local records in this checkout. Only confirm changes
in a checkout you trust.

For an interruption before completion, check the proposed changes to
files and staging. Each output directory is compared as a unit. Without
the Git command line the entire index must match before restoration.
Inspect the index of a linked worktree manually in that case.

Suppose `files.output` selects `stats-*.csv` and the build stops after
clearing `stats-model.csv`. Recovery checks the saved name against
current output patterns and exclusions even though the file is missing.
If a new raw input rule also matches the file, recovery blocks it and
rejects the old confirmation token.

Keep a separate copy of later edits. Moving an edited directory such as
`reports/` aside can still leave recovery blocked. To retry, put back
the contents and permissions recorded at the last checkpoint. If you
cannot reconstruct that state, finish recovery manually and acknowledge
it as shown below. Inspect again after fixing any blocker and confirm
the fresh preview.

``` r

preview <- projr_build_recover()
projr_build_recover(project = ".", confirm = preview$confirm)
```

The retry restores outstanding verified paths. It cannot undo arbitrary
script writes or external effects. If you have instead finished the work
manually, acknowledge that attempt without changing files or Git
staging.

``` r

preview <- projr_build_recover()
projr_build_recover(project = ".", action = "resolve", confirm = preview$confirm)
```

Both actions retain the backup in `.projr/recovery/`. Keep it until you
have verified the results. While recovery remains unresolved,
development builds warn and continue. Interactive production asks
whether to continue once and defaults to stopping. An unattended
production build stops even with prior checkout approval or an explicit
`project`. Continuing can overwrite affected files and publish
incomplete results. It leaves the backup and recovery warning in place.

Publishing takes a separate claim at the archive. See
[Collaboration](https://satvilab.github.io/projr/articles/collaboration.html#recover-when-a-collaborator-gets-there-first)
for archive recovery.

Review configured directories and destinations before building an
unfamiliar project. If a build needs to clear an external directory
outside the default locations, approve that directory for the checkout
with
[`projr_path_allow()`](https://satvilab.github.io/projr/reference/projr_path_allow.md).
Use a regular `.projr/` directory for build state. Keep the root README,
its rendered files and its figure and cache directories inside the
checkout. projr checks these paths before rendering the README.

To keep existing output when preparing a build, set
`clear_output = "never"`. Renderers can still replace their own output
files. Set `build.git: false` to disable automatic commits and pushes,
and `build.r-packages.snapshot: false` to disable dependency snapshots.
If a package README uses the project package, projr installs the
checked-out version into a temporary library for that render. Call
[`projr_init_renviron()`](https://satvilab.github.io/projr/reference/projr_init_renviron.md)
to preview optional defaults for your R environment file. In an
interactive session, confirm the indicated path to append the entries.

Each R hook, script and standalone R Markdown render starts in a fresh R
session by default. Load packages and source helpers in each file.
Projects that rely on state across sequential steps can enable
[`settings.r.session: shared`](https://satvilab.github.io/projr/articles/scripts-and-hooks.html#r-sessions).

The production record keeps `session_info` for the process running projr
and `r_analysis` for the R processes running these steps. Each entry in
`r_analysis$steps` identifies a step and gives one-based indices into
`inventories` and `changes`. The inventory lists R and loaded package
versions before the step. The changes list records packages loaded,
unloaded or changed in version by the end of the step. Packages loaded
and unloaded within one step can go undetected. These observations
cannot replace a dependency lockfile. The detailed run log includes
observations for later steps such as the post-build hook, after the
build record is complete.

### Stage 1: Pre-execution

#### Validation

The build validates the environment before starting:

1.  [`projr_yml_check()`](https://satvilab.github.io/projr/reference/projr_yml_check.md)
    validates `_projr.yml`
2.  Each script selected by name must exist, each inclusion pattern must
    match a file, and configured hooks must exist
3.  Required rendering packages must be installed
4.  GitHub publication requires credentials for the destination
    repository
5.  Automatic commits require a Git repository. When using the Git
    executable, projr checks that Git can resolve the author and
    committer. You can build locally with `build.git: false`
6.  For a push, the local branch needs an upstream. By default, projr
    also checks that the local branch is up to date
7.  For each archive selected for publication, projr shows its last
    successful upload alongside the local base and proposed build
    version. An empty archive passes. By default the local base must be
    at least as recent as the upload, and the proposed version must be
    newer. See [archive version
    checks](https://satvilab.github.io/projr/articles/configuration.html#archive-version-checks)
    to change the rule or the selection.

While holding the checkout lock, a production build rejects a version
already recorded in `.projr/builds/` or a legacy `BUILDLOG.md`. It
checks again when writing the record. Version headings inside fenced
code blocks in a legacy log are examples and do not count as builds.

Git requirements, source and include paths, and overlapping destinations
are checked before package installation and raw-input downloads. When
projr creates a starter configuration outside Git, it disables automatic
commits.

Run
[`projr_build_check_packages()`](https://satvilab.github.io/projr/reference/projr_build_check_packages.md)
to inspect the configured production build. Use `dev = TRUE` to check
development requirements and preview production tools separately.
Installations follow the [build requirements
policy](https://satvilab.github.io/projr/articles/configuration.html#build-requirements).
A build verifies required installations before the first hook.
Production builds also check for `rmarkdown` when the project contains
`README.Rmd`, even if the selected scripts are all R files or the list
is empty. A README that uses the project package also requires
`pkgbuild`. Set `build.readme: false` to skip the README render and its
dependency checks.

#### Remote destination preparation

Checks the selected archive destinations and their available publication
histories. A destination listed only under `remotes` stays available for
reading. projr creates any missing GitHub release when it sends the
build, after the build commit. A build that fails earlier leaves no new
release or tag.

#### Documentation and dependency snapshot

- Records R dependencies before and after rendering by default. Choose a
  single phase with `settings.r.packages.snapshot: pre` or `post`.
  Incomplete snapshots preserve the previous file and warn in the final
  summary. Set `settings.r.packages.must-work.snapshot: true` to stop on
  failure. See [R package
  snapshots](https://satvilab.github.io/projr/articles/configuration.html#r-package-snapshots).
- Updates `.gitignore` and `.Rbuildignore`
- Sets up docs directory paths

#### Version calculation

projr tracks three version numbers during a production build:

- Pre-run version: the version before the build starts
- Run version: the version during the build
- Failure version: the version to revert to on failure

Version transitions:

    Production (patch) from dev:
      0.0.1-1 → 0.0.2 (success)
      0.0.1-1 → 0.0.2 → 0.0.1-1 (failure)

    Production (patch) from release:
      0.0.1 → 0.0.2 (success)
      0.0.1 → 0.0.2 → 0.0.1 (failure)

    Dev build from last completed release:
      0.0.1 → 0.0.1-1

    Dev build from dev (no change):
      0.0.1-1 → 0.0.1-1

You can check or set the version directly:

``` r

projr_version_get()
projr_version_set("0.1.0")
```

#### Hooks

Pre-build hooks run after validation and any `build.source` fetches,
before the pre-build commit and rendering. `post-output` hooks run after
rendering, before outputs are hashed, and `post` hooks run last.

``` r

# Add hooks from R
projr_yml_hooks_add_pre("setup-data.R")
projr_yml_hooks_add_post("cleanup.R")

# Or add to any stage
projr_yml_hooks_add("logger.R", stage = "both")
```

See
[`vignette("scripts-and-hooks")`](https://satvilab.github.io/projr/articles/scripts-and-hooks.md)
for full configuration details.

#### Pre-build git commit

When `build.git.commit` is `TRUE`, projr records changes in the checkout
with the message `"Snapshot pre-build"`. This includes tracked edits
and, by default, untracked files outside the ignore rules. The commit
comes after the pre-build hooks and before projr sets the run version or
clears outputs, so a failed build leaves no commit that records its
version.

#### Output directory preparation

After setting the run version, projr uses `clear_output` to decide when
to clear final outputs. Keep inputs outside directories you choose to
clear.

- `"never"` (the default) skips clearing.
- `"pre"` clears outputs before hashing inputs and running scripts.
- `"post"` removes unchanged old files after the post-output hooks and
  before copying staged results into place.

``` r

projr_build_patch(clear_output = "pre")
# or
Sys.setenv(PROJR_CLEAR_OUTPUT = "pre")
```

or in `_projr.yml`:

``` yaml
build:
  clear-output: pre
```

The argument takes precedence over `PROJR_CLEAR_OUTPUT`, which takes
precedence over `build.clear-output`.

Only production builds clear final outputs such as `_output`. Staging
cleanup applies to the active branch and checkout. Use
[`projr_path_get_staging_dir()`](https://satvilab.github.io/projr/reference/projr_path_get_staging.md)
to see the current location.

Development staging is cleared by default, once per build invocation,
not between pipelines. Set `dev.clear-staging: false` to accumulate
results in the current development folder, or override the setting for
one build:

``` r

projr_build_dev(pipeline = "semester-1")
projr_build_dev(pipeline = "semester-2", clear_staging = FALSE)
```

To retain a particular subtree while clearing the rest of the default
eligible staging directories:

``` yaml
dev:
  clear-staging:
    - '!^output/semester-1$'
```

Regular expressions match directory paths relative to the current
staging root (for example, `output/semester-1`), using forward slashes.
A matching positive expression clears that subtree. A quoted expression
starting with `!` protects it and its descendants, even if a parent is
selected. When only exclusions are given, start with the default
eligible directories. An invalid expression or a matching error,
including a regex match-limit warning, stops selective cleanup before
anything is removed. Default cleanup clears staged `docs` and `docs-*`
directories. It preserves files at the staging root and the top-level
`old` directory. Selective cleanup also protects `old`. It does not
follow or remove symlinks or special entries. It does not clear earlier
versions, ordinary cache directories, or final local output directories.
Retained files may be stale; the project author is responsible for
choosing which to refresh.

#### Pre-build manifest

projr hashes the files in each selected input directory and writes a
temporary `manifest.csv` in the versioned build folder. After the build,
it merges those hashes with the output hashes. For cache labels, it
excludes the managed `projr/` subtree. A symbolic link can refer to a
file or directory inside the same input directory. A link that leads
outside it, a directory link cycle, or a special file stops hashing.
Dangling links are skipped.

| label    | fn            | version | hash    |
|----------|---------------|---------|---------|
| raw-data | dataset.csv   | v0.0.2  | abc123… |
| cache    | processed.rds | v0.0.2  | def456… |

------------------------------------------------------------------------

### Stage 2: Execution

#### Script selection

Scripts are selected in this priority order:

1.  The `steps` or `pipeline` argument for this build
2.  `dev.steps` in the active configuration (development builds only)
3.  `build.steps` in the active configuration
4.  Automatic detection from the project configuration and top-level
    scripts

Each selection replaces the entire sequence. Choose `steps` to mix
paths, globs, parallel groups and [named
pipelines](https://satvilab.github.io/projr/articles/scripts-and-hooks.html#named-pipelines).
Use `pipeline` alone to run just the specified pipelines.

Add `- exclude: scratch.R` in YAML or `"!scratch.R"` in R to skip
matching files within that list. A selection containing only exclusions
filters automatic discovery. An empty selection (`steps: []` in YAML or
`steps = character()` in R) skips all pipelines, scripts and documents.
Build or dev hooks still run in their usual phases.

#### Document rendering

projr chooses a build engine for each selected script or project.

| Engine | What runs |
|----|----|
| `r` | A plain R script. |
| `python` | A Python (`.py`) script, run with the system Python. |
| `rmd` | R Markdown renders a standalone `.Rmd` file. |
| `quarto_document` | Quarto renders a standalone `.qmd` file. |
| `quarto_project` | Quarto renders the project defined by `_quarto.yml`, `quarto-project` or both. |
| `bookdown` | Bookdown renders the book defined by `_bookdown.yml`. |

Explicitly selected scripts run in order. A project renders its selected
documents together at the position of its last selected document. To
place a whole project between scripts, use
[`@quarto-project`](https://satvilab.github.io/projr/articles/configuration.html#quarto-projects).
For an automatic build, a project renders first, followed by top-level R
and Python scripts.

#### Options for a build engine

If the build uses one engine, pass its options directly in
`args_engine`. For example, this renders two standalone R Markdown
documents quietly.

``` r

projr_build_dev(
  steps = c("summary.Rmd", "appendix.Rmd"),
  args_engine = list(quiet = TRUE)
)
```

When the build uses several engines, group the options by engine name.
For example, this builds a Quarto project with its `print` profile and
renders a standalone R Markdown appendix quietly.

``` r

projr_build_dev(
  steps = c("index.qmd", "appendix.Rmd"),
  args_engine = list(
    quarto_project = list(profile = "print"),
    rmd = list(quiet = TRUE)
  )
)
```

projr collects the site in the configured `docs` directory (in the build
folder, `.projr/staging/v<version>/`, for a development build), even
when the Quarto profile sets `project.output-dir`.

Omit an engine to use its defaults. Plain R and Python scripts take no
render options. You can omit `args_engine` entirely for any build. If
you pass ungrouped options to a mixed build, projr reports the selected
engine names before starting the build.

With older versions of the `quarto` R package, projr 0.23.1 and later
can pass Quarto CLI arguments through the wrapper’s `pandoc_args`
parameter. If the wrapper cannot express a requested option, projr
checks whether the installed CLI supports it and can render directly
with that CLI.

#### Script execution

R scripts and hooks run in the global environment of their analysis
process. Use
[`projr::projr_path_get_dir()`](https://satvilab.github.io/projr/reference/projr_path_get_dir.md)
inside a script to write to the correct output directories. Python
scripts and hooks run in a separate Python process from the project
root, using `PROJR_PYTHON`, `python3` or `python`, and inherit the
build’s environment variables such as `PROJR_BUILD_VERSION`. See
[`vignette("scripts-and-hooks")`](https://satvilab.github.io/projr/articles/scripts-and-hooks.md).

``` r

out_dir <- projr::projr_path_get_dir("output", staged = TRUE)
write.csv(results, file.path(out_dir, "results.csv"))
```

------------------------------------------------------------------------

### Stage 3: Post-execution

#### Artifact finalization

After the post-output hooks run, production builds move staged results
to their final directories. Here are two examples on `main` with the
default settings.

- `.projr/staging/v0.0.2/output` → `_output`
- Staged `docs` directory → `docs`

If `clear_output = "post"`, the final directories are cleared before
copying: projr removes the files that were there before the build and
are unchanged. Files a script wrote or rewrote directly in a final
directory during the build are kept. Since 0.23.3 projr checks file
contents before deleting a candidate, so a file with changed bytes
survives even if its size and modification time match the old file.

An output directory can include other declared directories by label. For
example, to publish a bundle of raw measurements, rendered reports and
tables, configure the receiving output:

``` yaml
directories:
  cache:
    path: _tmp
  raw-measurements:
    path: inputs/measurements
  docs:
    path: reports
  output-tables:
    path: tables
  output-bundle:
    path: publication
    include: [raw-measurements, docs, output-tables]
```

This creates `publication/raw-measurements/`, `publication/docs/` and
`publication/output-tables/`. Development builds collect the same layout
in the build folder. The receiving output’s manifest and archive include
the copies. An included output may have its own includes. projr finishes
those first and reports circular includes during configuration checks.
Reserve each included label’s subdirectory for projr. When you retain
previous output, projr refreshes those subdirectories and preserves
their siblings.

#### Post-build manifest

1.  Hashes files in `output` and `docs` directories
2.  Merges with the pre-build manifest
3.  Records the build version in each hashed directory’s manifest index

See the Manifest System section below for query functions.

#### Documentation updates

For production builds, projr updates roxygen2 `.Rd` files and
`NAMESPACE` (if roxygen comments exist) and `CITATION.cff`,
`codemeta.json` and `inst/CITATION` (version numbers) while collecting
outputs. An output package (`directories.<label>.package`) is built
after them, so it carries the same help and citation as the build
commit. After hashing, projr updates:

- `README.md`, rendered from the root `README.Rmd` when present and
  `build.readme` is enabled. You can commit the Markdown and its figures
  in `README_files/` together.
- One build record in `.projr/builds/`, such as `v0.0.2.json`
- `CHANGELOG.md`, generated from those records in descending version
  order

To show readers how to run
[`projr_build()`](https://satvilab.github.io/projr/reference/projr_build.md)
or
[`projr_restore()`](https://satvilab.github.io/projr/reference/projr_restore.md)
in `README.Rmd`, put the commands in a plain R code block or use an R
chunk with `eval = FALSE` so rendering the README only displays them.

Each record includes a change summary, the configuration used for the
build, and its resolved archive destinations. For fewer than 10 changes
in a directory, the summary lists the affected files. Use
[`projr_buildlog()`](https://satvilab.github.io/projr/reference/projr_buildlog.md)
to read the latest record as an R list. To read a specific build, supply
its version. Render one build as Markdown or omit the version to render
the full history.

``` r

projr_buildlog("0.0.2")
cat(projr_buildlog_render("0.0.2"), sep = "\n")
```

projr writes the record and changelog before rendering the README. To
display the latest version in `README.Rmd`, use
`` `r projr::projr_buildlog()$version` ``. In an R chunk with
`results = "asis"`, include the changelog or link to a configured GitHub
archive. This example uses a destination named `archive` with its
repository recorded.

``` r

cat(projr::projr_changelog(), sep = "\n")

release <- projr::projr_buildlog()$destinations$github$archive
if (is.null(release$transport) && !is.null(release$repo)) {
  cat(sprintf(
    "\n[Build archive](https://github.com/%s/releases/tag/%s)\n",
    release$repo,
    utils::URLencode(release$destination, reserved = TRUE)
  ))
}
```

#### Post-build git commit

Records the build in Git with a commit message of the form
`"Build v{version}: {message}"`.

#### Git push

With `build.git.push: true`, Git must accept the build commit before
projr sends files to an archive. If another collaborator advances the
branch during the build, the rejected push leaves the local commits
available for recovery. See
[Collaboration](https://satvilab.github.io/projr/articles/collaboration.md).

Configure git behavior in `_projr.yml`:

``` yaml
build:
  git:
    commit: true
    push: true
    add-untracked: true
```

Or from R:

``` r

projr_yml_git_set(commit = TRUE, push = TRUE, add_untracked = TRUE)
```

#### Remote distribution

For a build that pushes to Git and sends files to archives, allow local
space for a copy of the selected files. projr keeps these files under
`.projr/pending-publications/` until publication succeeds. If an upload
fails after Git accepts the build,
[`projr_publish_retry()`](https://satvilab.github.io/projr/reference/projr_publish_retry.md)
can finish the transfers from the publishing checkout.

The following settings in `_projr.yml` control distribution.

| Parameter | Options | Description |
|----|----|----|
| `structure` | `archive`, `latest`, `cas` | Store versioned files, the current files, or content-addressed snapshots |
| `send.cue` | `always`, `if-change` | When to send |
| `send.strategy` | `sync-diff`, `sync-purge`, `upload-all`, `upload-missing` | How to update |
| `send.inspect` | `manifest`, `file`, `none` | How to detect changes |

For quick archiving without editing `_projr.yml`, use the
`archive_github` or `archive_local` parameters:

``` r

# Archive declared raw, output and docs directories to a GitHub release
projr_build_patch(msg = "Release v0.0.2", archive_github = TRUE)

# Archive specific directories
projr_build_patch(msg = "Archive outputs", archive_github = c("output", "docs"))

# Archive locally
projr_build_patch(msg = "Local backup", archive_local = TRUE)
```

See
[`vignette("send-to-remotes")`](https://satvilab.github.io/projr/articles/send-to-remotes.md)
for full configuration details.

#### Post-build hooks

Post-build hooks run last, once the build is complete and published,
with the project at the completed build version (for example, `0.0.2`).
A failing post-build hook does not undo the build: projr records it as
successful and then reports the error. If publication creates a CAS
snapshot locator commit or a post-build hook creates a commit, projr
pushes those additional commits when Git pushing is enabled. Hooks that
change outputs belong under `post-output`, which runs before hashing.
See
[`vignette("scripts-and-hooks")`](https://satvilab.github.io/projr/articles/scripts-and-hooks.md).

------------------------------------------------------------------------

### Manifest System

Production builds record input directories before rendering and output
directories afterward. Each hashed label has its own history under
`.projr/manifests/`. In `raw-data/versions.csv`, each project build has
one row in the `version` column. The `directory_version` column shows
the earliest build with those exact files and can repeat. Here is an
example with shortened snapshot IDs.

``` csv
label,version,directory_version,snapshot
raw-data,v1.0.0,v1.0.0,abcd…
raw-data,v1.1.0,v1.0.0,abcd…
raw-data,v1.2.0,v1.2.0,ef01…
raw-data,v1.3.0,v1.0.0,abcd…
```

Here the data changed in v1.2.0 and returned to its original contents in
v1.3.0. The four builds share two file lists. Open
`raw-data/files-<snapshot>.csv` to see each relative filename (`fn`) and
its hash (`hash`, such as `blake3:<hex>`). The full SHA-256 in the index
identifies those exact CSV bytes. A change in `output/` updates that
label’s history independently.

An existing project can continue reading its root `manifest.csv`. Its
next production build imports the old history and writes subsequent
updates under `.projr/manifests/`.

Use these functions in the analysis checkout to query its recorded
history.

``` r

# Changes between two versions
changes <- projr_manifest_changes("0.0.1", "0.0.2")
changes[, c("label", "fn", "change_type")]

# Changes across multiple versions
projr_manifest_range("0.0.1", "0.0.5")

# Latest version that recorded files for each label
projr_manifest_last_change()
```

------------------------------------------------------------------------

### Logging

#### Output levels

Control console verbosity with `PROJR_OUTPUT_LEVEL`:

| Level     | Description                                                     |
|-----------|-----------------------------------------------------------------|
| `"none"`  | Hide projr progress messages. Warnings and errors still appear. |
| `"std"`   | Major step progress (default)                                   |
| `"debug"` | Detailed operations, file counts, remote plans                  |

``` r

Sys.setenv(PROJR_OUTPUT_LEVEL = "debug")
projr_build_patch(msg = "Debug run")
```

Standard output follows the work selected for this build. For example, a
development build that runs one R script shows the script it runs. A
configured post-build hook appears when it starts. If the build fails,
the detailed log keeps the steps leading up to the error.

#### Log files

Each build keeps its log under `.projr/logs/` at the project root.

    .projr/logs/
    ├── output/                    # Production build logs
    │   ├── history/builds.md      # All build records
    │   └── output/YYYY-MMM-DD/
    │       └── HH-MM-SS-UUID.qmd  # Detailed log
    └── dev/                       # Development build logs
        └── ...

The detailed log also follows each download and upload: when it starts,
its progress every 30 seconds (size, percentage, rate and time left),
and its size, duration and rate when it ends. Checksum checks and
extraction of downloaded archives are timed too. None of this reaches
the console unless `PROJR_OUTPUT_LEVEL` is `debug`. To follow a long
download, run `tail -f` on the newest log file. Set
`PROJR_LOG_PROGRESS_SECONDS` to change the interval. A failed transfer
is logged with how far it got and why.

Outside a build, `projr_source(log = TRUE)` writes the same detail to
its own log under `.projr/logs/source/` and prints the log’s path.

History tracking (`builds.md`) is always maintained. Detailed per-build
logs can be disabled:

``` r

Sys.setenv(PROJR_LOG_DETAILED = "FALSE")
```

View or clear logs:

``` r

projr_log_view()
projr_log_clear()
```

#### Debugging a failed build

1.  Enable debug output and re-run:

``` r

Sys.setenv(PROJR_OUTPUT_LEVEL = "debug")
projr_build_patch(msg = "Debug run")
```

2.  Read the detailed log with
    [`projr_log_view()`](https://satvilab.github.io/projr/reference/projr_log_view.md).

3.  Check git status:

``` r

system("git status")
system("git diff")
```

4.  Verify package requirements:

``` r

projr_build_check_packages()
```

5.  If authentication is the issue:

``` r

projr_instr_auth_github()
```

------------------------------------------------------------------------

### Build Function Quick Reference

#### projr_build_patch / projr_build_minor / projr_build_major

``` r

projr_build_patch(
  msg = "Build message",
  args_engine = list(),
  profile = NULL,
  pipeline = NULL,
  archive_github = FALSE,
  archive_local = FALSE,
  always_archive = TRUE,
  clear_output = NULL,
  project = NULL,
  force_stages = FALSE,
  steps = NULL
)
```

#### projr_build_dev

``` r

projr_build_dev(
  steps = NULL,
  args_engine = list(),
  profile = NULL,
  pipeline = NULL,
  project = NULL,
  force_stages = FALSE,
  clear_staging = NULL
)
```

#### Configuration helpers

``` r

# Validate configuration
projr_yml_check()

# Read configuration
projr_yml_get()

# Get project paths
projr_path_get("output", "results.csv")
projr_path_get_dir("output", staged = TRUE)
```

------------------------------------------------------------------------

### Complete Lifecycle Example

A typical workflow from setup through production build:

``` r

# 1. Check configuration is valid
projr_yml_check()

# 2. Check the current version
projr_version_get()

# 3. Run a dev build while iterating
projr_build_dev()

# 4. When ready, do a production build with archiving
projr_build_patch(
  msg = "Add regression analysis",
  archive_github = TRUE
)

# 5. Check what changed
projr_manifest_last_change()

# 6. Review the build log
projr_log_view()
```

In this example, the GitHub release holds the archived inputs and
results. Git records the code and build history when commits are
enabled, leaving the working copy clean at the completed build version
(such as `0.0.2`). The next
[`projr_build_dev()`](https://satvilab.github.io/projr/reference/projr_build_dev.md)
moves the checkout to its development successor (`0.0.2-1`).

------------------------------------------------------------------------

### Further reading

- [`vignette("scripts-and-hooks")`](https://satvilab.github.io/projr/articles/scripts-and-hooks.md)
  – build scripts and hooks
- [`vignette("send-to-remotes")`](https://satvilab.github.io/projr/articles/send-to-remotes.md)
  – remote distribution
- [`vignette("dest-send-workflow")`](https://satvilab.github.io/projr/articles/dest-send-workflow.md)
  – destination send workflow diagrams
- [`vignette("environment")`](https://satvilab.github.io/projr/articles/environment.md)
  – environment variables reference
- [`vignette("how-to-guides")`](https://satvilab.github.io/projr/articles/how-to-guides.md)
  – task-focused guides
- [`vignette("concepts")`](https://satvilab.github.io/projr/articles/concepts.md)
  – core concepts
