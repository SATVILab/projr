# Preview a development or production build

Show the selected steps, local inputs, paths, changes to files and
publication destinations without approving or starting a build. With no
configuration file, use the starter settings in memory. The preview
stays offline. It cannot predict what user code will do or check remote
contents. Package resolution, interpreter probes and verification of
cached bytes wait for the approved build.

## Usage

``` r
projr_build_plan(
  bump_component,
  args_engine = list(),
  profile = NULL,
  pipeline = NULL,
  archive_github = FALSE,
  archive_local = FALSE,
  always_archive = TRUE,
  clear_output = NULL,
  project = NULL,
  force_stages = FALSE,
  steps = NULL,
  clear_staging = NULL,
  fetch = TRUE
)
```

## Arguments

- bump_component:

  A release component, or `"dev"`. Omit to select the lowest release
  component in the project's version format.

- args_engine:

  List of options for the selected build engines. For one engine, use
  its native arguments directly, e.g. `list(quiet = TRUE)` for one or
  more standalone R Markdown documents. When multiple engines run, group
  options by engine, e.g.
  `list(quarto_project = list(profile = "print"), rmd = list(quiet = TRUE))`.
  Use `quarto_project`, `quarto_document` or `notebook` for
  [`quarto::quarto_render()`](https://quarto-dev.github.io/quarto-r/reference/quarto_render.html),
  `rmd` for
  [`rmarkdown::render()`](https://pkgs.rstudio.com/rmarkdown/reference/render.html)
  and `bookdown` for
  [`bookdown::render_book()`](https://pkgs.rstudio.com/bookdown/reference/render_book.html).
  The `typst`, `latex` and `pandoc` engines accept a character vector
  under `args` for extra command-line options. Plain R (`r`) and Python
  (`python`) scripts take no render options. Omit any engine to use its
  defaults. The default [`list()`](https://rdrr.io/r/base/list.html)
  works for any selection. Quarto renders in the foreground so later
  scripts and hooks see its output.

- profile:

  character. `projr` profile to use. Sets `PROJR_PROFILE` for the build,
  so it overrides that variable and the `profile` key in
  `_projr-local.yml` and `_projr.yml`.

- pipeline:

  Character vector. Run only the named pipelines, in order. Globs match
  definitions in declaration order. Each pipeline runs once. Use either
  `pipeline` or `steps` for a one-off selection.

- archive_github:

  `TRUE`, `FALSE` or a character vector of directory labels. If `TRUE`,
  then all directories (`raw-data`, `output`, etc) are uploaded to a
  GitHub release named `archive` as versioned files (e.g.
  `output-v0.1.2.zip`). If `FALSE`, then no directories are uploaded. If
  a character vector, then only the directories specified are uploaded.
  Default is `FALSE`. Ignored if a release named `archive` is already
  selected under `build.dest` in the `projr` configuration file.
  Otherwise, `remotes.github.archive` is registered in `_projr.yml` if
  absent, without adding it to `build.dest`.

- archive_local:

  `TRUE`, `FALSE` or character vector of directory labels. If `TRUE`,
  then all directories (`raw-data`, `output`, etc) are archived to a
  local directory. If `FALSE`, then no directories are archived locally.
  If a character vector, then only the directories specified are
  archived. Default is `FALSE`. When used, `remotes.local.archive` (with
  `path: _archive`) is registered in `_projr.yml` if absent, without
  adding it to `build.dest`.

- always_archive:

  logical. If `TRUE`, then the directories are uploaded regardless of
  whether the directory to be uploaded has exactly the same contents as
  the latest version of the directory on the GitHub release. Default is
  `TRUE`. Ignored if a release named `archive` is already selected under
  `build.dest` in the `projr` configuration file.

- clear_output:

  character. When to clear output directories: "pre" (before build),
  "post" (after build) or "never". The default `NULL` uses the
  `PROJR_CLEAR_OUTPUT` environment variable, then `build.clear-output`
  in `_projr.yml`, then "never".

- project:

  Directory to inspect. Defaults to the current working directory.
  Supplying a path here does not approve a build.

- force_stages:

  Run all selected stages afresh with `TRUE`, or supply exact
  pipeline-qualified names such as `"primary:fit"`. The default `FALSE`
  permits reuse only for stages with `reuse: true` and matching inputs
  and outputs.

- steps:

  Character vector or list. Replace the entire configured sequence for
  this build. For example,
  `list("prepare.R", list(pipeline = "fit"), "report.qmd")`. Use
  [`character()`](https://rdrr.io/r/base/character.html) to record a
  build without running steps. Use `"@quarto-project"` to render a
  Quarto project once at that point. Without Quarto project settings,
  the marker creates a temporary default project. To select specific
  chapters of a configured book, list its documents instead. Books keep
  their appendices. Lifecycle hooks remain independent. The default
  `NULL` uses `build.steps` or automatic discovery. To group independent
  pipelines, use a step such as
  `list(parallel = list(list(pipeline = "fit"), list(pipeline = "checks")))`.

- clear_staging:

  `NULL`, a logical scalar, or a character vector of regular expressions
  matching directory paths relative to the current development staging
  directory, with forward slashes. `NULL` uses `dev.clear-staging`,
  defaulting to `TRUE` (the existing cleanup). `FALSE` retains staging.
  Positive patterns select directory subtrees; prefix a pattern with `!`
  to protect matching subtrees, even inside a selected parent. With only
  exclusions, start with the default eligible directories. An explicit
  empty vector clears nothing. The staging root, its root-level files
  and the reserved `old` directory are never selected. Explicit positive
  patterns can select `docs`. Production builds always use their
  existing staging cleanup.

- fetch:

  logical or character. `TRUE` keeps the active profile's `build.source`
  cues. `FALSE` skips discovery and transfer for all copy sources. Use
  `"if-empty"`, `"if-change"` or `"always"` to override their cues for
  one run, retaining pins, selections and conflict checks. Direct inputs
  still resolve in place unless disabled by `cue: never`. Hooks and
  scripts can still download files themselves.

## Value

Invisibly, a list of local decisions and pending checks. Its fields may
change as build planning evolves.

## See also

[`projr_build()`](https://satvilab.github.io/projr/reference/projr_build.md),
[`projr_build_dev()`](https://satvilab.github.io/projr/reference/projr_build_dev.md),
[`projr_build_recover()`](https://satvilab.github.io/projr/reference/projr_build_recover.md)

## Examples

``` r
project <- tempfile()
dir.create(project)
plan <- projr_build_plan("dev", project = project)
#> Development build in /tmp/Rtmp4bgWh9/file1b563386f403
#>   Create _projr.yml with starter settings.
#>   Version (first build) -> v0.0.0-1
#>   Build tool installation: ask
#>   R package restore off
#>   R package install off
#>   R package snapshot off
#>   Staging .projr/staging/v0.0.0-1, clear subdirectories except old
#>   raw-data /tmp/Rtmp4bgWh9/file1b563386f403/_raw_data (retain)
#>   cache /tmp/Rtmp4bgWh9/file1b563386f403/_tmp (retain)
#>   output /tmp/Rtmp4bgWh9/file1b563386f403/_output (retain)
#>     staged at /tmp/Rtmp4bgWh9/file1b563386f403/.projr/staging/v0.0.0-1/output
#>   docs /tmp/Rtmp4bgWh9/file1b563386f403/docs (retain)
#>     staged at /tmp/Rtmp4bgWh9/file1b563386f403/.projr/staging/v0.0.0-1/docs
#>   Steps from automatic discovery
#>   Git commits: off
#>   Scripts and hooks can make additional changes. Interpreter and dependency checks finish during preparation.
unlink(project, recursive = TRUE)
```
