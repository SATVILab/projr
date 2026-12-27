# Build project to output

Run a production build, record its input and output hashes, and publish
to the selected archives. `projr_build_major()`, `projr_build_minor()`
and `projr_build_patch()` select the version component to increment.

## Usage

``` r
projr_build(
  bump_component,
  msg = NULL,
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
  approve = FALSE
)

projr_build_major(
  msg = NULL,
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
  approve = FALSE
)

projr_build_minor(
  msg = NULL,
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
  approve = FALSE
)

projr_build_patch(
  msg = NULL,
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
  approve = FALSE
)
```

## Arguments

- bump_component:

  "major", "minor", "patch" or missing. Specifies version component to
  increment. If missing, then is set equal to the lowest version
  component in used version format. No default (i.e. is missing by
  default).

- msg:

  character. Message to append to Git commit messages. Default is
  `NULL`, in which case the user is prompted for a message or, if the
  session is not interactive, it is left empty. Default is `NULL`. Note
  that the Git messages in this case would not be blank - they would
  simply consist of details as to the version being bumped to and the
  stage in the build process at which the commit was made.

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

  Path to the project root. The default discovers the project from the
  working directory. By default the first interactive build asks to run
  its scripts and hooks, change project files and publish configured
  outputs. projr remembers approval for this checkout in the user's R
  configuration directory. In a noninteractive session, pass the root
  explicitly (for example, `project = "."`) to authorize this build
  without saving approval. Configured external directories used for
  build cleanup may also need approval through
  [`projr_path_allow()`](https://satvilab.github.io/projr/reference/projr_path_allow.md).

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

- approve:

  Logical. Set `TRUE` to authorize this build once without prompting or
  saving approval. Run from the checkout root or specify the root in
  `project`. The default `FALSE` keeps the usual approval rules,
  including saved approvals and explicit unattended roots. Separate
  checks for external paths, recovery and publication still apply.

## Value

Invisibly returns `TRUE` when the build completes.

## Examples

``` r
# A minimal project in the temporary directory
dir <- file.path(tempdir(), "projr-example-build")
dir.create(dir)
old_wd <- setwd(dir)
writeLines(
  c(
    "directories:",
    "  output:",
    "    path: _output",
    "build:",
    "  git: false",
    "  r-packages: {snapshot: false}"
  ),
  "_projr.yml"
)
writeLines(
  'writeLines("result", projr::projr_path_get("output", "result.txt"))',
  "analysis.R"
)

# \donttest{
# Run analysis.R, bump the patch version and move its output to _output
old_opt <- options(projr.supervise = FALSE, repos = character())
tryCatch(
  projr_build_patch(msg = "First build", project = dir),
  finally = options(old_opt)
)
#> 
#> ── Output Build: Pre-execution ─────────────────────────────────────────────────
#> • Checking project configuration
#> • Setting build version to 0.0.1
#> 
#> ── Output Build: Execution ─────────────────────────────────────────────────────
#> • Running R script analysis.R
#> 
#> ── Output Build: Post-execution ────────────────────────────────────────────────
#> ℹ Copied output from .projr/staging/v0.0.1/output to _output
#> • Recording build metadata
#> ✔ Build completed successfully
projr_version_get()
#> [1] "0.0.1"
list.files("_output")
#> [1] "result.txt"
# }
setwd(old_wd)
unlink(dir, recursive = TRUE)
```
