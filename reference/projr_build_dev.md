# Build dev project

Runs the selected scripts and renders documents for development.
Development builds preserve the project's version and can run before its
first versioned build. The exception: if the version is that of the last
completed production build, the build first sets its development
successor, such as `0.0.2-1`. Use
[`projr_path_get_staging_dir()`](https://satvilab.github.io/projr/reference/projr_path_get_staging.md)
to locate the staged outputs for this checkout and branch.

## Usage

``` r
projr_build_dev(
  steps = NULL,
  args_engine = list(),
  profile = NULL,
  pipeline = NULL,
  project = NULL,
  force_stages = FALSE,
  clear_staging = NULL,
  fetch = TRUE,
  approve = FALSE
)
```

## Arguments

- steps:

  Character vector of paths or a list of script selections. Paths or
  glob patterns for scripts to build, relative to the project root or
  absolute. Supported types are `.R` and `.py` scripts and `.Rmd`,
  `.qmd`, `.ipynb`, `.typ`, `.tex` and `.md` documents. Select `.typ`,
  `.tex` and `.md` by exact path or with an extension-specific glob.
  Notebooks execute by default. Set `build.execute-notebooks: false` to
  use Quarto's execution settings. Python scripts use the project's
  `.venv` when `build.python` selects an environment. Otherwise they use
  `PROJR_PYTHON`, `settings.python.path`, `python3` or `python`, in that
  order. Prefix a pattern with `!` to exclude matches. Use an empty
  character vector to skip all steps, including pipelines. A one-off
  selection replaces the entire configured list. With `NULL`, use
  `dev.steps`, then `build.steps`. Inherited pipelines skip their hooks
  in development. Explicitly selected pipelines run theirs. If neither
  sequence is set, a Quarto or Bookdown project renders before
  automatically detected R and Python scripts. Without a project,
  scripts are detected in the project root and run alphabetically. When
  every entry is an exclusion, use these automatic rules and skip the
  matching files. In a YAML steps list, use an entry such as
  `- exclude: scratch.R` or a quoted string such as `"!scratch.R"`. A
  `parallel` entry groups independent script branches or named
  pipelines. Each branch retains its order. Enable concurrent branches
  with `settings.parallel.enabled`. Pipelines and any script groups
  inside them share one `settings.parallel.workers` limit.

  Explicit selections run in order, with each glob expanded
  alphabetically. Listing an R or Python script or standalone document
  twice runs it twice. A repeated project document is an error. If a
  selection includes Quarto or Bookdown project documents, those
  documents render together at the position of the last selected project
  document. Use `"@quarto-project"` to place one project render between
  scripts. The marker uses `_quarto.yml` or `_quarto.yaml` with
  overrides from the `quarto-project` mapping in `_projr.yml` and its
  profiles. Without either, Quarto discovers documents in a temporary
  default project. Selected chapters retain book appendices. Projr
  restores the project YAML after collection and post-output hooks,
  including on failure.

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

- approve:

  Logical. Set `TRUE` to authorize this build once without prompting or
  saving approval. Run from the checkout root or specify the root in
  `project`. The default `FALSE` keeps the usual approval rules,
  including saved approvals and explicit unattended roots. Separate
  checks for external paths, recovery and publication still apply.

## Value

Invisibly returns `TRUE` after a successful build.

## Examples

``` r
# A minimal project in the temporary directory
dir <- file.path(tempdir(), "projr-example-build-dev")
dir.create(dir)
old_wd <- setwd(dir)
writeLines(
  c(
    "directories:",
    "  output:",
    "    path: _output",
    "build:",
    "  git: false"
  ),
  "_projr.yml"
)
writeLines(
  'writeLines("result", projr::projr_path_get("output", "result.txt"))',
  "analysis.R"
)

# \donttest{
# Run analysis.R; the output stays in staging
old_opt <- options(projr.supervise = FALSE, repos = character())
tryCatch(
  projr_build_dev(project = dir),
  finally = options(old_opt)
)
#> 
#> ── Development Build: Pre-execution ────────────────────────────────────────────
#> • Checking project configuration
#> • No project version found; creating VERSION with initial version 0.0.0-1
#> 
#> ── Development Build: Execution ────────────────────────────────────────────────
#> • Running R script analysis.R
#> 
#> ── Development Build: Post-execution ───────────────────────────────────────────
#> ✔ Build completed successfully
projr_path_get("output", "result.txt")
#> [1] ".projr/staging/v0.0.0-1/output/result.txt"
# }
setwd(old_wd)
unlink(dir, recursive = TRUE)
```
