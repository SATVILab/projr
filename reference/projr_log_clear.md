# Clear build logs

Delete build logs based on specified criteria.

## Usage

``` r
projr_log_clear(
  build_type = "all",
  history = TRUE,
  output = TRUE,
  before_date = NULL,
  before_version = NULL
)
```

## Arguments

- build_type:

  Character. `"output"`, `"dev"`, `"source"` (logs of
  `projr_source(log = TRUE)`), or `"all"`. Default is `"all"`.

- history:

  Logical. Clear history files. Default is TRUE.

- output:

  Logical. Clear output log files. Default is TRUE.

- before_date:

  Character. Clear logs before this date (YYYY-MM-DD). Default is NULL
  (no date filter).

- before_version:

  Character. Clear logs before this version. Default is NULL (no version
  filter).

## Value

Invisibly returns `TRUE` after clearing matching log files.

## Examples

``` r
# A minimal project in the temporary directory
dir <- file.path(tempdir(), "projr-example-log-clear")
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
projr_log_clear()
# }
setwd(old_wd)
unlink(dir, recursive = TRUE)
```
