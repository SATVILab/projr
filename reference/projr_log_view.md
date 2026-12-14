# View build log (last n lines)

Display the last N lines of a detailed build log file.

## Usage

``` r
projr_log_view(
  log_file = NULL,
  build_type = "auto",
  n_lines = 10,
  show_header = TRUE
)
```

## Arguments

- log_file:

  Character. Path to a log file. If NULL, the most recent log file
  across both output and dev builds will be used. To view a specific
  build type, use the build_type parameter.

- build_type:

  Character. Either "output", "dev", or "auto" (default). When "auto",
  selects the most recent log across both types. When "output" or "dev",
  selects the most recent log of that specific type.

- n_lines:

  Integer. Number of lines to show from the end of the file. Default
  is 10. Set to NULL or NA to show the entire file.

- show_header:

  Logical. Whether to print a short header including the logfile path
  and last modification time. Default is TRUE.

## Value

Invisibly returns the displayed log lines as a character vector, or
`NULL` when no log file is found.

## Examples

``` r
# A minimal project in the temporary directory
dir <- file.path(tempdir(), "projr-example-log-view")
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
projr_build_dev(project = dir)
#> 
#> ── Development Build: Pre-Build Preparation ────────────────────────────────────
#> • Checking project configuration
#> • No project version found; creating VERSION with initial version 0.0.0-1
#> 
#> ── Development Build: Build ────────────────────────────────────────────────────
#> • Running R script analysis.R
#> 
#> ── Development Build: Post-Build ───────────────────────────────────────────────
#> ✔ Build completed successfully
projr_log_view()
#> Log file: /tmp/Rtmp8DHHk5/projr-example-log-view/.projr/logs/dev/output/2026-Dec-14/08-31-03-7332a3bb-e780-46f9-bda4-bf17ab861d7c.qmd
#> Modified: 2026-12-14 08:31:04
#> 
#> ## Development Build: Post-Build
#> [08:31:04] **DEBUG**: Development builds skip production metadata and publication 
#> 
#> ---
#> 
#> # Build Summary
#> 
#> - **Status**: [OK] SUCCESS
#> - **Duration**: 0.39 seconds
#> - **Completed**: 2026-12-14 08:31:04 
# }
setwd(old_wd)
unlink(dir, recursive = TRUE)
```
