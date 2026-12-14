# Cat useful information

Print the most recent rows of `CHANGELOG.md` to the console.

## Usage

``` r
projr_cat_changelog(n_row = 10)
```

## Arguments

- n_row:

  integer. Number of rows to cat.

## Value

Invisibly returns `NULL`, called for its side effect of printing
changelog lines.

## Examples

``` r
# A minimal project in the temporary directory
dir <- file.path(tempdir(), "projr-example-cat-changelog")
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
# Builds take a few seconds
projr_build_patch(msg = "First build", project = dir)
#> 
#> ── Output Build: Pre-Build Preparation ─────────────────────────────────────────
#> • Checking project configuration
#> • Setting build version to 0.0.1
#> 
#> ── Output Build: Build ─────────────────────────────────────────────────────────
#> • Running R script analysis.R
#> 
#> ── Output Build: Post-Build ────────────────────────────────────────────────────
#> ℹ Copied output from .projr/staging/v0.0.1/output to _output
#> • Recording build metadata
#> ✔ Build completed successfully
projr_cat_changelog()
#> # CHANGELOG  - Patch (v0.0.1): runner (2026-12-14 16:45:12)   - First build
# }
setwd(old_wd)
unlink(dir, recursive = TRUE)
```
