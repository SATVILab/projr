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
writeLines("build: {git: false}", "_projr.yml")
writeLines(
  c("# CHANGELOG", "", "- Patch (v0.0.1)", "  - First build"),
  "CHANGELOG.md"
)
projr_cat_changelog()
#> # CHANGELOG  - Patch (v0.0.1)   - First build
setwd(old_wd)
unlink(dir, recursive = TRUE)
```
