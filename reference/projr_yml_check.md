# Check active `projr` settings.

Checks correctness of active `projr` settings.

## Usage

``` r
projr_yml_check(profile = NULL)
```

## Arguments

- profile:

  character(). Profile to validate with its inherited and local
  settings. If not supplied, then the merged profile is used. Default is
  NULL.

## Value

Returns `TRUE` if all checks pass. Otherwise throws an error.

## Examples

``` r
# A minimal project in the temporary directory
dir <- file.path(tempdir(), "projr-example-check")
dir.create(dir)
old_wd <- setwd(dir)
writeLines(
  c(
    "directories:",
    "  output:",
    "    path: _output"
  ),
  "_projr.yml"
)

projr_yml_check()
setwd(old_wd)
unlink(dir, recursive = TRUE)
```
