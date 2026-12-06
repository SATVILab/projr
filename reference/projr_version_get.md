# Returns project version

Returns project version

## Usage

``` r
projr_version_get()
```

## Value

Character.

## Examples

``` r
# A minimal project in the temporary directory
dir <- file.path(tempdir(), "projr-example-version-get")
dir.create(dir)
old_wd <- setwd(dir)
writeLines(
  c("directories:", "  output:", "    path: _output"),
  "_projr.yml"
)
writeLines("0.1.0", "VERSION")

projr_version_get()
#> [1] "0.1.0"

setwd(old_wd)
unlink(dir, recursive = TRUE)
```
