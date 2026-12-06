# Add the `parameters` key

Add the `parameters` key to the `projr` configuration.

## Usage

``` r
projr_yml_par_add(profile = "default")
```

## Arguments

- profile:

  character. If `NULL`, then the default profile is used. Default is
  `"default"`.

## Value

Invisibly returns `TRUE` if the `parameters` key was added, or `FALSE`
if it already existed.

## Examples

``` r
# A minimal project in the temporary directory
dir <- file.path(tempdir(), "projr-example-par-add")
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

projr_yml_par_add()
projr_yml_get()$parameters
#> list()
setwd(old_wd)
unlink(dir, recursive = TRUE)
```
