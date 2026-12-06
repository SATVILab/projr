# Delete local `projr` settings file.

Deletes `_projr-local.yml` file.

## Usage

``` r
projr_profile_delete_local()
```

## Value

Invisibly returns `TRUE` if `_projr-local.yml` was deleted, or `FALSE`
if it did not exist.

## Examples

``` r
# A minimal project in the temporary directory
dir <- file.path(tempdir(), "projr-example-profile-delete-local")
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

projr_profile_create_local()
projr_profile_delete_local()
file.exists("_projr-local.yml")
#> [1] FALSE
setwd(old_wd)
unlink(dir, recursive = TRUE)
```
