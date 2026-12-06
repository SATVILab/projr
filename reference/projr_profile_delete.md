# Delete a projr profile from \_projr.yml

Deletes a `projr` profile from `_projr.yml` and/or its corresponding
`_projr-<profile>.yml` file.

## Usage

``` r
projr_profile_delete(profile)
```

## Arguments

- profile:

  character. `projr` profile to delete.

## Value

`invisible(TRUE)`.

## Examples

``` r
# A minimal project in the temporary directory
dir <- file.path(tempdir(), "projr-example-profile-delete")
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

projr_profile_create("test")
projr_profile_delete("test")
file.exists("_projr-test.yml")
#> [1] FALSE
setwd(old_wd)
unlink(dir, recursive = TRUE)
```
