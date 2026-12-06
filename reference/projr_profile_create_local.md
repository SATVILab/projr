# Create a local `projr` profile

Create a `projr` profile with highest precedence (i.e. its settings
overwrite any others) that is ignored by Git.

## Usage

``` r
projr_profile_create_local()
```

## Value

Invisibly returns `TRUE` if `_projr-local.yml` was created.

## Details

Note that if any setting in `_projr-local.yml` is empty, then a
lower-precendence file's setting (i.e. from `_projr-<profile>.yml` or
`_projr.yml`) is used. Empty settings are by default indicated by `~`.

## Examples

``` r
# A minimal project in the temporary directory
dir <- file.path(tempdir(), "projr-example-profile-local")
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

# Settings for this machine only (ignored by Git)
projr_profile_create_local()
file.exists("_projr-local.yml")
#> [1] TRUE
projr_profile_delete_local()
setwd(old_wd)
unlink(dir, recursive = TRUE)
```
