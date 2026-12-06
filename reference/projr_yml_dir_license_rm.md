# Remove license configuration for a directory

Remove license configuration for a specific directory label from
`_projr.yml`.

## Usage

``` r
projr_yml_dir_license_rm(label, profile = "default")
```

## Arguments

- label:

  character. Directory label (e.g., "output", "raw-data", "docs",
  "cache").

- profile:

  character. Profile to use. Default is "default".

## Value

Invisible TRUE if license configuration was removed.

## Examples

``` r
# A minimal project in the temporary directory
dir <- file.path(tempdir(), "projr-example-license-rm")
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

projr_yml_dir_license_set("CC-BY", "output")
projr_yml_dir_license_rm("output")
projr_yml_dir_license_get("output")
#> NULL
setwd(old_wd)
unlink(dir, recursive = TRUE)
```
