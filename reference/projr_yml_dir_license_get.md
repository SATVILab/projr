# Get license configuration for a directory

Get license configuration for a specific directory label from
`_projr.yml`.

## Usage

``` r
projr_yml_dir_license_get(label, profile = "default")
```

## Arguments

- label:

  character. Directory label (e.g., "output", "raw-data", "docs",
  "cache").

- profile:

  character. Profile to use. Default is "default".

## Value

License configuration (character or list) or NULL if no license is
configured.

## Examples

``` r
# A minimal project in the temporary directory
dir <- file.path(tempdir(), "projr-example-license-get")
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
projr_yml_dir_license_get("output")
#> [1] "CC-BY"
setwd(old_wd)
unlink(dir, recursive = TRUE)
```
