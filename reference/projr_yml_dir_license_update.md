# Update LICENSE files with current DESCRIPTION authors

Regenerates LICENSE files for directories with existing license
configurations, using literal `Authors@R` records from DESCRIPTION. When
these are missing or require computation, the default author is
`"Project Authors"`.

## Usage

``` r
projr_yml_dir_license_update(labels = NULL, profile = "default")
```

## Arguments

- labels:

  character vector. Directory labels to update. If NULL (default),
  updates all directories with license configurations.

- profile:

  character. Profile to use. Default is "default".

## Value

Invisible character vector of labels that were updated.

## Examples

``` r
# A minimal project in the temporary directory
dir <- file.path(tempdir(), "projr-example-license-update")
dir.create(dir)
old_wd <- setwd(dir)
writeLines(
  c(
    "directories:",
    "  raw-data:",
    "    path: _raw_data",
    "  output:",
    "    path: _output"
  ),
  "_projr.yml"
)

projr_yml_dir_license_set("CC-BY", "raw-data")
dir.create("_raw_data")

# Write LICENSE files into every directory with a licence configured
projr_yml_dir_license_update()
#> ℹ Updated license settings for: raw-data
file.exists("_raw_data/LICENSE")
#> [1] TRUE
setwd(old_wd)
unlink(dir, recursive = TRUE)
```
