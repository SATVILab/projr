# Manually create LICENSE files without YAML configuration

Creates LICENSE files in directories without adding license
configuration to `_projr.yml`. This allows manual editing of licenses
without them being overwritten during builds. If a license configuration
exists in the YAML for a directory, it will take precedence and
overwrite the manual license.

## Usage

``` r
projr_license_create_manual(
  type,
  labels = NULL,
  authors = NULL,
  year = NULL,
  profile = "default"
)
```

## Arguments

- type:

  character. License type. Supported types: "CC-BY", "CC0",
  "Apache-2.0", "MIT", "Proprietary".

- labels:

  character vector. Directory labels to create licenses for. If NULL,
  creates for all raw data directories (raw-data, cache).

- authors:

  character vector. Authors or copyright holders. If `NULL`, projr uses
  literal [`person()`](https://rdrr.io/r/utils/person.html) records in
  `Authors@R` from DESCRIPTION, or `"Project Authors"` when unavailable.

- year:

  integer. Copyright year. If NULL, uses current year.

- profile:

  character. Profile to use. Default is "default".

## Value

Invisible character vector of labels where licenses were created.

## Examples

``` r
# A minimal project in the temporary directory
dir <- file.path(tempdir(), "projr-example-license-manual")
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

dir.create("_raw_data")
# A LICENSE file in the raw data directory, without changing _projr.yml
projr_license_create_manual("MIT", "raw-data", authors = "Jane Doe")
#> ℹ Created LICENSE files for: raw-data
#> ℹ These licenses are not in YAML config and can be manually edited. They will not be overwritten during builds.
readLines("_raw_data/LICENSE", n = 3)
#> [1] "MIT License"                 ""                           
#> [3] "Copyright (c) 2026 Jane Doe"
setwd(old_wd)
unlink(dir, recursive = TRUE)
```
