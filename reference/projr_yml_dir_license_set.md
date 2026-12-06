# Set license for a directory

Set license configuration for a specific directory label in
`_projr.yml`. Licenses are automatically generated during builds.

## Usage

``` r
projr_yml_dir_license_set(
  type,
  label,
  authors = NULL,
  year = NULL,
  profile = "default"
)
```

## Arguments

- type:

  character. License type. Supported types: "CC-BY", "CC0",
  "Apache-2.0", "MIT", "Proprietary". Common variations are also
  accepted (e.g., "ccby", "apache", "mit").

- label:

  character. Directory label (e.g., "output", "raw-data", "docs",
  "cache").

- authors:

  character vector. Authors or copyright holders. If `NULL`, projr uses
  literal [`person()`](https://rdrr.io/r/utils/person.html) records in
  `Authors@R` from DESCRIPTION, or `"Project Authors"` when unavailable.

- year:

  integer. Copyright year. If NULL, uses current year.

- profile:

  character. Profile to use. Default is "default".

## Value

Invisible TRUE if license was set successfully.

## Examples

``` r
# A minimal project in the temporary directory
dir <- file.path(tempdir(), "projr-example-license-set")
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

# Simple format: just the licence type
projr_yml_dir_license_set("CC-BY", "output")

# Full format with authors and year
projr_yml_dir_license_set(
  "MIT",
  "raw-data",
  authors = c("Jane Doe", "John Smith"),
  year = 2024
)
projr_yml_dir_license_get("raw-data")
#> $type
#> [1] "MIT"
#> 
#> $authors
#> [1] "Jane Doe"   "John Smith"
#> 
#> $year
#> [1] 2024
#> 
setwd(old_wd)
unlink(dir, recursive = TRUE)
```
