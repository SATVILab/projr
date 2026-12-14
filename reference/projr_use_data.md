# Save package datasets

Stage datasets for the current build. Production builds collect public
datasets in the project's `data/` directory and internal datasets in
`R/sysdata.rda`. The `data` label is built in. When using this helper,
reserve `data/` and its subdirectories for package datasets in the
active configuration.

## Usage

``` r
projr_use_data(
  ...,
  internal = FALSE,
  overwrite = FALSE,
  compress = "bzip2",
  version = 2,
  ascii = FALSE,
  staged = TRUE
)
```

## Arguments

- ...:

  Unquoted names of existing objects to save. For public datasets, each
  name must be a portable filename component, such as `survey_data`.

- internal:

  If `FALSE`, saves each object in its own `.rda` file in the `data/`
  directory. These data files bypass the usual export mechanism and are
  available whenever the package is loaded (or via
  [`data()`](https://rdrr.io/r/utils/data.html) if `LazyData` is not
  true).

  If `TRUE`, stores all objects in a single `R/sysdata.rda` file.
  Objects in this file follow the usual export rules. Note that this
  means they will be exported if you are using the common
  `exportPattern()` rule which exports all objects except for those that
  start with `.`.

- overwrite:

  Set to `TRUE` to replace existing dataset files. The default is
  `FALSE`.

- compress:

  Choose the type of compression used by
  [`save()`](https://rdrr.io/r/base/save.html). Should be one of "gzip",
  "bzip2", or "xz".

- version:

  The serialization format version to use. The default, 2, was the
  default format from R 1.4.0 to 3.5.3. Version 3 became the default
  from R 3.6.0 and can only be read by R versions 3.5.0 and higher.

- ascii:

  if `TRUE`, an ASCII representation of the data is written. The default
  value of `ascii` is `FALSE` which leads to a binary file being
  written. If `NA` and `version >= 2`, a different ASCII representation
  is used which writes double/complex numbers as binary fractions.

- staged:

  logical. Use the staging directory for this build by default. Set to
  `FALSE` to write directly into the package. See
  [`projr_path_get_staging_dir()`](https://satvilab.github.io/projr/reference/projr_path_get_staging.md).

## Value

Invisibly returns `TRUE` after saving the requested data object(s).

## Details

Taken directly from the documentation for the original `usethis`
function, and adjusted slightly.

## See also

The [data chapter](https://r-pkgs.org/data.html) of [R
Packages](https://r-pkgs.org).

## Examples

``` r
# A minimal package project in the temporary directory
dir <- file.path(tempdir(), "projr-example-use-data")
dir.create(dir)
old_wd <- setwd(dir)
writeLines(
  c("Package: example", "Title: Example", "Version: 0.0.1"),
  "DESCRIPTION"
)
writeLines(c("build:", "  git: false"), "_projr.yml")

x <- 1:10
# Outside a build, write straight to data/
projr_use_data(x, staged = FALSE)
list.files("data")
#> [1] "x.rda"

setwd(old_wd)
unlink(dir, recursive = TRUE)
```
