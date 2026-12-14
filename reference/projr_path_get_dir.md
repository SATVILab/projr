# Return path to profile-specific directory

Returns path to `projr` profile-specific directory. Also creates the
directory if it does not exist, and ignores it if requested by
`_projr.yml`. If the path is relative, then it is calculated with
respect to the project directory, but returned relative to the current
working directory.

## Usage

``` r
projr_path_get_dir(
  label,
  ...,
  create = TRUE,
  format = c("auto", "relative", "absolute"),
  staged = TRUE
)
```

## Arguments

- label:

  character. The built-in `data` label or a directory label declared
  under `directories`. For other labels, the active configuration
  supplies the `path`.

- ...:

  Specifies sub-directory of directory returned. Passed to `file.path`.

- create:

  logical. If `TRUE`, then the directory is created if it does not exist
  and it is ignored (or not) from `.gitignore` and `.Rbuildignore` as
  specified in `_projr.yml`. Default is `TRUE`.

- format:

  character. One of `"auto"`, `"relative"` or `"absolute"`. If `"auto"`,
  then the format of the path returned is inherited from the format of
  the path specified in `_projr.yml`. If `"relative"`, then the path
  returned is relative to the current working directory. If
  `"absolute"`, then the path returned is absolute.

- staged:

  logical. When `TRUE` (the default), stage outputs, documentation and
  package data under
  [`projr_path_get_staging_dir()`](https://satvilab.github.io/projr/reference/projr_path_get_staging.md)
  for the current build version. When `FALSE`, return their configured
  final paths. Both settings use the resolved source directory for
  direct inputs in a development build and leave that directory
  untouched. Other input and cache directories use their configured
  paths.

## Value

Character. Path to directory requested.

## Examples

``` r
# A minimal project in the temporary directory
dir <- file.path(tempdir(), "projr-example-dir")
dir.create(dir)
old_wd <- setwd(dir)
writeLines(
  c("directories:", "  raw-data:", "    path: _raw_data"),
  "_projr.yml"
)

projr_path_get_dir("raw-data")
#> [1] "_raw_data"
dir.exists("_raw_data")
#> [1] TRUE

setwd(old_wd)
unlink(dir, recursive = TRUE)
```
