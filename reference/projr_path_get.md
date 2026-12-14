# Return path

Returns path to `projr` profile-specific directory. Differs from
[`projr_path_get_dir()`](https://satvilab.github.io/projr/reference/projr_path_get_dir.md)
in that it does not assume that the path is to a directory.

Will create the parent directory of the specified path if it does not
exist, and ignore it if requested by `_projr.yml`.

## Usage

``` r
projr_path_get(
  label,
  ...,
  create = TRUE,
  format = c("auto", "relative", "absolute"),
  staged = TRUE
)
```

## Arguments

- label:

  character. The built-in `data` label or a directory label declared in
  the active configuration.

- ...:

  Specifies sub-path of directory returned.

- create:

  logical. If `TRUE`, then the parent directory is created if it does
  not exist and it is ignored (or not) from `.gitignore` and
  `.Rbuildignore` as specified in `_projr.yml`. Default is `TRUE`.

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
dir <- file.path(tempdir(), "projr-example-path")
dir.create(dir)
old_wd <- setwd(dir)
writeLines(
  c("directories:", "  output:", "    path: _output"),
  "_projr.yml"
)

# Staging path during a build
projr_path_get("output", "table.csv")
#> [1] ".projr/staging/v0.0.0-1/output/table.csv"
# Final path
projr_path_get("output", "table.csv", staged = FALSE)
#> [1] "_output/table.csv"

setwd(old_wd)
unlink(dir, recursive = TRUE)
```
