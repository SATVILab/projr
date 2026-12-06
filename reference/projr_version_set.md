# Set Project Version

Updates the `Version` field of `DESCRIPTION` when present. Otherwise,
stores the project version in a root `VERSION` file. This is useful in
cases where you need to increment the version manually, for example, if
a collaborator has pushed changes and you want to manually set your
version before merging.

## Usage

``` r
projr_version_set(version, only_if_exists = TRUE)
```

## Arguments

- version:

  A character string specifying the version to set. It may include a
  development component (e.g., "1.2.3-dev") or just the stable version
  (e.g., "1.2.3").

- only_if_exists:

  A logical flag indicating whether to update the `VERSION` file only if
  it already exists (`TRUE`) or to create it if it doesn't exist
  (`FALSE`). Defaults to `TRUE`.

## Value

Invisibly returns `TRUE` if successful.

## Examples

``` r
# A minimal project in the temporary directory
dir <- file.path(tempdir(), "projr-example-version-set")
dir.create(dir)
old_wd <- setwd(dir)
writeLines(
  c("directories:", "  output:", "    path: _output"),
  "_projr.yml"
)
writeLines("0.1.0", "VERSION")

projr_version_set("0.2.0")
readLines("VERSION")
#> [1] "v0.2.0"

setwd(old_wd)
unlink(dir, recursive = TRUE)
```
