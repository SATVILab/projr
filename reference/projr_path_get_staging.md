# Get the staging path for the current build

Development builds leave outputs and documents in staging. Production
builds move them to their final directories before publication.

Without Git or on `main`, staging uses `.projr/staging/v<version>/`.
Other branches use `.projr/staging/<branch>/v<version>/`. A cache label
with `projr: true` moves staging under that cache, to
`.projr/staging/<branch>-<checkout-id>/v<version>/`. The identifier
comes from the canonical project path. Outside Git the project name
stands in for the branch. Branch names use the same encoding as
`@branch`.

## Usage

``` r
projr_path_get_staging_dir(..., create = FALSE, profile = NULL)

projr_path_get_staging(..., create = FALSE, profile = NULL)
```

## Arguments

- ...:

  Unnamed path components below the version folder. For example,
  `projr_path_get_staging_dir("docs", "img")` locates the `img`
  directory inside the staged `docs` directory.

- create:

  logical. If `TRUE`, create the directory for
  `projr_path_get_staging_dir()` or just its parent for
  `projr_path_get_staging()`.

- profile:

  character. The name of the `projr` profile to use. Default is `NULL`,
  which uses the current `projr` profile.

## Value

character. Path to the requested staged file or directory.

## See also

[`projr_path_get()`](https://satvilab.github.io/projr/reference/projr_path_get.md),
[`projr_path_get_dir()`](https://satvilab.github.io/projr/reference/projr_path_get_dir.md)

## Examples

``` r
# A minimal project in the temporary directory
dir <- file.path(tempdir(), "projr-example-staging")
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

# Where a build stages output before moving it to _output
projr_path_get_staging("output", "table.csv")
#> [1] ".projr/staging/v0.0.0-1/output/table.csv"
projr_path_get_staging_dir("output")
#> [1] ".projr/staging/v0.0.0-1/output"
setwd(old_wd)
unlink(dir, recursive = TRUE)
```
