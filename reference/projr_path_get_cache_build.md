# Get the `projr` build folder

Get the folder where `projr` stages a build. It is `.projr/v<version>/`
(`.projr/dev/` before the project has a version), or
`<cache>/projr/v<version>/` for the cache directory that sets
`projr: true` in `_projr.yml`. For development builds, this is the final
directory for `output` and `docs` items. For production builds, this is
the staging directory. After the documents are rendered, they are copied
to their final directories.

`projr_path_get_cache_build()` assumes the path is to a file, whereas
`projr_path_get_cache_build_dir()` assumes the path is to a directory.
This distinctiion is only relevant when `create = TRUE`, as it
determines what directory is attempted to be created.

## Usage

``` r
projr_path_get_cache_build_dir(..., create = FALSE, profile = NULL)

projr_path_get_cache_build(..., create = FALSE, profile = NULL)
```

## Arguments

- ...:

  comma-separated strings specified initially the label (e.g. `"docs"`
  or `"output"`) as well as, optionally, sub-directories (e.g. `"img"`).
  For example, `projr_path_get_cache_build_dir("docs", "img")` returns
  the path to the `img` directory in the `docs` sub-directory of the
  build folder.

- create:

  logical. If `TRUE`, then the directory is created if it does not
  exist.

- profile:

  character. The name of the `projr` profile to use. Default is `NULL`,
  which uses the current `projr` profile.

## Value

character. Path to the cache (sub-)directory for `projr` builds.

## See also

[`projr_path_get()`](https://satvilab.github.io/projr/reference/projr_path_get.md),
[`projr_path_get_dir()`](https://satvilab.github.io/projr/reference/projr_path_get_dir.md)

## Examples

``` r
# A minimal project in the temporary directory
dir <- file.path(tempdir(), "projr-example-cache-build")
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
projr_path_get_cache_build("output", "table.csv")
#> [1] ".projr/dev/output/table.csv"
projr_path_get_cache_build_dir("output")
#> [1] ".projr/dev/output"
setwd(old_wd)
unlink(dir, recursive = TRUE)
```
