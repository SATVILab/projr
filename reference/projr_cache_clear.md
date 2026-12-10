# Clear projr's user cache

Removes files that projr keeps in its user cache directory,
`tools::R_user_dir("projr", "cache")`. Nothing in a project depends on
them, and projr recreates what it needs on next use.

The cache holds:

- `github/`: copies of small metadata files (`VERSION.zip`,
  `manifest.zip`) read from GitHub releases outside builds, so repeated
  restores do not download them again. projr removes entries unused for
  30 days, and the least recently used beyond 50, whenever it adds one.

- `uv/`: the uv executable installed by
  [`projr_uv_install()`](https://satvilab.github.io/projr/reference/projr_uv_install.md),
  and the Python and packages uv downloads for projr's Python helpers
  (unless `UV_CACHE_DIR` or `UV_PYTHON_INSTALL_DIR` is set).

## Usage

``` r
projr_cache_clear(what = "all")
```

## Arguments

- what:

  character. `"all"` (default) removes the whole cache directory,
  `"github"` the GitHub metadata and `"uv"` the uv files.

## Value

The removed paths that existed, invisibly.

## See also

[`projr_uv_install()`](https://satvilab.github.io/projr/reference/projr_uv_install.md)

## Examples

``` r
# Point R's user cache at the temporary directory for this example
old <- Sys.getenv("R_USER_CACHE_DIR", unset = NA)
Sys.setenv(R_USER_CACHE_DIR = file.path(tempdir(), "projr-example-cache"))
dir.create(
  file.path(tools::R_user_dir("projr", "cache"), "github"),
  recursive = TRUE
)

projr_cache_clear()
#> ℹ Removed /tmp/RtmpG0LABJ/projr-example-cache/R/projr
dir.exists(tools::R_user_dir("projr", "cache"))
#> [1] FALSE

if (is.na(old)) {
  Sys.unsetenv("R_USER_CACHE_DIR")
} else {
  Sys.setenv(R_USER_CACHE_DIR = old)
}
unlink(file.path(tempdir(), "projr-example-cache"), recursive = TRUE)
```
