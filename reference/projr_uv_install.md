# Install uv for projr

Downloads the uv release archive for this platform from GitHub
(astral-sh/uv), verifies it against the SHA-256 checksum recorded in
projr, and keeps only the `uv` executable in projr's cache directory
(`tools::R_user_dir("projr", "cache")`). No administrator rights are
needed and the `PATH` is not changed; delete that directory to remove
it.

## Usage

``` r
projr_uv_install(overwrite = FALSE)
```

## Arguments

- overwrite:

  Logical. Replace a uv that projr installed before. Default `FALSE`.

## Value

The path to the uv executable, invisibly.

## Details

projr uses uv to run its Python helpers, such as the one for Hugging
Face repositories: uv provides a suitable Python and the helper's
packages, kept under the same directory unless `UV_CACHE_DIR` or
`UV_PYTHON_INSTALL_DIR` is set, so no Python setup is needed. projr uses
an existing uv first (`PROJR_UV`, the `PATH`, or the standalone
installer's location) and only calls this when none is found, after
asking (or automatically when `PROJR_AUTO_INSTALL=TRUE`).

projr installs uv 0.13.10 by default. Set `PROJR_UV_VERSION` (for
example `"0.13.12"`) to install another release; its archive is then
checked only against the checksum published beside it.

## Examples

``` r
if (FALSE) { # \dontrun{
# Downloads uv from GitHub
projr_uv_install()
} # }
```
