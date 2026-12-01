# Install uv for projr

Downloads the uv release archive for this platform from GitHub
(astral-sh/uv), verifies it against its published SHA-256 checksum, and
keeps only the `uv` executable in projr's cache directory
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
packages in its own cache, so no Python setup is needed. projr uses an
existing uv first (`PROJR_UV`, the `PATH`, or the standalone installer's
location) and only calls this when none is found, after asking (or
automatically when `PROJR_AUTO_INSTALL=TRUE`).

Set `PROJR_UV_VERSION` (for example `"0.13.10"`) to install a specific
release instead of the latest one.
