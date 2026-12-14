# Environment Variables

Environment variables configure projr projects without hardcoding
values, useful for managing settings across environments and storing
auth tokens.

## Environment Files

projr reads `KEY=VALUE` files in a specific order. Variables already set
in your system environment are never overridden.

| File | Purpose | Git-tracked? |
|----|----|:--:|
| `_environment.local` | Machine-specific overrides (highest priority) | No |
| `_environment-<profile>` | Profile-specific settings | Yes |
| `_environment` | Global defaults (lowest priority) | Yes |

## File Format

One variable per line. Names must match `[a-zA-Z][a-zA-Z0-9_]*`. Values
are taken as-is after `=` (leading/trailing whitespace trimmed). No
quotes needed — quotes become part of the value. Empty values (`VAR=`)
are skipped. Lines starting with `#` are comments; inline `#` comments
are also supported.

``` bash
# Build configuration
PROJR_OUTPUT_LEVEL=std
PROJR_LOG_DETAILED=TRUE  # inline comment

# URLs and paths work without quotes
API_URL=https://api.example.com?param=value
DATA_PATH=/path/to/data

# Secrets go in _environment.local
# GITHUB_PAT=your_token_here
```

Do not put spaces around `=`. `KEY = value` won’t parse correctly.

## Example Setup

`_environment`:

``` bash
PROJR_OUTPUT_LEVEL=std
PROJR_LOG_DETAILED=TRUE
PROJR_CLEAR_OUTPUT=pre
```

`_environment-dev`:

``` bash
PROJR_OUTPUT_LEVEL=debug
PROJR_CLEAR_OUTPUT=never
```

`_environment.local`:

``` bash
GITHUB_PAT=ghp_your_github_token_here
```

## Loading Variables

``` r

projr_env_set()                                    # load all files
projr_env_set("_environment.local")                # load specific file
projr_env_set(c("_environment", "_environment-dev")) # load multiple
```

Without arguments, files are loaded in this order (first match wins):

1.  `_environment.local`
2.  `_environment-<QUARTO_PROFILE>` (if set)
3.  `_environment-<PROJR_PROFILE>` (if set)
4.  `_environment`

Non-existent files are silently skipped. `_environment.local` is
automatically added to `.gitignore`.

To use a custom GitHub, Zenodo or Hugging Face API endpoint, set
`GITHUB_API_URL`, `PROJR_ZENODO_API` or `HF_ENDPOINT` in the calling
environment. projr ignores these names in project environment files so a
checkout cannot change where these services receive your credentials
through those files. Set `PROJR_MAX_DOWNLOAD_SIZE` and
`PROJR_UV_VERSION` in the calling environment as well. projr reserves
`PROJR_BUILD_*` and `PROJR_RUN_CONFIG` for communication with build
processes.

## Profiles

Set `PROJR_PROFILE` or `QUARTO_PROFILE` to load profile-specific files.

``` r

Sys.setenv(PROJR_PROFILE = "dev")
projr_env_set()  # loads _environment-dev

# Multiple profiles (comma or semicolon separated)
Sys.setenv(PROJR_PROFILE = "test,dev")
projr_env_set()  # loads _environment-test, then _environment-dev
```

`QUARTO_PROFILE` works the same way (comma-separated only) and takes
precedence over `PROJR_PROFILE` in the loading order.

Profile names `"default"` and `"local"` are reserved and filtered out
automatically.

## Key Variables

### Build Control

| Variable | Values | Default | Notes |
|----|----|----|----|
| `PROJR_OUTPUT_LEVEL` | `none`, `std`, `debug` | `std` | Case-sensitive |
| `PROJR_CLEAR_OUTPUT` | `pre`, `post`, `never` | `never` | Case-sensitive |
| `PROJR_LOG_DETAILED` | `TRUE`/`FALSE` | `TRUE` | Case-insensitive |
| `PROJR_ZENODO_QUOTA` | Size such as `200GB` | `50GB` | Quota of a Zenodo record whose quota Zenodo has raised |
| `PROJR_ZENODO_MAX_FILES` | Whole number | `100` | File limit of such a Zenodo record |
| `PROJR_LOG_PROGRESS_SECONDS` | Seconds | `30` | Interval between transfer progress lines in the detailed log |
| `PROJR_AUTO_INSTALL` | `TRUE`/`FALSE` | Unset | Case-insensitive |
| `PROJR_PYTHON` | Path or command | Unset | Python for `.py` scripts and hooks |
| `PROJR_UV` | Path | Unset | uv for projr’s Python helpers |
| `PROJR_MAX_DOWNLOAD_SIZE` | Size such as `50GB`, or `none` | `20GB` | Largest download, unpacked ZIP, or restored CAS directory. Repeated CAS file objects count once per output path |
| `PROJR_CHECK_PATH_LENGTH` | `TRUE`/`FALSE` | `TRUE` | `FALSE` skips the Windows path-length check before restores, fetches, ZIP extraction and directory copies |
| `PROJR_S3_CONCURRENCY` | Whole number | `8` | Concurrent S3 payload uploads and downloads, including downloads from content-addressed (`structure: cas`) archives. `1` transfers one at a time. The maximum is 64 |
| `PROJR_UV_VERSION` | uv release, such as `0.13.12` | `0.13.10` | Release [`projr_uv_install()`](https://satvilab.github.io/projr/reference/projr_uv_install.md) downloads; projr checks its own pinned release against checksums it records |

`PROJR_OUTPUT_LEVEL` controls console verbosity. `debug` shows detailed
messages including remote operations. Warnings and errors remain visible
at every level.

`PROJR_CLEAR_OUTPUT` controls when final output directories are cleared
in production builds: `pre` clears before build, `post` after (keeping
files that scripts wrote there during the build), `never` (the default)
skips clearing. It takes precedence over `build.clear-output` in
`_projr.yml`.

`PROJR_LOG_DETAILED` controls detailed `.qmd` log files under
`.projr/logs/` at the project root. Build history (`builds.md`) is
always maintained.

`PROJR_AUTO_INSTALL` overrides `settings.build-dependencies.install` in
development and production. `TRUE` installs missing build requirements,
including uv when needed. `FALSE` disables installation. When unset,
builds follow the YAML policy, which defaults to asking once during
interactive preparation. Unattended builds under that default stop with
instructions for required tools. Production-only tools remain optional
during development.

`PROJR_PYTHON` names the Python that runs `.py` build scripts and hooks.
It overrides `settings.python.path` in your Git-ignored
`_projr-local.yml`. With neither set, projr uses the first working
`python3` or `python` on the `PATH`. Set machine-local `settings.r.path`
to the Rscript for child R processes. Share supported versions under
`settings.r.version` and `settings.python.version` in `_projr.yml`.
Builds check the versions during preflight, and reproduction reports
differences from the build record. When `build.python` selects a project
environment, scripts and hooks use `.venv`. `PROJR_PYTHON` and
`settings.python.path` can choose the base Python when replay creates
that environment.

`PROJR_UV` names the uv executable projr uses to run its own Python
helpers, such as the one for Hugging Face repositories. uv provides a
suitable Python and the helper’s packages, kept in projr’s cache
directory (see below) unless you set `UV_CACHE_DIR` or
`UV_PYTHON_INSTALL_DIR`, so these helpers need no Python setup. When
unset, projr looks for `uv` on the `PATH`, in `~/.local/bin` and
`~/.cargo/bin`, and in its cache directory. If none is found, projr
offers to download uv (see
[`projr_uv_install()`](https://satvilab.github.io/projr/reference/projr_uv_install.md));
`PROJR_UV_VERSION` picks the release.

``` r

Sys.setenv(PROJR_OUTPUT_LEVEL = "debug")
Sys.setenv(PROJR_LOG_DETAILED = "FALSE")
projr_build_dev()
```

An explicit `clear_output` overrides `PROJR_CLEAR_OUTPUT`, which
overrides `build.clear-output`. Development builds ignore all production
clearing policies and leave the final output directories alone. Set
console verbosity with `PROJR_OUTPUT_LEVEL`.

### Profiles

| Variable | Format | Notes |
|----|----|----|
| `PROJR_PROFILE` | Comma or semicolon separated | Earlier profiles take precedence |
| `QUARTO_PROFILE` | Comma separated | Takes precedence over `PROJR_PROFILE` |

### Authentication

| Variable | Purpose |
|----|----|
| `GITHUB_PAT` | GitHub API operations (checked first) |
| `GITHUB_TOKEN` | GitHub API fallback (checked after `GITHUB_PAT`) |
| `GITHUB_PAT_<NAME>` | The token for GitHub remotes with `token: <name>` |
| `HF_TOKEN_<NAME>` | The token for Hugging Face remotes with `token: <name>` |
| `HF_TOKEN` | Hugging Face fallback, checked before the active `hf auth login` |
| `ZENODO_TOKEN` | Zenodo uploads and draft reads for remotes without `token` |
| `ZENODO_TOKEN_<NAME>` | The token for Zenodo remotes with `token: <name>` |

GitHub falls back to `gitcreds` if neither GitHub variable is set. Store
tokens in `_environment.local` only — never commit them. A remote’s
`token` key names its token so different remotes can use different
accounts; see
[`vignette("send-to-remotes")`](https://satvilab.github.io/projr/articles/send-to-remotes.md).

``` r

projr_instr_auth_github()  # setup instructions
```

## Files projr keeps outside projects

Outside a project, projr writes only to its user directories from
[`tools::R_user_dir()`](https://rdrr.io/r/tools/userdir.html), which
follow R’s `R_USER_CONFIG_DIR` and `R_USER_CACHE_DIR` (and the XDG
variables on Linux):

| Location | Contents |
|----|----|
| `tools::R_user_dir("projr", "config")` | Build approvals for each checkout, [`projr_path_allow()`](https://satvilab.github.io/projr/reference/projr_path_allow.md) approvals and tokens stored by `projr_auth_*()` |
| `tools::R_user_dir("projr", "cache")/github/` | Release metadata (`VERSION.zip`, `manifest.zip`) read outside builds. Entries unused for 30 days, and the least recently used beyond 50, are removed whenever one is added |
| `tools::R_user_dir("projr", "cache")/uv/` | The uv executable from [`projr_uv_install()`](https://satvilab.github.io/projr/reference/projr_uv_install.md), and the Python and packages uv downloads for projr’s helpers |

Nothing in a project depends on the cache. Remove it with
[`projr_cache_clear()`](https://satvilab.github.io/projr/reference/projr_cache_clear.md),
or only part of it with `projr_cache_clear("github")` or
`projr_cache_clear("uv")`.

## Precedence

From highest to lowest priority:

1.  Applicable build arguments (for example, `clear_output = "post"`)
2.  System/session environment (`Sys.setenv(...)`)
3.  `_environment.local`
4.  `_environment-<QUARTO_PROFILE>`
5.  `_environment-<PROJR_PROFILE>`
6.  `_environment`

Variables already set are never overridden by files:

``` r

Sys.setenv(MY_VAR = "original")
# _environment contains: MY_VAR=new
projr_env_set()
Sys.getenv("MY_VAR")  # "original"
```

## Required Variables

Create `_environment.required` to list variables that must be set.
During builds, projr warns (but continues) if any are missing.

``` bash
# _environment.required
GITHUB_PAT
DATABASE_URL
API_KEY
```

``` r

writeLines(c("GITHUB_PAT", "API_KEY"), "_environment.required")
writeLines(c("GITHUB_PAT=ghp_...", "API_KEY=..."), "_environment.local")
projr_build_dev()  # warns if required variables are missing
```

## Tips

- Store secrets in `_environment.local` — it’s auto-added to
  `.gitignore`.
- Use `_environment.required` to document mandatory variables for your
  team.
- `PROJR_OUTPUT_LEVEL` and `PROJR_CLEAR_OUTPUT` are case-sensitive
  (lowercase only). `PROJR_LOG_DETAILED` and `PROJR_AUTO_INSTALL` accept
  any case.

## See Also

- [`?projr_env_set`](https://satvilab.github.io/projr/reference/projr_env_set.md)
  — Load environment variables from files
- [`?projr_build_dev`](https://satvilab.github.io/projr/reference/projr_build_dev.md)
  — Development builds
- [`?projr_build`](https://satvilab.github.io/projr/reference/projr_build.md)
  — Production builds
- [`?projr_profile_create`](https://satvilab.github.io/projr/reference/projr_profile_create.md)
  — Create new profiles
