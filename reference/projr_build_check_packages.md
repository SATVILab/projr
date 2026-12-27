# Check if required packages for build are available

Check the selected build steps without installing software, fetching
inputs or contacting publication destinations. The check uses the active
project library, including the selected renv profile and any locked tool
versions. With `settings.r.library` set to an existing study library
path or `renv`, renderer and project dependencies use that library and
R's system library. Build tools use the calling session's libraries.
Missing study packages appear in `missing` and `message`. Only tools
receive installation commands. Inspection uses the calling R version and
looks for Python and uv on disk. Only an approved build runs configured
executables to check the child R version, Python modules and uv. During
development, missing production-only requirements are optional. Actual
builds use `settings.build-dependencies.install` to ask interactively
(the default), always install or never install missing build tools.
`PROJR_AUTO_INSTALL=TRUE` or `FALSE` overrides that policy in both
modes.

## Usage

``` r
projr_build_check_packages(profile = NULL, dev = FALSE, all_remotes = FALSE)
```

## Arguments

- profile:

  character. `projr` profile to use. Default is NULL (use current
  profile).

- dev:

  logical. Check development steps and include a separate production
  preview. The default checks the configured production build.

- all_remotes:

  logical. Include clients for unused registered remotes and the
  optional GitHub client in this check.

## Value

A list with the following elements:

- available:

  Logical. TRUE when selected requirements are satisfied.

- missing:

  Character vector of missing or incompatible R packages.

- install_cmds:

  Character vector of R commands to install missing packages. Empty if
  all packages are available.

- message:

  Character. Package status and any missing external tools.

- production:

  With `dev = TRUE`, the corresponding result for production.

## Examples

``` r
# A minimal project in the temporary directory
dir <- file.path(tempdir(), "projr-example-check-packages")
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

old_opt <- options(repos = character())
tryCatch(
  projr_build_check_packages(),
  finally = options(old_opt)
)
#> $available
#> [1] TRUE
#> 
#> $missing
#> character(0)
#> 
#> $install_cmds
#> character(0)
#> 
#> $message
#> [1] "All required packages are installed."
#> 
setwd(old_wd)
unlink(dir, recursive = TRUE)
```
