# Check if required packages for build are available

Checks if all packages required for the current project build are
installed. Returns structured information about missing packages and
installation commands.

This is particularly useful in CI/CD environments where the installation
commands need to be captured and executed programmatically.

## Usage

``` r
projr_build_check_packages(profile = NULL)
```

## Arguments

- profile:

  character. `projr` profile to use. Default is NULL (use current
  profile).

## Value

A list with the following elements:

- available:

  Logical. TRUE if all required packages are installed, FALSE otherwise.

- missing:

  Character vector of missing package names. Empty if all packages are
  available.

- install_cmds:

  Character vector of R commands to install missing packages. Empty if
  all packages are available.

- message:

  Character. Human-readable message about package status.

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

projr_build_check_packages()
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
#> [1] "No additional packages are required for the build."
#> 
setwd(old_wd)
unlink(dir, recursive = TRUE)
```
