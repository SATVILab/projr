# Set renv snapshot options

`projr_yml_renv_set` sets renv snapshot options for the project.

The option controls whether
[`renv::snapshot()`](https://rstudio.github.io/renv/reference/snapshot.html)
is called before and after production rendering.

## Usage

``` r
projr_yml_renv_set(renv = NULL, simplify_default = TRUE, profile = "default")
```

## Arguments

- renv:

  Snapshot phase in a project with a renv lockfile or activation script.
  Use `"pre"`, `"post"`, `"pre-and-post"` (the default), or `"never"`.
  `TRUE` and `"auto"` select both phases. `FALSE` selects neither.
  Initialize renv separately before building. If `NULL`, then setting is
  not changed. Default is `NULL`.

- simplify_default:

  logical. If `TRUE`, then if the setting is the same as the default
  (`"pre-and-post"`), then the setting is removed from the default
  profile. Named profiles retain an explicit override. Default is
  `TRUE`.

- profile:

  character. Profile to add the setting to. If `"default"` (the
  default), the setting is added to the default profile, which is
  `_projr.yml`. If `NULL`, then the active profile is used (i.e the
  merge of `_projr-local.yml`, `_projr-<profile>.yml` and `_projr.yml`)
  and written to `_projr.yml`. If another character vector, then the
  corresponding profile is used and written to `_projr-<profile>.yml`.

## Value

Invisibly returns `TRUE` after updating the configuration file.

## Examples

``` r
# A minimal project in the temporary directory
dir <- file.path(tempdir(), "projr-example-renv")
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

# Do not snapshot renv at builds
projr_yml_renv_set(FALSE)
projr_yml_get()$build$renv
#> [1] FALSE
setwd(old_wd)
unlink(dir, recursive = TRUE)
```
