# Get project parameters

Get project parameters from `param` key in `projr` configuration.

## Usage

``` r
projr_par_get(..., profile = NULL)

projr_param_get(..., profile = NULL)
```

## Arguments

- ...:

  character. Sequential names to specify path in list. For example,
  `projr_param_get("a", "b")` returns the value of `projr$param$a$b`.

- profile:

  character. If `NULL`, then the active profile is used. Default is
  `NULL`.

## Value

The requested parameter value, a list of all parameters when `...` is
empty, or `NULL` if not found.

## Examples

``` r
# A minimal project in the temporary directory
dir <- file.path(tempdir(), "projr-example-par-get")
dir.create(dir)
old_wd <- setwd(dir)
writeLines(
  c(
    "directories:",
    "  output:",
    "    path: _output",
    "parameters:",
    "  alpha: 0.05",
    "  groups:",
    "    treated: 10"
  ),
  "_projr.yml"
)

projr_par_get()
#> $alpha
#> [1] 0.05
#> 
#> $groups
#> $groups$treated
#> [1] 10
#> 
#> 
projr_par_get("alpha")
#> [1] 0.05
projr_par_get("groups", "treated")
#> [1] 10
setwd(old_wd)
unlink(dir, recursive = TRUE)
```
