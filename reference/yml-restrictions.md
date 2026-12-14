# Set restrictions for production builds

Configure which branches may build and how projr checks Git and archive
versions before a production build. Omit a setting or pass `NULL` to
leave its current value in place.

## Usage

``` r
projr_yml_restrictions_set(
  branch = NULL,
  ...,
  not_behind_git = NULL,
  profile = "default",
  not_behind_remote = NULL,
  rule = NULL
)
```

## Arguments

- branch:

  `TRUE` allows any branch (default), a character vector allows the
  named branches, and `FALSE` prevents production builds on any branch.

- ...:

  Must be empty. Supply the remaining arguments by their full names.

- not_behind_git:

  Whether to check if the local branch is behind its Git upstream.
  Defaults to `TRUE`.

- profile:

  Name of the profile to update. The default is `"default"`.

- not_behind_remote:

  Which archives to check. `TRUE` (default) checks the destinations
  selected for publication by this build. `FALSE` skips archive version
  checks. To check specific destinations, supply a character vector of
  remote names such as `c("reports", "backup")`. Write a title
  registered under both types as `<type>:<title>`, for example
  `"github:reports"`. Selected archives are checked even when the build
  will not publish to them.

- rule:

  Which project version must be at least as recent as each selected
  archive's completed version. `"base_version_not_behind"` (or `"base"`,
  the default) compares the version before the bump.
  `"target_version_not_behind"` (or `"target"`) compares the version the
  build will create.

## Value

Invisibly returns `TRUE`.

## Examples

``` r
# A minimal project in the temporary directory
dir <- file.path(tempdir(), "projr-example-restrictions")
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

projr_yml_restrictions_set(branch = c("main", "dev"))
projr_yml_restrictions_set(not_behind_git = FALSE)
projr_yml_get()$build$restrictions
#> $branch
#> [1] "main" "dev" 
#> 
#> $not_behind_git
#> [1] FALSE
#> 
setwd(old_wd)
unlink(dir, recursive = TRUE)
```
