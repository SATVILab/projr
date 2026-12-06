# Initialize a compendium

Write only the supplied entries under `comp` in the selected YAML file.
Repository lines are passed verbatim to `repos clone`. Projects build in
the order supplied. Use an empty vector or list to clear an inherited
entry.

## Usage

``` r
projr_init_compendium(
  repos = NULL,
  projects = NULL,
  profile = "default",
  project = NULL
)
```

## Arguments

- repos:

  Character vector of repos.list lines.

- projects:

  Character vector of project directories or a list of directories and
  mappings with `project`, `profile` and `build` fields.

- profile:

  Configuration file to update. A fresh compendium needs the default
  file before adding a named profile.

- project:

  Directory to configure. Defaults to the enclosing projr root or the
  working directory for a new compendium.

## Value

Invisibly, the path to the updated YAML file.

## See also

[`projr_comp_clone()`](https://satvilab.github.io/projr/reference/projr_comp_clone.md),
[`projr_init_workspace()`](https://satvilab.github.io/projr/reference/projr_init_workspace.md)

## Examples

``` r
# A minimal project in the temporary directory
dir <- file.path(tempdir(), "projr-example-compendium")
dir.create(dir)
old_wd <- setwd(dir)
writeLines(
  c(
    "directories:"
  ),
  "_projr.yml"
)

projr_init_compendium(
  repos = "owner/analysis analysis",
  projects = "analysis"
)
projr_yml_get()$comp
#> $repos
#> [1] "owner/analysis analysis"
#> 
#> $projects
#> [1] "analysis"
#> 
setwd(old_wd)
unlink(dir, recursive = TRUE)
```
