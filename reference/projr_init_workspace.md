# Initialize a VS Code workspace

Use explicit local folders or repos.list lines. With neither supplied,
read the active compendium's repository list, then fall back to
`repos.list`. Repository lines require `repos workspace` on the PATH.
Existing settings, folder names, and extra folders are retained.

## Usage

``` r
projr_init_workspace(
  folders = NULL,
  repos = NULL,
  profile = NULL,
  project = NULL
)
```

## Arguments

- folders:

  Local folder paths, relative to the workspace root or absolute.

- repos:

  Character vector of repos.list lines.

- profile:

  Compendium profile to read. An explicit profile also names the
  workspace file.

- project:

  Workspace root. Defaults to the enclosing projr root or the working
  directory when there is no projr configuration.

## Value

Invisibly, the path to the workspace file.

## Examples

``` r
# A minimal project in the temporary directory
dir <- file.path(tempdir(), "projr-example-workspace")
dir.create(dir)
old_wd <- setwd(dir)
writeLines(
  c(
    "directories:"
  ),
  "_projr.yml"
)

projr_init_workspace(folders = c("analysis", "report"))
list.files(all.files = TRUE, no.. = TRUE)
#> [1] "_projr.yml"                    "entire-project.code-workspace"
setwd(old_wd)
unlink(dir, recursive = TRUE)
```
