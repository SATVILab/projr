# Initialize a GitHub Actions workflow

Analysis workflows run only on manual dispatch and perform development
builds. In a compendium they clone the configured repositories, restore
dependencies in each checkout and override all child build modes to dev.
Production workflows manually bump the version and run a production
build on the default branch, using Git and the configured build
destinations. Reproduction workflows replay a selected GitHub build in
an offline sandbox and upload its file comparison. See the configuration
vignette for credentials, dependency requirements and publication
recovery. A devcontainer workflow validates with the Dev Container CLI
and can optionally publish to GHCR on a manual run of the default
branch. The registry credential is used only by the job that publishes
the built image.

## Usage

``` r
projr_init_gha(
  template = c("analysis", "devcontainer", "production", "reproduce"),
  compendium = NULL,
  profile = NULL,
  r_version = as.character(getRversion()),
  projr_ref = "main",
  publish = FALSE,
  badge = FALSE,
  repository = NULL,
  overwrite = FALSE,
  project = NULL
)
```

## Arguments

- template:

  Workflow to generate. One of analysis, devcontainer, production or
  reproduce.

- compendium:

  Whether to run a compendium. NULL detects `comp`.

- profile:

  Projr profile(s) for analysis or the production dispatch default.

- r_version:

  Exact R version to set up for the R workflows.

- projr_ref:

  GitHub ref of projr to install in the workflow.

- publish:

  Enable GHCR publishing for the devcontainer workflow.

- badge:

  Add an analysis status badge to README.Rmd, or README.md if there is
  no README.Rmd.

- repository:

  GitHub repository for the badge. Defaults to GitHub origin.

- overwrite:

  Replace an existing workflow file.

- project:

  Checkout root. Defaults to the enclosing projr root or cwd.

## Value

Invisibly, the workflow path.

## Examples

``` r
# A minimal project in the temporary directory
dir <- file.path(tempdir(), "projr-example-gha")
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

# A GitHub Actions workflow that builds the project
projr_init_gha()
list.files(".github/workflows")
#> [1] "projr-analysis.yml"
setwd(old_wd)
unlink(dir, recursive = TRUE)
```
