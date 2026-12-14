# projr

<!-- badges: start -->
[![R-CMD-check](https://github.com/SATVILab/projr/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/SATVILab/projr/actions/workflows/R-CMD-check.yaml)
[![Codecov test coverage](https://codecov.io/gh/SATVILab/projr/branch/main/graph/badge.svg)](https://app.codecov.io/gh/SATVILab/projr?branch=main)
[![Project Status: Active](https://www.repostatus.org/badges/latest/active.svg)](https://www.repostatus.org/#active)
[![DOI](https://zenodo.org/badge/486647841.svg)](https://doi.org/10.5281/zenodo.18402379)
<!-- badges: end -->

Run an R analysis, save the files for each version, and restore the inputs
when you want to reproduce a result.

Git can tell you which script produced a figure. If the data live outside
Git and have changed since then, you also need the files that script read.
projr records file hashes for each build, so you can restore the matching
inputs from an archive and check whether the new figure matches the original.

## Build and save a version

In a GitHub project, put the original inputs in `_raw_data/` and have your
analysis save its results in `_output/`. Run the build from the project folder.

```r
library(projr)
projr_build(archive_github = TRUE)
```

The first time you build in a folder, projr asks once to confirm, writes a
starter `_projr.yml`, records a version, and uploads `_raw_data/` and
`_output/` to the repository’s `archive` release on GitHub. You need GitHub
credentials with permission to create releases, and people who can read the
repository can access the archived inputs.

If your project uses other folder names, you can keep them and set their
paths in `_projr.yml`.

## Reproduce a result

Clone the repository and check out the build you want. In R, restore its
raw inputs and run a local preview.

```r
library(projr)
projr_restore()
projr_build_dev()
```

To check whether the production build produces the same files, run
`projr_reproduce("owner/repo")` with your repository name.

To download finished reports or results into a folder of your choice, see the
[guide to retrieving files](https://satvilab.github.io/projr/articles/restore-artifacts.html#get-files-from-a-completed-build).

## Install

```r
install.packages(c("remotes", "gh"))
remotes::install_github("SATVILab/projr@*release")
```

To install a specific version, replace `*release` with its tag, such as
`v0.23.3`. To install the current development code, use `SATVILab/projr@main`.
Find the [latest stable release and its source tarball](https://github.com/SATVILab/projr/releases/latest)
and read the [changes by version](https://satvilab.github.io/projr/news/index.html).

Follow the [worked example](https://satvilab.github.io/projr/articles/get-started.html)
to publish and reproduce a small analysis. The [configuration key reference](https://satvilab.github.io/projr/articles/config-reference.html)
lists the available settings and the [function reference](https://satvilab.github.io/projr/reference/index.html)
documents the R functions.

## Related tools

| For this task | Consider |
| --- | --- |
| Skip work in an R pipeline when its dependencies are unchanged | [targets](https://docs.ropensci.org/targets/) |
| Record and restore the R packages a project uses | [renv](https://rstudio.github.io/renv/) |
| Publish versioned analysis results as a website | [workflowr](https://workflowr.github.io/workflowr/) |
| Version datasets and models alongside Git | [DVC](https://doc.dvc.org/start) |
| Track inputs, outputs and dependencies between analyses | [orderly](https://mrc-ide.github.io/orderly/) |

Use projr when you want to keep your existing scripts and reports and give
the whole project a version you can restore and check. For example, an R
script can run a targets pipeline using your renv library. projr can archive
the input files and finished report together for that build.

## Getting help

If you encounter a bug or have a feature request, please [file an issue](https://github.com/SATVILab/projr/issues).
See [CONTRIBUTING.md](CONTRIBUTING.md) for development guidelines.

## Code of Conduct

Please note that the `projr` project is released with a
[Contributor Code of Conduct](CODE_OF_CONDUCT.md). By contributing to this
project, you agree to abide by its terms.

## Licence

See [LICENSE](LICENSE) file for details.
