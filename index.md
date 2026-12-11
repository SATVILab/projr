# Build and restore *an R analysis*

Keep inputs in `_raw_data/` and write results to `_output/`. With these
folder names you can publish a versioned build to GitHub Releases
without writing a configuration file, then restore the inputs in a fresh
copy of the project.

[Get started
→](https://satvilab.github.io/projr/articles/get-started.md)[Function
reference](https://satvilab.github.io/projr/reference/index.md)

```
├── _raw_data/
│   └── measurements.csv
├── analysis.R
└── _output/
    └── mean.txt
```

› `projr_build(archive_github = TRUE)`

analysis/

## Run your first build

Open a local clone of a GitHub repository where you can push commits and
create releases. Install projr and its publishing tools once, then load
the package in R.

``` r

install.packages(c("remotes", "gh"))
remotes::install_github("SATVILab/projr@*release")
library(projr)
```

To install a specific version, replace `*release` with its tag, such as
`v0.23.3`. To install the development version, use
`SATVILab/projr@main`. Get the [latest stable release and its source
tarball](https://github.com/SATVILab/projr/releases/latest) or read the
[changes by version](https://satvilab.github.io/projr/news/index.md).

### Read an input and write a result

Create `_raw_data/measurements.csv` with a `value` column containing
`2`, `4`, and `6`, and save the following script as `analysis.R` in the
project root. `projr_path_get("output", ...)` writes `_output/mean.txt`
on a published build and keeps preview builds separate.

``` r

measurements <- read.csv("_raw_data/measurements.csv")
result <- mean(measurements$value)
output <- projr::projr_path_get("output", "mean.txt")
writeLines(as.character(result), output)
```

### Publish a version

Run this in the R console. The first time you build in a folder, projr
asks once to confirm.

``` r

projr_build(archive_github = TRUE)
```

projr writes a starter `_projr.yml`, records a version, and uploads
`_raw_data/` and `_output/` to the repository’s `archive` release on
GitHub (using your GitHub token with write access).

### Restore the inputs

Clone the repository into a new folder, open it in R, and run:

``` r

projr::projr_restore()
```

projr downloads the recorded inputs for that version and checks that
they match. To re-run the analysis in a fresh clone and verify the
results too, see [Check whether a build
reproduces](https://satvilab.github.io/projr/articles/restore-artifacts.html#check-whether-a-build-reproduces).

## Adapt the workflow

[Project configuration ↗Keep your existing folder names by declaring
their paths in
`_projr.yml`.](https://satvilab.github.io/projr/articles/configuration.md)

[Scripts and documents ↗Choose which scripts and documents to run, and
in what
order.](https://satvilab.github.io/projr/articles/scripts-and-hooks.md)

[Getting files ↗Download finished reports or restore the inputs for a
specific
build.](https://satvilab.github.io/projr/articles/restore-artifacts.md)

For local archives, see how to [preview and retire older
builds](https://satvilab.github.io/projr/articles/send-to-remotes.html#retire-builds-from-a-local-archive).
