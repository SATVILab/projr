<div class="projr-hero">
<div class="projr-intro">
<h1>Build and restore <em>an R analysis</em></h1>
<p>Keep inputs in <code>_raw_data/</code> and write results to <code>_output/</code>. With these folder names you can publish a versioned build to GitHub Releases without writing a configuration file, then restore the inputs in a fresh copy of the project.</p>
<div class="projr-actions"><a class="btn btn-primary" href="articles/get-started.html">Get started <span aria-hidden="true">→</span></a><a class="projr-quiet-link" href="reference/index.html">Function reference</a></div>
</div>
<figure class="projr-project">
<figcaption><span class="fa-regular fa-folder-open" aria-hidden="true"></span> analysis/</figcaption>
<pre aria-label="Example project directory"><code><span class="projr-lines">├──</span> <strong>_raw_data/</strong>
<span class="projr-lines">│   └──</span> measurements.csv
<span class="projr-lines">├──</span> analysis.R
<span class="projr-lines">└──</span> <strong>_output/</strong>
<span class="projr-lines">    └──</span> mean.txt</code></pre>
<div class="projr-console"><span aria-hidden="true">›</span> <code>projr_build(archive_github = TRUE)</code></div>
</figure>
</div>

## Run your first build

Open a local clone of a GitHub repository where you can push commits
and create releases. Install projr and its publishing tools once, then
load the package in R.

```r
install.packages(c("remotes", "gh"))
remotes::install_github("SATVILab/projr@*release")
library(projr)
```

To install a specific version, replace `*release` with its tag, such as
`v0.23.3`. To install the development version, use `SATVILab/projr@main`.
Get the [latest stable release and its source tarball](https://github.com/SATVILab/projr/releases/latest)
or read the [changes by version](news/index.html).

<div class="projr-workflow">

### Read an input and write a result

Create `_raw_data/measurements.csv` with a `value` column containing `2`,
`4`, and `6`, and save the following script as `analysis.R` in the project
root. `projr_path_get("output", ...)` writes `_output/mean.txt` on a
published build and keeps preview builds separate.

```r
measurements <- read.csv("_raw_data/measurements.csv")
result <- mean(measurements$value)
output <- projr::projr_path_get("output", "mean.txt")
writeLines(as.character(result), output)
```

### Publish a version

Run this in the R console. The first time you build in a folder, projr asks
once to confirm.

```r
projr_build(archive_github = TRUE)
```

projr writes a starter `_projr.yml`, records a version, and uploads
`_raw_data/` and `_output/` to the repository’s `archive` release on GitHub
(using your GitHub token with write access).

### Restore the inputs

Clone the repository into a new folder, open it in R, and run:

```r
projr::projr_restore()
```

projr downloads the recorded inputs for that version and checks that they
match. To re-run the analysis in a fresh clone and verify the results too, see
[Check whether a build reproduces](articles/restore-artifacts.html#check-whether-a-build-reproduces).

</div>

## Adapt the workflow

<div class="projr-guides">
<div><a class="projr-guide" href="articles/configuration.html"><span class="projr-guide-title">Project configuration <span aria-hidden="true">↗</span></span><span>Keep your existing folder names by declaring their paths in <code>_projr.yml</code>.</span></a></div>
<div><a class="projr-guide" href="articles/scripts-and-hooks.html"><span class="projr-guide-title">Scripts and documents <span aria-hidden="true">↗</span></span><span>Choose which scripts and documents to run, and in what order.</span></a></div>
<div><a class="projr-guide" href="articles/restore-artifacts.html"><span class="projr-guide-title">Getting files <span aria-hidden="true">↗</span></span><span>Download finished reports or restore the inputs for a specific build.</span></a></div>
</div>

For local archives, see how to [preview and retire older builds](articles/send-to-remotes.html#retire-builds-from-a-local-archive).
