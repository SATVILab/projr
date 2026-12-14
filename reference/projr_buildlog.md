# Read a recorded production build

Read a production build's metadata, including its version, message,
configuration and resolved archive destinations. Older builds supply the
metadata recorded in the legacy Markdown log.

## Usage

``` r
projr_buildlog(version = NULL)
```

## Arguments

- version:

  Character. Build version, optionally prefixed with `v`. The default
  selects the latest recorded build.

## Value

A named list, or NULL if the requested build has no record.

## Examples

``` r
# A minimal project in the temporary directory
dir <- file.path(tempdir(), "projr-example-buildlog")
dir.create(dir)
old_wd <- setwd(dir)
writeLines(
  c(
    "directories:",
    "  output:",
    "    path: _output",
    "build:",
    "  git: false"
  ),
  "_projr.yml"
)
writeLines(
  'writeLines("result", projr::projr_path_get("output", "result.txt"))',
  "analysis.R"
)
# \donttest{
# Builds take a few seconds
projr_build_patch(msg = "First build", project = dir)
#> 
#> ── Output Build: Pre-Build Preparation ─────────────────────────────────────────
#> • Checking project configuration
#> • Snapshotting R dependencies with pak
#> ℹ Creating lockfile /tmp/RtmpaBuXPW/projr-example-buildlog/.projr/.snapshot-116…
#> ✖ Creating lockfile /tmp/RtmpaBuXPW/projr-example-buildlog/.projr/.snapshot-116…
#> 
#> • Setting build version to 0.0.1
#> 
#> ── Output Build: Build ─────────────────────────────────────────────────────────
#> • Running R script analysis.R
#> 
#> ── Output Build: Post-Build ────────────────────────────────────────────────────
#> ℹ Copied output from .projr/staging/v0.0.1/output to _output
#> • Recording build metadata
#> • Snapshotting R dependencies with pak
#> ℹ Creating lockfile /tmp/RtmpaBuXPW/projr-example-buildlog/.projr/.snapshot-859…
#> ✖ Creating lockfile /tmp/RtmpaBuXPW/projr-example-buildlog/.projr/.snapshot-859…
#> 
#> Warning: R package snapshot pre failed (pak): ! error in pak subprocess Caused by error: ! Could not solve package dependencies: * projr: Can't find package called projr.
#> Warning: R package snapshot post failed (pak): ! error in pak subprocess Caused by error: ! Could not solve package dependencies: * projr: Can't find package called projr.
#> ✔ Build completed successfully
record <- projr_buildlog()
record$version
#> [1] "v0.0.1"
# }
setwd(old_wd)
unlink(dir, recursive = TRUE)
```
