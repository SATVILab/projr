# Generate the project changelog

Render the production build records in descending version order. Use
this to include changelog entries in a README or to rebuild
`CHANGELOG.md` after merging build records from multiple branches.

## Usage

``` r
projr_changelog(regenerate = FALSE)
```

## Arguments

- regenerate:

  Logical. Write the generated Markdown to `CHANGELOG.md`. In a checkout
  with no JSON build records, return its existing changelog.

## Value

A character vector of Markdown lines, returned invisibly when
`regenerate = TRUE`.

## Examples

``` r
# A minimal project in the temporary directory
dir <- file.path(tempdir(), "projr-example-changelog")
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
#> ℹ Creating lockfile /tmp/RtmpxHAEpc/projr-example-changelog/.projr/.snapshot-a5…
#> ✖ Creating lockfile /tmp/RtmpxHAEpc/projr-example-changelog/.projr/.snapshot-a5…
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
#> ℹ Creating lockfile /tmp/RtmpxHAEpc/projr-example-changelog/.projr/.snapshot-7b…
#> ✖ Creating lockfile /tmp/RtmpxHAEpc/projr-example-changelog/.projr/.snapshot-7b…
#> 
#> Warning: R package snapshot pre failed (pak): ! error in pak subprocess Caused by error: ! Could not solve package dependencies: * projr: Can't find package called projr.
#> Warning: R package snapshot post failed (pak): ! error in pak subprocess Caused by error: ! Could not solve package dependencies: * projr: Can't find package called projr.
#> ✔ Build completed successfully
cat(projr_changelog(), sep = "\n")
#> # CHANGELOG
#> 
#> - Patch (v0.0.1): runner (2026-12-14 17:34:58)
#>   - First build
# }
setwd(old_wd)
unlink(dir, recursive = TRUE)
```
