# Query Files Changed Between Versions

Query which files changed between two project versions based on the
manifest. Returns files that were added, modified, or removed between
the versions.

List the first and last recorded versions of each file in the range,
including builds that reused an earlier directory snapshot.

Show the most recent version that recorded files in each directory,
including builds that reused an earlier directory snapshot.

## Usage

``` r
projr_manifest_changes(version_from = NULL, version_to = NULL, label = NULL)

projr_manifest_range(version_start = NULL, version_end = NULL, label = NULL)

projr_manifest_last_change(version = NULL)
```

## Arguments

- version_from:

  character. Starting version (e.g., "0.0.1" or "v0.0.1"). If NULL, uses
  the earliest version in the manifest.

- version_to:

  character. Ending version (e.g., "0.0.2" or "v0.0.2"). If NULL, uses
  the current project version.

- label:

  character. Optional directory label to filter by.

- version_start:

  character. Starting version (inclusive). If NULL, uses earliest
  version.

- version_end:

  character. Ending version (inclusive). If NULL, uses current version.

- version:

  character. Version to query. If NULL, uses current project version.

## Value

A data.frame with columns:

- label:

  Directory label

- fn:

  File path relative to directory

- change_type:

  Type of change: "added", "modified", or "removed"

- hash_from:

  File hash in version_from (NA for added files)

- hash_to:

  File hash in version_to (NA for removed files)

Returns a 0-row data.frame if no changes found.

A data.frame with columns:

- label:

  Directory label

- fn:

  File path relative to directory

- version_first:

  First version where file appeared

- version_last_change:

  Last version in the range that recorded this file

- hash:

  File hash at that last version

A data.frame with columns:

- label:

  Directory label

- version_last_change:

  Most recent version that recorded files in this directory

- n_files:

  Number of files in directory at this version

## Details

Run these queries in the project checkout whose history you want to
inspect. Production builds record each directory's history under
`.projr/manifests/`. Builds with identical filenames and file contents
share one file list for that directory. Older projects can also be
queried from their root `manifest.csv`.

To retrieve the files recorded for a build, use
[`projr_get_local()`](https://satvilab.github.io/projr/reference/projr_get.md)
or
[`projr_get_github()`](https://satvilab.github.io/projr/reference/projr_get.md).

## Examples

``` r
# A minimal project in the temporary directory
dir <- file.path(tempdir(), "projr-example-manifest")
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
#> • Setting build version to 0.0.1
#> 
#> ── Output Build: Build ─────────────────────────────────────────────────────────
#> • Running R script analysis.R
#> 
#> ── Output Build: Post-Build ────────────────────────────────────────────────────
#> ℹ Copied output from .projr/staging/v0.0.1/output to _output
#> • Recording build metadata
#> ✔ Build completed successfully
writeLines(
  'writeLines("changed", projr::projr_path_get("output", "result.txt"))',
  "analysis.R"
)
projr_build_patch(msg = "Second build", project = dir)
#> 
#> ── Output Build: Pre-Build Preparation ─────────────────────────────────────────
#> • Checking project configuration
#> • Setting build version to 0.0.2
#> 
#> ── Output Build: Build ─────────────────────────────────────────────────────────
#> • Running R script analysis.R
#> 
#> ── Output Build: Post-Build ────────────────────────────────────────────────────
#> ℹ Copied output from .projr/staging/v0.0.2/output to _output
#> • Recording build metadata
#> ✔ Build completed successfully

# Files added, modified or removed between the two builds
projr_manifest_changes()
#>    label         fn change_type
#> 1 output result.txt    modified
#>                                                                 hash_from
#> 1 blake3:1497a38adcc7f0d29a3ebb365e4b5424a0ca6d80435b69d54141738a985668af
#>                                                                   hash_to
#> 1 blake3:cbeb7950aa328c4cf8da7a717ddd45858f5b9e40d3ec6b8d3ad329b887d789bd
projr_manifest_changes(label = "output")
#>    label         fn change_type
#> 1 output result.txt    modified
#>                                                                 hash_from
#> 1 blake3:1497a38adcc7f0d29a3ebb365e4b5424a0ca6d80435b69d54141738a985668af
#>                                                                   hash_to
#> 1 blake3:cbeb7950aa328c4cf8da7a717ddd45858f5b9e40d3ec6b8d3ad329b887d789bd
projr_manifest_range(projr_buildlog()$version)
#>    label         fn version_first version_last_change
#> 1 output result.txt        v0.0.2              v0.0.2
#>                                                                      hash
#> 1 blake3:cbeb7950aa328c4cf8da7a717ddd45858f5b9e40d3ec6b8d3ad329b887d789bd
projr_manifest_last_change()
#>    label version_last_change n_files
#> 1 output              v0.0.2       1
# }
setwd(old_wd)
unlink(dir, recursive = TRUE)
```
