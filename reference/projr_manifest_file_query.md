# Query When a Specific File Last Changed

Query when a specific file last changed in the manifest. Returns the
most recent version where the file's hash was different from the
previous version, or when it first appeared.

Check if a specific file changed between two versions. Returns TRUE if
the file's hash is different between the versions, was added, or was
removed.

Get all versions where a specific file changed or appeared. Returns a
chronological list of all versions in the manifest where the file's hash
is different from the previous version.

Get the version when a specific file first appeared in the manifest.

## Usage

``` r
projr_manifest_file_last_change(fn, label = NULL, version_end = NULL)

projr_manifest_file_changed(
  fn,
  label = NULL,
  version_from = NULL,
  version_to = NULL
)

projr_manifest_file_history(fn, label = NULL)

projr_manifest_file_first(fn, label = NULL)
```

## Arguments

- fn:

  character. File path relative to the directory (e.g., "data.csv",
  "subdir/file.txt").

- label:

  character. Directory label (e.g., "output", "raw-data"). If NULL,
  searches all directories for the file.

- version_end:

  character. End version to search up to. If NULL, uses current project
  version.

- version_from:

  character. Starting version (e.g., "0.0.1" or "v0.0.1"). If NULL, uses
  the earliest version in the manifest.

- version_to:

  character. Ending version (e.g., "0.0.2" or "v0.0.2"). If NULL, uses
  the current project version.

## Value

A data.frame with columns:

- label:

  Directory label

- fn:

  File path

- version_last_change:

  Version when file last changed

- hash:

  Current file hash at that version

Returns a 0-row data.frame if file not found.

A data.frame with columns:

- label:

  Directory label

- fn:

  File path

- changed:

  Logical - TRUE if file changed

- change_type:

  Type of change: "added", "modified", "removed", or "unchanged"

- hash_from:

  File hash in version_from (NA for added files)

- hash_to:

  File hash in version_to (NA for removed files)

Returns a 0-row data.frame if file not found in either version.

A data.frame with columns:

- label:

  Directory label

- fn:

  File path

- version:

  Version where file changed or appeared

- hash:

  File hash at this version

- change_type:

  Type of change: "first_appearance", "modified", or "current"

Returns a 0-row data.frame if file not found.

A data.frame with columns:

- label:

  Directory label

- fn:

  File path

- version_first:

  Version when file first appeared

- hash:

  File hash at first appearance

Returns a 0-row data.frame if file not found.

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
dir <- file.path(tempdir(), "projr-example-manifest-file")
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
version <- projr_version_get()
projr_manifest_file_last_change("result.txt", label = "output")
#>    label         fn version_last_change
#> 1 output result.txt              v0.0.1
#>                                                                      hash
#> 1 blake3:1497a38adcc7f0d29a3ebb365e4b5424a0ca6d80435b69d54141738a985668af
projr_manifest_file_history("result.txt", label = "output")
#>    label         fn version
#> 1 output result.txt  v0.0.1
#>                                                                      hash
#> 1 blake3:1497a38adcc7f0d29a3ebb365e4b5424a0ca6d80435b69d54141738a985668af
#>   change_type
#> 1     current
projr_manifest_file_first("result.txt", label = "output")
#>    label         fn version_first
#> 1 output result.txt        v0.0.1
#>                                                                      hash
#> 1 blake3:1497a38adcc7f0d29a3ebb365e4b5424a0ca6d80435b69d54141738a985668af
projr_manifest_file_changed("result.txt", "output", version_from = version)
#>    label         fn changed change_type
#> 1 output result.txt   FALSE   unchanged
#>                                                                 hash_from
#> 1 blake3:1497a38adcc7f0d29a3ebb365e4b5424a0ca6d80435b69d54141738a985668af
#>                                                                   hash_to
#> 1 blake3:1497a38adcc7f0d29a3ebb365e4b5424a0ca6d80435b69d54141738a985668af
# }
setwd(old_wd)
unlink(dir, recursive = TRUE)
```
