# Download directories from another projr analysis

Copy whole directories from a completed build into `out/<label>/`. projr
verifies each file against the build manifest before installing any of
the selected directories.

## Usage

``` r
projr_get(type, ...)

projr_get_local(
  path = NULL,
  remote = NULL,
  label = NULL,
  version = NULL,
  out = ".",
  overwrite = FALSE,
  snapshot = NULL
)

projr_get_github(
  repo = NULL,
  remote = NULL,
  tag = NULL,
  label = NULL,
  version = NULL,
  out = ".",
  overwrite = FALSE,
  snapshot = NULL
)
```

## Arguments

- type:

  A source type, `"local"`, `"github"`, `"s3"` or `"hf"`. For `"s3"` and
  `"hf"`, pass `remote` (a title under `remotes.s3` or `remotes.hf` in
  the current project) and optionally `label`, `version`, `snapshot`,
  `out` and `overwrite`.

- ...:

  Arguments for `projr_get_local()` or `projr_get_github()`, or for an
  S3 or Hugging Face remote as described for `type`.

- path:

  Path to the producing analysis or a local tree-v1 CAS store.

- remote:

  Title of a remote in the current project's configuration. Supply
  exactly one of this title and the direct source (`path` or `repo`).

- label:

  Directory labels to copy. By default, copy the labels recorded for the
  selected build at the source.

- version:

  Exact build version, with or without a leading `v`. Defaults to the
  producer's completed build or the release's recorded project version.

- out:

  Directory to receive a subdirectory for each label.

- overwrite:

  Allow replacement of changed or extra files in the selected output
  directories. Matching files can be reused with either setting.

- snapshot:

  Optional 64-character, lowercase BLAKE3 identifier of an exact tree-v1
  CAS snapshot. It selects one immutable reference even when multiple
  references share a version. If supplied, `version` must match.

- repo:

  A producing GitHub project in `owner/repo` or `owner/repo@branch`
  form. Without a branch, use its default branch.

- tag:

  Concrete GitHub release tag. With a direct repository, a tag
  identifies an ordinary release directly. For a CAS release, omit `tag`
  or supply it alongside `snapshot` to use the producer's tracked
  locator.

## Value

A named character vector of absolute paths to the verified directories.

## Details

To inspect an archive's records, open `manifests/<label>/versions.csv`
at a local destination. On GitHub, download the release's `projr.zip`,
and open `<label>/versions.csv` in the `manifest.zip` inside it. The
`snapshot` column identifies the matching `files-<snapshot>.csv`, which
lists the expected paths and hashes. Several builds can share a file
list. To query build history in a checkout, use
[`projr_manifest_changes()`](https://satvilab.github.io/projr/reference/projr_manifest_query.md)
or
[`projr_manifest_file_history()`](https://satvilab.github.io/projr/reference/projr_manifest_file_query.md).

## Examples

``` r
# A minimal project in the temporary directory
dir <- file.path(tempdir(), "projr-example-get")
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
#> ℹ Creating lockfile /tmp/RtmpgzZRPN/projr-example-get/.projr/.snapshot-8f73b892…
#> ✖ Creating lockfile /tmp/RtmpgzZRPN/projr-example-get/.projr/.snapshot-8f73b892…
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
#> ℹ Creating lockfile /tmp/RtmpgzZRPN/projr-example-get/.projr/.snapshot-c44912a6…
#> ✖ Creating lockfile /tmp/RtmpgzZRPN/projr-example-get/.projr/.snapshot-c44912a6…
#> 
#> Warning: R package snapshot pre failed (pak): ! error in pak subprocess Caused by error: ! Could not solve package dependencies: * projr: Can't find package called projr.
#> Warning: R package snapshot post failed (pak): ! error in pak subprocess Caused by error: ! Could not solve package dependencies: * projr: Can't find package called projr.
#> ✔ Build completed successfully
# Copy the output of the latest build of a local project
out <- file.path(tempdir(), "projr-example-get-out")
projr_get_local(path = dir, label = "output", out = out)
#> ✔ Verified output for build v0.0.1
#>                                         output 
#> "/tmp/RtmpgzZRPN/projr-example-get-out/output" 
unlink(out, recursive = TRUE)
# }
setwd(old_wd)
unlink(dir, recursive = TRUE)

if (FALSE) { # \dontrun{
# Need network access to GitHub
projr_get_github(repo = "owner/analysis@main", label = "raw-data")
projr_get("github", remote = "reports", version = "1.2.0", out = "downloads")
} # }
```
