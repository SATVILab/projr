# Check whether directories can be retrieved from a source

`projr_get_check()` inspects a source without writing to any local
output directory. With `verify = FALSE` (the default), it checks that
the source, build manifest and required files or archive assets are
present and listed. With `verify = TRUE`, it downloads into a temporary
staging directory and verifies every file's bytes against the recorded
hashes, reporting any missing file, missing recorded hash, hash mismatch
or extra file.

## Usage

``` r
projr_get_check(type, ..., verify = FALSE)
```

## Arguments

- type:

  A source type, `"local"`, `"github"`, `"s3"` or `"hf"`. For `"s3"` and
  `"hf"`, pass `remote` (a title under `remotes.s3` or `remotes.hf` in
  the current project) and optionally `label`, `version`, `snapshot`,
  `out` and `overwrite`.

- ...:

  Arguments for
  [`projr_get_local()`](https://satvilab.github.io/projr/reference/projr_get.md)
  or
  [`projr_get_github()`](https://satvilab.github.io/projr/reference/projr_get.md),
  or for an S3 or Hugging Face remote as described for `type`.

- verify:

  Logical. If `FALSE` (default), check manifest and file/asset
  availability without downloading payload bytes (`verified` is
  `FALSE`). If `TRUE`, stage and hash every file to verify its bytes.

## Value

A list with:

- `ok`: logical scalar, `TRUE` when every checked directory is available
  (and verified when `verify = TRUE`) with no issues.

- `verify`: logical scalar matching the `verify` argument.

- `version`: resolved build version string, or `NA_character_`.

- `directories`: a data frame with one row per checked directory
  (`label`, `archive`, `version`, `manifest`, `available`, `verified`,
  `status`, `detail`).

- `issues`: a data frame of file-level problems (`label`, `file`,
  `issue`, `expected`, `actual`), where `issue` is one of
  `"missing_file"`, `"missing_hash"`, `"hash_mismatch"`, `"extra_file"`
  or `"error"`.

## See also

[`projr_get()`](https://satvilab.github.io/projr/reference/projr_get.md),
[`projr_restore_check()`](https://satvilab.github.io/projr/reference/projr_restore_check.md),
[`projr_restore()`](https://satvilab.github.io/projr/reference/projr_restore.md)

## Examples

``` r
# A minimal project in the temporary directory
dir <- file.path(tempdir(), "projr-example-get-check")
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
#> ℹ Creating lockfile /tmp/RtmpgzZRPN/projr-example-get-check/.projr/.snapshot-a2…
#> ✖ Creating lockfile /tmp/RtmpgzZRPN/projr-example-get-check/.projr/.snapshot-a2…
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
#> ℹ Creating lockfile /tmp/RtmpgzZRPN/projr-example-get-check/.projr/.snapshot-7e…
#> ✖ Creating lockfile /tmp/RtmpgzZRPN/projr-example-get-check/.projr/.snapshot-7e…
#> 
#> Warning: R package snapshot pre failed (pak): ! error in pak subprocess Caused by error: ! Could not solve package dependencies: * projr: Can't find package called projr.
#> Warning: R package snapshot post failed (pak): ! error in pak subprocess Caused by error: ! Could not solve package dependencies: * projr: Can't find package called projr.
#> ✔ Build completed successfully
projr_get_check("local", path = dir, label = "output", verify = TRUE)
#> ✔ output [project:/tmp/RtmpgzZRPN/projr-example-get-check]: verified
#> $ok
#> [1] TRUE
#> 
#> $verify
#> [1] TRUE
#> 
#> $version
#> [1] "v0.0.1"
#> 
#> $directories
#>    label                                         archive version manifest
#> 1 output project:/tmp/RtmpgzZRPN/projr-example-get-check  v0.0.1     TRUE
#>   available verified   status detail
#> 1      TRUE     TRUE verified       
#> 
#> $issues
#> [1] label    file     issue    expected actual  
#> <0 rows> (or 0-length row.names)
#> 
# }
setwd(old_wd)
unlink(dir, recursive = TRUE)

if (FALSE) { # \dontrun{
# Needs network access to GitHub
projr_get_check("github", repo = "owner/analysis@main", verify = TRUE)
} # }
```
