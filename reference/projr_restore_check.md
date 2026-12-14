# Check whether recorded raw inputs for a build can be restored

`projr_restore_check()` inspects whether a colleague can restore the raw
inputs for a selected build in the current checkout, without modifying
any local input directories or project metadata.

## Usage

``` r
projr_restore_check(
  label = NULL,
  version = NULL,
  destination = NULL,
  verify = FALSE
)
```

## Arguments

- label:

  Character vector of directory or file group labels, such as
  `"raw-data"` or `"files-raw"`. Defaults to all raw directories and raw
  file groups.

- version:

  Character. An exact production build version. By default projr reads
  the checkout's version. On the follow-up development commit it uses
  the most recent completed build record in the checkout.

- destination:

  Character. A unique archive title registered in the checkout or the
  selected build's configuration. Use `"local:reports"` or
  `"github:reports"` when more than one backend registers `reports`. The
  recorded path or release tag for that build takes precedence. Omit
  this argument to use the one remote whose `content` lists the labels,
  or else the GitHub release `archive` (the local `archive` if
  registered without a GitHub `archive`). To migrate a bare GitHub tag,
  register the tag with
  [`projr_yml_remote_add_github()`](https://satvilab.github.io/projr/reference/projr_yml_remote_add.md)
  and supply its title. For a direct download, use
  [`projr_get_github()`](https://satvilab.github.io/projr/reference/projr_get.md)
  with `repo` and `tag`.

- verify:

  Logical. If `FALSE` (default), report archive, manifest and file/asset
  availability without verifying downloaded bytes. If `TRUE`, download
  into a temporary staging directory and verify each file's bytes
  against the recorded hashes.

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

[`projr_restore()`](https://satvilab.github.io/projr/reference/projr_restore.md),
[`projr_get_check()`](https://satvilab.github.io/projr/reference/projr_get_check.md)

## Examples

``` r
# A minimal project in the temporary directory
dir <- file.path(tempdir(), "projr-example-restore-check")
dir.create(dir)
old_wd <- setwd(dir)
writeLines(
  c(
    "directories:",
    "  raw-data:",
    "    path: _raw_data",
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
# Archive the raw data and output in a local folder
projr_yml_dest_add_local("archive", content = c("raw-data", "output"), path = "_archive")
dir.create("_raw_data")
writeLines("a,b", "_raw_data/data.csv")
# \donttest{
# Builds take a few seconds
projr_build_patch(msg = "First build", project = dir)
#> 
#> ── Output Build: Pre-Build Preparation ─────────────────────────────────────────
#> • Checking project configuration
#> ℹ Local base: none, proposed: v0.0.1 (base_version_not_behind).
#> ℹ local.archive: empty, check passed
#> • Snapshotting R dependencies with pak
#> ℹ Creating lockfile /tmp/RtmpxHAEpc/projr-example-restore-check/.projr/.snapsho…
#> ✖ Creating lockfile /tmp/RtmpxHAEpc/projr-example-restore-check/.projr/.snapsho…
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
#> ℹ Creating lockfile /tmp/RtmpxHAEpc/projr-example-restore-check/.projr/.snapsho…
#> ✖ Creating lockfile /tmp/RtmpxHAEpc/projr-example-restore-check/.projr/.snapsho…
#> 
#> ℹ Updating local destination '/tmp/RtmpxHAEpc/projr-example-restore-check/_archive'
#> Warning: R package snapshot pre failed (pak): ! error in pak subprocess Caused by error: ! Could not solve package dependencies: * projr: Can't find package called projr.
#> Warning: R package snapshot post failed (pak): ! error in pak subprocess Caused by error: ! Could not solve package dependencies: * projr: Can't find package called projr.
#> ✔ Build completed successfully
projr_restore_check(destination = "archive", verify = TRUE)
#> ✔ raw-data [local:/tmp/RtmpxHAEpc/projr-example-restore-check/_archive]: verified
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
#>      label                                                    archive version
#> 1 raw-data local:/tmp/RtmpxHAEpc/projr-example-restore-check/_archive  v0.0.1
#>   manifest available verified   status detail
#> 1     TRUE      TRUE     TRUE verified       
#> 
#> $issues
#> [1] label    file     issue    expected actual  
#> <0 rows> (or 0-length row.names)
#> 
# }
setwd(old_wd)
unlink(dir, recursive = TRUE)
```
