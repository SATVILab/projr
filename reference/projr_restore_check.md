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

  character vector or NULL. Directory labels to restore. Default is
  `NULL`, restoring every declared raw directory.

- version:

  Character. An exact production build version. By default projr reads
  the checkout's version. On the follow-up development commit it uses
  the most recent completed build record in the checkout.

- destination:

  Character. A registered remote title (`<type>:<title>` when the title
  is used by both types) or a concrete release tag in the checkout's
  repository. Defaults to the one registered remote whose `content`
  lists the labels, or else `"archive"` (GitHub unless only
  `remotes.local.archive` is registered). For a registered GitHub title,
  use the repository and release tag for the selected build. A local
  archive is read from the path recorded for that build, so it must be
  reachable from this machine.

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
if (FALSE) { # \dontrun{
projr_restore_check()
projr_restore_check(version = "1.2.3", verify = TRUE)
} # }
```
