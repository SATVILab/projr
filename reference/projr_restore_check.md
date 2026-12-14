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
