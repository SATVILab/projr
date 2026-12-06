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
if (FALSE) { # \dontrun{
projr_get_check("local", path = "../analysis", label = "output")
projr_get_check("github", repo = "owner/analysis@main", verify = TRUE)
} # }
```
