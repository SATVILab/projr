# Restore the files used by a checked-out build

`projr_restore()` restores raw inputs from the GitHub release published
by `projr_build_patch(archive_github = TRUE)` and the other production
builds, or from a registered local, GitHub, S3 or Hugging Face archive.
Run it inside the checked-out project. It verifies file paths and hashes
before installing the inputs. Files already matching the recorded
snapshot are kept. With no explicit destination, it can also retrieve
inputs from the exact Zenodo record or draft logged by the build. A
draft requires a token with access to that deposition. If its current
files differ from the recorded names or hashes, restoration from the
draft stops before installing them, including with `clear = TRUE`.

## Usage

``` r
projr_restore(label = NULL, version = NULL, destination = NULL, clear = FALSE)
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

- clear:

  Logical. Allow replacement of existing input files that differ from
  the snapshot, including extra files. The default fills missing files
  and stops if local changes would be lost.

## Value

Invisibly returns `TRUE` after restoring and verifying the selected
directories and file groups, or `FALSE` if no labels are selected.

## Details

On Windows without long-path support, projr stops before downloading if
a planned file path would reach 260 characters (248 for its folder).
Move the project to a shorter location or enable long paths
(`LongPathsEnabled` in the registry, with R 4.2 or later, and
`git config core.longpaths true`). Set `PROJR_CHECK_PATH_LENGTH=FALSE`
to skip the check.

## Examples
