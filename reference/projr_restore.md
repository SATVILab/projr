# Restore the files used by a checked-out build

`projr_restore()` restores raw inputs from the GitHub release published
by `projr_build_patch(archive_github = TRUE)` and the other production
builds, or from a local archive registered under `remotes.local`. Run it
inside the checked-out project. It verifies file paths and MD5s before
installing the inputs. Files already matching the recorded snapshot are
kept. With no explicit destination, it can also retrieve inputs from the
exact Zenodo record or draft logged by the build. A draft requires a
token with access to that deposition. If its current files differ from
the recorded names or hashes, restoration from the draft stops before
installing them, including with `clear = TRUE`.

## Usage

``` r
projr_restore(label = NULL, version = NULL, destination = NULL, clear = FALSE)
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

- clear:

  Logical. Allow replacement of existing input files that differ from
  the snapshot, including extra files. The default fills missing files
  and stops if local changes would be lost.

## Value

Invisibly returns `TRUE` after restoring and verifying the selected
directories, or `FALSE` if the checkout declares no raw directories.

## Details

On Windows without long-path support, projr stops before downloading if
a planned file path would reach 260 characters (248 for its folder).
Move the project to a shorter location or enable long paths
(`LongPathsEnabled` in the registry, with R 4.2 or later, and
`git config core.longpaths true`). Set `PROJR_CHECK_PATH_LENGTH=FALSE`
to skip the check.

## Examples

``` r
if (FALSE) { # \dontrun{
projr_restore()
projr_restore(label = "raw-measurements", version = "1.2.3")
} # }
```
