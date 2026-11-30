# Restore the files used by a checked-out build

`projr_restore()` restores raw inputs from the GitHub release published
by `projr_build_patch(archive_github = TRUE)` and the other production
builds. Run it inside the checked-out project. It verifies file paths
and MD5s before installing the inputs. Files already matching the
recorded snapshot are kept.

## Usage

``` r
projr_restore(
  label = NULL,
  version = NULL,
  destination = NULL,
  clear = FALSE
)
```

## Arguments

- label:

  character vector or NULL. Directory labels to restore. Default is
  `NULL`, restoring every declared raw directory.

- version:

  Character. An exact production build version. By default projr reads
  the checkout's version. On the follow-up development commit it uses
  the most recent completed build in the checkout's
  `.projr/BUILDLOG.md`.

- destination:

  Character. A registered GitHub remote title or a concrete release tag
  in the checkout's repository. Defaults to the one registered GitHub
  remote whose `content` lists the labels, or else `"archive"`. For a
  registered title, use the repository and release tag for the selected
  build.

- clear:

  Logical. Allow replacement of existing input files that differ from
  the snapshot, including extra files. The default fills missing files
  and stops if local changes would be lost.

## Value

Invisibly returns `TRUE` after restoring and verifying the selected
directories, or `FALSE` if the checkout declares no raw directories.

## Examples

``` r
if (FALSE) { # \dontrun{
projr_restore()
projr_restore(label = "raw-measurements", version = "1.2.3")
} # }
```
