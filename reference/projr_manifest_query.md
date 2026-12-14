# Query Files Changed Between Versions

Query which files changed between two project versions based on the
manifest. Returns files that were added, modified, or removed between
the versions.

List the first and last recorded versions of each file in the range,
including builds that reused an earlier directory snapshot.

Show the most recent version that recorded files in each directory,
including builds that reused an earlier directory snapshot.

## Usage

``` r
projr_manifest_changes(version_from = NULL, version_to = NULL, label = NULL)

projr_manifest_range(version_start = NULL, version_end = NULL, label = NULL)

projr_manifest_last_change(version = NULL)
```

## Arguments

- version_from:

  character. Starting version with an optional `v` prefix, `"first"`,
  `"latest"` or `"previous"` (the default). Here `"previous"` selects
  the completed build immediately before `version_to`.

- version_to:

  character. Ending version with an optional `v` prefix, `"first"`,
  `"latest"` (the default) or `"previous"`. Here `"previous"` selects
  the completed build before the latest.

- label:

  character. Optional directory label to filter by.

- version_start:

  character. Starting version (inclusive). If NULL, uses earliest
  version.

- version_end:

  character. Ending version (inclusive). If NULL, uses current version.

- version:

  character. Version to query. If NULL, uses current project version.

## Value

A data.frame with columns:

- label:

  Directory label

- fn:

  File path relative to directory

- change_type:

  Type of change: "added", "modified", or "removed"

- hash_from:

  File hash in version_from (NA for added files)

- hash_to:

  File hash in version_to (NA for removed files)

Returns a 0-row data.frame if no changes found.

A data.frame with columns:

- label:

  Directory label

- fn:

  File path relative to directory

- version_first:

  First version where file appeared

- version_last_change:

  Last version in the range that recorded this file

- hash:

  File hash at that last version

A data.frame with columns:

- label:

  Directory label

- version_last_change:

  Most recent version that recorded files in this directory

- n_files:

  Number of files in directory at this version

## Details

Run these queries in the project checkout whose history you want to
inspect. Production builds record each directory's history under
`.projr/manifests/`. Builds with identical filenames and file contents
share one file list for that directory. Older projects can also be
queried from their root `manifest.csv`.

`projr_manifest_changes()` and
[`projr_manifest_file_changed()`](https://satvilab.github.io/projr/reference/projr_manifest_file_query.md)
now compare the two highest completed production versions in this
checkout by default. Resolve the end first, then its predecessor, before
filtering by label or filename. A build that reused a snapshot still
counts. Without a preceding build the comparison stops with an error.
Identical snapshots yield no changes and matching files are reported as
unchanged. To compare the full history, use
`projr_manifest_changes(version_from = "first", version_to = "latest")`.

The checkout's
[`projr_version_get()`](https://satvilab.github.io/projr/reference/projr_version_get.md)
can be lower than the highest completed version.
[`projr_restore()`](https://satvilab.github.io/projr/reference/projr_restore.md)
uses the checkout's stable version by default, falling back to the build
log for a development version.
[`projr_buildlog()`](https://satvilab.github.io/projr/reference/projr_buildlog.md)
selects the highest numbered JSON record by default.

To retrieve the files recorded for a build, use
[`projr_get_local()`](https://satvilab.github.io/projr/reference/projr_get.md)
or
[`projr_get_github()`](https://satvilab.github.io/projr/reference/projr_get.md).

## Examples
