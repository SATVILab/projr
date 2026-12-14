# Preview or apply retention for a local archive

Plan which completed publications to retain and which manifest-owned
payloads could be removed from a registered local archive. The preview
verifies files and leaves the archive and checkout unchanged.

## Usage

``` r
projr_remote_prune(
  remote,
  keep_last = NULL,
  keep = NULL,
  profile = NULL,
  confirm = NULL,
  resume = FALSE
)
```

## Arguments

- remote:

  character. Registered archive title, optionally prefixed with
  `local:`.

- keep_last:

  integer. Number of newest completed builds to keep.

- keep:

  character. Exact versions to keep, with an optional `v` prefix.

- profile:

  character. projr profile(s) used to resolve the archive.

- confirm:

  character. Token from a preview for the same archive and selection. A
  matching token authorizes retiring the builds and deleting the listed
  payloads.

- resume:

  logical. Finish an interrupted, previously confirmed operation on this
  archive. Omit `keep_last`, `keep` and `confirm` when resuming.

## Value

A list with the archive path, retained and retiring publication rows,
protected payloads and reasons, relative removal paths and logical
bytes, skipped paths and reasons, and the preview token.

## Details

Supply exactly one of `keep_last` and `keep`. Always keep the archive's
current build. This preview requires an ordinary, label-prefixed local
archive with modern publication history and a fixed path. It
conservatively protects all recorded payloads matching retained
snapshots, including inherited labels, and reports unowned or unverified
paths. Versions must have exactly three numeric components. Keep the
preview token and pass it back with the same selection to apply. An
interrupted prune keeps its archive claim. Resume from the same host
after the original process exits, or after a reported error. A process
killed before it creates the journal may leave a claim for manual
recovery. Keep the archive claim and journal together during recovery.

Use a projr version supporting retirement for online reads and all
writes to a pruned archive. Older clients can see historical entries and
may fail to retrieve files, or read shared bytes for a retired build.
Verified offline files and independent archives retain their own
availability. Each preview can reclaim a previously protected payload
once no retained build needs it. Any unverified path stays in place
until a later preview can verify it. Coordinate any external changes
when no projr writer is active. Logical bytes are the size of the listed
files before deletion.

## Examples

``` r
if (FALSE) { # \dontrun{
# Needs a registered archive and deletes files after confirmation
plan <- projr_remote_prune("local:archive", keep_last = 3L)
projr_remote_prune("local:archive", keep_last = 3L, confirm = plan$token)
# If the confirmed operation was interrupted
projr_remote_prune("local:archive", resume = TRUE)
} # }
```
