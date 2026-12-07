# Preview retention for a local archive

Plan which completed publications to retain and which manifest-owned
payloads could be removed from a registered local archive. The preview
verifies files and leaves the archive and checkout unchanged.

## Usage

``` r
projr_archive_prune(remote, keep_last = NULL, keep = NULL, profile = NULL)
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
paths. Retirement and deletion are future operations. The token
identifies the observed preview and does not grant permission to delete
files.

## Examples

``` r
if (FALSE) { # \dontrun{
projr_archive_prune("local:archive", keep_last = 3L)
} # }
```
