# Select a registered remote for publishing or as a source

`projr_yml_dest_add()` selects a remote registered under `remotes` (see
[`projr_yml_remote_add_local()`](https://satvilab.github.io/projr/reference/projr_yml_remote_add.md)
and friends) for production builds to publish to, under `build.dest`.
`projr_yml_source_add()` selects one as a source of raw inputs, under
`build.source`.

## Usage

``` r
projr_yml_dest_add(
  title,
  content = NULL,
  send_cue = NULL,
  send_strategy = NULL,
  send_inspect = NULL,
  profile = "default"
)

projr_yml_source_add(
  title,
  content = NULL,
  version = NULL,
  cue = NULL,
  inspect = NULL,
  strategy = NULL,
  conflict = NULL,
  profile = "default"
)
```

## Arguments

- title:

  character. A remote registered under `remotes`, by its title or as
  `<type>:<title>` when the title is used by more than one type.

- content:

  character vector or NULL. Labels or wildcard patterns (`*` and `?`) to
  publish or fetch. NULL uses the configured default (`content` for
  publishing or `get.content` for fetching), or else every eligible
  label.

- send_cue:

  "always" or "if-change". When to send.

- send_strategy:

  "upload-all", "upload-missing", "sync-purge" or "sync-diff". How to
  synchronise.

- send_inspect:

  "manifest", "file" or "none". What to compare against.

- profile:

  character. projr profile to write to. "default" writes to
  `_projr.yml`.

- version:

  character or NULL. `"latest"` or an x, x.y or x.y.z version to fetch.

- cue, inspect, strategy, conflict:

  Fetch settings for this source; see
  [`vignette("configuration")`](https://satvilab.github.io/projr/articles/configuration.md).

## Value

Invisibly returns `TRUE`.

## Examples

``` r
if (FALSE) { # \dontrun{
projr_yml_dest_add("archive", content = "output")
projr_yml_source_add("archive", content = "raw-data")
} # }
```
