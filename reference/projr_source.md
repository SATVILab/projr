# Fetch raw inputs from their sources

Checks and fetches directories from the remotes that supply them,
outside a build. Without `remote`, `projr_source()` uses the remotes
selected under `build.source`, or else every remote registered under
`remotes`. A label offered by more than one registered remote must be
fetched with `remote`.

Arguments override the configured `get` settings for this call. Files
that still match the last fetch are updated. Files changed locally since
then are conflicts: an interactive session asks whether to keep or
replace them, and otherwise `conflict` decides. Nothing changes until
every selected label has been checked.

On Windows without long-path support, projr stops before downloading if
a planned file path would reach 260 characters (248 for its folder).
Move the project to a shorter location or enable long paths
(`LongPathsEnabled` in the registry, with R 4.2 or later, and
`git config core.longpaths true`). Set `PROJR_CHECK_PATH_LENGTH=FALSE`
to skip the check.

## Usage

``` r
projr_source(
  label = NULL,
  remote = NULL,
  version = NULL,
  cue = NULL,
  strategy = NULL,
  inspect = NULL,
  conflict = NULL,
  log = FALSE,
  from = NULL,
  root = NULL,
  files = NULL
)
```

## Arguments

- label:

  Character. Directory labels to fetch. Defaults to each source's
  selection, which is every declared raw directory unless `build.source`
  lists content.

- remote:

  Character. A remote registered under `remotes`, named by its title or
  as `<type>:<title>` when the title is used by both types.

- version:

  Character. `"latest"`, a major version (`"1"`), a minor version
  (`"1.2"`), an exact build (`"1.2.3"`), or `"current"` to restore the
  inputs recorded for this checkout's completed build (see
  [`projr_restore()`](https://satvilab.github.io/projr/reference/projr_restore.md)).
  Defaults to the configured version, or `"latest"`. For URL and Zenodo
  sources, use `"latest"` and select the checksum, record, concept or
  draft in the remote definition.

- cue:

  Character. `"if-change"` (the default here), `"always"`, `"if-empty"`
  or `"never"`.

- strategy:

  Character. `"sync-diff"`, `"sync-purge"`, `"download-all"` or
  `"download-missing"`.

- inspect:

  Character. `"manifest"`, `"file"` or `"none"`.

- conflict:

  Character. `"error"`, `"local"` (keep changed local files) or
  `"remote"` (replace them).

- log:

  Logical. Write a detailed log of this call, including the progress of
  each download, to `.projr/logs/source/`. Default is `FALSE`.

- from, root, files:

  Select files within the remote label for this call, replacing the
  configured `content` entry for `label`, which must name one label.
  `from` is the remote's label (default: the configured one, else
  `label`). `root` is a folder inside it whose contents are installed
  without the `root` prefix. `files` lists globs relative to `root`: `*`
  and `?` match within a folder, `**` across folders, and a leading `!`
  excludes. See the `content` settings in
  [`vignette("configuration")`](https://satvilab.github.io/projr/articles/configuration.md).

## Value

Invisibly returns `TRUE`.

## See also

[`projr_restore()`](https://satvilab.github.io/projr/reference/projr_restore.md),
[`projr_get_local()`](https://satvilab.github.io/projr/reference/projr_get.md),
[`projr_get_github()`](https://satvilab.github.io/projr/reference/projr_get.md)

## Examples

``` r
if (FALSE) { # \dontrun{
projr_source()
projr_source("raw-survey", remote = "github:survey-team", version = "0.6")
projr_source(conflict = "remote")
projr_source(log = TRUE)
projr_source(
  "raw-preprocessed",
  remote = "preprocessed",
  from = "output-processed-data",
  root = "raw-data-processed",
  files = c("**/*.fcs", "!**/qc/**")
)
} # }
```
