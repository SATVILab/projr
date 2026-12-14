# Fetch raw inputs from their sources

Checks and fetches directories from the remotes that supply them,
outside a build. Without `remote`, `projr_source()` uses the remotes
selected under `build.source`, or else every remote registered under
`remotes`. A label offered by more than one registered remote must be
fetched with `remote`.

`mode: direct` applies to development builds. To copy files from a
source configured for direct reads, select a profile that sets
`mode: copy` for that source before calling `projr_source()`.

Arguments override the configured `get` settings for this call. Files
that still match the last fetch are updated. Files changed locally since
then are conflicts: an interactive session asks whether to keep or
replace them, and otherwise `conflict` decides. Nothing changes until
every selected label has been checked.

Downloads use private directories under `.projr/staging/` in the
checkout or its configured build cache. On another filesystem or when
this location is unavailable, projr stages near the target. A later
transfer in the same location can remove interrupted downloads with a
matching checkout receipt and a released lock. Unmarked directories and
rollback backups are kept.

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

  Character. Directory or file group labels. Defaults to each source's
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
  Defaults to the configured version, or `"latest"`. Development
  project, URL and Zenodo sources accept only `"latest"`. Pin a URL by
  checksum or a Zenodo download by record in the remote definition.

- cue:

  Character. `"if-change"` (the default here), `"always"`, `"if-empty"`
  or `"never"`. `"if-empty"` fills missing file group members, preserves
  existing members and skips populated directories. `"never"` skips the
  request before remote discovery.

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
  excludes. Files outside the selection stay on disk. Changing a pattern
  or the receiving group can require a new manifest lookup at the same
  version. See the `content` settings in
  [`vignette("configuration")`](https://satvilab.github.io/projr/articles/configuration.md).
  With `version = "current"`, `files` filters one file group using the
  checkout's manifest. Only matching files can be replaced. This restore
  keeps recorded paths and rejects `from`, `root`, directory filters and
  the strategies `"download-all"` and `"download-missing"`.

## Value

Invisibly returns `TRUE`.

## See also

[`projr_restore()`](https://satvilab.github.io/projr/reference/projr_restore.md),
[`projr_get_local()`](https://satvilab.github.io/projr/reference/projr_get.md),
[`projr_get_github()`](https://satvilab.github.io/projr/reference/projr_get.md)

## Examples

``` r
# A producer project with one completed build
producer <- file.path(tempdir(), "projr-example-producer")
dir.create(producer)
old_wd <- setwd(producer)
writeLines(
  c("directories:", "  output:", "    path: _output", "build:", "  git: false"),
  "_projr.yml"
)
writeLines(
  'writeLines("a,b", projr::projr_path_get("output", "data.csv"))',
  "make.R"
)
# \donttest{
# Builds take a few seconds
projr_build_patch(project = producer)
#> 
#> ── Output Build: Pre-Build Preparation ─────────────────────────────────────────
#> • Checking project configuration
#> • Snapshotting R dependencies with pak
#> ℹ Creating lockfile /tmp/RtmpaBuXPW/projr-example-producer/.projr/.snapshot-bd7…
#> ✖ Creating lockfile /tmp/RtmpaBuXPW/projr-example-producer/.projr/.snapshot-bd7…
#> 
#> • Setting build version to 0.0.1
#> 
#> ── Output Build: Build ─────────────────────────────────────────────────────────
#> • Running R script make.R
#> 
#> ── Output Build: Post-Build ────────────────────────────────────────────────────
#> ℹ Copied output from .projr/staging/v0.0.1/output to _output
#> • Recording build metadata
#> • Snapshotting R dependencies with pak
#> ℹ Creating lockfile /tmp/RtmpaBuXPW/projr-example-producer/.projr/.snapshot-a4f…
#> ✖ Creating lockfile /tmp/RtmpaBuXPW/projr-example-producer/.projr/.snapshot-a4f…
#> 
#> Warning: R package snapshot pre failed (pak): ! error in pak subprocess Caused by error: ! Could not solve package dependencies: * projr: Can't find package called projr.
#> Warning: R package snapshot post failed (pak): ! error in pak subprocess Caused by error: ! Could not solve package dependencies: * projr: Can't find package called projr.
#> ✔ Build completed successfully

# A consumer project that reads the producer's output as raw data
consumer <- file.path(tempdir(), "projr-example-consumer")
dir.create(consumer)
setwd(consumer)
writeLines(
  c("directories:", "  raw-data:", "    path: _raw_data"),
  "_projr.yml"
)
projr_yml_remote_add_project("producer", path = producer)
projr_yml_source_add("producer", content = c("raw-data" = "output"))
projr_source()
#> • Checking raw-input sources
#> ✔ Verified output for build v0.0.1
#> ℹ Updated raw-data from project:producer: none -> v0.0.1 (1 written, 0 removed).
list.files("_raw_data")
#> [1] "data.csv"
unlink(consumer, recursive = TRUE)
# }
setwd(old_wd)
unlink(producer, recursive = TRUE)
```
