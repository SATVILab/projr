# Restoring Artifacts

Use
[`projr_get_github()`](https://satvilab.github.io/projr/reference/projr_get.md)
or
[`projr_get_local()`](https://satvilab.github.io/projr/reference/projr_get.md)
to copy files for a completed build into a folder of your choice. To
rerun an analysis, use
[`projr_restore()`](https://satvilab.github.io/projr/reference/projr_restore.md)
in its checkout, then run
[`projr_build_dev()`](https://satvilab.github.io/projr/reference/projr_build_dev.md).

## Get files from a completed build

These examples work outside a projr project. The first downloads reports
from a GitHub Release. The second copies results from an analysis on
disk and works without Git or a network connection.

``` r

library(projr)

reports <- projr_get_github(repo = "owner/study@analysis",
                            label = "docs", version = "1.2.3", out = "received")
list.files(reports[["docs"]])

results <- projr_get_local(path = "../study", label = "output", out = "received")
list.files(results[["output"]])
```

In the GitHub example, `analysis` is the branch containing the study
code and `1.2.3` is the build you want. Omit the branch to use the
repository’s default branch. When you know the release address, use its
repository and tag directly. For example, this reads from the release
named `reports` in a separate repository.

``` r

projr_get_github(repo = "owner/study-results", tag = "reports",
                 label = "docs", version = "1.2.3", out = "received")
```

Omit `version` to select the most recent completed build recorded at the
source. Supply one label or a vector of labels, such as
`c("raw-data", "docs")`. With `label = NULL`, projr looks up the labels
recorded for that build in the source manifest. A historical copy
requires files matching the recorded paths and hashes.

Each label gets its own subfolder, such as `received/docs/`. A relative
`out` starts in your working directory. Its default is `"."`. Downloads
to the same folder use a small `.projr-get.lock` file to take turns. The
returned character vector gives the absolute path of each subfolder,
named by label. projr stages and verifies the files before installing
them. It keeps matching files and reports conflicting local changes or
extra files. Set `overwrite = TRUE` when you want projr to replace the
contents of the requested subfolders.

Inside a project, you can read a named archive from its `remotes`
configuration. For example, the following reads the local archive called
`shared` in the [configuration
reference](https://satvilab.github.io/projr/articles/configuration.html#saving-artifacts).

``` r

projr_get_local(remote = "shared", label = "output-figures", out = "received")
```

Use either `remote` or the direct address (`path` for local projects,
`repo` for GitHub). A registered GitHub archive can likewise be selected
with `projr_get_github(remote = "reports", ...)`. If the type is stored
in a variable, pass it to `projr_get(type, ...)`. For a registered S3 or
Hugging Face archive, use `projr_get("s3", remote = "store", ...)` or
`projr_get("hf", remote = "hub", ...)` with the title from your
configuration.

To check a source before downloading, call
[`projr_get_check()`](https://satvilab.github.io/projr/reference/projr_get_check.md)
with the same arguments as
[`projr_get()`](https://satvilab.github.io/projr/reference/projr_get.md),
for example
`projr_get_check("github", repo = "owner/repo", label = "output")`. It
writes nothing locally and reports whether each directory’s manifest and
files are available. With `verify = TRUE`, it downloads to a temporary
folder and checks every file against its recorded hash.

## Rebuild a checked-out version

After checking out a production build or its follow-up development
commit, run
[`projr_restore()`](https://satvilab.github.io/projr/reference/projr_restore.md)
in the clone. For a project published with
`projr_build_patch(archive_github = TRUE)`, the release named `archive`
already contains the required inputs. Each raw directory is restored to
its configured path. You can then render the checked-out scripts with
[`projr_build_dev()`](https://satvilab.github.io/projr/reference/projr_build_dev.md).

``` r

projr_restore()
projr_build_dev()
```

[`projr_restore_check()`](https://satvilab.github.io/projr/reference/projr_restore_check.md)
takes the same `label`, `version` and `destination` arguments and
reports whether those inputs can be restored without changing the
checkout. Add `verify = TRUE` to download them to a temporary folder and
check their hashes.

projr first tries files archived for the checked-out version, then
earlier uploads with the same directory contents. It recovers missing
manifest data from the release and verifies the complete file list and
hashes before installing any downloads. If the checkout lacks both
`DESCRIPTION` and `VERSION`, projr can recover the version from its
build records. You can also supply `version = "1.2.3"`.

A partially populated input directory is filled when its existing files
match. To replace local edits or remove extra files, supply
`clear = TRUE`.

For
[`projr_restore()`](https://satvilab.github.io/projr/reference/projr_restore.md),
[`projr_restore_check()`](https://satvilab.github.io/projr/reference/projr_restore_check.md)
and
[`projr_reproduce()`](https://satvilab.github.io/projr/reference/projr_reproduce.md),
use a registered archive title such as `destination = "reports"`. If the
checkout and the selected build’s configuration together identify more
than one archive with that title, choose `"local:reports"` or
`"github:reports"`. projr uses the recorded release tag or path for that
build. Reproduction uses the same archive for missing output file lists,
inputs and requested caches.

If you previously passed a GitHub release tag directly, register it with
`projr_yml_remote_add_github("reports", tag = "published-results")` and
use `destination = "github:reports"`. For direct downloads use
`projr_get_github(repo = "owner/study", tag = "published-results")`.

Without `destination`,
[`projr_restore()`](https://satvilab.github.io/projr/reference/projr_restore.md)
uses the one registered remote whose `content` lists the labels, or else
the release named `archive`. If a named destination’s `content` leaves
out a label, it stops before contacting the remote.

When you omit `destination`, projr can also use the Zenodo source
recorded for a raw input. A published source resolves to the build’s
exact record, even if the configuration selected a concept’s latest
version. A draft resolves to its recorded deposition and requires a
token with access to it. If the deposition’s files have changed, the
manifest check stops the restore and preserves your local inputs,
including with `clear = TRUE`.

To restore from a local archive, such as one made with
`projr_build_patch(archive_local = TRUE)`, name it with `destination`
(`"local:<title>"` when a GitHub remote has the same title). If
`remotes.local.archive` is the only archive registered, it is the
default. projr reads the archive at the path recorded for the build, so
the path must be reachable from this machine, for example on a shared
drive.

``` r

projr_restore(destination = "local:archive")
```

### When builds share the same inputs

For example, the Tutu analysis used the same four raw input files in
v0.2.0 and v0.6.1. Its checkout records v0.2.0 as the first build with
that file list. Its GitHub archive first recorded the list at v0.6.1.
You can see both records in the [checkout’s version
history](https://github.com/MiguelRodo/comp-upskilling/blob/8d9e476fa7d73794a882f39a7f3b22d2e74172d0/.projr/manifests/raw-data/versions.csv)
and the [release’s
`manifest.zip`](https://github.com/MiguelRodo/comp-upskilling/releases/tag/archive).

In a checkout containing those builds, this comparison returns zero
changed files.

``` r

projr_manifest_changes("v0.2.0", "v0.6.1", label = "raw-data")
```

The comparison reads the checkout’s history. When you restore the
earlier build, projr 0.7.0 and later can use a later upload if the exact
and earlier copies are unavailable. The release must record the same
snapshot, and every downloaded filename and hash must match.

## Check whether a build reproduces

After editing an analysis, use
[`projr_reproduce()`](https://satvilab.github.io/projr/reference/projr_reproduce.md)
to check the current working files against the last completed production
build. The `repo` argument is now optional. A changed input can produce
the same result, so check inputs, analytical outputs and documents
separately.

``` r

edited <- projr_reproduce()
subset(edited$inputs$files, status != "identical")
edited$outputs$exact
edited$documents$exact

# Compare the same working files with an older build
older <- projr_reproduce(version = "1.2.3")

# Check what someone else could reproduce from committed files
clean <- projr_reproduce(repo = ".")
clean$exact
```

A local replay uses current raw inputs, active settings, installed R
libraries and the project’s existing Python environment. It runs each
selected stage in a private temporary copy so even relative writes to
final output paths leave production files and local edits intact. The
copy excludes Git history, production outputs, caches, local archive
directories and installed project libraries. Its size limit is
`PROJR_MAX_DOWNLOAD_SIZE` (20 GB by default). Use regular files and
project-relative input, output and cache directories. Archives can live
elsewhere. Choose scripts and hooks you trust. They retain your
permissions to write outside the copy. Local runs use the checkout’s
build approval. For one unattended run at the root, use
`projr_reproduce(project = ".")`.

A wildcard such as `survey-*.csv` includes a new `survey-2026.csv` in
the working analysis. An explicit list of two earlier surveys ignores
it. Both comparisons use only the members recorded for the reference
build. To compare two records without running the analysis, use
[`projr_manifest_changes()`](https://satvilab.github.io/projr/reference/projr_manifest_query.md)
or
[`projr_manifest_file_changed()`](https://satvilab.github.io/projr/reference/projr_manifest_file_query.md).
By default those functions compare the last two completed builds.

Supply `repo`, `path` or `commit` for a fresh clone. An omitted
repository means the current repository. Use `path` for a new or empty
clone directory and `destination` for a registered archive supplying
inputs or missing manifests. For a local repository, relative local
archive paths resolve from the source repository, so the archive can
stay out of Git. The caller’s checkout stays on its branch.

| Clone selection | Code and reference |
|----|----|
| `repo = "."` or `path = "study-check"` | Latest completed build on the selected branch. |
| `repo = "."` with `version = "1.2.3"` | Code, inputs and expected outputs for that build. |
| `commit` alone | Last completed build at or before the commit, using that build’s code. |
| `commit` and `version` | Specified commit’s code with the named version’s inputs and expected outputs. |

A cold replay clears the analysis cache directories before running the
production scripts. Pass cache labels to reuse intermediate results from
the selected build’s archive.

``` r

result <- projr_reproduce(
  "owner/study",
  version = "1.2.3",
  destination = "archive",
  cache = c("cache-model", "cache-simulations")
)
result$replay_mode
result$restored_cache
result$exact
```

Each requested label must have been published to that destination. projr
checks the archived filenames and hashes before running any hooks or
scripts. `replay_mode` identifies a `"cold"` or `"cache-assisted"` run.
`restored_cache` lists the restored labels and their verified snapshot
IDs when available. Both modes can return `exact = TRUE`. A cold match
shows the scripts produced matching outputs from cleared analysis
caches. A cache-assisted match shows matching outputs with the recorded
intermediate results available for reuse. Projr reserves
`.projr/content/` for the managed content store. Replay stops before
clearing or replacing an analysis directory that contains this store.

In a fresh clone a lockfile supplies package versions. With only a
`DESCRIPTION`, pak installs the dependencies and their versions are
unpinned. Inspect `result$dependencies$packages` to see which versions
were available. The overall result is true only when the recorded inputs
and results match. A status of `unrecorded` means the reference lacks
comparison evidence. Inspect `result$inputs$files` for inputs and
`result$files` for output and document changes. For example, a PDF can
have matching text and still differ in its metadata. The results stay in
the checkout you selected with `path`.

## projr_restore_repo()

Clones a GitHub repository and restores artifacts in one step.

``` r

projr_restore_repo(
  repo,          # "owner/repo" or "repo"
  path = NULL,   # clone destination (default: subdirectory named after repo)
  label = NULL,  # which artifacts (default: all raw-* labels)
  remote = NULL, # a remote under `remotes`: "archive" or "github:archive"
  version = NULL # build version to restore (default: configured or "latest")
)
```

``` r

# Clone into a subdirectory
projr_restore_repo("owner/repo")

# Clone to a specific path
projr_restore_repo("owner/repo", path = "~/projects/my-analysis")

# Clone and restore a specific completed build version
projr_restore_repo("owner/repo", version = "1.0.0")
```

The function reads `_projr.yml` in the cloned repo and fetches its
directories with
[`projr_source()`](https://satvilab.github.io/projr/reference/projr_source.md),
which downloads all `raw-*` artifacts by default. Cache is not included
unless requested explicitly. Returns `TRUE` on success.

## projr_restore_repo_wd()

A convenience wrapper that clones directly into the current working
directory.

``` r

projr_restore_repo_wd(
  repo,
  label = NULL,
  remote = NULL,
  version = NULL
)
```

``` r

setwd("~/projects/my-analysis")
projr_restore_repo_wd("owner/repo")
```

This writes files into your current directory, so make sure you are in
the right place before calling it.

## projr_source()

Fetches artifacts into an existing local project (no cloning) from the
remotes registered under `remotes` in `_projr.yml`. Without `remote`, it
uses `build.source`, or else the single registered remote that published
each label.

``` r

projr_source(
  label = NULL,     # which artifacts (default: all raw-* labels)
  remote = NULL,    # "<title>" or "<type>:<title>" under `remotes`
  version = NULL,   # "latest" (default), "1", "1.2", "1.2.3" or "current"
  cue = NULL,       # "if-change" (default here), "if-empty", "always" or "never"
  strategy = NULL,  # "sync-diff" (default), "sync-purge", "download-all" or "download-missing"
  inspect = NULL,   # "manifest" (default), "file" or "none"
  conflict = NULL   # "error", "local" or "remote" for changed local files
)
```

``` r

# Fetch everything raw
projr_source()

# Fetch raw data and cache
projr_source(label = c("raw-data", "cache"))

# Fetch from a specific remote
projr_source(remote = "local:network-backup")
```

## Keep verified inputs for offline restores

Set `settings.cache-content: true` to keep verified file contents across
downloads and restores. Set `cache: false` on an individual label to
disable both cache reads and writes for it.

``` yaml
settings:
  cache-content: true

directories:
  raw-survey:
    path: _raw_data/survey
  raw-reference:
    path: _raw_data/reference
    cache: false
  cache:
    path: _tmp
    projr: true
    cache-store: true
```

Here `_tmp/.projr/cache/` stores the file objects and
`_tmp/.projr/staging/` holds the build working directories. The flags
can use separate cache labels. Without a `cache-store: true` label, the
store is `.projr/cache/` in the checkout. Selecting a location alone
leaves caching disabled. Set a machine-specific path in
`_projr-local.yml`. External locations follow the approval rules in
[`projr_path_allow()`](https://satvilab.github.io/projr/reference/projr_path_allow.md).

A complete cached snapshot can satisfy
[`projr_restore()`](https://satvilab.github.io/projr/reference/projr_restore.md)
when the checkout has its manifest. It can also satisfy an exact version
request to a named or configured
[`projr_source()`](https://satvilab.github.io/projr/reference/projr_source.md)
remote after that snapshot has been fetched. Requests for the latest
version or a version prefix still consult the remote. Use
`cue = "always"` to check the remote again with
[`projr_source()`](https://satvilab.github.io/projr/reference/projr_source.md).
Use `inspect = "file"` with that cue to verify and retain an archive
copy even when the working files already match. Enabling caching while a
working snapshot is current may leave the store empty until a verified
fetch. Older last-fetch records without a concrete source identity still
protect local edits. An exact version request checks the archive once to
establish which producer supplied that version.

A complete cached snapshot can still restore a retired build offline
when the checkout has its manifest. See [local archive
retention](https://satvilab.github.io/projr/articles/send-to-remotes.html#retire-builds-from-a-local-archive).

Since 0.23.3, copy-mode fetches from a local `project` remote with
`stage: dev`, `cue: if-change`, `inspect: manifest` and
`strategy: sync-diff` stage only the files they need to install. If the
fetch installs files and content caching is enabled, it also verifies
and retains any unchanged files missing from the cache so the complete
snapshot can be restored.

Projr verifies filenames and hashes in staging and applies the usual
local-edit protections. If an object is missing or corrupt, projr tries
the archive. The managed `.projr/cache/` subtree is excluded from
published cache labels and preserved when clearing or restoring ordinary
analysis cache files. To reclaim its disk space, remove the managed
subtree when no projects are using it. The next fetch can repopulate it.

## Parameters

- `label` – character vector of directory labels to restore. `NULL`
  (default) restores all `raw-*` labels. Valid labels include
  `raw-data`, `cache`, `output`, and `docs`. Prefer regenerating
  `output`/`docs` with
  [`projr_build_dev()`](https://satvilab.github.io/projr/reference/projr_build_dev.md)
  rather than restoring them.

- `remote`
  ([`projr_source()`](https://satvilab.github.io/projr/reference/projr_source.md),
  [`projr_restore_repo()`](https://satvilab.github.io/projr/reference/projr_restore_repo.md))
  – a remote registered under `remotes`, named by its title or as
  `<type>:<title>`.

- `conflict`
  ([`projr_source()`](https://satvilab.github.io/projr/reference/projr_source.md))
  – what to do with local files changed since the last fetch. `"error"`
  stops before changing anything, `"local"` keeps them and `"remote"`
  replaces them. An interactive session asks instead, offering to keep,
  replace or cancel.

- `version`
  ([`projr_source()`](https://satvilab.github.io/projr/reference/projr_source.md),
  [`projr_restore_repo()`](https://satvilab.github.io/projr/reference/projr_restore_repo.md),
  [`projr_restore_repo_wd()`](https://satvilab.github.io/projr/reference/projr_restore_repo.md))
  – `"latest"`, a major/minor/exact build version (`"1"`, `"1.2"`,
  `"1.2.3"`), or `"current"` to restore the checkout’s recorded build
  (as
  [`projr_restore()`](https://satvilab.github.io/projr/reference/projr_restore.md)
  does).

- `cue`, `strategy` and `inspect`
  ([`projr_source()`](https://satvilab.github.io/projr/reference/projr_source.md))
  – override the `get` settings described in
  [`vignette("configuration")`](https://satvilab.github.io/projr/articles/configuration.md).

- `repo` (restore_repo functions only) – GitHub repository in
  `"owner/repo"` or `"repo"` format.

- `path` (projr_restore_repo only) – where to clone. `NULL` creates a
  subdirectory; `"."` clones into the current directory.

## Authentication

projr 0.6.1 used `httr` for GitHub downloads without installing it. If
you restore an older renv project pinned to projr 0.6.1 and see a
missing-`httr` error, run `renv::install("httr")` in that project, then
retry the download.

For private GitHub artifacts, use a credential with access to the
project. Run
[`projr_instr_auth_github()`](https://satvilab.github.io/projr/reference/instr_auth.md)
for instructions. A local destination needs read access to the folder.

## Configuring remotes

To publish files for other readers, define a named archive under
`remotes` and select its labels under `build`, as shown in the
[configuration
reference](https://satvilab.github.io/projr/articles/configuration.html#saving-artifacts).
A registered archive remains readable when it is absent from the current
build settings.

For an existing configuration that keeps the address and publishing
settings together under `build`, use
[`projr_yml_dest_add_github()`](https://satvilab.github.io/projr/reference/projr_yml_dest_add_github.md)
or
[`projr_yml_dest_add_local()`](https://satvilab.github.io/projr/reference/projr_yml_dest_add.md)
to configure destinations in `_projr.yml`:

``` r

# Archive raw data to GitHub releases
projr_yml_dest_add_github(
  title = "raw-data-@version",
  content = "raw-data",
  send_cue = "if-change"
)

# Archive to a local directory
projr_yml_dest_add_local(
  title = "backup",
  content = "raw-data",
  path = "/mnt/shared/project-data"
)
```

Add restoration instructions to your project README so collaborators
know what to run:

``` markdown
## Setup

1. Restore project: `projr::projr_restore_repo("owner/repo")`
2. Install dependencies: `renv::restore()`
3. Build project: `projr::projr_build_dev()`
```

## Examples

### New collaborator setup

``` r

# Clone and restore artifacts
projr_restore_repo("satvilab/my-study")

# Enter project, install dependencies, build
setwd("my-study")
renv::restore()
projr_build_dev()
```

### Selective restoration in an existing project

``` r

# Restore only raw data (skip cache, output, etc.)
projr_source(label = "raw-data")

# Regenerate everything else
projr_build_dev()
```

### Keeping inputs in sync before each build

List the remotes that supply raw inputs under `build.source` in
`_projr.yml`. Each build then fetches them before any hook or script
runs.

``` yaml
build:
  source:
    backup:
      cue: if-change
```

The default `cue: if-empty` leaves a populated folder alone. For a file
group it keeps existing files, including edits, and fetches missing
members. With `if-empty` or `never`, a build warns and continues if a
retained input was last fetched from another source or outside the
requested version range. A fetch that would overwrite a local edit stops
by default. Resolve it outside the build with one of these calls.

``` r

projr_source(label = "raw-data", conflict = "remote") # take the remote copy
projr_source(label = "raw-data", conflict = "local")  # keep your edits
```

Production builds record each fetched label’s remote, version and
snapshot. Read them with `projr_buildlog()$raw_sources`.

### Falling back between remotes

``` r

# Try GitHub first, fall back to local
result <- tryCatch(
  projr_source(remote = "github:archive"),
  error = function(e) FALSE
)

if (!result) {
  projr_source(remote = "local:backup")
}
```

## Notes

- [`projr_source()`](https://satvilab.github.io/projr/reference/projr_source.md)
  selects the latest completed build by default. Use
  [`projr_restore()`](https://satvilab.github.io/projr/reference/projr_restore.md)
  for the verified inputs of this checkout’s build.

- [`projr_source()`](https://satvilab.github.io/projr/reference/projr_source.md)
  checks every selected label before changing any files.

- For debug output, set `Sys.setenv(PROJR_OUTPUT_LEVEL = "debug")`
  before restoring.

## See also

- [`?projr_restore`](https://satvilab.github.io/projr/reference/projr_restore.md)
  – full function documentation
- [`vignette("send-to-remotes")`](https://satvilab.github.io/projr/articles/send-to-remotes.md)
  – configuring remotes for archiving
- [`vignette("environment")`](https://satvilab.github.io/projr/articles/environment.md)
  – environment variables including `GITHUB_PAT`
