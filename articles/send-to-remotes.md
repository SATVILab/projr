# Sending to Remotes

projr can automatically send artifacts to remote destinations during
production builds
([`projr_build_patch()`](https://satvilab.github.io/projr/reference/projr_build.md),
[`projr_build_minor()`](https://satvilab.github.io/projr/reference/projr_build.md),
[`projr_build_major()`](https://satvilab.github.io/projr/reference/projr_build.md)).
Development builds
([`projr_build_dev()`](https://satvilab.github.io/projr/reference/projr_build_dev.md))
never upload to remotes.

Supported remote types:

- GitHub Releases in the analysis repository or a specified destination
  repository
- Local directories – local, network-mounted, or cloud-synced folders
- S3-compatible object storage – AWS S3, Hugging Face Storage Buckets,
  Cloudflare R2, Backblaze B2, MinIO and others
- Hugging Face Hub dataset and model repositories

Archive directories by their configured labels, such as `raw-data`,
`output`, or `docs`. GitHub supplies its own source-code download for
the commit at the release tag.

For `latest` and `archive` destinations, keep hashing enabled for each
selected directory. To publish a cache, select its label explicitly and
set `directories.cache.hash: true`. A missing manifest stops the build.
A recorded empty directory can replace a populated one. CAS destinations
use their own content hashes.

Build steps should leave recorded inputs unchanged. When publishing
without a Git push, projr stages the files needed for each ordinary
transfer under the build staging directory and checks their hashes
before sending them. For GitHub and Zenodo destinations with splitting
enabled, projr checks the selected files against the manifest and
verifies the ZIP contents or binary parts directly. This avoids a second
full copy even when a single ZIP fits. Other destinations receiving the
same label still stage their own uploads.

Put the address of a named archive under `remotes` and select it under
`build.dest`. This example publishes documents to a GitHub release named
`reports` in the analysis repository.

``` yaml
remotes:
  github:
    reports: {}
build:
  dest:
    reports:
      content: [docs]
```

To pause uploads, remove `reports` from `build.dest`. Readers can still
get previously published reports with
`projr_get_github(remote = "reports", label = "docs")` from a project
where that name is registered. See the [configuration
reference](https://satvilab.github.io/projr/articles/configuration.html#saving-artifacts)
for local archives, separate GitHub repositories, and the all-label
selection. The `projr_yml_dest_add_*()` helpers below write both the
`remotes` entry and the `build.dest` selection. To register a remote
without publishing to it, use
[`projr_yml_remote_add_local()`](https://satvilab.github.io/projr/reference/projr_yml_remote_add.md),
[`projr_yml_remote_add_github()`](https://satvilab.github.io/projr/reference/projr_yml_remote_add.md),
[`projr_yml_remote_add_s3()`](https://satvilab.github.io/projr/reference/projr_yml_remote_add.md)
or
[`projr_yml_remote_add_hf()`](https://satvilab.github.io/projr/reference/projr_yml_remote_add.md);
select it later with
[`projr_yml_dest_add()`](https://satvilab.github.io/projr/reference/projr_yml_select_remote.md),
or as a source of raw inputs with
[`projr_yml_source_add()`](https://satvilab.github.io/projr/reference/projr_yml_select_remote.md).

## GitHub Destinations

Configure a GitHub remote for the checkout and a credential with write
access to releases in the destination repository. Run
[`projr_instr_auth_github()`](https://satvilab.github.io/projr/reference/instr_auth.md)
for setup.

``` r

# Add a GitHub release for raw data
projr_yml_dest_add_github(
  title = "raw-data-@version",
  content = "raw-data"
)

# Add a GitHub release for outputs
projr_yml_dest_add_github(
  title = "output-@version",
  content = "output"
)
```

YAML equivalent:

``` yaml
remotes:
  github:
    "raw-data-@version": {}
    "output-@version": {}
build:
  dest:
    "raw-data-@version":
      content: [raw-data]
    "output-@version":
      content: [output]
```

Parameters:

- `title` names the archive under `remotes.github` and sets both the
  release name and the Git tag. For version 1.2.3, `"archive-@version"`
  produces `archive-v1.2.3`. The literal `"archive"` shares one release
  across versions.
- `branch` optionally sets the branch in the GitHub repository whose
  commit a newly created release should target. Use `branch: "@branch"`
  for the current checkout’s branch. A missing branch or a conflicting
  existing Git tag stops release creation.
- `content` – directory label to archive (for example, `raw-data` or
  `output`).
- `token` optionally names the token this remote uses (see below).
- `prefix` optionally starts every asset name, so several projects can
  share one release: with `prefix: team-a`, the release holds
  `team-a-output-v1.2.3.zip` and `team-a-projr.zip`. Each project sees
  only its own assets. Give every project sharing a release its own
  prefix. Readers find the prefix by themselves when the release holds
  one project; otherwise set it on the remote. A CAS remote cannot use a
  prefix.

### Tokens for GitHub remotes

By default every GitHub remote uses your usual GitHub token:
`GITHUB_PAT`, then the gh package’s token, then the one in git’s
credential store, then `GH_TOKEN` and `GITHUB_TOKEN`. To publish one
remote under a different account, such as a lab organisation’s bot, give
it a `token` name in `_projr.yml`. GitHub, Hugging Face and Zenodo token
names start with an ASCII letter or digit and can also contain periods,
underscores or hyphens.

``` yaml
remotes:
  github:
    lab-archive:
      repo: my-lab/study-archive
      tag: archive
      token: lab-bot
```

For a remote with `token: lab-bot`, projr uses the first of:

1.  the environment variable `GITHUB_PAT_LAB_BOT` (the name in upper
    case, with other characters as `_`), for example a CI secret;
2.  the token in git’s credential store for
    `https://lab-bot@github.com`;
3.  your usual GitHub token.

Each person stores their own token under the same name, so the
configuration can be shared.
[`projr_init_github()`](https://satvilab.github.io/projr/reference/projr_init.md)
does this: it asks for a missing token without showing it, checks it
with GitHub, stores it in git’s credential store (where git and other
tools find it too) and reports whether it can push to the remote’s
repository. To store one yourself, run
`gitcreds::gitcreds_set("https://lab-bot@github.com")`.

## Local Destinations

Choose a writable local or mounted folder. Relative paths resolve from
the project root.

``` r

# Archive to local directory
projr_yml_dest_add_local(
  title = "local-backup",
  content = "output",
  path = "~/project-archive/output"
)

# Archive to network drive
projr_yml_dest_add_local(
  title = "network-backup",
  content = "raw-data",
  path = "/mnt/shared/projects/my-project/data"
)
```

YAML equivalent:

``` yaml
remotes:
  local:
    local-backup:
      path: "~/project-archive/output"
build:
  dest:
    local-backup:
      content: [output]
```

Parameters:

- `title` – name of the archive under `remotes.local`.
- `content` – directory label to archive.
- `path` – destination directory (absolute or project-relative).

In YAML, `path-append-label: false` omits the label directory. An
archive then stores files under `<path>/v1.2.3/`, while a latest
destination stores them directly under `<path>/`. Both keep their
directory histories in `<path>/manifests/`. A latest destination with
this layout reserves the top-level names `manifests`, `manifest.csv`,
`VERSION`, `VERSION-history.csv`, `BUILD-history.csv` and `CHANGELOG.md`
for release metadata. Files in subdirectories can use those names. For
this latest layout, the destination’s `VERSION` and matching manifest
record an empty build. When all archived files go missing after a
populated build, `projr_source(conflict = "remote")` leaves the local
files in place.

Local destination names and paths and GitHub release names accept
`@branch`, `@version`, and `@uuid`. For example,
`archives/@branch/@version-@uuid` keeps a separate local archive for
each build. Find the concrete title and destination in
`projr_buildlog(version = "1.2.3")$destinations`. Use
`projr_restore(version = "1.2.3")` in a checkout to restore the inputs
from a build published with `archive_github = TRUE`. To copy published
directories elsewhere, use
[`projr_get_local()`](https://satvilab.github.io/projr/reference/projr_get.md)
or
[`projr_get_github()`](https://satvilab.github.io/projr/reference/projr_get.md)
with `version` and `out`. The [restore
guide](https://satvilab.github.io/projr/articles/restore-artifacts.md)
covers both workflows.

### Retire builds from a local archive

Since projr 0.23.0,
[`projr_remote_prune()`](https://satvilab.github.io/projr/reference/projr_remote_prune.md)
can retire older builds from a registered local archive with modern
publication records, a fixed path, `structure: archive` and
`path-append-label: true` (the default). Builds must have three-part
versions such as `1.2.3`. From the project checkout, preview the effect
of keeping the three newest published builds.

``` r

plan <- projr_remote_prune("local:local-backup", keep_last = 3L)
plan$retiring
plan$removals
plan$protected
plan$skipped
```

To keep specific versions, use `keep = c("1.2.3", "1.2.5")` in place of
`keep_last` and include the archive’s current build in the list. Projr
protects payloads that retained builds still need, including inherited
directories. Review the plan before passing its token with the same
selection. A confirmed prune records the retirement and deletes the
listed, verified payloads.

``` r

projr_remote_prune("local:local-backup", keep_last = 3L, confirm = plan$token)
```

Use projr 0.23.0 or later for online reads and writes to a pruned
archive. A verified offline cache or another archive can still supply a
build it retained. If a confirmed prune is interrupted, keep the claim
and journal together and run
`projr_remote_prune("local:local-backup", resume = TRUE)` from the
original host after the first process exits. See the
[`projr_remote_prune()`
reference](https://satvilab.github.io/projr/reference/projr_remote_prune.md)
for recovery details.

## Zenodo destinations

A Zenodo remote with `concept` or `draft` can receive builds. projr only
uploads to an unpublished draft. Publish it on Zenodo’s website when you
are ready: several builds, or several projects, can add to the draft
first.

``` yaml
remotes:
  zenodo:
    deposit:
      concept: 1234567 # add to the concept's new-version draft
      # draft: 7654321 # or to an existing unpublished deposition
      prefix: SATVILab-tb # default: the project's GitHub owner-repo
build:
  dest:
    deposit:
      content: [raw-data, output]
      split: {max-size: 5GB}
```

With `concept`, projr uses the concept’s open new-version draft,
creating it when needed. A Zenodo draft holds files the way a GitHub
release holds assets: each project’s files start with its prefix
(`SATVILab-tb-output-v1.2.3.zip`) and its metadata is in
`SATVILab-tb-projr.zip`, so projects sharing a record keep separate
histories. `split` works as for GitHub. Selecting `code` or `package`
uploads a tarball of the build commit or the R source package
(`SATVILab-tb-code-v1.2.3.zip`), so the record holds the code that
produced its outputs; unlike a GitHub release, no matching Git tag is
needed. Set `ZENODO_TOKEN`, or `token: <name>` and
`ZENODO_TOKEN_<NAME>`. `PROJR_ZENODO_API` selects another Zenodo
instance, such as the sandbox. Once published,
[`projr_restore()`](https://satvilab.github.io/projr/reference/projr_restore.md)
in the checkout reads the latest published record of the concept.

Before sending anything to a Zenodo draft, projr checks that the build
fits the record’s quota: the labels it will upload (estimated from their
uncompressed files; a label unchanged since its last upload adds
nothing), the metadata and the lock, against the space and file count
left in the draft. Zenodo does not report a record’s quota, so projr
assumes Zenodo’s defaults of 50 GB and 100 files. If Zenodo has raised a
record’s quota, set `PROJR_ZENODO_QUOTA` (such as `"200GB"`) and
`PROJR_ZENODO_MAX_FILES`.

As for other destinations, the build stops if the Zenodo archive holds a
newer version than the local build. Zenodo cannot claim a draft
atomically, so avoid building into one draft from two places at the same
time. projr does not set the record’s metadata: fill in the title,
creators and licence on Zenodo when publishing.

## S3-compatible destinations

An `s3` remote stores files as objects in a bucket, with the same layout
as a local destination: `<prefix>/<label>/v1.2.3/...` for an archive and
`<prefix>/<label>/...` for latest, with `VERSION`, the directory
histories and the publication records at the prefix root. Files are
stored individually, not zipped. Install the optional `paws.storage`
package. Publishing requires `paws.storage` 0.7.0 or later and an
endpoint that supports conditional uploads so projr can claim the
archive before writing. Projr uses AWS Signature Version 4 for presigned
URLs.

S3 file transfers use up to eight concurrent requests by default. Set
`PROJR_S3_CONCURRENCY` to adjust this limit. Concurrent transfers retry
individual requests on HTTP 429 and 5xx responses. Projr signs each
request when a connection is available and signs it again on retry.
Large uploads use multipart transfers. With libcurl older than 8.4.0 and
a download size limit enabled, downloads run sequentially to enforce
that limit.

``` yaml
remotes:
  s3:
    archive:
      bucket: my-analysis
      prefix: study           # optional; the bucket root by default
      structure: archive
build:
  dest:
    archive:
      content: [raw-data, output]
```

| Field under `remotes.s3.<title>` | Meaning |
|----|----|
| `bucket` | Required. The bucket must already exist. |
| `prefix` | Key prefix for this destination; accepts `@branch`, `@version` and `@uuid`. |
| `endpoint` | HTTPS service URL for an S3-compatible provider. Omit for AWS. Local emulators can use HTTP on `localhost`, `127.0.0.1` or `[::1]`. |
| `region` | Defaults to `us-east-1`. |
| `aws-profile` | A named profile in your AWS credentials file (not a projr profile). |
| `path-style` | Use `true` to put the bucket in the URL path. By default projr uses path style with an explicit `endpoint` and the SDK default otherwise. |

If your provider uses `https://my-analysis.objects.example.org/file`,
set `endpoint: https://objects.example.org` and `path-style: false`.
This asks the SDK to put the bucket in the hostname. Custom endpoints
retain path style on HTTP loopback servers, with incompatible bucket
names such as names containing a period, or when
[`paws.storage::config()`](https://rdrr.io/pkg/paws.common/man/set_service_parameter.html)
lacks the `s3_virtual_address` option. For path style the same file
lives at `https://objects.example.org/my-analysis/file`.

Register it from R with
[`projr_yml_remote_add_s3()`](https://satvilab.github.io/projr/reference/projr_yml_remote_add.md),
then select it with
[`projr_yml_dest_add()`](https://satvilab.github.io/projr/reference/projr_yml_select_remote.md),
or do both at once with
[`projr_yml_dest_add_s3()`](https://satvilab.github.io/projr/reference/projr_yml_dest_add_s3.md):

``` r

projr_yml_remote_add_s3(
  "archive",
  bucket = "my-analysis",
  endpoint = "https://<namespace>.s3.hf.co",
  aws_profile = "hf"
)
projr_yml_dest_add("archive", content = c("raw-data", "output"))
```

For rollback, projr lists the prefix while holding the publication claim
and saves the previous bytes of objects it will replace or delete. Use
an endpoint with consistent object listings and give the publishing
credentials list and read access to the archive.

Credentials never go in `_projr.yml`. projr uses the standard AWS
mechanisms: `AWS_ACCESS_KEY_ID` and `AWS_SECRET_ACCESS_KEY` (for example
in `_environment.local`), or a profile in `~/.aws/credentials` named by
`aws-profile`.

A remote’s `aws-profile` always takes precedence over the `AWS_*`
environment variables, so one project can use different credentials for
different services, for example a Hugging Face profile for one remote
and the environment’s AWS keys for another:

``` ini
# ~/.aws/credentials
[hf]
aws_access_key_id = HFAK...
aws_secret_access_key = ...
```

For a Hugging Face Storage Bucket, use your namespace’s endpoint and S3
keys generated from a Hugging Face token (on the token’s menu in your
Access Tokens settings, choose **Generate S3 credentials**):

``` yaml
remotes:
  s3:
    archive:
      endpoint: https://<namespace>.s3.hf.co
      bucket: my-analysis
```

A publication claims the destination with `<prefix>/.projr/build.lock`,
created only if it does not already exist, so two builds cannot publish
there at once. After a crash, delete that object once no build is
running. S3 deletions are permanent; projr only removes objects under
the label and version it is updating.

## Hugging Face Hub repositories

An `hf` repository remote stores files in a Hugging Face dataset or
model repository, with the same layout as a local or S3 destination:
`<prefix>/<label>/v1.2.3/...` for an archive and `<prefix>/<label>/...`
for latest, with `VERSION`, the directory histories and the publication
records at the prefix root. Files are stored individually, not zipped,
and every publication is a set of Git commits, so the repository keeps
the full history.

``` yaml
remotes:
  hf:
    hub:
      repo: my-namespace/my-analysis-data
      prefix: study           # optional; the repository root by default
build:
  dest:
    hub:
      content: [raw-data, output]
```

| Field under `remotes.hf.<title>` | Meaning |
|----|----|
| `repo` | Required. `namespace/name` of the repository or bucket. |
| `repo-type` | `dataset` (default), `model` or `bucket`. |
| `revision` | Branch to publish to and read from. Defaults to `main`. Omit for buckets. |
| `prefix` | Path prefix in the repository or bucket; accepts `@branch`, `@version` and `@uuid`. |
| `token` | Name of the token this remote uses (never the token itself); see below. |

The quickest start is
[`projr_init_hf()`](https://satvilab.github.io/projr/reference/projr_init_hf.md).
It sets up the tools, registers the remote, stores a token and checks
that the token can write to the repository, offering to create the
repository if it does not exist:

``` r

projr_init_hf(repo = "my-namespace/my-analysis-data", title = "hub")
```

It asks only about what is missing, so run it again any time to check
every `hf` remote. To register remotes yourself, use
[`projr_yml_remote_add_hf()`](https://satvilab.github.io/projr/reference/projr_yml_remote_add.md)
and select one with
[`projr_yml_dest_add()`](https://satvilab.github.io/projr/reference/projr_yml_select_remote.md),
or do both at once with
[`projr_yml_dest_add_hf()`](https://satvilab.github.io/projr/reference/projr_yml_dest_add_hf.md).

### The Python tools

projr talks to the Hub through the official Python client,
`huggingface_hub` with its Xet storage backend. You do not need to
install Python for this. projr uses the first of:

1.  a Python that already has `huggingface_hub` (1.0 or later) and
    `hf_xet` (`PROJR_PYTHON`, else `python3`, else `python`);
2.  [uv](https://docs.astral.sh/uv/), which downloads a suitable Python
    and the packages into projr’s cache directory the first time and
    reuses them after that without touching any other Python on the
    computer. `projr_cache_clear("uv")` removes them.

If neither is available, a build offers to download uv into its own
cache directory during interactive preparation. The [build requirements
policy](https://satvilab.github.io/projr/articles/configuration.html#build-requirements)
controls installation in both build modes. You can also run
[`projr_uv_install()`](https://satvilab.github.io/projr/reference/projr_uv_install.md).

### Tokens

Tokens never go in `_projr.yml`. Instead, a remote’s `token` key names
the token it uses, so the configuration can be committed and shared:
each person stores their own token under the same name. For a remote
with `token: my-lab`, projr uses the first of:

1.  the environment variable `HF_TOKEN_MY_LAB` (the name in upper case,
    with other characters as `_`), for example a CI secret;
2.  the token stored as `my-lab` in `huggingface_hub`’s token store,
    which
    [`projr_init_hf()`](https://satvilab.github.io/projr/reference/projr_init_hf.md)
    (or `hf auth login`) writes and the `hf` command-line tool shares;
3.  `HF_TOKEN`, then the active `hf auth login`.

A remote without a `token` key goes straight to step 3. This lets one
project publish to repositories under different accounts or
organisations, each with its own token.
[`projr_init_hf()`](https://satvilab.github.io/projr/reference/projr_init_hf.md)
gives a new remote a token named after the repository’s namespace, asks
for the token without showing it, checks it with Hugging Face and stores
it; it does not change your active login.

Each dataset or model publication is a short sequence of commits, each
made on top of the previous one, so a commit by anyone else in between
stops projr:

1.  An opening commit adds `<prefix>/.projr/publish.json`, recording the
    version and labels being published.
2.  New and changed files go up in data commits of at most 500 files or
    2 GB each (set `PROJR_HF_COMMIT_FILES` and `PROJR_HF_COMMIT_BYTES`
    to change this).
3.  One closing commit removes obsolete files, writes the manifests,
    `VERSION` and publication records, and deletes `publish.json`.
4.  projr tags the closing commit `v<version>` (`<prefix>/v<version>`
    when a prefix is set). An existing tag for an archive version stops
    the publication before anything is committed.

`projr_get("hf", remote = ...)`,
[`projr_source()`](https://satvilab.github.io/projr/reference/projr_source.md)
and `projr_restore(destination = "hf:<title>")` read from the head of
`revision`, verify names and hashes against the manifest, and write
plain files: no links into the Hugging Face cache, and no cache folders.

While `publish.json` exists, the repository is being published or a
publication did not finish, so it may be partly updated. Builds and
readers refuse to use it. If a publication fails before any data commit,
projr removes `publish.json` again; after that, it stays. Once no
publication is running, check the repository, delete
`<prefix>/.projr/publish.json`, and publish again. Tags still point at
complete publications.

## Hugging Face Storage Buckets

Use `repo-type: bucket` for native Xet transfers to a Hugging Face
Storage Bucket. Supply a Hugging Face token through `HF_TOKEN`, a named
token, or `hf auth login`. An existing Python needs `huggingface_hub`
2.6.0 or later and `hf_xet`. The uv runner provisions these dependencies
automatically.

``` yaml
remotes:
  hf:
    storage:
      repo: my-namespace/my-storage-bucket
      repo-type: bucket
      prefix: study
build:
  dest:
    storage:
      content: [raw-data, output]
```

The `remotes` mapping can also live in `.projr/config/remotes.yml` with
`profile: remotes` in `_projr.yml`.

On a consuming project, register the same remote and set
`build.source: storage` to fetch its raw inputs, or run
`projr_restore(destination = "hf:storage")` to restore a recorded build.
Buckets support the `archive` and `latest` layouts, including the same
`VERSION`, manifest and history files. Files transfer in parallel
through the native bucket API and restores verify them against the
manifest.

Schedule one publisher for each set of overlapping bucket prefixes,
including parent and child prefixes. This applies to every client that
can write those keys, including clients using the S3 gateway. Keep reads
of an overlapping parent or child archive outside the publication
window. Each archive checks the marker at its own root. Use one
transport for reads and writes that can overlap in time. The native and
S3 transports use different publication markers. The native bucket API
applies batches non-transactionally and offers no exclusive create for
the publication marker. projr writes `<prefix>/.projr/publish.json`
before sending and removes it after updating `VERSION`. Native readers
check the marker and publication generation around listing and
transfers, and ask you to retry if either changes. If the interrupted
build was pushed to its Git upstream, run
[`projr_publish_retry()`](https://satvilab.github.io/projr/reference/projr_publish_retry.md)
from the publishing checkout with its saved receipt. Keep the receipt
and its staged files if you need to retry from a hosted runner. An
ephemeral runner may be discarded along with that state. If no receipt
exists, inspect the partial data and metadata before removing the marker
and publishing again.

## Customization Options

Both GitHub and local remotes accept the same optional parameters.
Defaults are shown first.

### structure

How versions are organized on the remote.

| Value | Behaviour |
|:---|:---|
| `"archive"` (default) | Keeps uploaded files under their build version. Unchanged files can be retrieved from a matching earlier upload. |
| `"latest"` | Overwrites the same location each build |
| `"cas"` | Keeps an immutable file once per content hash and stores a separate reference for each build. |

### Content-addressed archives

Choose `structure: cas` when versions share large files and you need
exact historical restores. Each file has a BLAKE3 identity. A directory
tree records filenames, child trees and empty directories. Each
completed snapshot associates a version and its selected labels with
their trees. Two builds can share the same tree while keeping separate
references. Editing one file adds its new bytes and the trees on its
path. Earlier versions remain available.

``` yaml
remotes:
  hf:
    surveys:
      repo: my-team/surveys
      prefix: study
      structure: cas
      manifest-style: tree
build:
  dest:
    surveys:
      content: [raw-data, output]
```

``` r

projr_get("hf", remote = "surveys", label = "raw-data",
          version = "1.2.0", out = "recovered")
```

Use the same settings under `remotes.local` with a `path`, or under
`remotes.s3` with a `bucket` and optional `prefix`. Give the store its
own path, prefix or release. Projr verifies the file contents before
installing a restore. A missing or corrupt object stops installation. A
published snapshot covers the complete selected directories, including
empty directories. Version-based reads select completed builds. After an
interrupted publication, an exact snapshot ID can still retrieve a fully
verified tree for recovery. Use the default sending options or
`sync-purge`. Symlinks, special files and names that collide on another
supported platform cause publication to stop.

With the default `manifest: remote`, the store holds file objects, tree
metadata and snapshot records. A local archive can use
`manifest: project` to keep full tree metadata in the checkout or
`manifest: both` for an additional copy. Preserve the checkout when it
holds the only metadata copy. Local CAS stores and checkout references
require a filesystem that supports hard links so concurrent writers can
install a complete object without overwriting another writer’s file.
Projr also saves a small reference under `.projr/remotes/`. In local and
object-store CAS archives, projr’s publication histories and changelog
live under `.projr/publication/`.

Local tree stores use projcli’s tree-v1 format. On Hugging Face and S3,
the same objects are separate repository files or bucket keys. Hugging
Face readers pin one commit, and the closing publication commit makes
the new snapshot visible. On GitHub Releases, the shared projcli format
uses a complete, immutable store ZIP per publication and a trusted
locator in the checkout. GitHub CAS consequently transfers the whole
ZIP; choose Hugging Face or S3 when transferring only changed objects
matters. Changes to the GitHub CAS archive require the optional `zip`
package (3.0.0 or later), as do reads.

### send_cue

When to create a new version on the remote.

| Value | Behaviour |
|:---|:---|
| `"if-change"` (default) | Upload only when content changed since last version |
| `"always"` | Upload every build, even if unchanged |

### send_strategy

How files are transferred.

| Value | Behaviour |
|:---|:---|
| `"sync-diff"` (default) | Upload changed/new files, remove deleted files |
| `"sync-purge"` | Replace the files for the selected label at the destination |
| `"upload-all"` | Upload all files (may overwrite) |
| `"upload-missing"` | Upload only files not present on remote |

Use `"sync-diff"` for efficiency. Use `"sync-purge"` to guarantee no
stale files. Avoid `"upload-missing"` if you delete files locally.

### send_inspect

How projr determines what already exists on the remote.

| Value | Behaviour |
|:---|:---|
| `"manifest"` (default) | Read the remote manifest (fast) |
| `"file"` | Download and hash actual remote files (slower, always accurate) |
| `"none"` | Treat remote as empty (forces full upload) |

Local archives keep their history in `manifests/`. A GitHub Release
keeps projr’s metadata in one `projr.zip` asset: the directory histories
(`manifest.zip`), `VERSION.zip`, `CHANGELOG.zip`, `VERSION-history.csv`
and `BUILD-history.csv`. Each publication replaces it once. Releases
written by earlier projr versions, with those files as separate assets,
still work; the first publication moves them into `projr.zip`. projr
claims `projr-manifest.lock` on the release before sending the first
selected directory and holds it while updating the publication history.
If a second upload encounters the lock, retry it after the first upload
finishes. If the first process was terminated, follow the [archive
recovery
steps](https://satvilab.github.io/projr/articles/collaboration.md) from
the publishing checkout.

### split

By default, a GitHub release holds each label as one ZIP. Use `split` to
limit the size of each uploaded payload part, its file count, or both.
Whole files travel in numbered ZIPs named `<archive>-partNNofMM.zip`,
such as `output-v1.2.3-part01of03.zip`:

``` yaml
remotes:
  github:
    archive: {}
build:
  dest:
    archive:
      content: [docs, raw-data, output]
      split:
        max-size: 1.9GB # every label
        output: {max-files: 500, mode: even}
        raw-data: false # never split
```

Settings apply to every label sent to the remote. A label key overrides
them for that label, and `false` turns splitting off for it.
`mode: fixed` (the default) fills each part up to the limits.
`mode: even` balances the parts. The size calculation allows for ZIP
headers as well as uncompressed file sizes. The limit applies to the
label’s payload, separately from the release metadata in `projr.zip`.

If a file would exceed `max-size` on its own, projr sends its bytes in
numbered `.bin` parts followed by its original path in `.path` parts.
With splitting enabled, projr also uses this format for relative paths
of 256 UTF-8 bytes or more because R can fail to locate those ZIP
members. Archive names ending in `-partNNofMM.zip` are reserved for
numbered parts, even when splitting is off. Generated part names must
fit in 255 UTF-8 bytes, including any release prefix, part number and
checksum.

You can include a large file in a managed directory or select it
directly. This example archives a single RAR file at the project root.

``` yaml
remotes:
  github:
    archive: {}
files:
  raw:
    paths: [survey.rar]
build:
  dest:
    archive:
      content: [files-raw]
      split: {max-size: 1.9GB}
```

Keep every part on the release. Run `projr_restore("files-raw")` in the
checkout to recover `survey.rar`. projr joins the bytes in order and
checks the path and file checksum before verifying the restored files
against the manifest. No reader settings or manual unpacking are needed.
For a label larger than the default 20 GB download and unpacking limit,
raise `PROJR_MAX_DOWNLOAD_SIZE` before restoring.

You can also set `split` under `remotes.github.<title>.send`. Zenodo
drafts support the same option. A label cannot be named `max-size`,
`max-files` or `mode`.

## Publishing to the same archive from several titles

Titles selected in the same build can publish disjoint labels to one
local path, GitHub release and asset prefix, S3 bucket prefix, or
Hugging Face repository revision and prefix. Each title keeps its send
settings. projr uses the first selected title’s connection to hold one
publication claim for the shared archive. It updates the manifest,
changelog, histories and `VERSION` only after all contributing titles
send. Use the same archive structure and separate label paths. Different
GitHub asset prefixes keep independent metadata bundles on the same
release.

If a publisher is killed while updating a local, GitHub or S3 archive,
keep the original checkout and archive claim for recovery. See
[Collaborating on a projr
project](https://satvilab.github.io/projr/articles/collaboration.md) for
the recovery steps.

## Complete Configuration Examples

### Comprehensive GitHub setup

``` r

# Raw data: reuse the earlier upload on the same release when unchanged
projr_yml_dest_add_github(
  title = "raw-data",
  content = "raw-data",
  structure = "archive",
  send_cue = "if-change",
  send_strategy = "sync-diff",
  send_inspect = "manifest"
)

# Output: archive every version
projr_yml_dest_add_github(
  title = "output-@version",
  content = "output",
  structure = "archive",
  send_cue = "always",
  send_strategy = "sync-diff",
  send_inspect = "manifest"
)

# Docs: overwrite with latest
projr_yml_dest_add_github(
  title = "docs-latest",
  content = "docs",
  structure = "latest",
  send_cue = "always",
  send_strategy = "sync-purge",
  send_inspect = "none"
)
```

### Local archive setup

``` r

# Raw data to local archive
projr_yml_dest_add_local(
  title = "raw-data-archive",
  content = "raw-data",
  path = "~/research-archive/my-project/raw-data",
  structure = "archive",
  send_cue = "if-change",
  send_strategy = "sync-diff",
  send_inspect = "manifest"
)

# Output to network drive
projr_yml_dest_add_local(
  title = "output-network",
  content = "output",
  path = "/mnt/shared/project/output",
  structure = "latest",
  send_cue = "always",
  send_strategy = "sync-purge",
  send_inspect = "none"
)
```

### Multiple remotes

projr uploads to every archive selected under `build.dest` during each
production build.

``` r

# GitHub for public sharing
projr_yml_dest_add_github(
  title = "output-@version",
  content = "output",
  structure = "archive"
)

# Local for quick backup
projr_yml_dest_add_local(
  title = "output-local",
  content = "output",
  path = "~/backup/output",
  structure = "archive"
)

# Network for team access
projr_yml_dest_add_local(
  title = "output-network",
  content = "output",
  path = "/mnt/shared/output",
  structure = "latest"
)
```

## Build Workflow

Production builds publish to the archives selected under `build.dest`
and to any one-off archive requested in the call.

``` r

projr_build_dev()   # does NOT upload to remotes
projr_build_patch() # uploads (0.1.0 -> 0.1.1)
projr_build_minor() # uploads (0.1.0 -> 0.2.0)
projr_build_major() # uploads (0.1.0 -> 1.0.0)
```

With remotes configured, a production build runs in this order.

1.  Check destination versions, fetch `build.source` inputs, run
    pre-build hooks, commit if configured and bump the version.
2.  With `clear-output: pre`, clear final outputs. Hash inputs, run
    scripts and render documents in the selected order, then run
    post-output hooks.
3.  With `clear-output: post`, remove unchanged files left over from
    before execution. Move staged results into place, hash outputs and
    update the manifest.
4.  Commit and push if configured.
5.  Upload to remotes, creating any GitHub release at this point, and
    record each publication.
6.  Run post-build hooks.

The default `clear-output: never` skips both clearing steps. Before
opting in, move any inputs you need to keep outside the directories you
clear.

Each destination keeps `VERSION-history.csv`, `BUILD-history.csv` and a
readable `VERSION` generated from them. Open `VERSION` to see which
directory versions each recent build published there, how projr checked
each copy, and which commit and branch produced it. See
[`vignette("dest-send-workflow")`](https://satvilab.github.io/projr/articles/dest-send-workflow.md)
for the details. A build stops before rendering if two remotes would
publish the same directory to the same release or path.

Check and validate your configuration:

``` r

projr_yml_get()$remotes
projr_yml_check()
```

If a destination has no new files, check its configured labels and
whether they changed during a production build. For GitHub, also check
release write access.

## Best Practices

- Use a literal tag such as `archive` to keep several builds in one
  GitHub release. Use `raw-data-@version` when each build needs its own
  release.
- Archive `raw-data` separately from `output`.
- Start with the defaults: `structure = "archive"`,
  `send_strategy = "sync-diff"`, `send_cue = "if-change"`,
  `send_inspect = "manifest"`.
- Use `send_cue = "if-change"` for large, rarely-changing datasets.
- For local remotes, prefer absolute paths (`~/archive/`,
  `/mnt/shared/`).
- Store tokens in `_environment.local` only – never commit secrets.
- Test configuration with
  [`projr_build_dev()`](https://satvilab.github.io/projr/reference/projr_build_dev.md)
  first (no uploads).
- For slow uploads, switch to `"sync-diff"` + `"manifest"` inspection.

## Quick Reference

``` r

# Minimal GitHub remote
projr_yml_dest_add_github(
  title = "output-@version",
  content = "output"
)

# Minimal local remote
projr_yml_dest_add_local(
  title = "output-backup",
  content = "output",
  path = "~/archive/output"
)

# Run production build
projr_build_patch()
```

Recommended defaults:

| Parameter       | Default       | Purpose                   |
|:----------------|:--------------|:--------------------------|
| `structure`     | `"archive"`   | Version tracking          |
| `send_cue`      | `"if-change"` | Skip unchanged content    |
| `send_strategy` | `"sync-diff"` | Transfer only differences |
| `send_inspect`  | `"manifest"`  | Fast remote inspection    |

## See Also

- [`?projr_yml_dest_add_github`](https://satvilab.github.io/projr/reference/projr_yml_dest_add_github.md)
  – GitHub remote documentation
- [`?projr_yml_dest_add_local`](https://satvilab.github.io/projr/reference/projr_yml_dest_add.md)
  – Local remote documentation
- [`vignette("dest-send-workflow")`](https://satvilab.github.io/projr/articles/dest-send-workflow.md)
  – Internal workflow for sending to destinations (with diagrams)
- [`vignette("restore-artifacts")`](https://satvilab.github.io/projr/articles/restore-artifacts.md)
  – Restoring archived artifacts
- [`vignette("environment")`](https://satvilab.github.io/projr/articles/environment.md)
  – Environment variables including `GITHUB_PAT`
