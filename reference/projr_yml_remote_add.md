# Register a remote

Register a local directory, GitHub release, S3-compatible bucket or
Hugging Face Hub repository under `remotes.<type>.<title>` in
`_projr.yml`, without selecting it for builds. A registered remote can
be read from
([`projr_get()`](https://satvilab.github.io/projr/reference/projr_get.md),
[`projr_restore()`](https://satvilab.github.io/projr/reference/projr_restore.md),
[`projr_source()`](https://satvilab.github.io/projr/reference/projr_source.md)),
and selected for publishing with
[`projr_yml_dest_add()`](https://satvilab.github.io/projr/reference/projr_yml_select_remote.md)
or as a source of raw inputs with
[`projr_yml_source_add()`](https://satvilab.github.io/projr/reference/projr_yml_select_remote.md).

In an interactive session, these ask whether to also publish to the new
remote in production builds. Set `dest` to choose without being asked.

## Usage

``` r
projr_yml_remote_add_local(
  title,
  path,
  structure = NULL,
  path_append_label = NULL,
  content = NULL,
  send_cue = NULL,
  send_strategy = NULL,
  send_inspect = NULL,
  overwrite = FALSE,
  dest = NULL,
  profile = "default"
)

projr_yml_remote_add_github(
  title,
  repo = NULL,
  tag = NULL,
  branch = NULL,
  token = NULL,
  prefix = NULL,
  structure = NULL,
  content = NULL,
  send_cue = NULL,
  send_strategy = NULL,
  send_inspect = NULL,
  overwrite = FALSE,
  dest = NULL,
  profile = "default"
)

projr_yml_remote_add_s3(
  title,
  bucket,
  prefix = NULL,
  endpoint = NULL,
  region = NULL,
  aws_profile = NULL,
  path_style = NULL,
  structure = NULL,
  path_append_label = NULL,
  content = NULL,
  send_cue = NULL,
  send_strategy = NULL,
  send_inspect = NULL,
  overwrite = FALSE,
  dest = NULL,
  profile = "default"
)

projr_yml_remote_add_hf(
  title,
  repo,
  repo_type = NULL,
  revision = NULL,
  prefix = NULL,
  token = NULL,
  structure = NULL,
  path_append_label = NULL,
  content = NULL,
  send_cue = NULL,
  send_strategy = NULL,
  send_inspect = NULL,
  overwrite = FALSE,
  dest = NULL,
  profile = "default"
)
```

## Arguments

- title:

  character. Name of the remote under `remotes.<type>`.

- path:

  character. Local directory, absolute or relative to the project root.

- structure:

  "archive" (default), "latest", or "cas" for a content-addressed tree
  archive.

- path_append_label:

  logical or NULL. Whether each label gets its own directory. Default
  (NULL) is TRUE.

- content:

  character vector or NULL. Labels or wildcard patterns (`*` and `?`)
  for what the remote already holds (`remotes.<type>.<title>.content`).
  This does not select it for publishing.

- send_cue, send_strategy, send_inspect:

  Default send settings for this remote (`remotes.<type>.<title>.send`).
  See
  [`projr_yml_dest_add()`](https://satvilab.github.io/projr/reference/projr_yml_select_remote.md).

- overwrite:

  logical. Whether to replace a remote already registered with this
  title. Default is FALSE.

- dest:

  logical or NULL. Whether to also select the remote under `build.dest`.
  NULL asks in an interactive session and otherwise does not.

- profile:

  character. projr profile to write to. "default" writes to
  `_projr.yml`.

- repo:

  character or NULL. For GitHub, the repository (`owner/repo`); defaults
  to the project's own repository. For Hugging Face (required), the Hub
  repository or bucket (`namespace/name`), which must already exist.

- tag:

  character or NULL. GitHub release tag; defaults to `title`.

- branch:

  character or NULL. Branch a new release tag targets.

- token:

  character or NULL. The name of the token this remote uses, never the
  token itself, so `_projr.yml` can be shared: each person stores their
  own token under the same name. The name is upper-cased, with other
  characters as `_`, in the environment variables below.

  - GitHub: `GITHUB_PAT_<NAME>`, else git's credential store entry for
    `https://<name>@github.com` (saved by
    [`projr_init_github()`](https://satvilab.github.io/projr/reference/projr_init.md)),
    else the usual lookup (`GITHUB_PAT`, gh, git's credential store,
    `GH_TOKEN`, `GITHUB_TOKEN`).

  - Hugging Face: `HF_TOKEN_<NAME>`, else the token stored under that
    name by
    [`projr_init_hf()`](https://satvilab.github.io/projr/reference/projr_init_hf.md)
    or `hf auth login`, else `HF_TOKEN` and the active login.

  Start the name with a letter or digit. The remaining characters can be
  letters, digits, periods, underscores or hyphens. Default (NULL) uses
  the usual lookup directly.

- prefix:

  character or NULL. Key prefix in the bucket, or path prefix in the
  Hugging Face repository or bucket; the root by default. For GitHub,
  the start of every asset name (`<prefix>-output-v1.2.3.zip`), so
  several projects can share one release; none by default.

- bucket:

  character. S3 bucket, which must already exist.

- endpoint:

  character or NULL. HTTPS URL of an S3-compatible service, such as
  `https://<namespace>.s3.hf.co`. Omit for AWS. HTTP is supported for a
  local emulator on `localhost`, `127.0.0.1` or `[::1]`. Supply
  credentials separately and omit query strings and fragments.

- region:

  character or NULL. Defaults to `us-east-1`.

- aws_profile:

  character or NULL. Profile in your AWS credentials file. Credentials
  are never written to `_projr.yml`.

- path_style:

  logical or NULL. TRUE puts the bucket in the URL path. NULL uses path
  style with an explicit `endpoint` and the SDK default otherwise. FALSE
  requests a bucket hostname where supported. Custom endpoints require
  HTTPS, a compatible bucket name and a version of `paws.storage` that
  supports `s3_virtual_address` for bucket hostnames.

- repo_type:

  "dataset", "model" or "bucket". Hugging Face storage type. Default
  (NULL) is "dataset".

- revision:

  character or NULL. Hugging Face branch to publish to and read from.
  Default (NULL) is "main" for repositories. Omit for buckets.

## Value

Invisibly returns `TRUE`.

## Examples

``` r
# A minimal project in the temporary directory
dir <- file.path(tempdir(), "projr-example-remote-add")
dir.create(dir)
old_wd <- setwd(dir)
writeLines(
  c(
    "directories:",
    "  output:",
    "    path: _output"
  ),
  "_projr.yml"
)

# Register remotes; none is published to until selected with
# projr_yml_dest_add()
projr_yml_remote_add_local("archive", path = "_archive")
#> ℹ Registered local remote 'archive'. To publish to it, run projr_yml_dest_add("archive").
projr_yml_remote_add_github("reports", repo = "owner/analysis", tag = "archive")
#> ℹ Registered github remote 'reports'. To publish to it, run projr_yml_dest_add("reports").
projr_yml_remote_add_s3("bucket", bucket = "my-bucket", prefix = "study")
#> ℹ Registered s3 remote 'bucket'. To publish to it, run projr_yml_dest_add("bucket").
projr_yml_remote_add_hf("hub", repo = "owner/data")
#> ℹ Registered hf remote 'hub'. To publish to it, run projr_yml_dest_add("hub").
names(projr_yml_get()$remotes)
#> [1] "local"  "github" "s3"     "hf"    
setwd(old_wd)
unlink(dir, recursive = TRUE)
```
