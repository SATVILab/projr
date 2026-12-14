# Add an S3-compatible bucket as a destination

Register an S3-compatible bucket (AWS S3, Hugging Face Storage Buckets,
Cloudflare R2, MinIO and others) as an archive and select it for
production builds. The address is written under `remotes.s3.<title>`,
and the selection, with its `content`, under `build.dest`. To register
without selecting, use
[`projr_yml_remote_add_s3()`](https://satvilab.github.io/projr/reference/projr_yml_remote_add.md).

## Usage

``` r
projr_yml_dest_add_s3(
  title,
  content,
  bucket,
  prefix = NULL,
  endpoint = NULL,
  region = NULL,
  aws_profile = NULL,
  path_style = NULL,
  structure = NULL,
  path_append_label = NULL,
  overwrite = TRUE,
  send_cue = NULL,
  send_strategy = NULL,
  send_inspect = NULL,
  profile = "default"
)
```

## Arguments

- title:

  character. Name of the remote under `remotes.<type>`.

- content:

  character vector. Labels of directories to publish.

- bucket:

  character. S3 bucket, which must already exist.

- prefix:

  character or NULL. Key prefix in the bucket, or path prefix in the
  Hugging Face repository or bucket; the root by default. For GitHub,
  the start of every asset name (`<prefix>-output-v1.2.3.zip`), so
  several projects can share one release; none by default.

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

- structure:

  "archive" (default), "latest", or "cas" for a content-addressed tree
  archive.

- path_append_label:

  logical or NULL. Whether each label gets its own directory. Default
  (NULL) is TRUE.

- overwrite:

  logical. Whether to replace an existing remote of the same title.
  Default is TRUE.

- send_cue, send_strategy, send_inspect:

  Send settings for this destination; see
  [`projr_yml_dest_add()`](https://satvilab.github.io/projr/reference/projr_yml_select_remote.md).

- profile:

  character. projr profile to write to. "default" writes to
  `_projr.yml`.

## Value

Invisibly returns `TRUE`.

## Examples

``` r
# A minimal project in the temporary directory
dir <- file.path(tempdir(), "projr-example-dest-s3")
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

projr_yml_dest_add_s3("bucket", content = "output", bucket = "my-bucket")
projr_yml_get()$remotes$s3
#> $bucket
#> $bucket$bucket
#> [1] "my-bucket"
#> 
#> 
setwd(old_wd)
unlink(dir, recursive = TRUE)
```
