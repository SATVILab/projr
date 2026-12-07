# Add a Hugging Face Hub repository or bucket as a destination

Register a Hugging Face dataset, model repository or storage bucket and
select it for production builds. The address is written under
`remotes.hf.<title>`, and the selection, with its `content`, under
`build.dest`. To register without selecting, use
[`projr_yml_remote_add_hf()`](https://satvilab.github.io/projr/reference/projr_yml_remote_add.md).
Publishing needs Python with `huggingface_hub` and `hf_xet`
(`pip install "huggingface_hub[hf_xet]"`).

## Usage

``` r
projr_yml_dest_add_hf(
  title,
  content,
  repo,
  repo_type = NULL,
  revision = NULL,
  prefix = NULL,
  token = NULL,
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

- repo:

  character or NULL. For GitHub, the repository (`owner/repo`); defaults
  to the project's own repository. For Hugging Face (required), the Hub
  repository or bucket (`namespace/name`), which must already exist.

- repo_type:

  "dataset", "model" or "bucket". Hugging Face storage type. Default
  (NULL) is "dataset".

- revision:

  character or NULL. Hugging Face branch to publish to and read from.
  Default (NULL) is "main" for repositories. Omit for buckets.

- prefix:

  character or NULL. Key prefix in the bucket, or path prefix in the
  Hugging Face repository or bucket; the root by default. For GitHub,
  the start of every asset name (`<prefix>-output-v1.2.3.zip`), so
  several projects can share one release; none by default.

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
dir <- file.path(tempdir(), "projr-example-dest-hf")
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

projr_yml_dest_add_hf(
  "hub",
  content = "output",
  repo = "owner/data",
  repo_type = "dataset"
)
projr_yml_get()$remotes$hf
#> $hub
#> $hub$repo
#> [1] "owner/data"
#> 
#> $hub$`repo-type`
#> [1] "dataset"
#> 
#> 
setwd(old_wd)
unlink(dir, recursive = TRUE)
```
