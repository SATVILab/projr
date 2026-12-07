# Set up Hugging Face repositories and buckets for publishing

Prepares everything an `hf` remote needs, asking only about what is
missing, so it is safe to run again:

1.  **A runner for projr's helper.** A Python with `huggingface_hub`
    (\>= 1.0 for repositories, \>= 2.6.0 for buckets) and `hf_xet`, or
    else uv, which provides Python and the packages itself. Without
    either, projr offers to install uv
    ([`projr_uv_install()`](https://satvilab.github.io/projr/reference/projr_uv_install.md)).

2.  **The remote.** With `repo`, registers `remotes.hf.<title>` unless
    it exists. Without it, checks every `hf` remote in the configuration
    (or only `title`).

3.  **A token.** Each remote's `token` key names its token. projr uses
    the environment variable `HF_TOKEN_<NAME>` (the name in upper case,
    other characters as `_`; for CI), else the token stored under that
    name, else `HF_TOKEN` or the active `hf auth login`. When none
    works, projr asks for a token without showing it, checks it with
    Hugging Face and stores it under the name in `huggingface_hub`'s
    token store (`stored_tokens` in the Hugging Face cache directory),
    which the `hf` command-line tool and other Python tools share. It
    does not change the active login. A remote without a `token` key
    gets one named after the repository's namespace. Tokens are never
    written to `_projr.yml`.

4.  **The repository or bucket.** Checks it exists, offering to create
    it (private by default), and that the token can write to it.

Outside an interactive session it only checks, and stops at the first
problem with instructions.

## Usage

``` r
projr_init_hf(
  title = NULL,
  repo = NULL,
  repo_type = "dataset",
  token = NULL,
  private = TRUE,
  create = NULL,
  dest = NULL,
  profile = "default"
)
```

## Arguments

- title:

  character or NULL. Name of the remote under `remotes.hf`. With `repo`,
  defaults to `"hf"`. Without `repo`, `NULL` checks every `hf` remote.

- repo:

  character or NULL. Hub repository or bucket (`namespace/name`) to
  register as `title`.

- repo_type:

  "dataset", "model" or "bucket". Used when registering or creating.
  Default is "dataset".

- token:

  character or NULL. Name of the token for a newly registered remote.
  Default (NULL) names it after the repository's namespace.

- private:

  logical. Whether a repository projr creates is private. Default is
  TRUE.

- create:

  logical or NULL. Whether to create a missing repository. NULL
  (default) asks in an interactive session and otherwise stops.

- dest:

  logical or NULL. Whether a newly registered remote is also selected
  for publishing (`build.dest`). NULL (default) asks in an interactive
  session.

- profile:

  character. Configuration profile to update. Default is "default".

## Value

Invisibly, a data frame with one row per remote: `title`, `repo`,
`account`, `token_source` and `writable`.

## See also

[`projr_yml_remote_add_hf()`](https://satvilab.github.io/projr/reference/projr_yml_remote_add.md),
[`projr_uv_install()`](https://satvilab.github.io/projr/reference/projr_uv_install.md)

## Examples

``` r
if (FALSE) { # \dontrun{
# Needs network access and a Hugging Face token
projr_init_hf("hub", repo = "owner/data", token = "projr")
} # }
```
