# Download all assets from a GitHub release

Downloads every asset attached to a GitHub release (identified by tag)
into a local directory. Uses the GitHub API via
[`.gh_request()`](https://satvilab.github.io/projr/reference/dot-gh_request.md)
and supports GitHub Enterprise via `api_url`.

## Usage

``` r
.remote_file_get_all_github_httr(
  repo,
  tag,
  fn,
  dest_dir,
  api_url = NULL,
  token = NULL,
  overwrite = TRUE,
  asset = NULL,
  ...,
  local_name = fn
)
```

## Arguments

- repo:

  Character string. Repository in format "owner/repo".

- tag:

  Character string. Release tag.

- fn:

  Character string. Asset filename to download.

- dest_dir:

  Character string. Local directory to save assets into. Created if it
  does not exist.

- api_url:

  Character string. Optional GitHub API URL.

- token:

  Character string. Optional GitHub token. If not supplied,
  `.auth_get_github_pat_find()` is used.

- overwrite:

  Logical. If FALSE, existing files are left untouched.

- asset:

  Optional asset metadata from an existing release listing.

- ...:

  Optional transfer arguments for
  [`.gh_request()`](https://satvilab.github.io/projr/reference/dot-gh_request.md),
  such as `max_bytes`.

- local_name:

  A short name for an asset in a private download directory.

## Value

Character vector of downloaded file paths (invisibly).
