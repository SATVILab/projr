# Configure remote authentication tokens

Store and verify authentication tokens for GitHub (`projr_auth_gh()`),
Hugging Face (`projr_auth_hf()`), and Zenodo (`projr_auth_zenodo()`),
and inspect active credential sources (`projr_auth_status()`).

Tokens are never written into `_projr.yml` or repository files. Storage
adapts to the platform:

- **Unscoped GitHub:** prefers `gitcreds` (native Windows Credential
  Manager, macOS Keychain, or configured Git credential helper), falling
  back to a user-private (`0600`) token file.

- **Hugging Face, Zenodo, and suffixed tokens:** uses the OS keyring via
  the optional `keyring` package when available; otherwise stores a
  `0600` token file under `tools::R_user_dir("projr", "config")/auth/`.

Setting `suffix` creates a project-scoped token (for example,
`projr_auth_hf(suffix = "projr")` sets `HF_TOKEN_PROJR` and stores
`huggingface_projr.token`) without overwriting default credentials.

## Usage

``` r
projr_auth_gh(
  token = NULL,
  suffix = NULL,
  store = c("auto", "gitcreds", "keyring", "file", "env"),
  verify = .is_interactive_and_not_test(),
  api_url = NULL
)

projr_auth_hf(
  token = NULL,
  suffix = NULL,
  store = c("auto", "keyring", "file", "env")
)

projr_auth_zenodo(
  token = NULL,
  suffix = NULL,
  store = c("auto", "keyring", "file", "env")
)

projr_auth_status(suffix = NULL)
```

## Arguments

- token:

  Character scalar or `NULL`. Token value to store. When `NULL` in an
  interactive session, prompts with masked input via
  [`askpass::askpass()`](https://rdrr.io/pkg/askpass/man/askpass.html).

- suffix:

  Character scalar or `NULL`. Optional token name/suffix for
  project-scoped credentials (e.g. `"projr"` -\> `HF_TOKEN_PROJR`).

- store:

  Storage backend: `"auto"` (default), `"gitcreds"` (GitHub only),
  `"keyring"`, `"file"`, or `"env"` (current R session only).

- verify:

  Logical. For `projr_auth_gh()`, whether to verify the token against
  the GitHub API before storing. Defaults to `TRUE` in interactive
  sessions and `FALSE` otherwise.

- api_url:

  Character scalar or `NULL`. Optional GitHub API base URL for GitHub
  Enterprise.

## Value

`projr_auth_gh()`, `projr_auth_hf()`, and `projr_auth_zenodo()`
invisibly return a named list with `service`, `suffix`, `env_var`, and
`store` (never the secret value). `projr_auth_status()` returns a data
frame with columns `service`, `suffix`, `env_var`, `available`, and
`source`.

## See also

[`projr_devcontainer_auth_forward()`](https://satvilab.github.io/projr/reference/projr_devcontainer_auth_forward.md),
[`projr_init_github()`](https://satvilab.github.io/projr/reference/projr_init.md),
[`projr_init_hf()`](https://satvilab.github.io/projr/reference/projr_init_hf.md)

## Examples

``` r
if (FALSE) { # \dontrun{
# Stores credentials; asks for tokens interactively
projr_auth_gh()
projr_auth_hf(suffix = "projr")
projr_auth_zenodo()
projr_auth_status()
} # }
```
