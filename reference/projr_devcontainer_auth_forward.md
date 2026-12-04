# Forward local auth token environment variables into a devcontainer

Adds `${localEnv:<VAR>}` entries under `remoteEnv` in
`.devcontainer/devcontainer.json` so host tokens are forwarded into
local devcontainers without writing any literal secrets into the
repository.

## Usage

``` r
projr_devcontainer_auth_forward(
  tokens,
  suffix = NULL,
  overwrite = TRUE,
  project = NULL
)
```

## Arguments

- tokens:

  Character vector of environment variable names (e.g.
  `"HF_TOKEN_PROJR"`, `"ZENODO_TOKEN"`) or service shortcuts (`"github"`
  / `"gh"`, `"hf"` / `"huggingface"`, `"zenodo"`).

- suffix:

  Character scalar or `NULL`. Optional suffix appended to service
  shortcuts (e.g. `tokens = "hf", suffix = "projr"` forwards
  `HF_TOKEN_PROJR` and `HF_PAT_PROJR`).

- overwrite:

  Logical. Whether to overwrite existing `remoteEnv` entries for the
  same variable names. Default is `TRUE`.

- project:

  Checkout root containing `.devcontainer/devcontainer.json`. Defaults
  to the enclosing projr root or the working directory.

## Value

Invisibly, the configuration path.

## See also

[`projr_init_devcontainer()`](https://satvilab.github.io/projr/reference/projr_init_devcontainer.md),
[`projr_auth_gh()`](https://satvilab.github.io/projr/reference/projr_auth.md),
[`projr_auth_hf()`](https://satvilab.github.io/projr/reference/projr_auth.md),
[`projr_auth_zenodo()`](https://satvilab.github.io/projr/reference/projr_auth.md)

## Examples

``` r
if (FALSE) { # \dontrun{
projr_devcontainer_auth_forward(c("github", "hf", "zenodo"))
projr_devcontainer_auth_forward("hf", suffix = "projr")
projr_devcontainer_auth_forward("HF_TOKEN_PROJR")
} # }
```
