# Add or update repository permissions for new GitHub Codespaces

Request access to repositories under the same owner as the host
repository. GitHub prompts the user to authorize the requested access
when creating a new Codespace. Existing Codespaces retain their current
authorization.

## Usage

``` r
projr_devcontainer_add_codespace(
  repositories = NULL,
  permissions = c(contents = "read"),
  repository = NULL,
  project = NULL
)

projr_devcontainer_update_codespace(
  repositories = NULL,
  permissions = c(contents = "read"),
  repository = NULL,
  project = NULL
)
```

## Arguments

- repositories:

  Character vector of explicit `owner/repo` names. Defaults to the other
  same-owner GitHub repositories listed in the selected project's active
  `comp.repos`.

- permissions:

  Named character vector with explicit read or write scopes. Updates
  replace the scopes for each named repository.

- repository:

  The host `owner/repo`. Defaults to the GitHub origin.

- project:

  Checkout root containing `.devcontainer/devcontainer.json`.

## Value

Invisibly, the configuration path.

## Details

Prefer Codespaces' native credential forwarding. For cross-owner private
repositories use separately authorized credentials, for example via
opt-in `setupmjr` authentication.

## Examples

``` r
if (FALSE) { # \dontrun{
# Needs a GitHub repository for the Codespace
projr_devcontainer_add_codespace(repositories = "owner/data")
} # }
```
