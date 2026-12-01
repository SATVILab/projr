# Create a GitHub repository using httr

Creates a repository for the authenticated user (`POST /user/repos`) or
for an organisation (`POST /orgs/{org}/repos`).

## Usage

``` r
.gh_repo_create_httr(
  name,
  org = NULL,
  private = TRUE,
  description = "",
  api_url = NULL,
  token = NULL
)
```

## Arguments

- name:

  Character string. Repository name.

- org:

  Character string or `NULL`. Organisation to own the repository.

- private:

  Logical. Whether the repository is private.

- description:

  Character string. Repository description.

- api_url:

  Character string. Optional GitHub API URL for enterprise instances.

- token:

  Character string. Optional GitHub token.

## Value

The created repository, as parsed from GitHub's response (including
`html_url` and `clone_url`).
