# Clone a project and fetch its directories

`projr_restore_repo()` clones a GitHub repository and fetches its
directories with
[`projr_source()`](https://satvilab.github.io/projr/reference/projr_source.md).
`projr_restore_repo_wd()` clones into the current directory.

## Usage

``` r
projr_restore_repo(
  repo,
  path = NULL,
  label = NULL,
  remote = NULL,
  version = NULL
)

projr_restore_repo_wd(repo, label = NULL, remote = NULL, version = NULL)
```

## Arguments

- repo:

  character. GitHub repository, as `"owner/repo"`, or `"repo"` for one
  owned by the authenticated user.

- path:

  character. Directory to clone into. Defaults to the repository name.

- label:

  Character. Directory or file group labels. Defaults to each source's
  selection, which is every declared raw directory unless `build.source`
  lists content.

- remote:

  Character. A remote registered under `remotes`, named by its title or
  as `<type>:<title>` when the title is used by both types.

- version:

  Character. `"latest"`, a major version (`"1"`), a minor version
  (`"1.2"`), an exact build (`"1.2.3"`), or `"current"` to restore the
  inputs recorded for this checkout's completed build (see
  [`projr_restore()`](https://satvilab.github.io/projr/reference/projr_restore.md)).
  Defaults to the configured version, or `"latest"`. Development
  project, URL and Zenodo sources accept only `"latest"`. Pin a URL by
  checksum or a Zenodo download by record in the remote definition.

## Value

Invisibly returns `TRUE` after fetching, or `FALSE` with a message if
the clone or fetch fails.

## See also

[`projr_source()`](https://satvilab.github.io/projr/reference/projr_source.md),
[`projr_restore()`](https://satvilab.github.io/projr/reference/projr_restore.md)

## Examples

``` r
if (FALSE) { # \dontrun{
# Needs Git and network access to GitHub
# Clone a repository into a subdirectory and restore its raw inputs
projr_restore_repo("owner/repo")
projr_restore_repo("owner/repo", path = "my-project")
# Clone into the current directory
projr_restore_repo_wd("owner/repo")
projr_restore_repo("owner/repo", label = "raw-data", remote = "github:archive")
projr_restore_repo("owner/repo", version = "1.0.0")
} # }
```
