# Initialize a projr project

`projr_init()` creates the standard project files. In an interactive
session it offers to collect missing metadata and set up Git and GitHub.
`projr_init_full()` also offers optional steps including renv, citation
files, an R package DESCRIPTION, a license and literate documentation.
Existing project files are reused.

## Usage

``` r
projr_init_github(
  user = NULL,
  org = NULL,
  public = FALSE,
  create_repo = TRUE,
  git_commit = TRUE
)

projr_init(
  git = NULL,
  git_commit = NULL,
  github = NULL,
  github_public = NULL,
  github_user = NULL,
  github_org = NULL,
  dir = NULL,
  readme = NULL,
  readme_rmd = NULL,
  desc = NULL,
  license = NULL,
  projr_yml = NULL,
  lit_doc = NULL,
  interactive = base::interactive(),
  title = NULL,
  description = NULL,
  authors = NULL,
  renv = NULL,
  bioc = NULL,
  cite = NULL,
  yml_path_from = NULL,
  paths = NULL
)

projr_init_full(..., interactive = base::interactive())

projr_init_all(
  github = TRUE,
  github_org = NULL,
  license = NULL,
  lit_doc = NULL
)

projr_init_renv(bioc = TRUE)

projr_init_cite()

projr_init_git(commit = TRUE)

projr_init_license(license, first_name, last_name)

projr_init_ignore()
```

## Arguments

- user:

  Character or `NULL`. GitHub username to use when creating the remote.
  Defaults to the authenticated user.

- org:

  Character or `NULL`. GitHub organisation that will own the repository.
  If supplied, it takes precedence over `user`.

- public:

  Whether a new GitHub repository is public when calling
  `projr_init_github()` directly (default `FALSE`).

- create_repo:

  Whether `projr_init_github()` may initialize local Git (default
  `TRUE`).

- git_commit:

  Whether to commit the initial project files. Defaults to `FALSE` when
  no answer is collected.

- git:

  Whether to initialize local Git. In a non-interactive session a new
  repository requires `git = TRUE`.

- github:

  Whether to create or connect a GitHub repository. Defaults to `FALSE`
  when no answer is collected. Requires a local Git repository.

- github_public:

  Whether a new GitHub repository is public (default `FALSE`).

- github_user, github_org:

  GitHub login or organisation name. The organisation takes precedence.
  By default use the authenticated account.

- dir:

  Whether to create the configured directories (default `TRUE`).

- readme:

  Whether to create a README (default `TRUE`).

- readme_rmd:

  Whether to create an R Markdown README (default `TRUE`). Use `FALSE`
  for plain Markdown.

- desc:

  Whether to create a package DESCRIPTION (default `FALSE`).

- license:

  Character. License type for `projr_init_license` (e.g. "ccby",
  "apache", "cc0", "proprietary").

- projr_yml:

  Whether to create the configuration if missing (default `TRUE`).

- lit_doc:

  Literate documentation scaffold, one of `"bookdown"`, `"project"` (a
  Quarto project), `"quarto"` (a single document), or `"rmd"`. Use
  `FALSE` to skip the choice in the full setup.

- interactive:

  Whether to offer prompts in an interactive R session. Non-interactive
  sessions always use the supplied arguments and defaults.

- title, description:

  Optional project title and description.

- authors:

  Optional list of author mappings with fields `given-name`,
  `family-name`, `email`, `role`, `orcid`, and `affiliation`.

- renv:

  Whether to initialize renv (default `FALSE`).

- bioc:

  Whether to include Bioconductor during renv setup (default `TRUE`).

- cite:

  Whether to create citation files (default `FALSE`).

- yml_path_from:

  Path to a custom configuration template for a new project.

- paths:

  Optional named list of paths for the configured directory labels. A
  concrete path supplied here or at the guided setup prompt authorizes
  creating that directory for this setup. Missing directories whose
  paths come from configuration use the rules in
  [`projr_path_allow()`](https://satvilab.github.io/projr/reference/projr_path_allow.md).

- ...:

  Arguments to `projr_init()`.

- commit:

  Whether to commit the initial project files when calling
  `projr_init_git()` directly (default `TRUE`).

- first_name:

  Character. First name used for proprietary license templates.

- last_name:

  Character. Last name used for proprietary license templates.

## Value

Invisibly returns `TRUE` after initialization. Individual setup helpers
may return `FALSE` for a skipped step.

## Details

`projr_init_github()` also sets up GitHub tokens. Without a default
token, an interactive session asks for one (input hidden), checks it
with GitHub and stores it in git's credential store. Each GitHub remote
whose `token` key names a token (see
[`projr_yml_remote_add_github()`](https://satvilab.github.io/projr/reference/projr_yml_remote_add.md))
is checked the same way: a missing token is asked for and stored as
`https://<name>@github.com` in git's credential store, and projr reports
whether it can push to the remote's repository. Outside an interactive
session it only reports what is missing.

Analysis projects store descriptive fields under `metadata` in the base
projr configuration. For an existing R package, DESCRIPTION supplies the
title, description and authors for a new README. Use literal
[`person()`](https://rdrr.io/r/utils/person.html) records in
`Authors@R`, including `c(person(...), person(...))`. If the field
requires computation, setup uses `metadata.authors` when available.
Generated R Markdown displays project metadata as text. Package citation
generation uses literal author and citation records and omits fields or
citation files that require other R code. Setup reuses existing
DESCRIPTION, README, licence and citation files.

## Examples

``` r
dir <- file.path(tempdir(), "projr-example-init")
dir.create(dir)
old_wd <- setwd(dir)

# The standard project files, without Git or prompts
projr_init(git = FALSE, interactive = FALSE)
#> ℹ Preparing directories for raw-data, cache, output
#> ℹ Rendered README.Rmd.
list.files(all.files = TRUE, no.. = TRUE)
#> [1] ".gitignore" ".projr"     "R"          "README.Rmd" "README.md" 
#> [6] "VERSION"    "_projr.yml" "_raw_data"  "_tmp"      

setwd(old_wd)
unlink(dir, recursive = TRUE)

if (FALSE) { # \dontrun{
# Needs Git, and GitHub credentials for the repository
projr_init(git = TRUE, github = TRUE)
} # }
```
