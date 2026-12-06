# Register a read-only source

Register a download or producer project in the selected configuration.
Use
[`projr_yml_source_add()`](https://satvilab.github.io/projr/reference/projr_yml_select_remote.md)
to select it for builds and map directory labels, e.g.
`content = c("raw-data" = "output")`.

## Usage

``` r
projr_yml_remote_add_url(
  title,
  url,
  path = NULL,
  sha256 = NULL,
  extract = NULL,
  profile = "default",
  overwrite = FALSE
)

projr_yml_remote_add_zenodo(
  title,
  record = NULL,
  concept = NULL,
  files = NULL,
  extract = NULL,
  token = NULL,
  profile = "default",
  overwrite = FALSE,
  draft = NULL
)

projr_yml_remote_add_project(
  title,
  path = NULL,
  repo = NULL,
  producer_profile = NULL,
  stage = NULL,
  profile = "default",
  overwrite = FALSE
)
```

## Arguments

- title:

  Remote name.

- url:

  HTTPS URL.

- path:

  For a URL, the downloaded file name. For a project, the producer's
  path relative to this project or an absolute path.

- sha256:

  Expected SHA-256 of the downloaded file.

- extract:

  Extract downloaded archives when TRUE.

- profile:

  Configuration file to write.

- overwrite:

  Replace an existing registration of the same type and title.

- record:

  Exact Zenodo record number.

- concept:

  Zenodo concept number, used instead of `record`.

- files:

  Zenodo file names or wildcard patterns (`*` and `?`) to download. NULL
  downloads every file.

- token:

  Name of the Zenodo token. For example, `token = "lab"` requires
  `ZENODO_TOKEN_LAB`. Omit the name to use `ZENODO_TOKEN` when set or to
  read public records anonymously. projr sends the token only to the
  configured HTTPS API host and port.

- draft:

  Unpublished Zenodo deposition ID, used instead of `record` or
  `concept`. Requires a token with access to the draft. With
  `cue: if-change`, projr fetches the files again and verifies the MD5
  supplied by Zenodo for each file.

- repo:

  GitHub producer as `owner/repo` or `owner/repo@branch`, used instead
  of `path`.

- producer_profile:

  Profile(s) to read in a local producer.

- stage:

  `"output"` (the default) or `"dev"` for a local producer.

## Value

Invisibly, TRUE.

## Examples

``` r
# A minimal project in the temporary directory
dir <- file.path(tempdir(), "projr-example-remote-read")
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

# Read-only sources for raw data
projr_yml_remote_add_url("reference", url = "https://example.org/data.zip")
projr_yml_remote_add_zenodo("published", record = "123456")
projr_yml_remote_add_project("producer", path = "../producer", stage = "dev")
projr_yml_get()$remotes
#> $url
#> $url$reference
#> $url$reference$url
#> [1] "https://example.org/data.zip"
#> 
#> 
#> 
#> $zenodo
#> $zenodo$published
#> $zenodo$published$record
#> [1] "123456"
#> 
#> 
#> 
#> $project
#> $project$producer
#> $project$producer$path
#> [1] "../producer"
#> 
#> $project$producer$stage
#> [1] "dev"
#> 
#> 
#> 
setwd(old_wd)
unlink(dir, recursive = TRUE)
```
