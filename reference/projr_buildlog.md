# Read a recorded production build

Read a production build's metadata, including its version, message,
configuration and resolved archive destinations. Older builds supply the
metadata recorded in the legacy Markdown log.

## Usage

``` r
projr_buildlog(version = NULL)
```

## Arguments

- version:

  Character. Build version, optionally prefixed with `v`. The default
  selects the latest recorded build.

## Value

A named list, or NULL if the requested build has no record.

## Examples

``` r
if (FALSE) { # \dontrun{
latest <- projr_buildlog()
latest$version
latest$destinations$github
} # }
```
