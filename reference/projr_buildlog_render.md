# Render recorded production build history

Generate Markdown from the stored build records. With no version,
include available legacy history after the JSON records.

## Usage

``` r
projr_buildlog_render(version = NULL)
```

## Arguments

- version:

  Character. Build version, optionally prefixed with `v`. The default
  renders the full history.

## Value

A character vector of Markdown lines.

## Examples

``` r
if (FALSE) { # \dontrun{
cat(projr_buildlog_render(), sep = "\n")
} # }
```
