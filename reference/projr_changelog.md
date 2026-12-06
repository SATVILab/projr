# Generate the project changelog

Render the production build records in descending version order. Use
this to include changelog entries in a README or to rebuild
`CHANGELOG.md` after merging build records from multiple branches.

## Usage

``` r
projr_changelog(regenerate = FALSE)
```

## Arguments

- regenerate:

  Logical. Write the generated Markdown to `CHANGELOG.md`. In a checkout
  with no JSON build records, return its existing changelog.

## Value

A character vector of Markdown lines, returned invisibly when
`regenerate = TRUE`.

## Examples

``` r
if (FALSE) { # \dontrun{
cat(projr_changelog(), sep = "\n")
projr_changelog(regenerate = TRUE)
} # }
```
