# Preview environment variables for projr setup

Lists optional project metadata variables missing from the user's
`.Renviron` (or the file named by `R_ENVIRON_USER`). In an interactive
session, asks before appending empty entries to that file. Fill in the
desired values and restart R to use them in
[`projr_init()`](https://satvilab.github.io/projr/reference/projr_init.md).

## Usage

``` r
projr_init_renviron()
```

## Value

Invisibly returns `TRUE` when entries were appended and `FALSE`
otherwise.

## Examples

``` r
if (FALSE) { # \dontrun{
# Edits your user .Renviron file
projr_init_renviron()
} # }
```
