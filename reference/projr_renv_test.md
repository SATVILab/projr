# Test renv restore

Tests
[`renv::restore()`](https://rstudio.github.io/renv/reference/restore.html)
without using the cache in a clean, temporary environment. Automatically
creates a temporary project directory, initializes `renv`, copies
required files, disables the cache via `.Rprofile`, and then performs
[`renv::restore()`](https://rstudio.github.io/renv/reference/restore.html).
Afterwards, it removes the temporary project's own `renv/library` if
requested.

**Note:** To ensure isolation, the test runs in a directory that is
completely separate from the parent project and executes `Rscript` with
the `--vanilla` option. The `--vanilla` flag seems essential to prevent
the project `renv` settings from being affected by testing.

## Usage

``` r
projr_renv_test(files_to_copy = NULL, delete_lib = TRUE)
```

## Arguments

- files_to_copy:

  character vector. Relative paths to files in the project directory to
  copy before restoring. The test always includes `renv.lock`.

- delete_lib:

  Logical. If `TRUE` (default), remove the temporary project's
  `renv/library` after the test.

## Value

`TRUE` if
[`renv::restore()`](https://rstudio.github.io/renv/reference/restore.html)
succeeds, `FALSE` otherwise.

## Examples

``` r
if (FALSE) { # \dontrun{
# Installs packages from the network into a temporary library
projr_renv_test()
} # }
```
