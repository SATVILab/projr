# Contributing to projr

Thank you for your interest in contributing to `projr`.

## Reporting bugs and requesting features

- Report vulnerabilities privately as described in
  [SECURITY.md](https://satvilab.github.io/projr/SECURITY.md). Remove
  tokens, private data and identifying paths from public examples,
  configuration snippets and logs.
- Please check [existing
  issues](https://github.com/SATVILab/projr/issues) before opening a new
  one.
- For bugs, include a minimal reproducible example, your R version
  ([`sessionInfo()`](https://rdrr.io/r/utils/sessionInfo.html)),
  operating system, and the relevant `_projr.yml` snippet.
- For feature requests, describe the workflow you are trying to support.

## Pull requests

1.  Fork the repository and create a branch from `main`.

2.  Keep changes focused and minimal.

3.  Follow the project style:

    - Exported functions use the `projr_` prefix (`snake_case`);
      internal helpers use a leading `.`.

    - Use the native pipe (`|>`) and 2-space indentation.

    - Format R code with [Air](https://posit-dev.github.io/air/):

      ``` sh
      air format R tests
      air format --check R tests
      ```

4.  Update documentation with
    [`devtools::document()`](https://devtools.r-lib.org/reference/document.html)
    and `_pkgdown.yml` if you add or remove exported functions
    ([`pkgdown::check_pkgdown()`](https://pkgdown.r-lib.org/reference/check_pkgdown.html)).

5.  Add tests under `tests/testthat/test-<feature>.R` and run the LITE
    test suite locally before opening a pull request:

    ``` r

    devtools::load_all()
    .test_set_lite()
    devtools::test()
    ```

6.  Add a bullet to `NEWS.md` for user-visible changes. Update the
    affected guides in `vignettes/` and the homepage in
    `pkgdown/index.md` in the same pull request when examples or
    workflows change. The pkgdown check builds the site on documentation
    pull requests. Changes publish on merge to `main`.

See the [manual workflow
tests](https://satvilab.github.io/projr/live-remotes.md) for
credential-free single-checkout and compendium runs, plus optional live
backend checks.

## Code of Conduct

Please note that this project is released with a [Contributor Code of
Conduct](https://satvilab.github.io/projr/CODE_OF_CONDUCT.md). By
participating in this project you agree to abide by its terms.
