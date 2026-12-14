## Submission

This is the first submission of projr to CRAN.

## Test environments

<!-- Fill in from the R-CMD-check-full workflow run for the submitted commit. -->

* GitHub Actions (R-CMD-check-full):
  * ubuntu-latest: R devel, release, oldrel-1 to oldrel-4, 4.1
  * macos-latest: R release
  * windows-latest: R release, 4.1
* Local: Ubuntu 24.04 (devcontainer), R release
* win-builder: R devel and release (to be run before submission)

## R CMD check results

0 errors | 0 warnings | 1 note

* The note reports non-portable compilation flags (for example
  `-Werror=format-security`, `-D_FORTIFY_SOURCE=2`) that come from the R
  configuration of the check machine, not from the package. Remove this item
  if the note does not appear on CI and win-builder.
* As a new submission, a "New submission" note from the incoming checks is
  also expected.

## Notes for reviewers

### Examples

Most exported functions have examples that run in a project created under
`tempdir()`; they restore the working directory and delete what they create.
Examples that run builds, restores or fetches take a few seconds each and are
wrapped in `\donttest{}`. The remaining `\dontrun{}` examples each start with
a comment giving the reason, which is one of:

* they need credentials (GitHub, Hugging Face or Zenodo tokens);
* they need network access (cloning or downloading from GitHub, installing
  packages with renv, downloading uv, looking up container images);
* they need Git state that cannot be set up in an example (a merge conflict,
  an interrupted publication), or interactive input;
* they edit the user's `.Renviron` file.

### Writing files

* projr writes into a user's project only when called on it. Before a build
  first changes a checkout, it asks for approval of that checkout's full path
  in an interactive session (`R/build-consent.R`); an unattended build must
  name the checkout explicitly with its `project` argument. Nothing is written
  when the package is loaded.
* User-level files go only to `tools::R_user_dir("projr", ...)`: build and
  path approvals and stored tokens under `"config"`, and a small GitHub
  release-metadata cache and uv's files under `"cache"`. The cache is pruned
  automatically and `projr_cache_clear()` removes it.
* Examples and tests write only to `tempdir()`. The test setup points `HOME`,
  `R_USER_CONFIG_DIR`, `R_USER_CACHE_DIR`, `R_USER_DATA_DIR` and the XDG
  directories at a temporary directory.

### External software and downloads

* Git, Quarto, Pandoc, Python and uv are optional
  (`SystemRequirements`); functions that need them check for them and stop
  with a message when they are missing.
* The optional `uv` executable (used to run projr's Python helper for
  Hugging Face repositories) is downloaded only after asking in an
  interactive session, or when the user sets `PROJR_AUTO_INSTALL=TRUE`. The
  release is pinned and its archive is verified against a SHA-256 checksum
  recorded in the package before the executable is installed under
  `tools::R_user_dir("projr", "cache")`. uv's own cache and the Pythons it
  downloads go to the same directory unless the user has configured them.
* Users can explicitly restore or install analysis packages with
  `projr_packages_restore()`, `projr_packages_install()`, or the corresponding
  opt-in build or development settings. Fresh reproduction installs the
  project's dependencies separately. Builds request permission to install
  missing build tools unless installation is enabled or disabled explicitly.

### Tests

Under `R CMD check` without `NOT_CRAN=true`, the test setup enables a fast,
offline subset: tests that need network access or credentials, and slow or
exhaustive tests, are skipped on CRAN. Tests that need Git, Quarto, Pandoc
or Python skip when the tool is not available. Tests use at most two
threads.
