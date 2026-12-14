## First submission of projr

**Draft for #1251. Candidate and check results pending.**

<!--
Before sending, replace the draft notice and pending results with evidence
for the selected 0.x submission. Keep the logs and SHA-256 of the tarball.

- Match the version, commit, NEWS and citations. Check the complete
  R-CMD-check-full matrix for this commit, from R 4.1 through devel.
- Build with current R release or patched. Run R CMD check --as-cran on
  the upload tarball with current R-devel (explain any fallback). Repeat
  with --run-donttest. Check the home and temporary directories for leftovers.
  Unset NOT_CRAN, R_PKG_TEST_LITE and R_PKG_TEST_CRAN for the ordinary
  CRAN subset. Unset PROJR_TEST_HF_REPO, PROJR_TEST_HF_BUCKET and
  PROJR_TEST_S3_ENDPOINT. Verify runtime, two-core limits and offline operation.
- Review urlchecker::url_check(), spelling::spell_check_package(), Title
  and Description. Resolve errors, warnings and notes beyond New submission.
- When authorised, run devtools::check_win_devel() and
  devtools::check_win_release(),
  then rhub::rhub_check() on Linux, macOS, Windows and a sanitizer or
  Valgrind platform. Record which jobs rebuild from the candidate source.
- Review https://CRAN.R-project.org/web/packages/policies.html and confirm
  permission for the optional binary download with CRAN. Submit the exact
  checked tarball via https://CRAN.R-project.org/submit.html and confirm
  the email. Track feedback under #1251. Keep release and tag approval separate.
-->

## Development rehearsal on 14 December 2026

Replace this section with the results for the selected submission candidate.
The rehearsal used the development checkout at `447788d6` (version field
0.26.0), Ubuntu 26.04 x86_64, R 4.6.2, TinyTeX and HTML Tidy 5.8.0.
Both commands checked the same local source tarball, SHA-256
`52a571cceaf48b35bd09012e2cbe94562f58508e36f2102d6e9dd1f2cd4cb075`.

| Command | Test time | Passed | Skipped | Errors | Warnings | Notes |
|---|---:|---:|---:|---:|---:|---:|
| `R CMD check --as-cran` | 24.3 s | 1,094 | 18 | 0 | 0 | 1 |
| `R CMD check --as-cran --run-donttest` | 25.1 s | 1,094 | 18 | 0 | 0 | 1 |

The counts refer to testthat expectations. Both checks reported only
“New submission”. The manuals, examples and rebuilt vignettes passed.
Neither run left temporary files. The disposable home contained the empty
R library directories and a Git configuration file. A separate startup
probe reproduced these with R and gert respectively. Running the installed
examples on their own left the home and temporary directories unchanged.

## Candidate environments and R CMD check results

* Version, commit and source tarball SHA-256 pending.
* Local OS, R version, flags, elapsed test time and results pending.
* GitHub Actions, win-builder and R-hub environments and results pending.
* Actual errors, warnings and notes with explanations pending.

## Examples and tests

The examples use temporary projects. Longer examples that build or
retrieve files use `\donttest{}` and temporarily disable the processx
supervisor. Each `\dontrun{}` block explains its prerequisites or side
effects. These include network access, credentials, interactive setup,
changes to libraries or lockfiles, running a user's analysis, pruning an
archive, and recovering a particular Git or interrupted build state.

Under R CMD check, tests default to an offline subset. Test setup redirects
home, user configuration, cache and data directories to a temporary folder,
clears GitHub and OSF token variables and disables automatic tool
installation. The ordinary check also disables live storage tests,
renv initialisation and the optional uv download. Full CI
sets `NOT_CRAN=true` for longer integration tests and uses fixture remotes.

projr uses callr and processx to isolate R sessions and run tools such as
Git, Python and document renderers. It waits for results and cleans up
child processes. Script execution is sequential by default and hashing
defaults to one core. Parallel tests use at most two workers for computation.

## Files and consent

Loading projr writes no files. Before the first interactive build in a
checkout, projr asks for approval of the resolved project root. Builds
can run scripts and hooks, change or clear files, install dependencies
when enabled, commit and push with Git, and publish to selected archives.
An unattended build needs saved approval or an explicit `project` root
for that invocation. User code runs with the caller's permissions.

For configured directory setup, restores, raw input fetches and build
cleanup, the default locations are the checkout, the session temporary
directory and visible sibling directories (including their contents).
The sibling exception excludes a shared parent that is a filesystem root,
the user's home or an ancestor of home. Other locations require an
interactive yes or prior approval with `projr_path_allow()`.

Approvals and optional file-based credentials use
`tools::R_user_dir("projr", "config")`. Authentication helpers can also
use Git's credential helper or the OS keyring. `projr_init_renviron()`
asks before appending entries to the user's environment file.
`projr_cache_clear()` removes GitHub metadata and managed uv files
under `tools::R_user_dir("projr", "cache")`. GitHub metadata is also
pruned automatically.

## Optional downloads

Users can request R package installation or restoration directly, in
build settings or by reproducing a build in a fresh clone. Snapshot
setup can offer to install a tagged version of renvvv from GitHub into
a temporary library. The tools are optional at package installation.

For Python helpers, projr can use an existing uv or download it on explicit
request, interactive approval or when automatic installation is enabled. The
default release uses a bundled SHA-256 checksum. A user-selected version
uses the checksum published with that release. The executable, Python
and helper packages use projr's user cache unless the user has configured
other uv cache or Python locations.
