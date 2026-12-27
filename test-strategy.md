# Test strategy

This document records which tests run where, on which platforms and R
versions, and why (issue \#1212).

## Test modes

| Mode | Activation | Scope | Observed test time |
|----|----|----|----|
| **CRAN** | Default under `R CMD check` or explicit `R_PKG_TEST_CRAN=true` | Selected offline files including a local build and restore | Under 1 min on Ubuntu |
| **LITE** | `NOT_CRAN=true`, `R_PKG_TEST_LITE=true` (`.test_set_lite()`) | All files with per-case skips for exhaustive parameter matrices | 21 min on Ubuntu |
| **Full** | `NOT_CRAN=true`, `R_PKG_TEST_LITE=false` | All available tests, including comprehensive cleanup cases | 26 min on Ubuntu, 73 min on Windows release |

These times cover `testthat.R` only. The [Linux
LITE](https://github.com/SATVILab/projr/actions/runs/49364690396/job/151935101571)
and [Linux
Full](https://github.com/SATVILab/projr/actions/runs/49362104754/job/151911747534)
runs used different commits and runners. The [Windows
run](https://github.com/SATVILab/projr/actions/runs/49351053641/job/151872150230)
reported failures after 73 minutes of tests. Allow extra time for setup,
compilation, examples and vignettes.

[`tests/testthat.R`](https://satvilab.github.io/tests/testthat.R)
selects files before testthat loads setup or evaluates top-level code.
An explicit `R_PKG_TEST_CRAN` takes precedence over `NOT_CRAN`. Both
LITE and Full leave file selection open. Direct calls to `test_local()`
and `test_file()` keep their own selection in every mode. Individual
tests may still skip based on mode or platform.

The installed-package CRAN check runs `workflow-single` through a
development build, two production versions, local retrieval and a cold
restore. It checks that a corrupt archive leaves local edits intact.
Other selected files cover configuration, consent, cleanup, hashing,
manifests and offline safeguards. Keep this set fast and independent of
renderers, credentials and network access. Time the installed tests when
adding a file.

PR checks run LITE for broader integration and rendering coverage,
including the Bookdown fixtures in `workflow-cran` and the dedicated
package lockfile tests in `packages-snapshot`. Weekly and release checks
run Full for the exhaustive cases. The offline workflow also runs Full
without networking.

## Rerun specific tests

Start R in the repository root. These examples run with the usual
package setup, helper files, temporary projects and teardown. Clear both
skip modes in this session so comprehensive tests can run.

``` r

Sys.setenv(NOT_CRAN = "true")
Sys.unsetenv(c("R_PKG_TEST_CRAN", "R_PKG_TEST_LITE"))
```

Use an anchored regular expression on filenames without `test-` or `.R`.
File filtering works with testthat 3.1.7, the historical CI version.

``` r

testthat::test_local(filter = "^errors$")
```

To repeat the same two files, including the directory tests skipped in
LITE, run the following in the same session.

``` r

for (i in 1:2) {
  results <- as.data.frame(testthat::test_local(
    filter = "^(errors|dir-comprehensive)$"
  ))
  stopifnot(
    setequal(results$file, c("test-errors.R", "test-dir-comprehensive.R")),
    "directory creation works" %in% results$test,
    !any(results$skipped)
  )
  if (i == 1) first <- results$test else stopifnot(identical(results$test, first))
}
```

With testthat 3.2.0 or newer, use `desc` for just the production
pre-hook case. Copy its entire description, including punctuation.

``` r

pkgload::load_all(".")
case <- ".build_hooks_run executes pre hooks for production builds"
result <- as.data.frame(testthat::test_file(
  "tests/testthat/test-build-hooks.R",
  desc = case,
  package = "projr",
  load_package = "source",
  stop_on_failure = TRUE
))
stopifnot(identical(result$test, case), !result$skipped, result$passed > 0)
```

An unmatched file filter or description raises an error. Check the
returned names even for a single case. Testthat evaluates earlier setup
expressions, so a top-level loop can run other tests. Give each case its
own literal `test_that()` description and call shared functions inside
it.

## CI tiers and triggers

| Event | Workflow(s) | Mode | OS / R matrix |
|----|----|----|----|
| **Pull request (`main`)** | `format.yaml`, `R-CMD-check.yaml` (`R-CMD-check-pr`), `parallel-scripts.yaml` (path-filtered) | LITE (`NOT_CRAN=true`, `R_PKG_TEST_LITE=true`) | `ubuntu-latest` (R `release`); `parallel-scripts` also runs on `macos-latest` and `windows-latest` |
| **Push / merge to `main`** | `R-CMD-check.yaml` (`R-CMD-check-pr`), `test-coverage.yaml` | LITE (check) + Full (coverage) | `ubuntu-latest` (R `release`) |
| **Release PR (`release/*`)** | `R-CMD-check.yaml` (`R-CMD-check-matrix`) | **Full** (`NOT_CRAN=true`) | `ubuntu-latest` (`release`, `devel`, `oldrel-1`), `windows-latest` (`release`), `macos-latest` (`release`) |
| **Weekly schedule (Mondays UTC)** | `R-CMD-check.yaml` (`R-CMD-check-matrix`), `test-coverage.yaml`, `offline-tests.yaml` | **Full** (`NOT_CRAN=true`) | All-OS matrix above + disconnected network-namespace offline check |
| **Manual dispatch** | `R-CMD-check.yaml`, `R-CMD-check-full.yaml`, `offline-tests.yaml`, `test-coverage.yaml`, `live-remotes.yaml` | Full (selectable `full`/`lite`/`cran` in `R-CMD-check.yaml`); live smoke in `live-remotes.yaml` | `R-CMD-check-full.yaml` sweeps every supported R version (`4.1`–`devel` on Ubuntu, `4.1` + `release` on Windows, `release` on macOS) |

## Remote services and secrets

- All PR, `main`, and scheduled workflows run **offline/mocked** with
  `PROJR_TEST_LIVE_GITHUB=false` and no service tokens. Fork PRs never
  receive secrets.
- Each remote backend has an in-process fake/mock in `tests/testthat/`:
  - **GitHub Releases**: `.test_github_request()` in `helper-github.R`
    mocks
    [`.gh_request()`](https://satvilab.github.io/projr/reference/dot-gh_request.md).
    Live release/tag isolation checks belong in a dedicated fixture
    repository using its short-lived `GITHUB_TOKEN` (see
    `.github/live-release-fixture.md`).
  - **Zenodo**: `.test_local_zenodo()` in `helper-zenodo.R` mocks the
    deposit API behind
    [`.gh_request()`](https://satvilab.github.io/projr/reference/dot-gh_request.md).
  - **S3**: mocked locally in `test-remote-s3.R`. A MinIO service
    container is not needed for standard CI; add one in a
    manual/scheduled job only if a wire-level S3 regression arises.
  - **Hugging Face**: `.test_hf_fake()` in `helper-hf.R` emulates
    `inst/python/projr_hf.py` without network or Python.

## Long-running tests, caching, and flaky tests

- `r-lib/actions/setup-r-dependencies` caches R packages automatically
  across runs.
- The Linux LITE job has 60 minutes, including dependency setup,
  building and checking the package. A slow runner can take more than 30
  minutes.
- Full platform checks run on release PRs, weekly schedules and manual
  dispatches. The regular matrix allows 120 minutes on Windows and 90
  elsewhere. The [full version
  matrix](https://github.com/SATVILab/projr/blob/main/.github/workflows/R-CMD-check-full.yaml)
  allows 120 minutes per job, with 210 minutes on Windows R 4.1 because
  that job runs the suite under both i386 and x64. Keep the complete
  suite in one session per architecture to catch tests that affect later
  cases.
- `R-CMD-check.yaml` uploads check outputs and snapshots on failure
  (`upload-snapshots: true`). Weekly runs on all OSes surface platform
  regressions and flakes between releases.
- Coverage is reported to Codecov from `main` and weekly runs using
  `.github/codecov.yml` (`target: auto`, `threshold: 1%`,
  `informational: true`).

## Package release verification

Publication is on hold. Once authorised, run **Prepare release branch**
on `main`, open the pull request from its summary and review the
version, citations, NEWS and [benchmark
comparison](#build-and-verification-benchmarks). Investigate unexpected
changes in elapsed time, memory and disk use. There is no time-based
performance threshold. Merging a three-part version change starts **R
Version and Release**. A matching stable tag push also starts it. The
publication job uses R package tools directly. Only the tests and
benchmarks run projr builds in their own fixtures.

### Before upload

The triggering commit must be reachable from `main`, including on tag
pushes and manual retries. The build verifies that the selected commit
is the triggering commit or one of its ancestors before installing
dependencies. The release run checks the selected commit’s citations. A
retry with an existing stable tag uses the tagged commit even if `main`
advanced. The following read-only checks block a new package upload.

- [Full package
  checks](https://github.com/SATVILab/projr/blob/main/.github/workflows/R-CMD-check-full.yaml)
  cover supported R versions on Ubuntu, Windows and macOS as shown
  above. The [compatibility
  matrix](https://github.com/SATVILab/projr/blob/main/.github/workflows/external-compatibility.yaml)
  also checks the pinned historical dependencies on R 4.1.1 and current
  dependencies.
- [Offline
  tests](https://github.com/SATVILab/projr/blob/main/.github/workflows/offline-tests.yaml)
  install dependencies first. The tests run without credentials in a
  fresh network namespace with loopback only. The full testthat job sets
  `NOT_CRAN=true`, `R_PKG_TEST_LITE=false` and `R_PKG_TEST_CRAN=false`
  and uses no filters. It requires all 12 cases in
  `test-build-pre-clear-comprehensive.R` to run. The job summary and
  `offline-testthat-results/full-totals.json` report flags and totals.
  The artifact’s `full.csv` identifies each skipped case. The separate
  installed-package check keeps its reduced test mode.
- [Benchmarks](https://github.com/SATVILab/projr/blob/main/.github/workflows/benchmarks.yaml)
  compare this commit with the preceding stable version. The release run
  summary links the report.
- The build job runs `R CMD build` once for publication, installs that
  tarball in a fresh library, loads projr and checks its version. The
  summary records the commit and SHA-256. The write job checks the
  downloaded workflow artifact against that digest before touching any
  tag or release.

For a transient check failure, rerun failed jobs in the same Actions run
to reuse successful jobs for that commit. A release PR check on a
different commit cannot substitute for these checks. If code changes,
start a fresh run for the corrected commit. Never move an existing
stable tag.

### After upload

The write job checks the published release and asset IDs, downloads the
package by asset ID and verifies its SHA-256. It verifies `vX.Y.Z`
against the selected commit and, for the newest release, updates and
verifies `vX.Y`, `vX` and `latest`. A failure here can leave a published
release.

- If publication is uncertain, inspect the release, drafts, tag and
  asset IDs first. Stop for any incomplete upload, conflicting record or
  wrong bytes. Never delete or replace the asset. For a download
  failure, compare a fresh download with the original run’s digest
  before repairing tags.
- After a verified upload and failed tag update, start a **new** manual
  **R Version and Release** run on the stable tag or on `main` while it
  still names that version. A complete asset selects tag repair only. It
  skips candidate checks, rebuilding, uploading and download
  verification. A missing asset on a mutable release goes through all
  candidate checks.

Run `bash .github/scripts/test-release.sh` on Linux with R, Git and
Python 3 to exercise the safeguards in a disposable repository with
local API stubs.

## Build and verification benchmarks

From the repository root, run `bash .github/scripts/benchmark.sh smoke`
to check the fixtures at small sizes. Use
`bash .github/scripts/benchmark.sh full` for measurements. Both commands
install the newest local `vX.Y.Z` tag and committed `HEAD` in separate
temporary R libraries, then use the same harness on the same machine.
Fetch tags first or pass a baseline as a second argument, for example
`full v0.26.0`. Use a checkout with Git, Bash, tar, the R package build
tools, projr’s required dependencies, testthat and withr. The harness
uses internal functions available in v0.26.0 and current source. It runs
local projects with Git and renv disabled.

The [benchmark
workflow](https://github.com/SATVILab/projr/blob/main/.github/workflows/benchmarks.yaml)
runs the full comparison on the first of each month, on PRs from
`release/*` to `main`, for release candidates and on manual dispatch.
Review the job summary before merging a release PR. Download the
artifact or look under `_tmp/benchmarks/<size>/` locally for
`comparison.md`, `baseline.csv` and `candidate.csv`. Repeat a surprising
measurement on a quiet machine. Runner times have no pass threshold. The
fixtures live under `.github/`, outside package checks.

- Full builds record and verify 100,000 64-byte files in 100 directories
  and three 128 MiB files. A separate archive has 40,000 empty files.
  The explicit file group selects one path in that archive. Full
  verification uses its directory manifest. Corruption checks follow the
  timed reads.
- After warmup, three development builds in one session count completed
  [`fs::file_move()`](https://fs.r-lib.org/reference/file_move.html)
  calls replacing ignore files. A generated history has 250 completed
  builds sharing a 10,000-file snapshot until one file changes in the
  last build. Default and explicit comparisons must agree.
- Two failures after capturing output lists and a successful retry share
  one session, with 5,000 files in each of three directories. Separate
  `clear-output: post` builds start with 20,000 files per directory.
  `memory` runs the installed code. The benchmark-only `disk` variant
  saves each list as uncompressed RDS and reads it back just before its
  comparison. Each script rewrites one file per directory. The harness
  checks that only the fresh results survive.

Fixture setup and validation are outside the timed calls. Each CSV row
records wall seconds and the peak parent R heap in MiB, estimated by
adding the separate cell and vector maxima from
[`gc()`](https://rdrr.io/r/base/gc.html) since `gc(reset = TRUE)`. This
upper bound excludes native allocations and child processes. The script
row records its child R heap separately. Build totals include phase
instrumentation and use the largest heap estimate across intervals. The
`temporary_bytes` column counts the logical sizes of recovery and spill
files at script entry, when they all coexist. It excludes filesystem
overhead and unrelated temporary files.

`state_entries` counts run bindings and `state_bytes` sums
[`object.size()`](https://rdrr.io/r/utils/object.size.html) of their
values. These describe reachable bookkeeping at each phase return and
after each build exits, independent of when R returns memory to the OS.
A binding can remain even if its value is NULL. The harness discards
leaked test bindings between scenarios, keeping them across the two
failures and retry.
