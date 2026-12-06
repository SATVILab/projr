# Test strategy

This document records which tests run where, on which platforms and R
versions, and why (issue \#1212).

## Test modes

| Mode | Activation | Scope | Target runtime (Ubuntu) |
|----|----|----|----|
| **CRAN** | `R_PKG_TEST_CRAN=true` (auto-set by `tests/testthat/setup.R` under `R CMD check` when `NOT_CRAN` is not true) | Fast, offline unit tests (~535 of 2,100 tests; skips slow renderers, builds, and comprehensive matrices) | \< 2 min |
| **LITE** | `NOT_CRAN=true`, `R_PKG_TEST_LITE=true` (`.test_set_lite()`) | Core suite including mocked remotes and document renders (~2,010 of 2,100 tests; skips exhaustive parameter matrices) | ~3–5 min |
| **Full** | `NOT_CRAN=true`, `R_PKG_TEST_LITE=false` | Entire offline suite (~2,100 tests across 179 files) | ~6–8 min (Ubuntu), ~30 min (Windows) |
| **Select** | `R_PKG_TEST_SELECT=true` (`.test_set_select()`) | Local debugging of individual tests | Seconds |

CRAN mode intentionally skips ~1,565 slow/integration tests to stay well
within CRAN’s check-time budget. Because CRAN mode is not representative
of full package behaviour, CI runs **LITE** or **Full**
(`NOT_CRAN=true`) rather than CRAN mode, reserving CRAN mode for
explicit `--as-cran` validation via manual dispatch.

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
- Slow full runs (notably Windows, ~30 min) are kept out of ordinary PRs
  and run on release PRs, weekly schedules, and manual dispatches with a
  90-minute timeout. Suite sharding is deferred until a single full OS
  run exceeds ~60 minutes.
- `R-CMD-check.yaml` uploads check outputs and snapshots on failure
  (`upload-snapshots: true`). Weekly runs on all OSes surface platform
  regressions and flakes between releases.
- Coverage is reported to Codecov from `main` and weekly runs using
  `.github/codecov.yml` (`target: auto`, `threshold: 1%`,
  `informational: true`).
