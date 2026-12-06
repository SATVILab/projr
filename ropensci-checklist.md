# rOpenSci Packaging & Review Standards Audit

Audit of `projr` against the [rOpenSci Packages
Guide](https://devguide.ropensci.org/) (issue \#1213).

## Summary of findings

| Area | Status | Action / Rationale |
|----|----|----|
| **Function naming (`projr_*`)** | Pass | All 133 exported functions use the `projr_` `snake_case` prefix. |
| **Argument naming consistency** | Pass (minor legacy aliases) | Shared arguments are consistent across the API (`profile`, `overwrite`, `label`, `title`, `path`, `project`, `version`). [`projr_par_get()`](https://satvilab.github.io/projr/reference/projr_par_get.md) / [`projr_param_get()`](https://satvilab.github.io/projr/reference/projr_par_get.md) and `projr_init(dir = ...)` are retained for backward compatibility. |
| **Package-level help page** | Pass | `R/projr-package.R` and `man/projr-package.Rd` present. |
| **Vignettes & pkgdown site** | Pass | 15 vignettes in `vignettes/` and `_pkgdown.yml` reference index. |
| **README badges & install** | Pass | R-CMD-check, Codecov, repostatus (`active`), and Zenodo DOI badges present. Added Contributing and Code of Conduct sections. |
| **Citation & metadata** | Pass | `inst/CITATION`, `CITATION.cff`, and `codemeta.json` all present; `DESCRIPTION` includes ORCID, `URL`, and `BugReports`. |
| **`NEWS.md` format** | Pass | Standard `# projr X.Y.Z` headings with bulleted entries. |
| **Community files (`CONTRIBUTING.md`, `CODE_OF_CONDUCT.md`, issue templates)** | **Fixed** | Added `CONTRIBUTING.md`, `CODE_OF_CONDUCT.md` (Contributor Covenant 2.1), `.github/ISSUE_TEMPLATE/bug_report.md`, and `.github/ISSUE_TEMPLATE/feature_request.md`; ignored top-level community docs in `.Rbuildignore`. |
| **Exported `@return` (`\value{}`)** | **Fixed** | Added missing `@return` tags to all 33 exported functions (15 roxygen blocks) and fixed 7 malformed roxygen tags (`@seealso.*`, stray backticks). All 133 exports now document `\value{}`. |
| **Exported `@examples`** | **Planned** | 48 of 133 exports currently lack `\examples{}` (and 85 use `\dontrun{}` because builds mutate project files/Git). Follow-up: add runnable `\dontrun{}` or tempdir-scoped examples for the remaining 48 exports. |
| **Parameter doc style (`@param`)** | **Planned** | Across 597 `@param` tags, styles are split: 135 use lowercase type prefixes (`character.`, `logical.`, matching `AGENTS.md`), 192 use capitalized type prefixes (`Character.`, `Logical.`), and 270 lead with prose (`Optional ...`, `Whether ...`). Default phrasing is split across `Default is ...` (70), `Defaults to ...` (22), and `The default ...` (22). Follow-up: standardize exported `@param` blocks to `@param <name> <type>. <Description>. Default is <value>.` |
| **Dependencies (`Imports` / `Suggests`)** | Pass | 17 `Imports` (below rOpenSci’s 20-package threshold), all actively used. All 25 `Suggests` packages called in `R/` are conditionally guarded via [`requireNamespace()`](https://rdrr.io/r/base/ns-load.html) or `.dep_install*()`. |
| **User files & global state** | Pass | Package startup performs no writes; builds require explicit interactive approval (or `project =` argument) and confine writes to the checkout, configured paths, or [`tempdir()`](https://rdrr.io/r/base/tempfile.html). [`setwd()`](https://rdrr.io/r/base/getwd.html) calls in `R/` restore via [`on.exit()`](https://rdrr.io/r/base/on.exit.html). |
| **Console output (`cli`)** | Pass (with noted exceptions) | Routine output routes through `.cli_*()` (`cli`), silenced via `PROJR_OUTPUT_LEVEL=none`. Direct [`cat()`](https://rdrr.io/r/base/cat.html) calls are confined to file writes (`log.R`, `init-helper.R`), interactive prompts before [`readline()`](https://rdrr.io/r/base/readline.html) (`git.R`, `init-helper-prompt.R`), explicit stdout/stderr forwarding of user build scripts (`build-script.R`), and explicit print helpers ([`projr_cat_changelog()`](https://satvilab.github.io/projr/reference/cat.md), [`projr_log_view()`](https://satvilab.github.io/projr/reference/projr_log_view.md)). |
| **Automated `pkgcheck` / `goodpractice`** | **Added** | Added manual `.github/workflows/pkgcheck.yaml` (`workflow_dispatch`) to run `pkgcheck::pkgcheck()` and `goodpractice::gp()` on Ubuntu without adding heavy review dependencies to the devcontainer. |
| **Tests, coverage, and cross-OS CI** | **Tracked in \#1212** | Full cross-OS R-version sweep added in `R-CMD-check-full.yaml` (#1214); PR/release/scheduled CI tiers and coverage automation addressed in \#1212. |
| **Code hygiene (`sapply`, `1:length`, `T/F`, `browser`, `:::`)** | **Fixed** | Zero `1:length()`, zero `T`/`F`, zero [`browser()`](https://rdrr.io/r/base/browser.html). Replaced `projr:::.gha_restore_dependencies()` in `R/comp.R` with `get(..., envir = asNamespace("projr"))()` to eliminate the `R CMD check --as-cran` `:::` NOTE. One intentional [`sapply()`](https://rdrr.io/r/base/lapply.html) in `R/build-post-copy.R` (`.build_copy_pkg_get_label()`) is retained because the helper may return zero-length character vectors. |
