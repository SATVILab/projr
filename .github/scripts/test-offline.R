# Run only from the disconnected, credential-free CI test step.
stopifnot(
  identical(Sys.getenv("PROJR_TEST_LIVE_GITHUB"), "false"),
  identical(Sys.getenv("PROJR_AUTO_INSTALL"), "false"),
  identical(Sys.getenv("GIT_ALLOW_PROTOCOL"), "file")
)
if (identical(commandArgs(trailingOnly = TRUE), "check")) {
  Sys.setenv(R_PKG_TEST_LITE = "true", R_REPOSITORIES = "NULL")
  tarball <- pkgbuild::build(dest_path = tempdir())
  dir.create("test-results", showWarnings = FALSE)
  status <- system2(
    file.path(R.home("bin"), "R"),
    c(
      "CMD",
      "check",
      "--no-manual",
      "--output=test-results",
      shQuote(tarball)
    )
  )
  quit(status = status)
}

Sys.setenv(
  NOT_CRAN = "true",
  R_PKG_TEST_LITE = "false",
  R_PKG_TEST_CRAN = "false"
)
flags <- Sys.getenv(c(
  "NOT_CRAN",
  "R_PKG_TEST_LITE",
  "R_PKG_TEST_CRAN",
  "PROJR_TEST_LIVE_GITHUB",
  "PROJR_TEST_RENV"
))
print(flags)
dir.create("test-results", showWarnings = FALSE)
testthat::set_max_fails(Inf)
files <- c(
  list.files("R", pattern = "[.]R$", full.names = TRUE),
  list.files("tests", pattern = "[.]R$", full.names = TRUE, recursive = TRUE)
)
invisible(lapply(files, parse))
invisible(jsonlite::fromJSON(".devcontainer/devcontainer.json"))

results <- tryCatch(
  as.data.frame(testthat::test_local(
    reporter = "summary",
    stop_on_failure = FALSE
  )),
  error = function(e) {
    writeLines(conditionMessage(e), "test-results/full-error.txt")
    stop(e)
  }
)
results$result <- NULL
write.csv(results, "test-results/full.csv", row.names = FALSE)
cleanup <- results[results$file == "test-build-pre-clear-comprehensive.R", ]
totals <- list(
  flags = as.list(flags),
  tests = nrow(results),
  passed = sum(results$passed),
  failed = sum(results$failed),
  errors = sum(results$error),
  warnings = sum(results$warning),
  skipped = sum(results$skipped),
  cleanup = sum(!cleanup$skipped & cleanup$passed > 0)
)
jsonlite::write_json(
  totals,
  "test-results/full-totals.json",
  auto_unbox = TRUE,
  pretty = TRUE
)
print(totals)
if (totals$cleanup < 12 || any(cleanup$skipped)) {
  stop("Expected all 12 comprehensive pre-clear tests to run.")
}
if (totals$failed || totals$errors) {
  quit(status = 1L)
}
