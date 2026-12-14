library(testthat)
library(projr)

# Only installed-package checks in CRAN mode restrict file discovery.
filter <- NULL
if (projr:::.is_test_cran()) {
  suites <- c(
    "assert-public",
    "build-consent",
    "build-recovery-copy",
    "cas-codec",
    "config-cache",
    "config-trust",
    "dir-clear-safety",
    "errors",
    "get-check",
    "hash-dir-walk",
    "manifest-store",
    "network-hardening",
    "safety-offline",
    "stage-plan",
    "version-validation",
    "workflow-single"
  )
  paths <- file.path("testthat", paste0("test-", suites, ".R"))
  stopifnot(all(file.exists(paths)))
  filter <- paste0("^(", paste(suites, collapse = "|"), ")$")
}

test_check("projr", filter = filter)
