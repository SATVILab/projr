# Run the project's local workflow fixtures without external accounts.
args <- commandArgs(trailingOnly = TRUE)
tiers <- c("smoke", "standard", "comprehensive")
tier <- if (length(args)) args[[1L]] else "smoke"
if (length(args) > 1L || !tier %in% tiers) {
  stop(
    "Usage: Rscript --vanilla .github/scripts/test-workflows.R ",
    "[smoke|standard|comprehensive]",
    call. = FALSE
  )
}
if (!file.exists("DESCRIPTION") || !dir.exists("tests/testthat")) {
  stop("Run this command from the projr source checkout.", call. = FALSE)
}
description <- read.dcf("DESCRIPTION", fields = c("Imports", "LinkingTo"))
dependencies <- unlist(strsplit(description[1L, ], ",", fixed = TRUE))
dependencies <- trimws(sub("\\(.*", "", dependencies))
packages <- unique(c(
  "testthat",
  "pkgload",
  "decor",
  "gert",
  "usethis",
  if (tier != "smoke") c("bookdown", "rmarkdown"),
  dependencies
))
missing <- packages[
  !vapply(
    packages,
    function(package) {
      length(find.package(package, quiet = TRUE)) > 0L
    },
    logical(1L)
  )
]
if (length(missing)) {
  stop(
    "Missing R packages for the workflow tests: ",
    paste(missing, collapse = ", "),
    ". Install the check dependencies listed in .github/live-remotes.md.",
    call. = FALSE
  )
}
if (tier != "smoke") {
  pandoc <- rmarkdown::find_pandoc(cache = FALSE)
  if (pandoc$version < "2.8") {
    stop(
      "The ",
      tier,
      " workflow tests require Pandoc 2.8 or newer for Bookdown. ",
      "Install Pandoc and put it on PATH, then rerun. See .github/live-remotes.md.",
      call. = FALSE
    )
  }
  # Preserve the detected renderer when the test setup switches HOME.
  Sys.setenv(RSTUDIO_PANDOC = normalizePath(pandoc$dir))
}

# The test setup supplies a temporary home and Git identity. Remove inherited
# credentials, external endpoints and project settings before loading it.
inherited <- names(Sys.getenv())
Sys.unsetenv(grep(
  "^(AWS_|GIT_|GH_|GITHUB_|HF_|HUGGING_FACE_|OSF_|PROJR_|RENV_|R_PKG_TEST_|ZENODO_)",
  inherited,
  value = TRUE
))
Sys.setenv(
  GIT_ALLOW_PROTOCOL = "file",
  PROJR_AUTO_INSTALL = "false",
  PROJR_TEST_LIVE_GITHUB = "false",
  PROJR_TEST_RENV = "false",
  NOT_CRAN = "true"
)

suites <- c("source-direct-local", "source-project", "workflow-single")
if (tier %in% c("standard", "comprehensive")) {
  suites <- c(
    suites,
    "comp",
    "get-check",
    "remote-local",
    "remote-registry",
    "restore-checked-build",
    "source",
    "source-download",
    "source-identity",
    "source-select",
    "yml-remote-add"
  )
}
if (tier == "comprehensive") {
  suites <- c(
    suites,
    "build-cas-safety",
    "build-defaults",
    "build-engines",
    "build-lock",
    "build-recovery",
    "build-root",
    "cas-read",
    "local-archive-case",
    "local-archive-layout",
    "log-transfer",
    "path-allow",
    "publication-recovery",
    "publication-retry",
    "reconcile",
    "reproduce-compare",
    "reproduce-current",
    "safety-offline",
    "stage-build",
    "stage-declarations",
    "yml-check"
  )
}
files <- file.path("tests/testthat", paste0("test-", suites, ".R"))
if (any(!file.exists(files))) {
  stop(
    "Missing workflow suites: ",
    paste(files[!file.exists(files)], collapse = ", ")
  )
}
message("Local ", tier, " workflow suites: ", paste(suites, collapse = ", "))
testthat::set_max_fails(Inf)
results <- as.data.frame(testthat::test_local(
  filter = paste0("^(", paste(suites, collapse = "|"), ")$"),
  reporter = "summary",
  stop_on_failure = FALSE
))
message(
  nrow(results),
  " cases, ",
  sum(results$passed),
  " passing expectations, ",
  sum(results$skipped),
  " skipped cases, ",
  sum(results$warning),
  " warnings, ",
  sum(results$failed),
  " failures and ",
  sum(results$error),
  " errors."
)
if (!nrow(results) || any(results$failed > 0 | results$error)) {
  quit(status = 1L)
}
