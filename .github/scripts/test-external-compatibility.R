specs <- strsplit(trimws(Sys.getenv("PROJR_COMPAT_PACKAGES")), "[[:space:]]+")[[
  1L
]]
for (spec in specs) {
  fields <- strsplit(spec, "@", fixed = TRUE)[[1L]]
  installed <- packageVersion(fields[[1L]])
  cat(fields[[1L]], as.character(installed), "\n")
  if (length(fields) == 2L && installed != fields[[2L]]) {
    stop("Expected ", spec, " but installed ", installed, call. = FALSE)
  }
}
cat(R.version.string, "\n")
expected_r <- Sys.getenv("PROJR_COMPAT_R", "release")
stopifnot(expected_r == "release" || getRversion() == expected_r)
stopifnot(requireNamespace("gitcreds", quietly = TRUE))
cat("libcurl", curl::curl_version()$version, "\n")
stopifnot(all(nzchar(Sys.which(c("quarto", "pandoc", "git", "uv")))))
testthat::test_local(
  filter = paste0(
    "^(external-compat|build-html|buildlog|cache|cite|network-hardening|",
    "publication-git|publication-retry|remote-hf|remote-s3|uv)$"
  ),
  reporter = "summary",
  stop_on_failure = TRUE
)

# A top-level loop used to run four unrelated backend tests before this case.
if (packageVersion("testthat") >= "3.2.0") {
  case <- "stage parameters can be raw files but not declared outputs"
  selected <- as.data.frame(testthat::test_file(
    "tests/testthat/test-build-files.R",
    desc = case,
    package = "projr",
    load_package = "source",
    reporter = "summary",
    stop_on_failure = TRUE
  ))
  stopifnot(
    identical(selected$test, case),
    !selected$skipped,
    selected$passed > 0
  )
}
