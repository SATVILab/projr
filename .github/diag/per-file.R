# Temporary: run selected test files with a timeout (Windows hang hunt).
args <- commandArgs(TRUE)
f <- args[[1]]; reporter <- args[[2]]; timeout <- as.numeric(args[[3]])
t0 <- Sys.time()
out <- processx::run(
  file.path(R.home("bin"), "Rscript.exe"),
  c("-e", sprintf(
    "options(warn = 1); testthat::test_file('%s', package = 'projr', load_package = 'installed', reporter = '%s')",
    file.path("tests/testthat", f), reporter)),
  timeout = timeout, error_on_status = FALSE, stderr_to_stdout = TRUE,
  cleanup_tree = TRUE)
cat(tail(strsplit(out$stdout, "\n")[[1]], 300), sep = "\n")
cat(sprintf("\n%s: %ss timeout=%s status=%s\n", f,
  round(as.numeric(difftime(Sys.time(), t0, units = "secs"))), out$timeout, out$status))
