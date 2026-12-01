# Temporary: run each test file in its own process with a timeout (Windows hang hunt).
args <- commandArgs(TRUE)
shard <- as.integer(args[[1]]); n_shard <- as.integer(args[[2]])
files <- sort(list.files("tests/testthat", "^test-.*\\.R$"))
files <- files[seq_along(files) %% n_shard == shard %% n_shard]
res <- data.frame(file = files, secs = NA_real_, status = NA_character_)
for (i in seq_along(files)) {
  f <- files[[i]]
  t0 <- Sys.time()
  out <- tryCatch(processx::run(
    file.path(R.home("bin"), "Rscript.exe"),
    c("-e", sprintf(
      "r <- as.data.frame(testthat::test_file('%s', package = 'projr', load_package = 'installed', reporter = 'summary')); cat('\\nFAILED', sum(r$failed), 'ERROR', sum(r$error), '\\n')",
      file.path("tests/testthat", f))),
    timeout = 300, error_on_status = FALSE, stderr_to_stdout = TRUE,
    cleanup_tree = TRUE),
    error = function(e) list(status = NA, stdout = conditionMessage(e), timeout = FALSE))
  res$secs[i] <- round(as.numeric(difftime(Sys.time(), t0, units = "secs")))
  res$status[i] <- if (isTRUE(out$timeout)) "TIMEOUT" else
    if (grepl("FAILED 0 ERROR FALSE|FAILED 0 ERROR 0", out$stdout)) "ok" else "FAIL"
  cat(sprintf("%-45s %5ss %s\n", f, res$secs[i], res$status[i]))
  if (res$status[i] != "ok") cat(tail(strsplit(out$stdout, "\n")[[1]], 40), sep = "\n")
  flush.console()
}
print(res[res$status != "ok", ])
