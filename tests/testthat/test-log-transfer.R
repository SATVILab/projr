test_that("downloads log their start, progress and end without the URL query", {
  skip_if(.is_test_select())
  log <- withr::local_tempfile(lines = "")
  withr::local_envvar(
    PROJR_BUILD_LOG = log,
    PROJR_LOG_DETAILED = "TRUE",
    PROJR_LOG_PROGRESS_SECONDS = "0.001",
    PROJR_OUTPUT_LEVEL = "none"
  )
  handle <- curl::new_handle()
  finish <- .transfer_log_start(
    handle,
    "raw-data-v1.zip",
    "https://files.example.org/x?token=secret"
  )
  .transfer_log_progress(
    "raw-data-v1.zip",
    c(2048, 1024),
    Sys.time() - 2,
    Sys.time()
  )
  finish(list(status_code = 200L))
  text <- readLines(log)
  expect_true(any(grepl(
    "Downloading raw-data-v1.zip from files.example.org",
    text
  )))
  expect_true(any(grepl("raw-data-v1.zip: 1 Kb of 2 Kb \\(50%", text)))
  expect_true(any(grepl("Downloaded raw-data-v1.zip: ", text)))
  expect_false(any(grepl("secret", text)))
})

test_that("a failed transfer and timed steps are logged", {
  skip_if(.is_test_select())
  log <- withr::local_tempfile(lines = "")
  withr::local_envvar(
    PROJR_BUILD_LOG = log,
    PROJR_LOG_DETAILED = "TRUE",
    PROJR_OUTPUT_LEVEL = "none"
  )
  finish <- .transfer_log_start(curl::new_handle(), "a.zip", "https://h/a")
  finish(error = simpleError("timed out"))
  expect_identical(.transfer_log_step("Extracted", "a.zip", 1 + 1), 2)
  text <- readLines(log)
  expect_true(any(grepl("Downloading a.zip failed after .*: timed out", text)))
  expect_true(any(grepl("Extracted a.zip in 0s", text)))
  expect_identical(.transfer_duration_format(3725), "1h 02m")
  expect_identical(.transfer_duration_format(125), "2m 05s")
})

test_that("transfers are not logged without a log or debug output", {
  skip_if(.is_test_select())
  withr::local_envvar(PROJR_BUILD_LOG = "", PROJR_OUTPUT_LEVEL = "std")
  handle <- curl::new_handle()
  finish <- .transfer_log_start(handle, "a.zip", "https://h/a")
  expect_null(finish(list(status_code = 200L)))
})
