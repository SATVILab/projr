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

test_that("a failed upload is logged as failed", {
  skip_if(.is_test_select())
  skip_if(.is_test_cran())
  log <- withr::local_tempfile(lines = "")
  withr::local_envvar(
    PROJR_BUILD_LOG = log,
    PROJR_LOG_DETAILED = "TRUE",
    PROJR_OUTPUT_LEVEL = "none"
  )
  body <- withr::local_tempfile(fileext = ".zip", lines = "payload")
  # Nothing listens on port 1, so the connection is refused at once.
  expect_error(.gh_request(
    "PUT",
    "https://127.0.0.1:1/upload",
    body_file = body
  ))
  text <- readLines(log)
  expect_true(any(grepl(
    paste0("Uploading ", basename(body), " to 127.0.0.1"),
    text,
    fixed = TRUE
  )))
  expect_true(any(grepl(
    paste0("Uploading ", basename(body), " failed after"),
    text,
    fixed = TRUE
  )))
})

test_that("file uploads close their connection after failures and retries", {
  skip_if(.is_test_select())
  body <- withr::local_tempfile()
  payload <- charToRaw("upload payload")
  writeBin(payload, body)
  withr::local_envvar(
    PROJR_ZENODO_API = "https://zenodo.fixture.invalid/api",
    ZENODO_TOKEN = "fixture-token"
  )

  body_options <- NULL
  local_mocked_bindings(
    handle_setopt = function(handle, ...) {
      opts <- list(...)
      if (!is.null(opts$readfunction)) body_options <<- opts
    },
    .package = "curl"
  )
  is_open <- function() body %in% showConnections()[, "description"]
  calls <- 0L
  local_mocked_bindings(.gh_request_fetch = function(...) {
    expect_false(is_open())
    calls <<- calls + 1L
    if (calls == 1L) {
      expect_identical(body_options$readfunction(3L), payload[1:3])
      stop("upload interrupted", call. = FALSE)
    }

    # With a known length curl can finish without a short read.
    expect_identical(body_options$readfunction(length(payload)), payload)
    body_options$seekfunction(0)
    expect_identical(body_options$readfunction(length(payload)), payload)
    status <- if (calls == 2L) 429L else 201L
    list(
      status_code = status,
      headers = charToRaw(sprintf(
        "HTTP/1.1 %s\r\nRetry-After: 0\r\n\r\n",
        status
      )),
      content = raw()
    )
  })
  expect_error(
    .gh_request("PUT", "https://fixture.invalid/upload", body_file = body),
    "upload interrupted"
  )
  expect_false(is_open())
  reply <- .zen_call("PUT", "files/a/payload", "test upload", body_file = body)
  expect_identical(reply$status, 201L)
  expect_identical(calls, 3L)
  expect_false(is_open())
})

test_that("a logged session writes its own log under .projr/logs", {
  skip_if(.is_test_select())
  project <- .test_setup_project(git = FALSE, rm_engine = TRUE)
  withr::local_envvar(PROJR_BUILD_LOG = NA, PROJR_LOG_DETAILED = "FALSE")
  usethis::with_project(project, {
    expect_identical(.log_session("source", FALSE, 1), 1)
    expect_length(list.files(file.path(".projr", "logs", "source")), 0L)
    expect_error(
      .log_session("source", TRUE, {
        .cli_debug("inside the session")
        stop("fetch failed")
      }),
      "fetch failed"
    )
    logs <- list.files(
      file.path(".projr", "logs", "source", "output"),
      recursive = TRUE,
      full.names = TRUE
    )
    expect_length(logs, 1L)
    text <- readLines(logs)
    expect_true(any(grepl("inside the session", text)))
    expect_true(any(grepl("FAILED", text)))
    expect_identical(Sys.getenv("PROJR_LOG_DETAILED"), "FALSE")
    expect_identical(Sys.getenv("PROJR_BUILD_LOG", NA), NA_character_)
    expect_error(projr_source(log = "yes"), "log")
  })
})
