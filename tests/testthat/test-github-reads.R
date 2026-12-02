test_that("GitHub reads retry transient errors and honour rate limit headers", {
  skip_if(.is_test_select())
  statuses <- c(502L, 429L, 403L, 200L)
  calls <- 0L
  delays <- numeric()
  local_mocked_bindings(.gh_read_sleep = function(seconds) {
    delays <<- c(delays, seconds)
  })
  .test_github_request(function(req) {
    calls <<- calls + 1L
    response <- .test_github_response(statuses[calls])
    if (response$status == 429L) {
      response$headers[["retry-after"]] <- "5"
    }
    if (response$status == 403L && calls == 3L) {
      response$headers[["x-ratelimit-remaining"]] <- "0"
    }
    response
  })
  expect_identical(.gh_get("https://fixture.invalid", character())$status, 200L)
  expect_length(delays, 3L)
  expect_gte(delays[2L], 5)
  statuses <- c(403L, 401L, 404L)
  calls <- 0L
  for (status in statuses) {
    expect_identical(
      .gh_get("https://fixture.invalid", character())$status,
      status
    )
  }
  expect_length(delays, 3L)
})

test_that("a broken GitHub connection retries at most four times", {
  skip_if(.is_test_select())
  calls <- 0L
  local_mocked_bindings(.gh_read_sleep = function(seconds) NULL)
  .test_github_request(function(req) {
    calls <<- calls + 1L
    stop(errorCondition(
      "connection lost",
      class = c("curl_error_recv_error", "curl_error")
    ))
  })
  expect_error(
    .gh_get("https://fixture.invalid", character()),
    "connection lost"
  )
  expect_identical(calls, 4L)
})

test_that("release listings revalidate by ETag and use the resolved credential", {
  skip_if(.is_test_select())
  calls <- 0L
  .test_github_request(function(req) {
    calls <<- calls + 1L
    expect_identical(unname(req$headers["Authorization"]), "token private")
    if (calls == 2L) {
      expect_identical(unname(req$headers["If-None-Match"]), '"test"')
      return(.test_github_response(304L))
    }
    result <- .test_github_response(200L, list(id = 12, assets = list()))
    result$headers$etag <- '"test"'
    result
  })
  tag <- basename(tempfile())
  read <- function() {
    .gh_read_release("org/project", tag, "private", "https://fixture.invalid")
  }
  expect_identical(read(), read())
})
