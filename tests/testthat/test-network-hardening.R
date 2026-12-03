# Network requests use https, verify where they can and never wait forever.

test_that("url remotes must use https", {
  skip_if(.is_test_select())
  expect_error(
    .yml_check_remote_download(
      "url",
      list(data = list(url = "http://example.org/data.zip"))
    ),
    "url"
  )
  expect_no_error(.yml_check_remote_download(
    "url",
    list(data = list(url = "https://example.org/data.zip"))
  ))
})

test_that("S3 endpoints use https except on localhost", {
  skip_if(.is_test_select())
  check <- function(endpoint) {
    .yml_check_remote_s3(list(bucket = "b", endpoint = endpoint), "s3.x")
  }
  expect_error(check("http://minio.example.org"), "https")
  expect_error(check("http://localhost.evil.example"), "https")
  expect_no_error(check("https://s3.example.org"))
  expect_no_error(check("http://localhost:9000"))
  expect_no_error(check("http://127.0.0.1:9000/"))
})

test_that("only api.github.com counts as github.com", {
  skip_if(.is_test_select())
  expect_identical(
    .auth_github_host("https://api.github.com"),
    "https://github.com"
  )
  expect_identical(
    .auth_github_host("https://api.github.com.evil.example/api/v3"),
    "https://api.github.com.evil.example"
  )
  expect_identical(
    .auth_github_host("https://ghe.example.org/api/v3"),
    "https://ghe.example.org"
  )
})

test_that("downloads without a checksum are flagged", {
  skip_if(.is_test_select())
  dir <- withr::local_tempdir()
  local_mocked_bindings(.download_file = function(url, dest, token) {
    writeLines("x", dest)
  })
  target <- list(
    token = NULL,
    files = data.frame(
      url = "https://example.invalid/f.csv",
      path = "f.csv",
      algo = NA,
      hash = NA
    )
  )
  expect_warning(.download_fetch(target, dir, FALSE), "without a checksum")
})

test_that("GitHub reads stop instead of waiting a long time", {
  skip_if(.is_test_select())
  local_mocked_bindings(.gh_read_sleep = function(seconds) {
    stop("should not sleep")
  })
  .test_github_request(function(req) {
    response <- .test_github_response(429L)
    response$headers[["retry-after"]] <- "3600"
    response
  })
  expect_error(.gh_get("https://fixture.invalid", character()), "rate limit")
})
