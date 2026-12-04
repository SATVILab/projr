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
  local_mocked_bindings(.download_file = function(url, dest, token, ...) {
    writeLines("x", dest)
  })
  target <- list(
    token = NULL,
    files = data.frame(
      url = "https://example.invalid/f.csv?signature=fixture",
      path = "f.csv",
      algo = NA,
      hash = NA
    )
  )
  expect_warning(
    .download_fetch(target, dir, FALSE),
    "Downloaded f\\.csv without a checksum"
  )
  target$files$algo <- "sha256"
  target$files$hash <- strrep("0", 64L)
  expect_error(
    .download_fetch(target, dir, FALSE),
    "^Checksum mismatch for f\\.csv\\.$"
  )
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

test_that("older curl handles still restrict redirects to HTTPS", {
  skip_if(.is_test_select())
  options <- list()
  local_mocked_bindings(
    curl_options = function() c(redir_protocols = 182L),
    handle_setopt = function(handle, ...) {
      options <<- c(options, list(...))
    },
    .package = "curl"
  )
  .http_handle()
  expect_identical(options$redir_protocols, 2L)
})

test_that("GitHub release assets use the expected API and upload origins", {
  skip_if(.is_test_select())
  api <- "https://api.github.com"
  upload <- "https://uploads.github.com/repos/team/repo/releases/9/assets"
  expect_identical(.gh_upload_url(upload, api, "team/repo", 9), upload)
  expect_error(.gh_upload_url(upload, api, "team/other", 9), "repository")
  expect_error(
    .gh_upload_url(upload, "https://enterprise.invalid", "team/repo", 9),
    "origin"
  )
  expect_error(
    .gh_upload_url("https://api.github.com:8443/upload", api, "team/repo", 9),
    "origin"
  )
  expect_error(
    .gh_release_asset_api("team/repo", "invalid", api),
    "GitHub resource ID"
  )
  expect_identical(
    .gh_release_asset_api("team/repo", 1e8, api),
    paste0(api, "/repos/team/repo/releases/assets/100000000")
  )
  expect_error(.github_api_base("http://api.example.org"), "HTTPS")
  expect_error(
    .github_api_base("https://api.example.org/?token=value"),
    "queries"
  )
  expect_identical(
    .auth_github_host("https://api.github.com:8443"),
    "https://api.github.com:8443"
  )
  expect_identical(
    .auth_github_host("https://api.team.ghe.com"),
    "https://team.ghe.com"
  )

  local_mocked_bindings(
    .gh_release_for_upload = function(...) {
      list(
        assets = list(list(name = "sample", id = 1)),
        upload_url = "https://storage.example.invalid/upload"
      )
    },
    .gh_release_asset_delete_id = function(...) stop("unexpected overwrite")
  )
  path <- withr::local_tempfile()
  writeLines("fixture", path)
  expect_error(
    .gh_release_asset_upload_httr(
      "team/repo",
      "archive",
      path,
      "sample",
      TRUE,
      api,
      "fixture"
    ),
    "origin"
  )
})

test_that("historical S3 data is checked before credential resolution", {
  skip_if(.is_test_select())
  local_mocked_bindings(.dep_install_only = function(...) {
    stop("unexpected setup")
  })
  expect_error(
    .s3_client(list(bucket = "bucket", endpoint = "http://store.invalid")),
    "https"
  )
  expect_error(
    .s3_client(list(
      bucket = "bucket",
      endpoint = "https://user@store.invalid"
    )),
    "embedded credentials"
  )
})

test_that("unknown-length HTTP responses respect the tighter byte limit", {
  skip_if(.is_test_select())
  withr::local_envvar(PROJR_MAX_DOWNLOAD_SIZE = "4")
  # Exercise the compatibility path as two chunks without Content-Length.
  local_mocked_bindings(
    curl_version = function() list(version = "8.3.0"),
    curl_fetch_stream = function(url, fun, handle) {
      fun(charToRaw("123"))
      fun(charToRaw("45"))
      list(status_code = 200L)
    },
    .package = "curl"
  )
  expect_error(
    .http_fetch("fixture", .http_handle(), max_bytes = 128L),
    "PROJR_MAX_DOWNLOAD_SIZE"
  )
  withr::local_envvar(PROJR_MAX_DOWNLOAD_SIZE = "5")
  response <- .http_fetch("fixture", .http_handle())
  expect_identical(response$content, charToRaw("12345"))
  dest <- withr::local_tempfile()
  writeLines("existing", dest)
  withr::local_envvar(PROJR_MAX_DOWNLOAD_SIZE = "4")
  expect_error(.download_file("fixture", dest), "size limit")
  expect_identical(readLines(dest), "existing")
})

test_that("GitHub write bodies stay on the original endpoint", {
  skip_if(.is_test_select())
  follows <- logical()
  local_mocked_bindings(
    handle_setopt = function(handle, ...) {
      values <- list(...)
      follows <<- c(follows, values$followlocation)
    },
    .package = "curl"
  )
  local_mocked_bindings(.http_fetch = function(...) {
    list(
      status_code = 200L,
      headers = charToRaw("HTTP/1.1 200 OK\r\n\r\n"),
      content = raw()
    )
  })
  for (method in c("GET", "POST", "PUT", "PATCH", "DELETE")) {
    .gh_request(method, "https://fixture.invalid/path")
  }
  expect_identical(follows, c(TRUE, rep(FALSE, 4L)))
})

.test_http_redirects <- function(respond, env = parent.frame()) {
  requests <- new.env(parent = emptyenv())
  requests$urls <- character()
  requests$headers <- list()
  headers <- NULL
  status <- NULL
  setopt <- curl::handle_setopt
  follow <- TRUE
  local_mocked_bindings(
    curl_version = function() list(version = "7.76.1"),
    handle_setopt = function(handle, ...) {
      follow <<- list(...)$followlocation %||% follow
      setopt(handle, ...)
    },
    handle_setheaders = function(handle, .list) {
      headers <<- .list
      handle
    },
    handle_data = function(handle) list(status_code = status),
    curl_fetch_stream = function(url, fun, handle) {
      expect_false(follow)
      requests$urls <- c(requests$urls, url)
      requests$headers <- c(requests$headers, list(headers))
      response <- respond(url)
      status <<- response$status
      fun(charToRaw(response$body %||% "an intermediate redirect body"))
      list(
        status_code = response$status,
        headers = charToRaw(paste0(
          "HTTP/1.1 ",
          response$status,
          "\r\n",
          if (!is.null(response$location)) {
            paste0("lOcAtIoN: ", response$location, "\r\n")
          },
          "\r\n"
        ))
      )
    },
    .package = "curl",
    .env = env
  )
  withr::local_envvar(PROJR_MAX_DOWNLOAD_SIZE = "1024", .local_envir = env)
  requests
}

test_that("older libcurl follows GitHub redirects without forwarding credentials", {
  skip_if(.is_test_select())
  urls <- c(
    "https://api.example.org/releases/latest",
    "https://api.example.org/assets",
    "https://API.EXAMPLE.ORG:443/assets?file=1",
    "https://api.example.org:8443/assets",
    "https://cdn.example.org/file?signature=fixture",
    "https://api.example.org/final"
  )
  locations <- c(
    "../assets",
    "//API.EXAMPLE.ORG:443/assets?file=1",
    urls[4:6]
  )
  statuses <- c(301L, 302L, 303L, 307L, 308L)
  body <- "final data"
  requests <- .test_http_redirects(function(url) {
    i <- match(url, urls)
    if (i == length(urls)) {
      return(list(status = 200L, body = body))
    }
    list(status = statuses[[i]], location = locations[[i]])
  })
  headers <- c(
    AuThOrIzAtIoN = "Bearer fixture",
    cOoKiE = "id=1",
    Accept = "*/*"
  )
  dest <- withr::local_tempfile()
  response <- .gh_request(
    "GET",
    urls[[1L]],
    headers,
    dest_file = dest,
    max_bytes = 16L
  )
  expect_identical(response$status, 200L)
  expect_identical(response$body_raw, raw())
  expect_identical(readBin(dest, "raw", 16), charToRaw(body))
  expect_identical(requests$urls, urls)
  expect_identical(
    requests$headers,
    c(rep(list(as.list(headers)), 3L), rep(list(list(Accept = "*/*")), 3L))
  )

  body <- strrep("x", 17L)
  expect_error(
    .gh_request("GET", urls[[1L]], headers, dest_file = dest, max_bytes = 16L),
    "Maximum file size exceeded"
  )
  expect_identical(readBin(dest, "raw", 16), charToRaw("final data"))
})

test_that("credentialed reads reject invalid redirects and bound redirect loops", {
  skip_if(.is_test_select())
  location <- "http://api.example.org/downgrade"
  requests <- .test_http_redirects(function(url) {
    list(
      status = 302L,
      location = location
    )
  })
  request <- function() {
    .gh_request(
      "GET",
      "https://api.example.org/file",
      c(Authorization = "fixture")
    )
  }
  expect_error(request(), "HTTPS")
  expect_length(requests$urls, 1L)
  location <- NULL
  expect_error(request(), "Location header")
  expect_length(requests$urls, 2L)
  location <- "/file"
  expect_error(request(), "limit of 10 HTTP redirects")
  expect_length(requests$urls, 13L)
})

test_that("Zenodo draft redirects stay on the API origin with older libcurl", {
  skip_if(.is_test_select())
  api <- "https://zenodo.example.org/api"
  origin <- "zenodo.example.org:443"
  location <- "/redirected"
  requests <- .test_http_redirects(function(url) {
    if (startsWith(url, api)) {
      return(list(status = 302L, location = location))
    }
    list(status = 200L, body = '{"id":1}')
  })
  expect_equal(.zenodo_record_get(api, "draft", "fixture", origin)$id, 1L)
  expect_identical(requests$headers[[2L]]$Authorization, "Bearer fixture")

  location <- "https://cdn.example.org/file"
  dest <- withr::local_tempfile()
  expect_error(
    .zenodo_record_get(api, "draft", "fixture", origin),
    "API origin"
  )
  expect_error(
    .download_file(paste0(api, "/file"), dest, "fixture", origin),
    "API origin"
  )
  expect_length(requests$urls, 4L)
  expect_false(file.exists(dest))

  .download_file(paste0(api, "/file"), dest, "fixture")
  expect_identical(tail(requests$urls, 1L), location)
  expect_null(requests$headers[[6L]]$Authorization)
  expect_identical(readLines(dest, warn = FALSE), '{"id":1}')
})

test_that("runtime readers validate the initial URL before transferring secrets or bytes", {
  skip_if(.is_test_select())
  expect_error(.download_target("url", list(url = "file:///fixture")), "url")
  expect_error(
    .gh_request("GET", "http://fixture.invalid", c(Authorization = "fixture")),
    "HTTPS"
  )
  local_mocked_bindings(
    .s3_client = function() {
      list(generate_presigned_url = function(...) {
        "http://fixture.invalid/file?signature=fixture"
      })
    },
    .s3_bucket = function() "bucket",
    .download_file = function(...) stop("unexpected transfer")
  )
  expect_error(.s3_get("file", withr::local_tempfile()), "https")
})
