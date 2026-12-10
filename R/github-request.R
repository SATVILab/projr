# GitHub HTTP transport
# ---------------------
# Every GitHub REST and release-asset request goes through `.gh_request()`,
# which is also the seam the tests mock.

#' Send one HTTP request to GitHub
#'
#' @description
#' GET requests follow HTTPS redirects. Credentials stay with the original
#' origin, even when a release asset is hosted elsewhere.
#'
#' @param method Character string. HTTP method (`"GET"`, `"POST"`,
#'   `"DELETE"`, ...).
#' @param url Character string. Request URL, including any query string.
#' @param headers Named character vector of request headers.
#' @param body_json List or `NULL`. Encoded as the JSON request body.
#' @param body_file Character string or `NULL`. Path to a file streamed from
#'   disk as the raw request body.
#' @param dest_file Character string or `NULL`. Write the response body to
#'   this file instead of keeping it in memory.
#' @param max_bytes Optional upper bound on bytes written to `dest_file`.
#'
#' @return A list with `status` (integer), `headers` (named list, lower-case
#'   names) and `body_raw` (raw vector; empty when `dest_file` is used).
#' @keywords internal
.gh_request <- function(
  method,
  url,
  headers = character(),
  body_json = NULL,
  body_file = NULL,
  dest_file = NULL,
  max_bytes = NULL
) {
  method <- toupper(method)
  # Writes can carry release assets or JSON; redirects may replay that body.
  follow <- identical(method, "GET")
  credentialed <- any(tolower(names(headers)) %in% c("authorization", "cookie"))
  if (!follow) {
    .https_origin(url, "GitHub")
  }
  handle <- .http_handle()
  curl::handle_setopt(handle, useragent = .gh_request_useragent())
  switch(
    method,
    GET = curl::handle_setopt(handle, httpget = TRUE),
    POST = curl::handle_setopt(handle, post = TRUE),
    curl::handle_setopt(handle, customrequest = method)
  )
  if (!is.null(body_json)) {
    json <- jsonlite::toJSON(
      .gh_request_compact(body_json),
      auto_unbox = TRUE,
      digits = 22
    )
    curl::handle_setopt(
      handle,
      postfields = charToRaw(enc2utf8(as.character(json)))
    )
  } else if (!is.null(body_file)) {
    close_body <- .gh_request_stream_file(handle, body_file)
    on.exit(close_body(), add = TRUE)
    finish_upload <- .transfer_log_start(
      handle,
      basename(body_file),
      url,
      "upload"
    )
  } else if (identical(method, "POST")) {
    curl::handle_setopt(handle, postfields = raw())
  }
  resp <- tryCatch(
    .gh_request_fetch(
      url,
      handle,
      headers,
      follow,
      credentialed,
      dest_file,
      max_bytes
    ),
    error = function(e) {
      if (!is.null(body_file)) {
        finish_upload(error = e)
      }
      stop(e)
    }
  )
  if (!is.null(body_file)) {
    finish_upload(resp)
  }
  list(
    status = as.integer(resp$status_code),
    headers = curl::parse_headers_list(resp$headers),
    body_raw = if (is.null(dest_file)) resp$content else raw()
  )
}

.gh_request_fetch <- function(
  url,
  handle,
  headers,
  follow,
  credentialed,
  dest_file,
  max_bytes
) {
  if (follow && credentialed) {
    .http_fetch_redirects(url, handle, headers, "GitHub", dest_file, max_bytes)
  } else {
    curl::handle_setopt(handle, followlocation = follow)
    if (length(headers)) {
      curl::handle_setheaders(handle, .list = as.list(headers))
    }
    .http_fetch(url, handle, dest_file, max_bytes)
  }
}

# Stream `path` as the request body without reading it into memory (the
# options httr::upload_file() used). The seek callback lets libcurl rewind
# when it must resend the body. The caller closes the file when the request
# ends, since libcurl can stop reading without reaching EOF.
.gh_request_stream_file <- function(handle, path) {
  con <- NULL
  open_con <- function() {
    if (is.null(con)) {
      con <<- file(path, "rb")
    }
    con
  }
  curl::handle_setopt(
    handle,
    post = TRUE,
    readfunction = function(nbytes, ...) readBin(open_con(), "raw", nbytes),
    seekfunction = function(offset, ...) {
      seek(open_con(), where = offset)
    },
    postfieldsize_large = file.size(path)
  )
  invisible(function() {
    if (!is.null(con)) close(con)
  })
}

# Drop NULL elements, as httr did before encoding a JSON body.
.gh_request_compact <- function(x) {
  x[!vapply(x, is.null, logical(1))]
}

# Whether libcurl is at least `version`. Builds such as "8.14.1-DEV" carry a
# suffix that numeric_version() rejects, so compare the leading numbers and
# treat an unparseable version as older.
.curl_version_at_least <- function(
  version,
  current = curl::curl_version()$version
) {
  current <- regmatches(current, regexpr("^[0-9]+([.][0-9]+)*", current))
  length(current) == 1L && numeric_version(current) >= version
}

.gh_request_useragent <- function() {
  paste0(
    "libcurl/",
    curl::curl_version()$version,
    " r-curl/",
    utils::packageVersion("curl"),
    " projr/",
    getNamespaceVersion("projr")
  )
}

# Parse a JSON response body into lists (objects and arrays alike), or NULL
# for an empty body.
.gh_response_json <- function(resp) {
  if (length(resp$body_raw) == 0L) {
    return(NULL)
  }
  jsonlite::fromJSON(.gh_response_text(resp), simplifyVector = FALSE)
}

.gh_response_text <- function(resp) {
  text <- rawToChar(resp$body_raw)
  Encoding(text) <- "UTF-8"
  text
}

# Stop unless the response succeeded, with httr::stop_for_status()'s message:
# "Not Found (HTTP 404). Failed to <task>."
.gh_response_check <- function(resp, task = NULL) {
  status <- resp$status
  if (status < 300L) {
    return(invisible(resp))
  }
  message <- paste0(
    .gh_http_reason(status),
    " (HTTP ",
    status,
    ").",
    if (!is.null(task)) paste0(" Failed to ", task, ".")
  )
  http_class <- paste0(
    "http_",
    unique(c(status, (status %/% 100L) * 100L, "error"))
  )
  stop(structure(
    list(message = message, call = NULL),
    class = c(http_class, "error", "condition")
  ))
}

.gh_http_reason <- function(status) {
  reasons <- c(
    "300" = "Multiple Choices",
    "301" = "Moved Permanently",
    "302" = "Found",
    "303" = "See Other",
    "304" = "Not Modified",
    "305" = "Use Proxy",
    "307" = "Temporary Redirect",
    "308" = "Permanent Redirect",
    "400" = "Bad Request",
    "401" = "Unauthorized",
    "402" = "Payment Required",
    "403" = "Forbidden",
    "404" = "Not Found",
    "405" = "Method Not Allowed",
    "406" = "Not Acceptable",
    "407" = "Proxy Authentication Required",
    "408" = "Request Timeout",
    "409" = "Conflict",
    "410" = "Gone",
    "411" = "Length Required",
    "412" = "Precondition Failed",
    "413" = "Request Entity Too Large",
    "414" = "Request-URI Too Long",
    "415" = "Unsupported Media Type",
    "416" = "Requested Range Not Satisfiable",
    "417" = "Expectation Failed",
    "418" = "I'm a teapot",
    "421" = "Misdirected Request",
    "422" = "Unprocessable Entity",
    "423" = "Locked",
    "424" = "Failed Dependency",
    "426" = "Upgrade Required",
    "428" = "Precondition Required",
    "429" = "Too Many Requests",
    "431" = "Request Header Fields Too Large",
    "451" = "Unavailable For Legal Reasons",
    "500" = "Internal Server Error",
    "501" = "Not Implemented",
    "502" = "Bad Gateway",
    "503" = "Service Unavailable",
    "504" = "Gateway Timeout",
    "505" = "HTTP Version Not Supported",
    "511" = "Network Authentication Required"
  )
  reason <- unname(reasons[as.character(status)])
  if (is.na(reason)) "Unknown HTTP status" else reason
}

# Retry reads only. A reply can be lost after a successful write, so callers
# that send data must reconcile it themselves.
.gh_get <- function(url, headers, dest_file = NULL, ...) {
  for (attempt in seq_len(4L)) {
    response <- tryCatch(
      .gh_request("GET", url, headers, dest_file = dest_file, ...),
      curl_error = identity
    )
    failed <- inherits(response, "curl_error")
    if (failed) {
      # DNS, connection, timeout, partial transfer and send/receive errors.
      retry <- inherits(
        response,
        c(
          "curl_error_couldnt_resolve_proxy",
          "curl_error_couldnt_resolve_host",
          "curl_error_couldnt_connect",
          "curl_error_operation_timedout",
          "curl_error_partial_file",
          "curl_error_send_error",
          "curl_error_recv_error",
          "curl_error_got_nothing",
          "curl_error_http2",
          "curl_error_http2_stream"
        )
      )
    } else {
      retry <- response$status >= 500L ||
        response$status == 429L ||
        (response$status == 403L &&
          (identical(response$headers[["x-ratelimit-remaining"]], "0") ||
            !is.null(response$headers[["retry-after"]])))
    }
    if (!retry || attempt == 4L) {
      if (failed) {
        stop(response)
      }
      return(response)
    }
    # Network retries must leave the analysis's R random-number stream intact.
    jitter <- strtoi(
      substr(uuid::UUIDgenerate(use.time = FALSE), 1L, 2L),
      16L
    ) /
      255
    delay <- (0.5 + jitter / 2) * 2^(attempt - 1L)
    after <- response$headers[["retry-after"]]
    if (!is.null(after)) {
      seconds <- suppressWarnings(as.numeric(after))
      if (is.na(seconds)) {
        seconds <- as.numeric(curl::parse_date(after)) - as.numeric(Sys.time())
      }
      delay <- max(delay, seconds, na.rm = TRUE)
    }
    if (identical(response$headers[["x-ratelimit-remaining"]], "0")) {
      reset <- suppressWarnings(as.numeric(response$headers[[
        "x-ratelimit-reset"
      ]]))
      delay <- max(delay, reset - as.numeric(Sys.time()), na.rm = TRUE)
    }
    if (delay > 900) {
      stop(
        "GitHub asked projr to wait ",
        ceiling(delay / 60),
        " minutes before retrying (rate limit). Try again later.",
        call. = FALSE
      )
    }
    .gh_read_sleep(delay)
  }
}

.gh_read_sleep <- function(seconds) Sys.sleep(seconds)

.https_origin <- function(url, service) {
  parts <- curl::curl_parse_url(url, decode = FALSE, params = FALSE)
  if (
    !identical(parts$scheme, "https") ||
      !is.null(parts$user) ||
      !is.null(parts$password)
  ) {
    stop(
      service,
      " requires an HTTPS URL without embedded credentials.",
      call. = FALSE
    )
  }
  # libcurl retains an IPv6 interface identifier only in the normalized URL.
  host <- if (startsWith(parts$host, "[")) {
    sub("^https://(\\[[^]]+\\]).*$", "\\1", parts$url)
  } else {
    chartr(
      "ABCDEFGHIJKLMNOPQRSTUVWXYZ",
      "abcdefghijklmnopqrstuvwxyz",
      parts$host
    )
  }
  paste0(host, ":", parts$port %||% "443")
}

# Follow credentialed GETs one hop at a time so older libcurl versions also
# enforce the HTTPS origin boundary, including changes to the port.
.http_fetch_redirects <- function(
  url,
  handle,
  headers,
  service,
  dest_file = NULL,
  max_bytes = NULL,
  required_origin = NULL
) {
  origin <- .https_origin(url, service)
  curl::handle_setopt(handle, followlocation = FALSE, netrc = 0L)
  stage <- if (!is.null(dest_file)) tempfile(tmpdir = dirname(dest_file))
  on.exit(unlink(stage, expand = FALSE))

  for (hop in 0:10) {
    if (!is.null(required_origin) && !identical(origin, required_origin)) {
      stop(
        service,
        " draft requests must stay on the API origin.",
        call. = FALSE
      )
    }
    curl::handle_setheaders(handle, .list = as.list(headers))
    response <- .http_fetch(
      url,
      handle,
      stage,
      max_bytes,
      filename = basename(dest_file %||% "response"),
      redirects = TRUE
    )
    if (!.http_is_redirect(response$status_code)) {
      if (!is.null(dest_file)) {
        fs::file_move(stage, dest_file)
      }
      return(response)
    }
    if (hop == 10L) {
      stop(service, " exceeded the limit of 10 HTTP redirects.", call. = FALSE)
    }
    location <- curl::parse_headers_list(response$headers)
    location <- unlist(
      location[names(location) == "location"],
      use.names = FALSE
    )
    if (length(location) != 1L || !nzchar(location)) {
      stop(
        service,
        " redirect requires one nonempty Location header.",
        call. = FALSE
      )
    }
    url <- curl::curl_parse_url(
      location,
      baseurl = url,
      decode = FALSE,
      params = FALSE
    )$url
    next_origin <- .https_origin(url, service)
    if (!identical(next_origin, origin)) {
      headers <- headers[
        !tolower(names(headers)) %in% c("authorization", "cookie")
      ]
      curl::handle_setopt(handle, cookielist = "ALL")
    }
    origin <- next_origin
  }
}

.http_is_redirect <- function(status) {
  status %in% c(301L, 302L, 303L, 307L, 308L)
}

# A curl handle for projr's network requests: give up on servers that do not
# connect or stall, refuse responses over projr's size limit (see
# `.size_limit()`), and never follow a redirect away from https.
.http_handle <- function() {
  handle <- curl::new_handle(
    connecttimeout = 60,
    low_speed_limit = 1,
    low_speed_time = 300,
    # Request identity bytes so libcurl's bound includes everything delivered.
    accept_encoding = "identity",
    http_content_decoding = FALSE
  )
  limit <- .size_limit()
  if (is.finite(limit)) {
    curl::handle_setopt(handle, maxfilesize_large = limit)
  }
  if ("redir_protocols_str" %in% names(curl::curl_options())) {
    curl::handle_setopt(handle, redir_protocols_str = "https")
  } else {
    # CURLPROTO_HTTPS in libcurl's older protocol bitmask.
    curl::handle_setopt(handle, redir_protocols = 2L)
  }
  handle
}

# Enforce the user's ceiling even when a caller knows an asset's expected size.
.http_fetch <- function(
  url,
  handle,
  dest_file = NULL,
  max_bytes = NULL,
  filename = if (is.null(dest_file)) "response" else basename(dest_file),
  redirects = FALSE
) {
  cap <- .size_limit()
  limit <- min(c(cap, max_bytes))
  # A caller's expected asset size applies to the final response. A redirect
  # body can be larger than the asset but still has to respect the global cap.
  check_response <- redirects && limit < cap
  curl_limit <- if (check_response) cap else limit
  if (is.finite(curl_limit)) {
    curl::handle_setopt(handle, maxfilesize_large = curl_limit)
  }
  fetch <- function() {
    if (
      check_response ||
        is.finite(limit) &&
          (limit == 0 || !.curl_version_at_least("8.4.0"))
    ) {
      # Count actual bytes when libcurl cannot enforce the response's limit.
      con <- if (is.null(dest_file)) {
        rawConnection(raw(), "wb")
      } else {
        file(dest_file, "wb")
      }
      on.exit(close(con))
      remaining <- if (!check_response) limit
      response <- curl::curl_fetch_stream(
        url,
        function(bytes) {
          if (is.null(remaining)) {
            status <- curl::handle_data(handle)$status_code
            remaining <<- if (.http_is_redirect(status)) cap else limit
          }
          remaining <<- remaining - length(bytes)
          if (remaining < 0) {
            stop("Maximum file size exceeded.", call. = FALSE)
          }
          writeBin(bytes, con)
        },
        handle = handle
      )
      if (is.null(dest_file)) {
        response$content <- rawConnectionValue(con)
      }
      response
    } else if (is.null(dest_file)) {
      curl::curl_fetch_memory(url, handle = handle)
    } else {
      curl::curl_fetch_disk(url, dest_file, handle = handle)
    }
  }
  finish <- if (!is.null(dest_file)) {
    .transfer_log_start(handle, filename, url)
  } else {
    function(response = NULL, error = NULL) invisible(NULL)
  }
  response <- tryCatch(
    {
      if (is.null(max_bytes) || cap < max_bytes) {
        .size_download(fetch(), filename)
      } else {
        fetch()
      }
    },
    curl_error = function(e) {
      e$message <- .http_error_text(conditionMessage(e))
      e$call <- NULL
      finish(error = e)
      stop(e)
    },
    error = function(e) {
      finish(error = e)
      stop(e)
    }
  )
  finish(response)
  response
}

.http_error_text <- function(message) {
  gsub("https?://[^[:space:]<>]+", "<URL>", message, ignore.case = TRUE)
}
