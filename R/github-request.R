# GitHub HTTP transport
# ---------------------
# Every GitHub REST and release-asset request goes through `.gh_request()`,
# which is also the seam the tests mock.

#' Send one HTTP request to GitHub
#'
#' @description
#' A thin wrapper around curl. GET requests follow redirects; libcurl does not send
#' the `Authorization` header to a different host (such as GitHub's asset
#' storage) after a redirect.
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
  auth <- "authorization" %in% tolower(names(headers))
  if (auth || !follow) {
    .https_origin(url, "GitHub")
  }
  if (follow && auth) {
    .http_check_auth_redirects("GitHub")
  }
  handle <- .http_handle()
  curl::handle_setopt(
    handle,
    useragent = .gh_request_useragent(),
    followlocation = follow
  )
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
    .gh_request_stream_file(handle, body_file)
  } else if (identical(method, "POST")) {
    curl::handle_setopt(handle, postfields = raw())
  }
  if (length(headers)) {
    curl::handle_setheaders(handle, .list = as.list(headers))
  }

  resp <- .http_fetch(url, handle, dest_file, max_bytes)
  list(
    status = as.integer(resp$status_code),
    headers = curl::parse_headers_list(resp$headers),
    body_raw = if (is.null(dest_file)) resp$content else raw()
  )
}

# Stream `path` as the request body without reading it into memory (the
# options httr::upload_file() used). The seek callback lets libcurl rewind
# when it must resend the body.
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
    readfunction = function(nbytes, ...) {
      bytes <- readBin(open_con(), "raw", nbytes)
      if (length(bytes) < nbytes) {
        close(con)
        con <<- NULL
      }
      bytes
    },
    seekfunction = function(offset, ...) {
      seek(open_con(), where = offset)
    },
    postfieldsize_large = file.size(path)
  )
  invisible(handle)
}

# Drop NULL elements, as httr did before encoding a JSON body.
.gh_request_compact <- function(x) {
  x[!vapply(x, is.null, logical(1))]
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

.http_check_auth_redirects <- function(service) {
  if (numeric_version(curl::curl_version()$version) < "7.83.0") {
    stop(
      "Authenticated ",
      service,
      " reads require libcurl 7.83.0 or newer ",
      "to protect credentials on redirects. Upgrade libcurl or use ",
      "anonymous access for public data.",
      call. = FALSE
    )
  }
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
  filename = if (is.null(dest_file)) "response" else basename(dest_file)
) {
  cap <- .size_limit()
  limit <- min(c(cap, max_bytes))
  if (is.finite(limit)) {
    curl::handle_setopt(handle, maxfilesize_large = limit)
  }
  fetch <- function() {
    if (
      is.finite(limit) &&
        (limit == 0 || numeric_version(curl::curl_version()$version) < "8.4.0")
    ) {
      # Older libcurl checks only advertised sizes. Count the actual body too.
      con <- if (is.null(dest_file)) {
        rawConnection(raw(), "wb")
      } else {
        file(dest_file, "wb")
      }
      on.exit(close(con))
      remaining <- limit
      response <- curl::curl_fetch_stream(
        url,
        function(bytes) {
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
  tryCatch(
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
      stop(e)
    }
  )
}

.http_error_text <- function(message) {
  gsub("https?://[^[:space:]<>]+", "<URL>", message, ignore.case = TRUE)
}
