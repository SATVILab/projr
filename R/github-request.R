# GitHub HTTP transport
# ---------------------
# Every GitHub REST and release-asset request goes through `.gh_request()`,
# which is also the seam the tests mock.

#' Send one HTTP request to GitHub
#'
#' @description
#' A thin wrapper around curl. Redirects are followed; libcurl does not send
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
  dest_file = NULL
) {
  method <- toupper(method)
  handle <- curl::new_handle()
  curl::handle_setopt(
    handle,
    useragent = .gh_request_useragent(),
    followlocation = TRUE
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

  if (is.null(dest_file)) {
    resp <- curl::curl_fetch_memory(url, handle = handle)
    body_raw <- resp$content
  } else {
    resp <- curl::curl_fetch_disk(url, dest_file, handle = handle)
    body_raw <- raw()
  }
  list(
    status = as.integer(resp$status_code),
    headers = curl::parse_headers_list(resp$headers),
    body_raw = body_raw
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
