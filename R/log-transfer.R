# Transfer progress in the detailed build log
# ===========================================
#
# Downloads and uploads write to the detailed build log (and the console at
# the debug output level): one line when a transfer starts, a progress line
# at most every `PROJR_LOG_PROGRESS_SECONDS` (default 30), and one line with
# its size, duration and rate when it ends. URLs are reduced to their host,
# so signed query strings never reach the log.

.transfer_log_active <- function() {
  !is.null(.log_build_file()) || .cli_output_level_get() == "debug"
}

.transfer_log_interval <- function() {
  value <- suppressWarnings(as.numeric(
    Sys.getenv("PROJR_LOG_PROGRESS_SECONDS", "30")
  ))
  if (is.na(value) || value <= 0) 30 else value
}

.transfer_size_format <- function(bytes) {
  format(structure(bytes, class = "object_size"), units = "auto")
}

.transfer_duration_format <- function(seconds) {
  seconds <- round(seconds)
  if (seconds < 60) {
    return(paste0(seconds, "s"))
  }
  minutes <- seconds %/% 60
  if (minutes < 60) {
    return(sprintf("%dm %02ds", minutes, seconds %% 60))
  }
  sprintf("%dh %02dm", minutes %/% 60, minutes %% 60)
}

.transfer_host <- function(url) {
  tryCatch(curl::curl_parse_url(url)$host, error = function(e) NULL) %||%
    "remote"
}

# Log the start of a transfer of `name` and report its progress through
# `handle`. Returns a function to call with the response when it ends.
.transfer_log_start <- function(handle, name, url, direction = "download") {
  if (!.transfer_log_active()) {
    return(function(response = NULL, error = NULL) invisible(NULL))
  }
  verb <- if (direction == "upload") "Uploading" else "Downloading"
  preposition <- if (direction == "upload") "to" else "from"
  host <- .transfer_host(url)
  .cli_debug("{verb} {name} {preposition} {host}")
  started <- Sys.time()
  last <- started
  interval <- .transfer_log_interval()
  done <- 0
  curl::handle_setopt(
    handle,
    noprogress = FALSE,
    progressfunction = function(down, up) {
      tryCatch(
        {
          counts <- if (direction == "upload") up else down
          done <<- counts[[2L]]
          now <- Sys.time()
          if (as.numeric(difftime(now, last, units = "secs")) >= interval) {
            last <<- now
            .transfer_log_progress(name, counts, started, now)
          }
        },
        error = function(e) NULL
      )
      TRUE
    }
  )
  function(response = NULL, error = NULL) {
    curl::handle_setopt(handle, noprogress = TRUE)
    if (!is.null(error)) {
      duration <- .transfer_duration_format(
        as.numeric(difftime(Sys.time(), started, units = "secs"))
      )
      size <- .transfer_size_format(done)
      message <- conditionMessage(error)
      .cli_debug("{verb} {name} failed after {size} in {duration}: {message}")
      return(invisible(NULL))
    }
    status <- response$status_code
    if (!is.null(status) && .http_is_redirect(status)) {
      return(invisible(NULL))
    }
    seconds <- as.numeric(difftime(Sys.time(), started, units = "secs"))
    rate <- if (seconds > 0) {
      paste0(", ", .transfer_size_format(done / seconds), "/s")
    } else {
      ""
    }
    outcome <- if (is.null(status) || status < 300L) {
      paste0(if (direction == "upload") "Uploaded " else "Downloaded ", name)
    } else {
      paste0(verb, " ", name, " ended with HTTP ", status)
    }
    size <- .transfer_size_format(done)
    duration <- .transfer_duration_format(seconds)
    .cli_debug("{outcome}: {size} in {duration}{rate}")
    invisible(NULL)
  }
}

.transfer_log_progress <- function(name, counts, started, now) {
  total <- counts[[1L]]
  done <- counts[[2L]]
  seconds <- as.numeric(difftime(now, started, units = "secs"))
  rate <- if (seconds > 0) done / seconds else 0
  of <- if (total > 0) {
    paste0(
      " of ",
      .transfer_size_format(total),
      " (",
      floor(100 * done / total),
      "%",
      if (rate > 0 && done < total) {
        paste0(
          ", about ",
          .transfer_duration_format((total - done) / rate),
          " left"
        )
      },
      ")"
    )
  } else {
    ""
  }
  size <- .transfer_size_format(done)
  speed <- .transfer_size_format(rate)
  .cli_debug("{name}: {size}{of} at {speed}/s")
}

# Run `code` and log how long a step on `name` took, such as verification.
.transfer_log_step <- function(step, name, code) {
  if (!.transfer_log_active()) {
    return(force(code))
  }
  started <- Sys.time()
  result <- force(code)
  duration <- .transfer_duration_format(
    as.numeric(difftime(Sys.time(), started, units = "secs"))
  )
  .cli_debug("{step} {name} in {duration}")
  result
}
