# CLI Output Management
# ======================
#
# This module provides functions for managing CLI output during builds.
# Three output levels are supported:
# - "none": No progress messages
# - "std": Standard progress messages (default)
# - "debug": Verbose messaging for debugging

# Output level detection
# ----------------------

#' Get the current output level
#'
#' @return Character. The output level to use.
#' @keywords internal
.cli_output_level_get <- function() {
  # Check environment variable
  env_level <- Sys.getenv("PROJR_OUTPUT_LEVEL", unset = "")
  if (nzchar(env_level)) {
    # Assertion failures use this logger, so validate its setting directly.
    if (!env_level %in% c("none", "std", "debug")) {
      stop("PROJR_OUTPUT_LEVEL must be none, std, or debug.", call. = FALSE)
    }
    return(env_level)
  }

  "std"
}

#' Check if messages should be shown at the given level
#'
#' @param required_level Character. The level required for the message.
#'
#' @return Logical. TRUE if the message should be shown.
#' @keywords internal
.cli_should_show <- function(required_level) {
  current_level <- .cli_output_level_get()
  level_hierarchy <- c("none" = 0, "std" = 1, "debug" = 2)
  level_hierarchy[current_level] >= level_hierarchy[required_level]
}

# Message wrappers
# ----------------

#' Evaluate glue expressions in message
#'
#' @param ... Message components that may contain glue expressions.
#'   Can include named arguments for glue substitution.
#' @param .envir Environment for variable evaluation
#'
#' @return Character. The evaluated message string.
#' @keywords internal
.cli_eval_message <- function(..., .envir = parent.frame()) {
  dots <- list(...)
  if (length(dots) == 0) {
    return("")
  }

  # Separate named and unnamed arguments
  # Handle case where names(dots) might be NULL
  dot_names <- names(dots)
  if (is.null(dot_names)) {
    # No named arguments, all are unnamed
    named_args <- list()
    unnamed_args <- dots
  } else {
    named_args <- dots[dot_names != ""]
    unnamed_args <- dots[dot_names == ""]
  }

  # Unnamed parts are templates written in projr's source: their {expr} are
  # evaluated. Pass data (paths, file names, remote values) as named
  # arguments or variables so it is never read as code.
  # Combine unnamed parts into a single string
  message_text <- paste(unlist(unnamed_args), collapse = " ")

  # Create a temporary environment with named arguments
  eval_env <- new.env(parent = .envir)
  for (name in names(named_args)) {
    eval_env[[name]] <- named_args[[name]]
  }

  # Evaluate {expressions} in the combined environment
  tryCatch(
    .cli_interpolate(message_text, eval_env),
    error = function(e) {
      # If interpolation fails, return the original text
      message_text
    }
  )
}

# Replace each `{expr}` in `text` with its value evaluated in `envir`, as
# glue::glue() does: `{{` and `}}` are literal braces, braces inside quoted
# strings in an expression do not count, values are recycled, and a
# zero-length value gives character(0).
.cli_interpolate <- function(text, envir) {
  chars <- strsplit(text, "", fixed = TRUE)[[1]]
  n <- length(chars)
  parts <- list()
  literal <- character()
  i <- 1L
  while (i <= n) {
    ch <- chars[[i]]
    if (ch %in% c("{", "}") && i < n && chars[[i + 1L]] == ch) {
      literal <- c(literal, ch)
      i <- i + 2L
      next
    }
    if (ch != "{") {
      literal <- c(literal, ch)
      i <- i + 1L
      next
    }
    # Find the matching close brace, skipping quoted strings.
    depth <- 1L
    quote <- NULL
    j <- i + 1L
    while (j <= n && depth > 0L) {
      cj <- chars[[j]]
      if (!is.null(quote)) {
        if (cj == "\\") {
          j <- j + 1L
        } else if (cj == quote) {
          quote <- NULL
        }
      } else if (cj %in% c("'", "\"", "`")) {
        quote <- cj
      } else if (cj == "{") {
        depth <- depth + 1L
      } else if (cj == "}") {
        depth <- depth - 1L
      }
      j <- j + 1L
    }
    if (depth > 0L || j - 2L < i + 1L) {
      stop("Expecting an expression between '{' and '}'", call. = FALSE)
    }
    parts <- c(parts, list(paste(literal, collapse = "")))
    literal <- character()
    code <- paste(chars[(i + 1L):(j - 2L)], collapse = "")
    value <- NULL
    for (expr in parse(text = code, keep.source = FALSE)) {
      value <- eval(expr, envir)
    }
    if (length(value) == 0L) {
      return(character())
    }
    parts <- c(parts, list(as.character(value)))
    i <- j
  }
  parts <- c(parts, list(paste(literal, collapse = "")))
  do.call(paste0, parts)
}

#' Show a stage header
#'
#' @param stage_name Character. Name of the build stage.
#' @param build_type Character. Type of build ("dev" or "output").
#'
#' @keywords internal
.cli_stage_header <- function(stage_name, build_type = "output") {
  build_label <- if (build_type == "dev") "Development" else "Output"
  message_text <- paste0(build_label, " Build: ", stage_name)

  # Write to this build's detailed log when enabled
  .log_build_section(message_text)

  # Show in console if appropriate
  if (!.cli_should_show("std")) {
    return(invisible(NULL))
  }

  # Use cli::cli_h1 which doesn't need .envir since we're constructing the full string
  cli::cli_h1(message_text)
}

#' Show a standard informational message
#'
#' @param ... Message components passed to cli::cli_alert_info
#' @param .envir Environment for variable evaluation
#' @param log_type Character. Type of log message ("info", "debug", etc.).
#' @param console_level Character. Minimum output level to show in console.
#' @param console_fn Function. CLI function to use for console output.
#'
#' @keywords internal
# Generic CLI message function for logging and console output
.cli_message <- function(
  ...,
  log_type,
  console_level = "std",
  console_fn,
  .envir = parent.frame()
) {
  show <- .cli_should_show(console_level)
  if (!show && is.null(.log_build_file())) {
    return(invisible(NULL))
  }
  message_text <- .cli_eval_message(..., .envir = .envir)
  if (...length()) {
    .log_build_append(message_text, log_type)
  }
  if (show) console_fn("{message_text}", .envir = environment())
}

.cli_info <- function(..., .envir = parent.frame()) {
  .cli_message(
    ...,
    log_type = "info",
    console_level = "std",
    console_fn = cli::cli_alert_info,
    .envir = .envir
  )
}

#' Show a success message
#'
#' @param ... Message components passed to cli::cli_alert_success
#' @param .envir Environment for variable evaluation
#'
#' @keywords internal
.cli_success <- function(..., .envir = parent.frame()) {
  .cli_message(
    ...,
    log_type = "success",
    console_level = "std",
    console_fn = cli::cli_alert_success,
    .envir = .envir
  )
}

#' Show a debug message (only shown at debug level)
#'
#' @param ... Message components passed to cli::cli_text
#' @param .envir Environment for variable evaluation
#'
#' @keywords internal
.cli_debug <- function(..., .envir = parent.frame()) {
  .cli_message(
    ...,
    log_type = "debug",
    console_level = "debug",
    console_fn = function(..., .envir) {
      cli::cli_text("[DEBUG] ", ..., .envir = .envir)
    },
    .envir = .envir
  )
}

#' Show a step message (sub-item in a stage)
#'
#' @param ... Message components passed to cli::cli_li
#' @param .envir Environment for variable evaluation
#'
#' @keywords internal
.cli_step <- function(..., .envir = parent.frame()) {
  .cli_message(
    ...,
    log_type = "step",
    console_level = "std",
    console_fn = cli::cli_li,
    .envir = .envir
  )
}

#' Start a process with a spinner/status indicator
#'
#' @param ... Message components
#'
#' @return Process ID for cli_process_done
#' @keywords internal
.cli_process_start <- function(...) {
  # Log the process start
  dots <- list(...)
  if (length(dots) > 0) {
    message_text <- paste(unlist(dots), collapse = " ")
    .log_build_append(paste0("Process started: ", message_text), "process")
  }

  if (!.cli_should_show("std")) {
    return(invisible(NULL))
  }
  cli::cli_process_start(...)
}

#' Mark a process as done
#'
#' @param id Process ID from cli_process_start
#' @param msg_done Success message
#' @param msg_failed Failure message
#' @param .envir Environment for the process
#'
#' @keywords internal
.cli_process_done <- function(
  id = NULL,
  msg_done = NULL,
  msg_failed = NULL,
  .envir = parent.frame()
) {
  # Log the process completion
  if (!is.null(msg_done)) {
    .log_build_append(paste0("Process done: ", msg_done), "process")
  } else if (!is.null(msg_failed)) {
    .log_build_append(paste0("Process failed: ", msg_failed), "process")
  } else {
    .log_build_append("Process completed", "process")
  }

  if (!.cli_should_show("std")) {
    return(invisible(NULL))
  }
  if (!is.null(id)) {
    if (is.null(msg_done) && !is.null(msg_failed)) {
      cli::cli_process_failed(id = id, msg_failed = msg_failed, .envir = .envir)
    } else {
      cli::cli_process_done(id = id, msg_done = msg_done, .envir = .envir)
    }
  }
}
