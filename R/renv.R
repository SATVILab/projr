#' @title Test renv restore
#'
#' @description
#' Tests `renv::restore()` without using the cache in
#' a clean, temporary environment.
#' Automatically creates a temporary project directory, initializes `renv`,
#' copies required files, disables the cache via
#' `.Rprofile`, and then performs `renv::restore()`.
#' Afterwards, it removes the temporary project's own `renv/library` if requested.
#'
#' **Note:**
#' To ensure isolation, the test runs in a directory that is completely separate
#' from the parent project and executes `Rscript` with the `--vanilla` option.
#' The `--vanilla` flag seems essential to prevent the project
#' `renv` settings from being affected by testing.
#'
#' @param files_to_copy character vector.
#' Relative paths to files in the project directory to copy before restoring.
#' The test always includes `renv.lock`.
#' @param delete_lib Logical.
#' If `TRUE` (default), remove the temporary project's `renv/library` after
#' the test.
#'
#' @return `TRUE` if `renv::restore()` succeeds, `FALSE` otherwise.
#' @export
#' @examples
#' \dontrun{
#' # Installs packages from the network into a temporary library
#' projr_renv_test()
#' }
projr_renv_test <- function(files_to_copy = NULL, delete_lib = TRUE) {
  # Creates a temporary environment to test renv::restore()
  # without using the cache.
  # Initializes renv, copies files, disables cache, and runs renv::restore().
  # Optionally deletes the restored library path afterwards.

  .assert_flag(delete_lib, TRUE)
  .assert_chr(files_to_copy)
  if (!all(.path_rel_is_safe(files_to_copy))) {
    stop(
      "files_to_copy must contain relative file paths within the project.",
      call. = FALSE
    )
  }
  working_dir <- tempfile("projr_renv_test_")
  dir.create(working_dir, recursive = TRUE, showWarnings = FALSE)

  wd_old <- getwd()
  on.exit(setwd(wd_old), add = TRUE)
  setwd(working_dir)
  .cli_debug("Testing renv in {working_dir}")

  .renv_rest_init()
  .renv_rest_activate()

  .dir_copy_file(files_to_copy |> union("renv.lock"), wd_old, working_dir)

  .renv_rest_disable_cache()

  success <- .renv_rest_restore()

  if (delete_lib) {
    .renv_rest_cleanup_lib()
  }

  success
}


#----------------- Sub-Functions -----------------#

.renv_rest_init <- function() {
  # Initializes renv in the current working directory using Rscript.
  # Stops execution on failure.

  cmd <- paste0("renv::init(); message(renv::project())")
  res <- .renv_rest_run_rscript(cmd, FALSE, TRUE)

  if (!res$success) {
    stop("Failed to initialize renv: ", res$error)
  }
}

.renv_rest_activate <- function() {
  # Activates renv in the current working directory using Rscript.
  # Stops execution on failure.

  working_dir <- getwd()
  cmd <- paste0(
    "renv::activate(",
    .r_string(working_dir),
    "); message(renv::project())"
  )
  res <- .renv_rest_run_rscript(cmd, FALSE, TRUE)

  if (!res$success) {
    stop("Failed to activate renv: ", res$error)
  }
}

.renv_rest_copy_files <- function(files_to_copy) {
  # Removes existing files and copies specified files (including renv.lock)
  # into the working directory.
  # Stops if file operations fail.

  files_to_copy <- union(files_to_copy, "renv.lock")

  # Note: the snippet references 'files_in_dir' but it isn't defined.
  # If needed, define or implement removal logic here.
  # i.e. .file_rm(files_in_dir)

  if (!is.null(files_to_copy) && length(files_to_copy) > 0) {
    .dir_copy_file(fn = files_to_copy, path_dir_to = getwd())
  }
}

.renv_rest_disable_cache <- function() {
  # Disables the renv cache by appending a setting to
  # .Rprofile in the current directory.
  # Stops execution on failure.

  append_success <- tryCatch(
    {
      cat(
        "renv::settings$use.cache(FALSE)\n",
        file = ".Rprofile",
        append = TRUE
      )
      TRUE
    },
    error = function(e) {
      FALSE
    }
  )

  if (!append_success) {
    stop("Failed to modify .Rprofile to disable renv cache.")
  }
}

.renv_rest_restore <- function() {
  # Runs renv::restore() via Rscript with --vanilla in the current directory.
  # Returns TRUE if successful, FALSE otherwise.

  wd <- getwd()
  cmd <- paste0(
    "renv::activate(",
    .r_string(wd),
    "); ",
    "renv::restore(project = ",
    .r_string(wd),
    ", prompt = FALSE, rebuild = TRUE)"
  )
  res <- .renv_rest_run_rscript(cmd, vanilla = TRUE)

  if (!res$success) {
    cli::cli_alert_danger("renv::restore() failed: {res$error}")
    return(FALSE)
  } else {
    .cli_success("Restored the renv environment")
  }

  res$success
}

.renv_rest_cleanup_lib <- function() {
  # Only the disposable project's own library belongs to this test.
  library <- file.path(getwd(), "renv", "library")
  .project_write_path(library, getwd())
  unlink(library, recursive = TRUE, expand = FALSE)
}

.renv_rest_run_rscript <- function(expr, message_path = TRUE, vanilla = FALSE) {
  # Runs the given R expression in a separate Rscript process.
  # If `vanilla` is TRUE, uses --vanilla.
  # If `message_path` is TRUE, logs stdout/stderr file paths.
  # Returns a list with 'success' and 'error'.

  rscript <- .path_rscript_get()

  stdout_file <- tempfile("rscript_stdout_")
  stderr_file <- tempfile("rscript_stderr_")

  if (message_path) {
    .cli_debug("Rscript output: {stdout_file} (stdout), {stderr_file} (stderr)")
  }

  if (vanilla) {
    args <- c("--vanilla", "-e", shQuote(expr))
  } else {
    args <- c("-e", shQuote(expr))
  }

  # Ensure system2() runs in a valid directory to prevent "getcwd() failed" errors
  # This can happen if the current directory has been deleted by tests
  # We need to check if getwd() fails or if the directory doesn't exist
  orig_dir <- tryCatch(getwd(), error = function(e) NULL)

  # Check if we need a temporary directory:
  # - orig_dir is NULL (getwd() returned NULL, often when directory is deleted)
  # - orig_dir is empty string (another way getwd() can signal issues)
  # - orig_dir doesn't exist
  needs_temp <- is.null(orig_dir) ||
    (is.character(orig_dir) && length(orig_dir) == 1 && nchar(orig_dir) == 0)

  if (!needs_temp && !is.null(orig_dir)) {
    # Even if getwd() returned something, the directory might have been deleted
    needs_temp <- tryCatch(!dir.exists(orig_dir), error = function(e) TRUE)
  }

  if (needs_temp) {
    # Change to a safe directory temporarily
    safe_dir <- tempdir()
    # Ensure tempdir exists
    if (!dir.exists(safe_dir)) {
      dir.create(safe_dir, recursive = TRUE, showWarnings = FALSE)
    }

    # Try to change to safe directory
    setwd_success <- tryCatch(
      {
        setwd(safe_dir)
        TRUE
      },
      error = function(e) {
        FALSE
      }
    )

    # Verify we successfully changed directory
    if (setwd_success) {
      new_dir <- tryCatch(getwd(), error = function(e) NULL)
      if (is.null(new_dir) || new_dir != safe_dir) {
        setwd_success <- FALSE
      }
    }

    # If tempdir didn't work, try /tmp as last resort
    if (!setwd_success) {
      tryCatch(
        {
          setwd("/tmp")
        },
        error = function(e) {
          # If even /tmp fails, we'll try to proceed anyway
          # system2() might still work in some environments
        }
      )
    }
  }

  res <- tryCatch(
    {
      system2(
        command = rscript,
        args = args,
        stdout = stdout_file,
        stderr = stderr_file
      )
    },
    error = function(e) {
      return(-1)
    }
  )

  # Restore original directory if it was valid and still exists
  if (!needs_temp && !is.null(orig_dir) && dir.exists(orig_dir)) {
    tryCatch(setwd(orig_dir), error = function(e) NULL)
  }

  if (res != 0) {
    output <- unlist(lapply(c(stderr_file, stdout_file), function(path) {
      tryCatch(readLines(path, warn = FALSE), error = function(e) character())
    }))
    error_msg <- paste(
      c(paste0("Rscript exited with status ", res, "."), output),
      collapse = "\n"
    )
    return(list(success = FALSE, error = error_msg))
  }

  list(success = TRUE, error = NULL)
}

# A path as an R string literal, for code passed to Rscript -e.
.r_string <- function(x) {
  encodeString(x, quote = "\"")
}
