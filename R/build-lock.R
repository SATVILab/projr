# One build writer per project
# ============================
#
# A build claims `.projr/build.lock` for its whole run, using the same protocol
# as projcli so that each tool also blocks the other:
#
# - create the file exclusively, with a fresh opaque attempt ID;
# - fail, without changing anything, if it already exists;
# - on exit, remove it only if it still holds this attempt's ID.
#
# After a crash, inspect the checkout claim with projr_build_unlock().
# Archive claims must use the publication recovery workflow.
#
# Helpers such as restore and source can participate in an active build
# through its inherited PROJR_BUILD_LOCK. A new build always needs a fresh claim.

.build_lock_path <- function(root) {
  file.path(root, ".projr", "build.lock")
}

# Returns a function that releases the claim. `what` names the claimed place
# in the error, such as a local destination.
.build_lock_acquire <- function(root = getwd(), what = NULL, reuse = TRUE) {
  dir <- file.path(root, ".projr")
  .path_check_no_links(dir)
  created_dir <- !dir.exists(dir)
  if (created_dir) {
    dir.create(dir)
  }
  path <- .build_lock_path(root)
  if (reuse && .build_lock_is_own(path)) {
    return(function(keep = FALSE) invisible(NULL))
  }
  id <- paste0("attempt-", gsub("-", "", uuid::UUIDgenerate(use.time = FALSE)))
  contents <- as.character(jsonlite::toJSON(
    list(
      attempt_id = id,
      host = Sys.info()[["nodename"]],
      pid = Sys.getpid(),
      process_started = tryCatch(
        as.numeric(ps::ps_create_time()),
        error = function(e) NULL
      ),
      started_at = .pub_time_utc()
    ),
    auto_unbox = TRUE,
    digits = NA
  ))
  created <- tryCatch(
    claim_file_create(path, contents),
    error = function(e) {
      # An incomplete claim of our own would block every later build.
      written <- .build_lock_read(path)
      if (!is.null(written) && startsWith(contents, written)) {
        unlink(path, expand = FALSE)
      }
      stop(e)
    }
  )
  if (!created) {
    .build_lock_remove_empty_dir(dir, created_dir)
    .build_lock_blocked(root, what)
  }
  previous <- Sys.getenv("PROJR_BUILD_LOCK", unset = NA_character_)
  Sys.setenv(PROJR_BUILD_LOCK = id)
  function(keep = FALSE) {
    if (is.na(previous)) {
      Sys.unsetenv("PROJR_BUILD_LOCK")
    } else {
      Sys.setenv(PROJR_BUILD_LOCK = previous)
    }
    # A script may have replaced or rewritten the claim; leave it alone then.
    if (!keep && identical(.build_lock_read(path), contents)) {
      unlink(path, expand = FALSE)
    }
    .build_lock_remove_empty_dir(dir, created_dir)
    invisible(NULL)
  }
}

.build_lock_blocked <- function(root, what = NULL) {
  path <- .build_lock_path(root)
  # A private or disappearing lock still blocks this attempt.
  contents <- tryCatch(
    suppressWarnings(.build_lock_read(path)),
    error = function(e) NULL
  )
  advice <- if (is.null(what)) {
    paste0(
      "For a nested build, add the steps or a named pipeline to the outer build. ",
      "If the build was interrupted, inspect the lock with projr_build_unlock(project = ",
      encodeString(as.character(fs::path_abs(root)), quote = '"'),
      ") and check snapshots with projr_build_recover()."
    )
  } else {
    .build_archive_claim_advice()
  }
  stop(
    if (is.null(what)) {
      "This checkout is already locked for a build"
    } else {
      paste("Another build may be using", what)
    },
    ". Lock: ",
    path,
    ". ",
    .build_lock_owner_text(.build_lock_parse(contents)),
    " ",
    advice,
    class = "projr_build_locked",
    call. = FALSE
  )
}

.build_lock_read <- function(path) {
  info <- fs::file_info(path, follow = FALSE, fail = FALSE)
  if (is.na(info$size) || info$size > 4096 || info$type != "file") {
    return(NULL)
  }
  bytes <- readBin(path, "raw", n = info$size)
  if (!any(bytes == as.raw(0))) rawToChar(bytes)
}

# Remove `.projr` only if this build created it and it is still empty.
.build_lock_remove_empty_dir <- function(dir, created_dir) {
  if (created_dir) {
    # A newer writer may already own the directory. Only try a nonrecursive
    # removal, with a trailing slash so a replacement file is left alone.
    suppressWarnings(file.remove(paste0(dir, "/")))
  }
  invisible(NULL)
}

# Whether the claim at `path` belongs to the build this process runs inside.
.build_lock_is_own <- function(path) {
  own <- Sys.getenv("PROJR_BUILD_LOCK")
  if (!nzchar(own)) {
    return(FALSE)
  }
  contents <- .build_lock_read(path)
  if (is.null(contents)) {
    return(FALSE)
  }
  identical(.build_lock_parse(contents)$attempt_id, own)
}

.build_lock_parse <- function(contents) {
  claim <- tryCatch(jsonlite::parse_json(contents), error = function(e) NULL)
  if (is.list(claim)) claim
}

.build_lock_owner_text <- function(claim) {
  fields <- c(
    attempt = "attempt_id",
    host = "host",
    PID = "pid",
    started = "started_at"
  )
  values <- lapply(unname(fields), function(field) claim[[field]])
  present <- vapply(
    values,
    function(value) {
      .is_string(value) ||
        (is.numeric(value) && length(value) == 1L && is.finite(value))
    },
    logical(1L)
  )
  if (!any(present)) {
    return("Owner information unavailable.")
  }
  values <- vapply(values[present], as.character, character(1L))
  elapsed <- if (.is_string(claim$started_at)) {
    started <- as.POSIXct(
      claim$started_at,
      format = "%Y-%m-%dT%H:%M:%SZ",
      tz = "UTC"
    )
    seconds <- as.numeric(difftime(Sys.time(), started, units = "secs"))
    if (is.finite(seconds) && seconds >= 0) {
      paste0(", elapsed ", floor(seconds), " seconds")
    }
  }
  paste0(
    "Owner: ",
    paste(names(fields)[present], encodeString(values), collapse = ", "),
    elapsed,
    "."
  )
}

.build_lock_owner_active <- function(claim) {
  pid <- claim$pid
  started <- claim$process_started
  .is_string(claim$host) &&
    identical(claim$host, Sys.info()[["nodename"]]) &&
    is.numeric(pid) &&
    length(pid) == 1L &&
    is.finite(pid) &&
    pid > 0 &&
    pid <= .Machine$integer.max &&
    pid == trunc(pid) &&
    is.numeric(started) &&
    length(started) == 1L &&
    is.finite(started) &&
    tryCatch(
      {
        handle <- ps::ps_handle(
          as.integer(pid),
          time = as.POSIXct(started, origin = "1970-01-01", tz = "UTC")
        )
        ps::ps_is_running(handle) ||
          {
            # JSON can round a process time that ps compares exactly on macOS.
            handle <- ps::ps_handle(as.integer(pid))
            recorded <- jsonlite::fromJSON(jsonlite::toJSON(
              as.numeric(ps::ps_create_time(handle)),
              auto_unbox = TRUE,
              digits = NA
            ))
            recorded == started && ps::ps_is_running(handle)
          }
      },
      error = function(e) FALSE
    )
}

.build_archive_claim_advice <- function() {
  paste(
    "Wait for an active publisher to finish. If publication was interrupted,",
    'see vignette("collaboration") before clearing the archive marker.',
    "If Git accepted the build, use projr_publish_retry() from the original",
    "publishing checkout."
  )
}

.build_lock_root <- function(project) {
  start <- as.character(fs::path_real(project %||% getwd()))
  root <- as.character(fs::path_real(
    rprojroot::find_root(.projr_root_criterion, path = start)
  ))
  if (!is.null(project) && !identical(start, root)) {
    stop("Pass the checkout root as project: ", root, call. = FALSE)
  }
  root
}

#' Inspect or remove a checkout's build lock
#'
#' Preview the exact lock and any recovery snapshots. After confirming that the
#' build and its child processes have stopped, pass the preview token to remove
#' that lock. A live local owner or a change detected during confirmation
#' prevents removal. Coordinate with other users and tools so they leave the
#' lock alone during confirmation. A client that bypasses the unlock guard
#' could replace the lock between the final check and deletion.
#'
#' Recovery snapshots and pending publications stay in the checkout. Use
#' [projr_build_recover()] to inspect unresolved attempts. Check
#' whether the build commit landed before restoring files from a snapshot.
#' A crash after the commit can leave a snapshot of the old state.
#' Use the archive recovery instructions in `vignette("collaboration")` for
#' a destination's publication claim.
#'
#' @param project Character. The root of an existing projr checkout. Defaults
#'   to the project containing the working directory for a preview.
#'   Supply the root explicitly when removing a lock.
#' @param confirm Character. The token from a previous preview. Supplying it
#'   confirms that the build and its children have stopped.
#' @return Invisibly, the confirmation token on preview, `TRUE` after removal,
#'   or `NULL` if there is no lock or the preview finds an active owner.
#' @export
#' @examples
#' \dontrun{
#' # Needs a stale checkout lock left by an interrupted build
#' token <- projr_build_unlock(project = ".")
#' # After checking that the writer has stopped:
#' projr_build_unlock(project = ".", confirm = token)
#' }
projr_build_unlock <- function(project = NULL, confirm = NULL) {
  .assert_string(project, required = !is.null(confirm))
  .assert_string(confirm)
  root <- .build_lock_root(project)
  path <- .build_lock_path(root)
  rel <- ".projr/build.lock"
  guard <- ".projr/build.unlock.lock"
  .path_check_no_links(root, rel)
  if (!is.null(confirm)) {
    # Serialize removals through this command. A client that bypasses the
    # guard can still replace the lock between the last read and unlink.
    .path_check_no_links(root, guard)
    .project_write_path(guard, root)
    lock <- filelock::lock(file.path(root, guard), timeout = 0)
    if (is.null(lock)) {
      stop(
        "Another session is checking this checkout lock. Try again.",
        call. = FALSE
      )
    }
    on.exit(filelock::unlock(lock), add = TRUE)
  }
  info <- fs::file_info(path, follow = FALSE, fail = FALSE)
  if (is.na(info$type)) {
    if (!is.null(confirm)) {
      stop("The build lock changed since preview.", call. = FALSE)
    }
    message("No build lock at ", path, ".")
    return(invisible(NULL))
  }
  contents <- .build_lock_read(path)
  if (is.null(contents)) {
    stop("Cannot safely inspect the build lock at ", path, ".", call. = FALSE)
  }
  token <- digest::digest(list(
    path,
    contents,
    info$inode,
    info$modification_time
  ))
  claim <- .build_lock_parse(contents)
  active <- .build_lock_is_own(path) || .build_lock_owner_active(claim)
  if (!is.null(confirm)) {
    if (
      !identical(token, confirm) || !identical(contents, .build_lock_read(path))
    ) {
      stop(
        "The build lock changed since preview. Inspect it again.",
        call. = FALSE
      )
    }
    if (active) {
      stop("The build lock has an active owner.", call. = FALSE)
    }
    if (unlink(path, expand = FALSE) != 0L) {
      stop("Could not remove the build lock at ", path, ".", call. = FALSE)
    }
    message("Removed the checkout build lock at ", path, ".")
    return(invisible(TRUE))
  }

  message("Build lock: ", path, "\n", .build_lock_owner_text(claim))
  recovery <- file.path(root, ".projr", "recovery")
  snapshots <- list.dirs(recovery, full.names = TRUE, recursive = FALSE)
  if (length(snapshots)) {
    message(
      "Preserve checkout recovery state and check whether the build commit landed with projr_build_recover().\n",
      paste0(
        "  ",
        snapshots,
        ifelse(
          file.exists(file.path(snapshots, "state.rds")),
          " (snapshot metadata saved)",
          " (snapshot metadata unavailable)"
        ),
        collapse = "\n"
      )
    )
  }
  if (active) {
    message("The lock has an active owner. Wait for it to finish.")
    return(invisible(NULL))
  }
  message(
    "Confirm that the writer and its child processes have stopped before removing this lock.\n",
    "projr_build_unlock(project = ",
    encodeString(root, quote = '"'),
    ', confirm = "',
    token,
    '")'
  )
  invisible(token)
}
