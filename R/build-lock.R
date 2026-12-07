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
# A crash leaves the file behind. projr never takes over an existing claim:
# after confirming that no build is running, delete the file and retry.
#
# A build started from inside the claiming build, for example by README.Rmd,
# a hook or a script, shares its claim. The owner puts its attempt ID in
# `PROJR_BUILD_LOCK`, which the same session and child processes inherit.

.build_lock_path <- function(root) {
  file.path(root, ".projr", "build.lock")
}

# Returns a function that releases the claim. `what` names the claimed place
# in the error, such as a local destination.
.build_lock_acquire <- function(root = getwd(), what = NULL) {
  dir <- file.path(root, ".projr")
  .path_check_no_links(dir)
  created_dir <- !dir.exists(dir)
  if (created_dir) {
    dir.create(dir)
  }
  path <- .build_lock_path(root)
  if (.build_lock_is_own(path)) {
    return(function(keep = FALSE) invisible(NULL))
  }
  id <- paste0("attempt-", gsub("-", "", uuid::UUIDgenerate(use.time = FALSE)))
  contents <- as.character(jsonlite::toJSON(
    list(attempt_id = id),
    auto_unbox = TRUE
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
    stop(errorCondition(
      paste0(
        "Another build may be using ",
        what %||% "this project",
        ": ",
        path,
        " exists. If no build is running, for example after a crash, ",
        "delete that file and retry."
      ),
      class = c("projr_build_locked", "projr_error"),
      call = NULL
    ))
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
  if (created_dir && !length(list.files(dir, all.files = TRUE, no.. = TRUE))) {
    unlink(dir, recursive = TRUE, expand = FALSE)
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
  claim <- tryCatch(jsonlite::fromJSON(contents), error = function(e) NULL)
  is.list(claim) && identical(claim$attempt_id, own)
}
