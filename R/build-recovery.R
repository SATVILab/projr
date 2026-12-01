# Restoring managed files after a failed production build
# =======================================================
#
# A production build records the files it manages before it changes any of
# them: `VERSION` and `DESCRIPTION` (their bytes), and the final output and
# docs directories, plus package `data/` and `R/sysdata.rda` (copied into
# `.projr/recovery/<attempt>/`). If any step fails before the post-build Git
# commit, they are restored exactly and directories the build created are
# removed. From that commit on (and so for publication), the new state is
# recorded in Git and the snapshot is discarded. The pre-build commit stays.
#
# Scripts and hooks can write anywhere; only these managed paths are restored.

.recovery_state <- new.env(parent = emptyenv())

.build_recovery_start <- function(root = getwd()) {
  .build_recovery_discard()
  # Keep the prefix short: Windows paths are limited to 260 characters, and
  # every snapshot path is this prefix plus a path inside an output directory.
  attempt <- substr(gsub("-", "", uuid::UUIDgenerate(use.time = FALSE)), 1, 8)
  dir <- file.path(root, ".projr", "recovery", attempt)
  files <- file.path(root, c("VERSION", "DESCRIPTION", "R/sysdata.rda"))
  dirs <- unique(.build_recovery_dirs(root))
  snapshot <- list()
  for (i in seq_along(dirs)) {
    path <- dirs[[i]]
    copy <- file.path(dir, i)
    if (dir.exists(path)) {
      fs::dir_create(dirname(copy))
      fs::dir_copy(path, copy)
    }
    snapshot[[i]] <- list(path = path, copy = copy, existed = dir.exists(path))
  }
  .recovery_state$dir <- dir
  .recovery_state$dirs <- snapshot
  .recovery_state$files <- lapply(
    stats::setNames(files, files),
    function(path) if (file.exists(path)) .pub_file_bytes(path)
  )
  # Only the build that took the snapshot restores it, not a build nested in
  # it (for example by README.Rmd); each build has its own run ID.
  .recovery_state$owner <- Sys.getenv("PROJR_BUILD_UUID")
  .recovery_state$active <- TRUE
  invisible(TRUE)
}

# Final output and docs directories inside the project, and package data.
.build_recovery_dirs <- function(root) {
  labels <- c(.yml_dir_get_label_output(NULL), .yml_dir_get_label_docs(NULL))
  paths <- vapply(
    labels,
    function(label) {
      as.character(projr_path_get_dir(
        label,
        safe = FALSE,
        create = FALSE,
        format = "absolute"
      ))
    },
    character(1L)
  )
  if (file.exists(file.path(root, "DESCRIPTION"))) {
    paths <- c(paths, file.path(root, "data"))
  }
  # Directories outside the project, or the project root itself, are not
  # copied.
  root <- as.character(fs::path_abs(root))
  paths <- as.character(fs::path_abs(paths))
  paths[fs::path_has_parent(paths, root) & paths != root]
}

# The post-build commit records the new state: from here on, keep it.
.build_recovery_discard <- function() {
  if (
    isTRUE(.recovery_state$active) &&
      !identical(.recovery_state$owner, Sys.getenv("PROJR_BUILD_UUID"))
  ) {
    return(invisible(FALSE))
  }
  if (length(.recovery_state$dir)) {
    unlink(.recovery_state$dir, recursive = TRUE)
    parent <- dirname(.recovery_state$dir)
    if (!length(list.files(parent, all.files = TRUE, no.. = TRUE))) {
      unlink(parent, recursive = TRUE)
    }
  }
  .recovery_state$active <- FALSE
  .recovery_state$dir <- NULL
  invisible(NULL)
}

.build_recovery_restore <- function() {
  if (
    !isTRUE(.recovery_state$active) ||
      !identical(.recovery_state$owner, Sys.getenv("PROJR_BUILD_UUID"))
  ) {
    return(invisible(FALSE))
  }
  for (entry in .recovery_state$dirs) {
    if (dir.exists(entry$path)) {
      unlink(entry$path, recursive = TRUE)
    }
    if (entry$existed) {
      fs::dir_create(dirname(entry$path))
      fs::dir_copy(entry$copy, entry$path)
    }
  }
  for (path in names(.recovery_state$files)) {
    bytes <- .recovery_state$files[[path]]
    if (is.null(bytes)) {
      unlink(path)
    } else {
      writeBin(bytes, path)
    }
  }
  .cli_info(
    "Restored the version files and final outputs as they were before the build"
  )
  .build_recovery_discard()
  invisible(TRUE)
}
