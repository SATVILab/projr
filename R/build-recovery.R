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
  root <- as.character(fs::path_real(root))
  # Keep the prefix short: Windows paths are limited to 260 characters, and
  # every snapshot path is this prefix plus a path inside an output directory.
  attempt <- substr(gsub("-", "", uuid::UUIDgenerate(use.time = FALSE)), 1, 8)
  dir <- file.path(root, ".projr", "recovery", attempt)
  files <- file.path(root, c("VERSION", "DESCRIPTION", "R/sysdata.rda"))
  dirs <- unique(.build_recovery_dirs(root))
  .project_write_path(c(files, dir, dirs), root)
  fs::dir_create(dirname(dir), mode = "0700")
  if (!dir.create(dir, mode = "0700", showWarnings = FALSE)) {
    stop("Cannot reserve the build recovery directory: ", dir, call. = FALSE)
  }
  ready <- FALSE
  on.exit(if (!ready) unlink(dir, recursive = TRUE, expand = FALSE))
  snapshot <- list()
  for (i in seq_along(dirs)) {
    path <- dirs[[i]]
    copy <- file.path(dir, i)
    if (dir.exists(path)) {
      fs::dir_copy(path, copy)
    }
    snapshot[[i]] <- list(path = path, copy = copy, existed = dir.exists(path))
  }
  contents <- lapply(
    stats::setNames(files, files),
    function(path) if (file.exists(path)) .pub_file_bytes(path)
  )
  # Only the build that took the snapshot restores it, not a build nested in
  # it (for example by README.Rmd); each build has its own run ID.
  key <- paste0("run-", Sys.getenv("PROJR_BUILD_UUID"))
  .recovery_state[[key]] <- list(
    root = root,
    dir = dir,
    dirs = snapshot,
    files = contents
  )
  ready <- TRUE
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
  root <- as.character(fs::path_real(root))
  paths <- vapply(paths, .path_resolve_links, character(1L), USE.NAMES = FALSE)
  paths <- paths[.path_within(paths, root) & paths != root]
  for (reserved in file.path(root, c(".projr", "_projr", ".git", "renv"))) {
    if (any(.path_within(paths, reserved))) {
      stop("A build output overlaps project state: ", reserved, call. = FALSE)
    }
  }
  paths
}

# The post-build commit records the new state: from here on, keep it.
.build_recovery_discard <- function() {
  key <- paste0("run-", Sys.getenv("PROJR_BUILD_UUID"))
  state <- .recovery_state[[key]]
  if (is.null(state)) {
    return(invisible(FALSE))
  }
  .path_check_no_links(state$root, fs::path_rel(state$dir, state$root))
  unlink(state$dir, recursive = TRUE, expand = FALSE)
  parent <- dirname(state$dir)
  if (!length(list.files(parent, all.files = TRUE, no.. = TRUE))) {
    unlink(parent, recursive = TRUE, expand = FALSE)
  }
  rm(list = key, envir = .recovery_state)
  invisible(NULL)
}

.build_recovery_restore <- function() {
  state <- .recovery_state[[paste0("run-", Sys.getenv("PROJR_BUILD_UUID"))]]
  if (is.null(state)) {
    return(invisible(FALSE))
  }
  .path_check_no_links(state$root, fs::path_rel(state$dir, state$root))
  for (entry in state$dirs) {
    .path_check_no_links(state$root, fs::path_rel(entry$path, state$root))
    if (dir.exists(entry$path)) {
      unlink(entry$path, recursive = TRUE, expand = FALSE)
    }
    if (entry$existed) {
      fs::dir_create(dirname(entry$path))
      fs::dir_copy(entry$copy, entry$path)
    }
  }
  for (path in names(state$files)) {
    .project_write_path(path, state$root)
    bytes <- state$files[[path]]
    if (is.null(bytes)) {
      unlink(path, expand = FALSE)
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
