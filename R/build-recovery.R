# Restoring managed files after a failed production build
# =======================================================
#
# A production build keeps the bytes of `VERSION`, `DESCRIPTION`,
# `R/sysdata.rda`, the build history files and the metadata it regenerates
# (citation files, `renv.lock`, `NAMESPACE`). It copies the final outputs,
# docs, package `data/`, the directory histories (`.projr/manifests/`) and
# generated help (`man/`) into `.projr/recovery/<attempt>/`.
# A failure before the post-build Git commit restores these files and removes
# directories created by this build. From that commit on, the new state is
# recorded in Git and the snapshot is discarded. The pre-build commit stays.
#
# Scripts and hooks can write anywhere; only these managed paths are restored.

.recovery_state <- new.env(parent = emptyenv())

.build_recovery_start <- function(root = getwd(), version = NULL) {
  .build_recovery_discard()
  root <- as.character(fs::path_real(root))
  # Keep the prefix short: Windows paths are limited to 260 characters, and
  # every snapshot path is this prefix plus a path inside an output directory.
  attempt <- substr(gsub("-", "", uuid::UUIDgenerate(use.time = FALSE)), 1, 8)
  dir <- file.path(root, ".projr", "recovery", attempt)
  files <- file.path(root, c("VERSION", "DESCRIPTION", "R/sysdata.rda"))
  python <- .build_user_state$current$python_environment
  metadata <- if (!is.null(version)) {
    unique(c(
      "CHANGELOG.md",
      .build_recovery_generated,
      .renv_lockfile_rel(root),
      python$lockfile,
      fs::path_rel(.buildlog_record_path(.version_v_add(version)), root),
      if (!length(.buildlog_versions())) {
        c(.project_old_buildlogs, .project_legacy_history)
      }
    ))
  } else {
    character()
  }
  .path_check_no_links(root, metadata)
  output_files <- .build_files_outputs()
  output_targets <- .files_targets(output_files, root)
  files <- c(files, file.path(root, metadata))
  metadata_dirs <- file.path(root, setdiff(dirname(metadata), c(".", ".projr")))
  new_dirs <- metadata_dirs[!dir.exists(metadata_dirs)]
  dirs <- unique(.build_recovery_dirs(root))
  # Project state a build rewrites; checked separately from the outputs,
  # which must not overlap it.
  state_dirs <- if (!is.null(version)) {
    .path_check_no_links(root, .build_recovery_generated_dirs)
    file.path(root, .build_recovery_generated_dirs)
  }
  raw <- vapply(
    .yml_dir_get_label_raw(NULL),
    function(label) {
      .path_resolve_links(
        .path_resolve_root(.dir_get(label, staged = FALSE)),
        allow_broken = TRUE
      )
    },
    character(1L)
  )
  # Raw inputs and their fetch records stay in place on build failure.
  dirs <- Filter(
    function(path) {
      !any(vapply(
        raw,
        function(input) .path_within_resolved(path, input),
        logical(1L)
      ))
    },
    dirs
  )
  recovery_dirs <- c(dirs, state_dirs)
  .project_write_path(c(files, dir, recovery_dirs), root)
  .path_check_no_links(root, fs::path_rel(dir, root))
  fs::dir_create(dirname(dir), mode = "0700")
  if (!dir.create(dir, mode = "0700", showWarnings = FALSE)) {
    stop("Cannot reserve the build recovery directory: ", dir, call. = FALSE)
  }
  ready <- FALSE
  on.exit(if (!ready) unlink(dir, recursive = TRUE, expand = FALSE))
  snapshot <- list()
  for (i in seq_along(recovery_dirs)) {
    path <- recovery_dirs[[i]]
    copy <- file.path(dir, i)
    reserved <- if (i <= length(dirs)) {
      inside <- raw[vapply(raw, .path_within_resolved, logical(1L), dir = path)]
      .path_force_rel(inside, path)
    }
    if (length(reserved)) {
      .path_join_remote(path, reserved)
    }
    existed <- dir.exists(path)
    if (existed) {
      .build_recovery_copy_dir(path, copy, reserved)
    }
    snapshot[[i]] <- list(
      path = path,
      copy = copy,
      existed = existed,
      reserved = reserved
    )
  }
  output_copies <- stats::setNames(
    rep(NA_character_, length(output_files)),
    output_files
  )
  for (i in which(file.exists(output_targets))) {
    from <- .files_targets(output_files[[i]], root)
    to <- file.path(dir, paste0("file-", i))
    if (!file_clone_cpp(from, to) && !file.copy(from, to, copy.date = TRUE)) {
      stop("Cannot back up output file ", from, ".", call. = FALSE)
    }
    Sys.setFileTime(to, file.mtime(from))
    output_copies[[i]] <- to
  }
  contents <- lapply(
    stats::setNames(files, files),
    function(path) if (file.exists(path)) .pub_file_bytes(path)
  )
  # Only the build that took the snapshot restores it, not a build nested in
  # it (for example by README.Rmd); each build has its own run ID.
  key <- paste0("run-", Sys.getenv("PROJR_BUILD_UUID"))
  declaration <- if (!is.null(version)) python$declaration
  index <- c(
    metadata,
    output_files,
    declaration,
    if (length(state_dirs)) .build_recovery_generated_dirs
  )
  index_paths <- unique(c(
    as.character(fs::path_rel(c(files, recovery_dirs), root)),
    declaration,
    output_files
  ))
  state <- list(
    format = 1L,
    attempt_id = Sys.getenv("PROJR_BUILD_LOCK"),
    run_id = Sys.getenv("PROJR_BUILD_UUID"),
    version = version,
    created_at = .pub_time_utc(),
    root = root,
    dir = dir,
    dirs = snapshot,
    files = contents,
    metadata = metadata,
    output_files = output_copies,
    index = index,
    index_paths = index_paths,
    index_entries = if (
      .git_system_get() == "git" && .git_repo_check_exists()
    ) {
      .git_index_entries(index_paths)
    },
    new_dirs = new_dirs
  )
  # A killed process can leave partial copies. Publish the snapshot metadata
  # only when its directory copies and saved file and index bytes are ready.
  tmp <- file.path(dir, "state.tmp")
  saveRDS(state, tmp, compress = FALSE)
  if (!file.rename(tmp, file.path(dir, "state.rds"))) {
    stop("Cannot finish the build recovery snapshot at ", dir, call. = FALSE)
  }
  .recovery_state[[key]] <- state
  ready <- TRUE
  invisible(TRUE)
}

# Files and directories the metadata step regenerates. A failure before the
# post-build commit puts them back, so no record claims an unfinished build.
.build_recovery_generated <- c(
  "CITATION.cff",
  "codemeta.json",
  "inst/CITATION",
  "renv.lock",
  "NAMESPACE"
)
.build_recovery_generated_dirs <- c(".projr/manifests", "man")

# Final output and docs directories inside the project, and package data.
.build_recovery_dirs <- function(root) {
  labels <- c(.yml_dir_get_label_output(NULL), .yml_dir_get_label_docs(NULL))
  paths <- vapply(
    labels,
    function(label) {
      as.character(projr_path_get_dir(
        label,
        staged = FALSE,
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

.build_recovery_git_index <- function() {
  state <- .recovery_state[[paste0("run-", Sys.getenv("PROJR_BUILD_UUID"))]]
  if (length(state$index) && .git_system_get() == "git") {
    .git_index_snapshot(state$index)
  }
}

.build_recovery_restore_dir <- function(root, entry) {
  .path_check_no_links(root, fs::path_rel(entry$path, root))
  # An incomplete scan cannot rule out a store, so leave the directory alone.
  store <- .path_find_cas_overlap(entry$path)
  if (length(store)) {
    return(paste0("CAS store at ", store))
  }
  if (dir.exists(entry$path)) {
    targets <- if (length(entry$reserved)) {
      file.path(entry$path, .content_cache_entries(entry$path, entry$reserved))
    } else {
      entry$path
    }
    if (unlink(targets, recursive = TRUE, expand = FALSE) != 0L) {
      return("could not remove the failed build's output")
    }
  }
  if (entry$existed) {
    fs::dir_create(dirname(entry$path))
    .build_recovery_copy_dir(entry$copy, entry$path, entry$reserved)
  }
  NULL
}

.build_recovery_restore <- function() {
  key <- paste0("run-", Sys.getenv("PROJR_BUILD_UUID"))
  state <- .recovery_state[[key]]
  if (is.null(state)) {
    return(invisible(FALSE))
  }
  .path_check_no_links(state$root, fs::path_rel(state$dir, state$root))
  .path_check_no_links(state$root, state$metadata)
  blocked <- character()
  for (entry in state$dirs) {
    reason <- tryCatch(
      .build_recovery_restore_dir(state$root, entry),
      error = conditionMessage
    )
    if (!is.null(reason)) {
      blocked <- c(blocked, paste0(entry$path, " (", reason, ")"))
    }
  }
  for (relative in names(state$output_files)) {
    reason <- tryCatch(
      {
        path <- .files_targets(relative, state$root)
        from <- state$output_files[[relative]]
        if (is.na(from)) {
          if (file.exists(path) && unlink(path, expand = FALSE) != 0L) {
            stop("could not remove the failed build's output")
          }
        } else {
          .path_check_no_links(state$dir, basename(from))
          fs::dir_create(dirname(path))
          if (
            !file.copy(
              from,
              .files_targets(relative, state$root),
              overwrite = TRUE,
              copy.mode = TRUE,
              copy.date = TRUE
            )
          ) {
            stop("could not restore the saved output")
          }
        }
        NULL
      },
      error = conditionMessage
    )
    if (!is.null(reason)) {
      blocked <- c(blocked, paste0(relative, " (", reason, ")"))
    }
  }
  for (path in names(state$files)) {
    .project_write_path(path, state$root)
    bytes <- state$files[[path]]
    if (is.null(bytes)) {
      unlink(path, expand = FALSE)
    } else if (!file.exists(path) || !identical(bytes, .pub_file_bytes(path))) {
      fs::dir_create(dirname(path))
      writeBin(bytes, path)
    }
  }
  for (directory in state$new_dirs) {
    .path_check_no_links(state$root, fs::path_rel(directory, state$root))
    if (!length(list.files(directory, all.files = TRUE, no.. = TRUE))) {
      unlink(directory, recursive = TRUE, expand = FALSE)
    }
  }
  if (length(blocked)) {
    # Keep the snapshot on disk for the blocked paths. Later builds have
    # their own snapshots and must never replay this one automatically.
    rm(list = key, envir = .recovery_state)
    message(
      "Restored the version, build history and remaining outputs.\n",
      "The following paths could not be restored.\n",
      paste0("  ", blocked, collapse = "\n"),
      "\nRecovery snapshot kept at ",
      state$dir,
      "."
    )
    return(invisible(FALSE))
  }
  .cli_info(
    "Restored the version, build history and final outputs as they were before the build"
  )
  .build_recovery_discard()
  invisible(TRUE)
}

# Copy a directory tree like fs::dir_copy(), using copy-on-write reflinks or
# in-kernel copies per regular file when available and falling back to
# fs::file_copy() otherwise.
.build_recovery_copy_dir <- function(from, to, reserved = character()) {
  from <- fs::path_norm(from)
  to <- fs::path_norm(to)
  if (length(reserved)) {
    fs::dir_create(to)
    for (entry in .content_cache_entries(from, reserved)) {
      src <- file.path(from, entry)
      dst <- file.path(to, entry)
      fs::dir_create(dirname(dst))
      if (fs::link_exists(src)) {
        fs::link_copy(src, dst)
      } else if (dir.exists(src)) {
        .build_recovery_copy_dir(src, dst)
      } else {
        fs::file_copy(src, dst)
      }
    }
    return(invisible(to))
  }
  # Windows R < 4.2 cannot list long paths reliably; copy plainly there.
  if (.is_windows() && getRversion() < "4.2.0") {
    fs::dir_copy(from, to)
    return(invisible(to))
  }
  fs::dir_create(to)
  entries <- fs::dir_info(from, all = TRUE, recurse = TRUE)
  if (!nrow(entries)) {
    return(invisible(to))
  }
  if (anyNA(entries$type)) {
    fs::dir_copy(from, to)
    return(invisible(to))
  }
  rel <- fs::path_rel(entries$path, from)
  dst <- fs::path(to, rel)
  is_dir <- entries$type == "directory"
  if (any(is_dir)) {
    fs::dir_create(dst[is_dir])
  }
  is_link <- entries$type == "symlink"
  if (any(is_link)) {
    fs::link_copy(entries$path[is_link], dst[is_link])
  }
  is_file <- entries$type == "file"
  if (any(is_file)) {
    src_files <- as.character(entries$path[is_file])
    dst_files <- as.character(dst[is_file])
    fallback <- !vapply(
      seq_along(src_files),
      function(i) file_clone_cpp(src_files[[i]], dst_files[[i]]),
      logical(1L)
    )
    if (any(fallback)) {
      fs::file_copy(src_files[fallback], dst_files[fallback])
    }
  }
  invisible(to)
}
