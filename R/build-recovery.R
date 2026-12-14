# Restoring managed files after a failed production build
# =======================================================
#
# A production build keeps the bytes of `VERSION`, `DESCRIPTION`,
# `R/sysdata.rda`, the build history files and the metadata it regenerates
# (citation files, package lockfiles, `NAMESPACE`). It copies the final outputs,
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
  # Restoring an output tree must not replace a separately managed file
  # before that file can be checked for unexpected contents.
  managed <- c(files, state_dirs)
  for (path in dirs) {
    overlap <- managed[
      .path_within(managed, path) | .path_within(path, managed)
    ]
    if (length(overlap)) {
      stop(
        "Build output ",
        path,
        " overlaps managed project state at ",
        overlap[[1L]],
        ". Use a separate output directory.",
        call. = FALSE
      )
    }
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
  groups <- .yml_files_get()
  raw_files <- .files_paths(groups[.files_class(names(groups)) == "raw"])
  raw <- c(raw, file.path(root, raw_files))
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
  on.exit(if (!ready) .build_recovery_cleanup(dir))
  progress <- list(
    root = root,
    dir = dir,
    attempt = Sys.getenv("PROJR_BUILD_LOCK"),
    version = version,
    run = Sys.getenv("PROJR_BUILD_UUID"),
    profile = Sys.getenv("PROJR_PROFILE"),
    commit = .yml_git_get_commit(NULL),
    phase = "snapshot"
  )
  .recovery_write(progress)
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
      signature = if (existed) .build_recovery_signature(path, reserved),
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
    .build_recovery_set_modes(to, file.mode(from))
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
    modes = if (!.is_windows()) {
      paths <- c(files, output_targets)
      stats::setNames(as.integer(file.mode(paths)), paths)
    },
    metadata = metadata,
    output_files = output_copies,
    output_hashes = .hash_file(
      output_targets[!is.na(output_copies)],
      "cpp",
      1L,
      "blake3"
    ),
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
  progress$state <- .recovery_hash(file.path(dir, "state.rds"))
  progress$paths <- .recovery_paths(state)
  progress$phase <- "preparation"
  progress$head <- .recovery_head(root)
  progress$history <- .recovery_history(root, version)
  .recovery_write(progress)
  state$progress <- progress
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
  ".projr/renv.lock",
  ".projr/pkg.lock",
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

# Backup directories inherit the original modes. Make just those directories
# writable for removal. Forced recursive unlink can chmod link targets.
.build_recovery_cleanup <- function(dir) {
  if (!.is_windows() && dir.exists(dir) && !fs::is_link(dir)) {
    dirs <- fs::dir_ls(dir, all = TRUE, recurse = TRUE, type = "directory")
    Sys.chmod(dirs, "0700", use_umask = FALSE)
  }
  unlink(dir, recursive = TRUE, expand = FALSE)
}

# The post-build commit records the new state: from here on, keep it.
.build_recovery_discard <- function() {
  key <- paste0("run-", Sys.getenv("PROJR_BUILD_UUID"))
  state <- .recovery_state[[key]]
  if (is.null(state)) {
    return(invisible(FALSE))
  }
  rm(list = key, envir = .recovery_state)
  .build_recovery_remove_snapshot(state)
}

.build_recovery_remove_snapshot <- function(state) {
  .path_check_no_links(state$root, fs::path_rel(state$dir, state$root))
  if (
    .build_recovery_cleanup(state$dir) != 0L ||
      file.exists(state$dir)
  ) {
    stop("Cannot remove build recovery snapshot at ", state$dir, call. = FALSE)
  }
  parent <- dirname(state$dir)
  if (dir.exists(parent) && !length(fs::dir_ls(parent, all = TRUE))) {
    .build_recovery_remove_file(parent)
  }
  invisible(NULL)
}

# Both git add --all and --update can touch unrelated, partially staged files.
# Save staging at each attempt, after any successful pre-build commit or script.
.build_recovery_git_index <- function(stage) {
  key <- paste0("run-", Sys.getenv("PROJR_BUILD_UUID"))
  state <- .recovery_state[[key]]
  if (is.null(state)) {
    return(NULL)
  }
  path <- if (!.git_system_check_git()) {
    file.path(.git_directory(state$root), "index")
  } else {
    .git_index_check_intent()
    NULL
  }
  snapshot <- list(path = path, before = .git_index_read(path))
  .path_check_no_links(state$root, fs::path_rel(state$dir, state$root))
  tmp <- tempfile(tmpdir = state$dir)
  saveRDS(snapshot, tmp, compress = FALSE)
  fs::file_move(tmp, file.path(state$dir, paste0(stage, "-index.rds")))
  .recovery_state[[key]]$staging <- snapshot
  .recovery_checkpoint(paste(stage, "staging"), observe = FALSE)
  function(done = FALSE) {
    if (done) {
      .recovery_state[[key]]$staging <- NULL
    } else {
      .recovery_state[[key]]$staging$staged <- .git_index_read(path)
      .recovery_checkpoint(paste(stage, "commit"), observe = FALSE)
    }
  }
}

# A literal Unix backslash can make fs read a different file after path tidying.
.build_recovery_names <- function(paths) {
  if (!.is_windows()) {
    unsafe <- grepl("\\", paths, fixed = TRUE, useBytes = TRUE)
    if (any(unsafe)) {
      stop(
        "Cannot verify a filename with a literal backslash during recovery: ",
        encodeString(paths[unsafe][[1L]]),
        call. = FALSE
      )
    }
  }
  paths
}

.build_recovery_signature <- function(path, reserved) {
  signature <- .stage_directory(
    path,
    "blake3",
    "cpp",
    1L,
    exclude = if (length(reserved)) reserved,
    recovery = TRUE
  )
  if (is.null(signature) || is.na(signature)) {
    stop("missing or unsafe directory: ", path)
  }
  signature
}

.build_recovery_restore_dir <- function(state, entry) {
  path <- entry$path
  .path_check_no_links(state$root, fs::path_rel(path, state$root))
  if (file.exists(path) && !dir.exists(path)) {
    stop("expected a directory, found a file")
  }
  # An incomplete scan cannot rule out a store, so leave the directory alone.
  store <- .path_find_cas_overlap(path)
  if (length(store)) {
    stop("CAS store at ", store)
  }
  if (entry$existed) {
    .path_check_no_links(state$dir, basename(entry$copy))
    if (
      !identical(
        .build_recovery_signature(entry$copy, entry$reserved),
        entry$signature
      )
    ) {
      stop("directory backup differs from the original")
    }
  }
  if (dir.exists(path)) {
    if (!.is_windows()) {
      .stage_directory_entries(path, entry$reserved, recovery = TRUE)
    }
    targets <- if (length(entry$reserved)) {
      file.path(path, .content_cache_entries(path, entry$reserved))
    } else {
      path
    }
    if (
      unlink(targets, recursive = TRUE, expand = FALSE) != 0L ||
        any(file.exists(targets) | fs::link_exists(targets))
    ) {
      stop("could not remove the failed build's output")
    }
  }
  if (entry$existed) {
    fs::dir_create(dirname(path))
    .build_recovery_copy_dir(entry$copy, path, entry$reserved)
    if (
      !identical(
        .build_recovery_signature(path, entry$reserved),
        entry$signature
      )
    ) {
      stop("restored directory differs from the backup")
    }
  }
}

.build_recovery_remove_file <- function(path) {
  if (dir.exists(path) && length(fs::dir_ls(path, all = TRUE))) {
    stop("refusing to remove a non-empty directory")
  }
  if (.is_windows() && dir.exists(path)) {
    fs::dir_delete(path)
  } else if (file.exists(path) && !suppressWarnings(file.remove(path))) {
    stop("removal failed")
  }
  if (file.exists(path) || fs::link_exists(path)) {
    stop("path still exists after removal")
  }
}

.build_recovery_restore_file <- function(
  state,
  path,
  bytes = NULL,
  copy = NULL
) {
  .path_check_no_links(state$root, fs::path_rel(path, state$root))
  .project_write_path(path, state$root)
  if (is.null(bytes) && (is.null(copy) || is.na(copy))) {
    return(.build_recovery_remove_file(path))
  }
  if (dir.exists(path)) {
    stop("expected a file, found a directory")
  }
  mode <- state$modes[[path]]
  if (!is.null(copy)) {
    .path_check_no_links(state$dir, basename(copy))
    matches <- function(file) {
      identical(
        .hash_file(file, "cpp", 1L, "blake3")[[1L]],
        state$output_hashes[[path]]
      )
    }
    if (
      !isTRUE(fs::is_file(copy, follow = FALSE)) ||
        (!.is_windows() && !identical(as.integer(file.mode(copy)), mode)) ||
        !matches(copy)
    ) {
      stop("missing, unsafe or changed file backup")
    }
  } else if (file.exists(path) && identical(bytes, .pub_file_bytes(path))) {
    if (!.is_windows() && !identical(as.integer(file.mode(path)), mode)) {
      .build_recovery_set_modes(path, mode)
    }
    return(invisible(NULL))
  }
  # Keep private bytes private even when replacing a more permissive file.
  fs::dir_create(dirname(path))
  tmp <- tempfile(tmpdir = dirname(path))
  on.exit(unlink(tmp, expand = FALSE))
  fs::file_create(tmp, mode = "0600")
  if (is.null(copy)) {
    writeBin(bytes, tmp)
    if (!identical(bytes, .pub_file_bytes(tmp))) {
      stop("restored file differs from the backup")
    }
  } else if (
    !file.copy(copy, tmp, overwrite = TRUE, copy.date = TRUE) || !matches(tmp)
  ) {
    stop("could not restore the saved output")
  }
  .build_recovery_set_modes(tmp, mode)
  fs::file_move(tmp, path)
}

.build_recovery_set_modes <- function(paths, modes) {
  if (.is_windows() || !length(paths)) {
    return(invisible(NULL))
  }
  if (
    !all(Sys.chmod(paths, modes, use_umask = FALSE)) ||
      !identical(as.integer(file.mode(paths)), as.integer(modes))
  ) {
    stop("could not restore original permissions")
  }
}

.build_recovery_restore <- function() {
  key <- paste0("run-", Sys.getenv("PROJR_BUILD_UUID"))
  state <- .recovery_state[[key]]
  if (is.null(state)) {
    return(invisible(FALSE))
  }
  if (
    state$progress$phase == "post commit" &&
      (is.null(state$progress$head) ||
        !identical(.recovery_head(state$root), state$progress$head))
  ) {
    rm(list = key, envir = .recovery_state)
    message(
      "The final commit may have landed. Files preserved. Inspect with projr_build_recover()."
    )
    return(invisible(FALSE))
  }
  blocked <- restored <- character()
  failed <- character()
  restore <- function(label, action) {
    tryCatch(
      {
        force(action)
        restored <<- c(restored, label)
        TRUE
      },
      error = function(error) {
        failed <<- c(failed, label)
        blocked <<- c(
          blocked,
          paste0(label, " (", conditionMessage(error), ")")
        )
        FALSE
      }
    )
  }
  safe <- restore("recovery store", {
    path <- file.path(state$dir, "state.rds")
    .path_check_no_links(state$root, fs::path_rel(path, state$root))
    if (!isTRUE(fs::is_file(path, follow = FALSE))) {
      stop("missing snapshot metadata")
    }
  })
  if (!is.null(state$staging)) {
    restore("Git staging", .git_index_restore(state$staging))
  }
  if (safe) {
    for (entry in state$dirs) {
      restore(entry$path, .build_recovery_restore_dir(state, entry))
    }
    for (relative in names(state$output_files)) {
      restore(
        relative,
        .build_recovery_restore_file(
          state,
          file.path(state$root, relative),
          copy = state$output_files[[relative]]
        )
      )
    }
    for (path in names(state$files)) {
      restore(
        path,
        .build_recovery_restore_file(state, path, state$files[[path]])
      )
    }
    for (directory in state$new_dirs) {
      restore(directory, {
        .path_check_no_links(state$root, fs::path_rel(directory, state$root))
        if (file.exists(directory) && !dir.exists(directory)) {
          stop("expected a directory, found a file")
        }
        if (
          dir.exists(directory) && !length(fs::dir_ls(directory, all = TRUE))
        ) {
          .build_recovery_remove_file(directory)
        }
      })
    }
  }
  if (length(blocked)) {
    # No later build may replay this attempt automatically.
    on.exit(rm(list = key, envir = .recovery_state), add = TRUE)
    if (safe) {
      tryCatch(
        .recovery_checkpoint("incomplete rollback", failed = failed),
        error = function(e) {
          message("Could not update recovery details: ", conditionMessage(e))
        }
      )
    }
    message(
      if (length(restored)) {
        paste0(
          "Restored or verified: ",
          paste(restored, collapse = ", "),
          ".\n"
        )
      },
      "The following paths could not be restored.\n",
      paste0("  ", blocked, collapse = "\n"),
      if (safe) {
        "\nRecovery snapshot kept at "
      } else {
        "\nInspect the recovery location at "
      },
      state$dir,
      ". Inspect and retry with projr_build_recover()."
    )
    return(invisible(FALSE))
  }
  .build_recovery_discard()
  .cli_info(
    "Restored the version, build history and final outputs as they were before the build"
  )
  if (!is.null(state$staging)) {
    .cli_info("Restored Git staging from before the rejected commit")
  }
  invisible(TRUE)
}

# POSIX link text is significant, including a trailing slash. fs normalizes
# it as a path, which can turn a dangling link into a working one.
.build_recovery_link_targets <- function(paths) {
  if (.is_windows()) {
    return(as.character(fs::link_path(paths)))
  }
  unname(Sys.readlink(paths))
}

.build_recovery_copy_links <- function(from, to) {
  if (.is_windows()) {
    return(fs::link_copy(from, to))
  }
  targets <- .build_recovery_link_targets(from)
  # file.symlink expands a leading tilde, changing the stored link text.
  literal <- startsWith(targets, "~")
  for (i in which(literal)) {
    processx::run("ln", c("-s", targets[[i]], to[[i]]))
  }
  if (any(!literal) && !all(file.symlink(targets[!literal], to[!literal]))) {
    stop("Could not copy recovery links.", call. = FALSE)
  }
}

# Copy a directory tree like fs::dir_copy(), using copy-on-write reflinks or
# in-kernel copies per regular file when available and falling back to
# fs::file_copy() otherwise.
.build_recovery_copy_dir <- function(from, to, reserved = character()) {
  from <- fs::path_norm(from)
  to <- fs::path_norm(to)
  if (length(reserved)) {
    fs::dir_create(to, mode = "0700")
    entries <- .build_recovery_names(.content_cache_entries(from, reserved))
    for (entry in entries) {
      src <- file.path(from, entry)
      dst <- file.path(to, entry)
      fs::dir_create(dirname(dst), mode = "0700")
      if (fs::link_exists(src)) {
        .build_recovery_copy_links(src, dst)
      } else if (dir.exists(src)) {
        .build_recovery_copy_dir(src, dst)
      } else {
        fs::file_copy(src, dst)
        .build_recovery_set_modes(dst, file.mode(src))
      }
    }
    .build_recovery_set_modes(to, file.mode(from))
    return(invisible(to))
  }
  # Windows R < 4.2 cannot list long paths reliably; copy plainly there.
  if (.is_windows() && getRversion() < "4.2.0") {
    fs::dir_copy(from, to)
    return(invisible(to))
  }
  fs::dir_create(to, mode = "0700")
  entries <- fs::file_info(
    .stage_directory_entries(from, recovery = TRUE),
    follow = FALSE
  )
  if (anyNA(entries$type)) {
    fs::dir_copy(from, to)
    return(invisible(to))
  }
  rel <- fs::path_rel(entries$path, from)
  dst <- fs::path(to, rel)
  is_dir <- entries$type == "directory"
  if (any(is_dir)) {
    fs::dir_create(dst[is_dir], mode = "0700")
  }
  is_link <- entries$type == "symlink"
  if (any(is_link)) {
    .build_recovery_copy_links(entries$path[is_link], dst[is_link])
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
  # Apply directory modes last, after creating all their children.
  managed <- is_file | is_dir
  .build_recovery_set_modes(
    dst[managed],
    bitwAnd(as.integer(entries$permissions[managed]), 4095L)
  )
  .build_recovery_set_modes(to, file.mode(from))
  invisible(to)
}
