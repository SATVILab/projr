# Both downloads and rollback backups use this prefix at any depth.
.source_stage_exclude <- "(.*/)?\\.projr-source-[^/]*"

.source_stage_parent <- function(path) {
  while (!dir.exists(path)) {
    parent <- dirname(path)
    if (parent == path) {
      stop("No existing parent for ", path, ".", call. = FALSE)
    }
    path <- parent
  }
  path
}

.source_stage_dir <- function(path) {
  path <- as.character(fs::path_abs(path))
  target <- .source_stage_parent(path)
  # Use a sibling of the version and branch folders, outside build cleanup.
  preferred <- tryCatch(
    {
      root <- .path_resolve_root(.dir_get_build_root(NULL))
      .path_check_no_links(dirname(dirname(root)), .staging_subtree)
      .path_check_direct_inputs(root, "stage raw inputs in")
      if (
        .is_same_filesystem(.source_stage_parent(root), target) &&
          .path_write_allowed(root, "stage raw inputs in")
      ) {
        fs::dir_create(root)
        .dir_create_private(".projr-source-", root)
      }
    },
    error = function(e) NULL
  )
  if (!is.null(preferred)) {
    return(preferred)
  }
  # A raw directory can itself be a mount point.
  parent <- .source_stage_parent(dirname(path))
  if (
    dir.exists(path) &&
      (file.access(parent, 2L) != 0L || !.is_same_filesystem(path, parent))
  ) {
    parent <- path
  }
  .dir_create_private(".projr-source-", parent)
}

# Bind a receipt to the physical directory in this checkout. A copied
# receipt, a replaced directory or a link is insufficient to authorize removal.
.source_stage_key <- function(dir) {
  paths <- c(.path_get(), dir)
  info <- fs::file_info(paths, follow = FALSE, fail = FALSE)
  if (isTRUE(all(info$type == "directory"))) {
    .stage_digest(list(
      "projr-source-stage-v1",
      fs::path_real(paths),
      info$device_id,
      info$inode,
      info$birth_time[[2L]]
    ))
  }
}

# filelock is reentrant within a process. Leave our own open plans alone.
.source_download_owner <- function() {
  .stage_digest(list(Sys.info()[["nodename"]], Sys.getpid()))
}

.source_download_receipt <- function(lock, owner, key) {
  info <- fs::file_info(lock, follow = FALSE, fail = FALSE)
  if (isTRUE(info$type == "file")) {
    .stage_digest(list(owner, key, info$device_id, info$inode))
  }
}

.source_download_claim <- function(dir) {
  key <- .source_stage_key(dir)
  lock <- file.path(dir, ".active")
  guard <- tryCatch(
    filelock::lock(lock, timeout = 0),
    error = function(e) NULL
  )
  # If locking isn't supported the download still works, without later
  # reclamation. Rollback backups never get a download receipt.
  if (!is.null(guard)) {
    owner <- .source_download_owner()
    receipt <- list(
      owner = owner,
      download = .source_download_receipt(lock, owner, key)
    )
    tryCatch(
      claim_file_create(
        file.path(dir, ".download"),
        jsonlite::toJSON(receipt, auto_unbox = TRUE)
      ),
      error = function(e) NULL
    )
  }
  list(key = key, guard = guard)
}

.source_stages_reclaim <- function(parent) {
  candidates <- list.files(
    parent,
    pattern = "^[.]projr-source-[a-f0-9]{8}$",
    all.files = TRUE,
    full.names = TRUE
  )
  for (dir in candidates) {
    tryCatch(.source_download_reclaim(dir), error = function(e) NULL)
  }
}

.source_download_reclaim <- function(dir) {
  key <- .source_stage_key(dir)
  if (is.null(key)) {
    return()
  }
  receipt <- .build_lock_parse(.build_lock_read(file.path(dir, ".download")))
  lock <- file.path(dir, ".active")
  if (
    !.is_string(receipt$owner) ||
      identical(receipt$owner, .source_download_owner()) ||
      !.is_string(receipt$download) ||
      !identical(
        receipt$download,
        .source_download_receipt(lock, receipt$owner, key)
      ) ||
      !.path_write_allowed(dir, "remove an interrupted download at")
  ) {
    return()
  }
  if (.is_windows()) {
    # A busy filelock 1.0.3 probe leaks a Windows handle. An in-place
    # rename fails immediately while the owner denies delete access.
    fs::file_move(lock, lock)
  }
  guard <- filelock::lock(lock, timeout = 0)
  if (is.null(guard)) {
    return()
  }
  .source_stage_release(dir, list(key = key, guard = guard))
}

.source_stage_release <- function(dir, claim) {
  if (!is.null(claim$guard)) {
    filelock::unlock(claim$guard)
  }
  if (!is.null(claim$key) && identical(claim$key, .source_stage_key(dir))) {
    unlink(dir, recursive = TRUE, expand = FALSE)
  }
}

.source_stages_release <- function(stages) {
  for (dir in names(stages)) {
    .source_stage_release(dir, stages[[dir]])
  }
}

.source_stages_clear <- function(plans) {
  .source_stages_release(attr(plans, "stages"))
}
