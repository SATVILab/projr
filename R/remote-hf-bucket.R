# Bucket batches are non-transactional. The publication marker blocks readers
# until deletions and metadata are durable. Only the original checkout's
# verified publication retry can resume an interrupted send.

.hf_bucket_retry_marker <- function(lock, same_title = TRUE) {
  pending <- .pub_state$pending
  if (!isTRUE(pending$retry)) {
    return(NULL)
  }
  path <- tempfile()
  on.exit(unlink(path))
  .hf_get(lock, path)
  marker <- tryCatch(jsonlite::read_json(path), error = function(e) NULL)
  if (
    identical(marker$run_id, pending$receipt$id) &&
      identical(marker$version, pending$receipt$version) &&
      (!same_title || identical(marker$title, .hf_target()$title)) &&
      .is_string(marker$attempt_id) &&
      grepl("^attempt-[0-9a-fA-F]{32}$", marker$attempt_id)
  ) {
    marker$attempt_id
  }
}

.hf_bucket_close_plan <- function(session) {
  keys <- names(session$meta) %||% character()
  closing <- .hf_key_vec(file.path(
    session$root,
    c(.pub_files(), "VERSION", ".projr/generation")
  ))
  format <- intersect(.hf_key(session$root, "manifests", "FORMAT"), keys)
  batches <- c(
    list(setdiff(keys, c(format, closing)), format),
    as.list(intersect(closing, keys))
  )
  list(
    batches = Filter(length, batches),
    deletes = intersect(session$deletes, session$remote$path)
  )
}

.hf_bucket_apply_close <- function(plan, paths, lock) {
  active <- .hf_session()
  existing <- if (is.null(active)) .hf_paths() else active$remote$path
  session <- list(target = .hf_target())
  deletes <- intersect(as.character(unlist(plan$deletes)), existing)
  if (length(deletes)) {
    .hf_session_commit(session, lapply(deletes, .hf_op_delete), NULL)
  }
  for (batch in plan$batches) {
    keys <- as.character(unlist(batch))
    .hf_session_commit(
      session,
      unname(Map(.hf_op_add, keys, paths[keys])),
      NULL
    )
  }
  # Keep VERSION and marker deletion in separate requests. A failed batch can
  # partially succeed, and the marker must outlive all data and metadata writes.
  .hf_session_commit(session, list(.hf_op_delete(lock)), NULL)
}

.hf_bucket_close <- function(session) {
  # Advance the generation while the marker is still present. Even readers
  # that miss the entire marker lifetime can detect a completed publication.
  path <- file.path(session$stage, "generation")
  writeLines(session$attempt, path)
  session$meta[[.hf_key(session$root, ".projr", "generation")]] <- path
  plan <- .hf_bucket_close_plan(session)
  paths <- unlist(session$meta)
  pending <- .pub_state$pending
  if (!is.null(pending)) {
    # Save the exact close before issuing its first non-transactional batch.
    # Retry replays these operations before reading publication history.
    saved <- file.path(pending$path, session$attempt)
    stage <- tempfile(tmpdir = pending$path)
    dir.create(stage)
    on.exit(unlink(stage, recursive = TRUE), add = TRUE)
    files <- file.path(stage, "files")
    fs::dir_create(files)
    for (i in seq_along(paths)) {
      fs::file_copy(paths[[i]], file.path(files, i))
    }
    plan$keys <- names(paths)
    plan$digest <- .stage_directory(files)
    jsonlite::write_json(plan, file.path(stage, "close.json"))
    if (!file.rename(stage, saved)) {
      stop(
        "Could not save the Hugging Face bucket publication close.",
        call. = FALSE
      )
    }
  }
  .hf_bucket_apply_close(plan, paths, session$lock)
}

# During explicit retry, an interrupted payload leaves history unchanged and
# can go through the normal send again. A saved close can finish directly.
.hf_bucket_resume <- function(remote_pre) {
  if (!isTRUE(.pub_state$pending$retry)) {
    return(FALSE)
  }
  lock <- .hf_publish_lock(remote_pre)
  if (!.hf_exists(lock)) {
    return(FALSE)
  }
  attempt <- .hf_bucket_retry_marker(lock)
  if (is.null(attempt)) {
    if (!is.null(.hf_bucket_retry_marker(lock, same_title = FALSE))) {
      # Other titles sharing the prefix may prepare from the baseline.
      # The title named in the marker is responsible for replaying the
      # close, and grouped publication acknowledges all titles together.
      return(TRUE)
    }
    .hf_publish_locked(lock)
  }
  saved <- file.path(.pub_state$pending$path, attempt)
  if (!file.exists(saved)) {
    return(TRUE)
  }
  plan <- jsonlite::read_json(.path_join_remote(saved, "close.json"))
  keys <- as.character(unlist(plan$keys))
  files <- file.path(saved, "files")
  paths <- .path_join_remote(files, as.character(seq_along(keys)))
  if (
    !fs::is_dir(saved, follow = FALSE) ||
      !identical(
        .stage_directory(files),
        as.character(unlist(plan$digest))
      )
  ) {
    stop(
      "The saved Hugging Face bucket publication close has changed.",
      call. = FALSE
    )
  }
  .hf_bucket_apply_close(plan, stats::setNames(paths, keys), lock)
  .hf_state$snapshot <- NULL
  FALSE
}
