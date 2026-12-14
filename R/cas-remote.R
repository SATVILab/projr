# Open the same tree-v1 store over each provider. The operation owns workspace.
.cas_open <- function(
  type,
  target,
  title,
  workspace,
  project,
  write = FALSE,
  snapshot = NULL,
  locator_bytes = NULL
) {
  if (type == "github") {
    archive <- .cas_github_store(
      target,
      title,
      workspace,
      project,
      write,
      snapshot,
      locator_bytes
    )
    archive$store <- .cas_completion_store(
      archive$store,
      type,
      target,
      workspace
    )
    return(archive)
  }
  store <- if (type == "local") {
    if (write) {
      .content_cache_protect(target$id)
    }
    .cas_store_placement(target$id, project, title, target[["manifest"]], write)
  } else {
    .cas_object_remote(type, target, workspace, write)
  }
  store <- .cas_completion_store(store, type, target, workspace)
  list(store = store, publish = function(snapshot) {
    function() .cas_store_locator(project, title, snapshot, store, type = type)
  })
}

.cas_object_remote <- function(type, target, workspace, write) {
  hf <- identical(type, "hf")
  prefix <- .s3_key(target$id)
  target$prefix <- prefix
  full <- function(key) .s3_key(prefix, key)
  scratch <- tempfile("cas-", tmpdir = workspace)
  fs::dir_create(scratch)
  # Capture the listing and revision together. Later callbacks may execute
  # outside the original target scope (e.g. during staged multi-label get).
  pinned <- if (hf && !write) {
    .with_hf_target(target, {
      .hf_helper_check()
      .hf_check_not_publishing(prefix)
      .hf_snapshot()
    })
  }
  scoped <- function(code) {
    if (!hf) {
      return(.with_s3_target(target, code))
    }
    if (write) {
      return(force(code))
    } # Inside the outer publication session.
    .with_hf_target(target, {
      .hf_state$snapshot <- pinned
      force(code)
    })
  }

  namespace <- "tree-snapshots/v1"
  list_refs <- function() {
    subkeys <- scoped(
      if (hf) .hf_list_rel(full(namespace)) else .s3_list_rel(full(namespace))
    )
    if (length(subkeys)) paste0(namespace, "/", subkeys) else character()
  }
  get <- function(key) {
    .cas_store_key_info(key)
    path <- file.path(scratch, key)
    if (!file.exists(path)) {
      fs::dir_create(dirname(path))
      partial <- tempfile(tmpdir = dirname(path))
      on.exit(unlink(partial, expand = FALSE))
      scoped(
        if (hf) .hf_get(full(key), partial) else .s3_get(full(key), partial)
      )
      .cas_store_check_key(key, partial)
      fs::file_move(partial, path)
    }
    path
  }

  # Hugging Face can download a whole batch through one helper invocation.
  prefetch <- if (hf) {
    function(keys) {
      keys <- unique(keys)
      if (!length(keys)) {
        return(invisible(NULL))
      }
      for (key in keys) {
        .cas_store_key_info(key)
      }
      keys <- keys[!file.exists(file.path(scratch, keys))]
      if (!length(keys)) {
        return(invisible(NULL))
      }
      for (start in seq.int(1L, length(keys), by = 256L)) {
        batch <- keys[start:min(length(keys), start + 255L)]
        paths <- file.path(scratch, batch)
        fs::dir_create(dirname(paths))
        scoped(.hf_get_many(vapply(batch, full, ""), paths))
        # Callers validate tree/record identities and file bytes on materialization.
      }
      invisible(NULL)
    }
  } else {
    # S3 downloads a bounded pool of presigned URLs at once. Each object is
    # verified before it enters the scratch store, as in get().
    function(keys) {
      keys <- unique(keys)
      for (key in keys) {
        .cas_store_key_info(key)
      }
      keys <- keys[!file.exists(file.path(scratch, keys))]
      if (length(keys) < 2L || !.s3_get_many_enabled()) {
        return(invisible(NULL))
      }
      fetched <- 0
      for (start in seq.int(1L, length(keys), by = 256L)) {
        batch <- keys[start:min(length(keys), start + 255L)]
        fetched <- fetched + prefetch_batch(batch)
        # One call covers objects that a single checkout materializes.
        if (fetched > .size_limit()) {
          stop(.size_limit_message("The CAS download"), call. = FALSE)
        }
      }
      invisible(NULL)
    }
  }
  prefetch_batch <- function(batch) {
    paths <- file.path(scratch, batch)
    fs::dir_create(dirname(paths))
    partials <- vapply(
      paths,
      function(path) tempfile(tmpdir = dirname(path)),
      ""
    )
    on.exit(unlink(partials, expand = FALSE))
    scoped(.s3_get_many(vapply(batch, full, ""), partials))
    for (i in seq_along(batch)) {
      .cas_store_check_key(batch[[i]], partials[[i]])
      fs::file_move(partials[[i]], paths[[i]])
    }
    sum(file.size(paths))
  }

  # Once a publication has found new objects, it lists each object shard once
  # instead of sending a HEAD per object. A key absent from the listing goes
  # straight to the exclusive PUT, which still detects a concurrent writer.
  # Republishing unchanged files keeps one HEAD per object and no listings.
  shards <- new.env(parent = emptyenv())
  absent <- 0L
  listed <- function(key) {
    shard <- dirname(key)
    if (is.null(shards[[shard]])) {
      if (absent < 32L) {
        return(TRUE)
      }
      shards[[shard]] <- scoped(.s3_list_rel(full(shard)))
    }
    basename(key) %in% shards[[shard]]
  }

  pending <- character()
  bytes <- 0
  flush <- function() {
    if (length(pending)) {
      .hf_put_data(unname(pending), names(pending))
      unlink(unname(pending), expand = FALSE)
      pending <<- character()
      bytes <<- 0
    }
  }
  put <- function(key, path) {
    if (!write) {
      stop("CAS store opened for reading.", call. = FALSE)
    }
    object <- .cas_store_key_info(key)
    remote <- full(key)
    head <- if (!hf && (object$kind != "file" || listed(key))) {
      scoped(.s3_cas_head(remote))
    }
    exists <- if (hf) .hf_exists(remote) else !is.null(head)
    if (!exists) {
      absent <<- absent + 1L
    }
    if (exists) {
      # The Hub reports a SHA-256 for LFS content. It covers the exact stored
      # bytes and avoids fetching large unchanged objects during publication.
      if (hf && object$kind == "file") {
        files <- .hf_session()$remote
        sha <- files$sha256[match(remote, files$path)]
        if (
          length(sha) &&
            !is.na(sha) &&
            identical(sha, .hash_file_batch(path, "cpp", "sha256"))
        ) {
          return(invisible(TRUE))
        }
      }
      if (
        !hf && object$kind == "file" && .s3_cas_checksum_matches(head, path)
      ) {
        return(invisible(TRUE))
      }
      .cas_store_check_key(key, get(key))
      return(invisible(TRUE))
    }
    # A writer can change a source file while it is being hashed. Freeze and
    # validate the bytes actually handed to the provider.
    frozen <- file.path(scratch, key)
    fs::dir_create(dirname(frozen))
    digests <- .cas_copy_hash(
      path,
      frozen,
      sha256 = !hf && object$kind == "file"
    )
    .cas_store_check_copy(key, frozen, digests)
    if (!hf) {
      if (
        !scoped(.s3_put(
          frozen,
          remote,
          if_none_match = TRUE,
          checksum = object$kind == "file",
          sha256 = digests[["sha256"]]
        ))
      ) {
        unlink(frozen, expand = FALSE)
        .cas_store_check_key(key, get(key))
      }
    } else if (object$kind == "snapshot") {
      flush()
      .hf_put(frozen, remote)
    } else {
      pending[remote] <<- frozen
      bytes <<- bytes + file.size(frozen)
      caps <- .hf_commit_caps()
      if (length(pending) >= caps[["files"]] || bytes >= caps[["bytes"]]) {
        flush()
      }
    }
    invisible(TRUE)
  }
  list(
    get = get,
    put = put,
    list = list_refs,
    flush = flush,
    prefetch = prefetch
  )
}

# Keep ordinary projr publication records outside the portable object graph.
# projcli reserves .projr/ in a local store and omits it from store exports.
.cas_accounting <- function(type, root) {
  if (type == "github") {
    return(root)
  }
  if (type == "local") {
    return(.cas_local_path(as.character(root), ".projr/publication"))
  }
  .s3_key(root, ".projr/publication")
}

.cas_send_title <- function(type, title, target, labels, output_run) {
  root <- .pub_remote_pre(type, target, labels[[1L]])
  accounting <- .cas_accounting(type, root)
  prepared <- .pub_take_prepared(type, title) %||%
    .pub_prepare(type, accounting)
  on.exit(
    unlink(prepared$workspace, recursive = TRUE, expand = FALSE),
    add = TRUE
  )
  release <- .pub_claim(type, root, shared = TRUE, labels = labels)
  on.exit(release(), add = TRUE, after = FALSE)
  .pub_check_observation(type, prepared)
  if (type == "local") {
    fs::dir_create(accounting)
  }

  archive <- .cas_open(
    type,
    target,
    title,
    prepared$workspace,
    .path_get(),
    write = TRUE
  )
  store <- .cas_store_access(archive$store)
  if (
    !is.null(prepared$cas_keys) && !setequal(prepared$cas_keys, store$list())
  ) {
    stop(
      "CAS snapshots changed during the build. Retry from the current archive.",
      call. = FALSE
    )
  }
  published <- FALSE
  on.exit(
    {
      if (!published) {
        try(
          {
            prepared$cas_keys <- store$list()
            .pub_pending_observe(type, prepared)
          },
          silent = TRUE
        )
      }
    },
    add = TRUE,
    after = FALSE
  )
  directories <- vapply(
    labels,
    .pub_payload_dir,
    "",
    staged = !output_run,
    create = FALSE
  )
  # An absent declared directory with no files represents an empty label, as it
  # does in an ordinary archive. Reject missing paths that are actually links.
  empty <- file.path(prepared$workspace, "empty")
  fs::dir_create(empty)
  directories[
    !file.exists(directories) & !fs::link_exists(directories)
  ] <- empty
  version <- .version_get_v()

  # Prepare immutable data before advertising the snapshot. Defer the sole
  # discovery record until the payload and changelog are complete.
  pending <- NULL
  writer <- store
  writer$put <- function(key, file) {
    if (startsWith(key, "tree-snapshots/v1/")) {
      pending <<- tempfile(tmpdir = prepared$workspace)
      fs::file_copy(file, pending)
    } else {
      store$put(key, file)
    }
  }
  raw <- labels[.yml_dir_label_class_detect_raw(labels)]
  exclusions <- stats::setNames(
    rep(list(.source_stage_exclude), length(raw)),
    raw
  )
  id <- .cas_store_publish(
    writer,
    directories,
    version,
    exclusions = exclusions
  )
  record <- .cas_snapshot_read(id, function(key) pending)
  if (!is.null(store$flush)) {
    store$flush()
  }
  .remote_write_changelog(type, accounting)
  key <- .cas_key("snapshot", id)
  # GitHub verifies the entire staged store ZIP before releasing any references.
  # The other object providers expose the snapshot using this one final put.
  already_complete <- key %in% (prepared$cas_keys %||% store$list())
  if (type == "github") {
    store$put(key, pending)
  } # Still private on disk.
  complete <- NULL
  records <- lapply(record$directories, function(directory) {
    label <- directory$label
    empty <- !length(.path_filter_spec(
      .pub_local_files(directories[[label]]),
      exclusions[[label]]
    ))
    list(
      directory = label,
      directory_version = .version_v_rm(version),
      availability = if (empty) "empty" else "available",
      status = "trusted",
      basis = "Verified content-addressed directory tree.",
      asset = key,
      reused = FALSE,
      structure = "cas",
      version_file = character(),
      remote_pre = accounting
    )
  })
  # The directory rows can be retried. A completed build row must never
  # point at a missing snapshot or an unavailable GitHub export locator.
  .pub_write(type, target, records, prepared, publish_snapshot = function() {
    complete <<- .cas_completion_begin(
      type,
      target,
      id,
      prepared$workspace,
      already_complete
    )
    if (type == "github") archive$publish(id)() else store$put(key, pending)
  })
  .pub_finish(type, accounting)
  published <- TRUE
  complete()
  if (type != "github") {
    archive$publish(id)()
  }
  # The production commit precedes remote transfers. Record only this verified
  # remote namespace so a fresh clone can recover the build's exact snapshot.
  if (.build_git_check(output_run)) {
    namespace <- if (type == "github") {
      dirname(.cas_gh_locator(.path_get(), title))
    } else {
      .cas_locator_base(.path_get(), title, type)
    }
    .git_commit_file(
      as.character(fs::path_rel(namespace, .path_get())),
      paste("Record CAS snapshot", id, "for", version)
    )
  }
  invisible(TRUE)
}
