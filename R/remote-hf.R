# Hugging Face backend: the local backend's layout in a Hub repository
# ===================================================================
#
# Each function mirrors its `_s3` counterpart in `R/remote-s3.R`, with a
# remote handle that is a path in the repository. See `R/remote-hf-client.R`
# for the transport, snapshots and commit sessions.

# ========================
# check existence
# ========================

# The root of an hf remote is a prefix in an existing repository.
.remote_check_exists_hf <- function(path) {
  tryCatch(
    {
      .hf_snapshot()
      TRUE
    },
    projr_hf_not_found = function(e) FALSE
  )
}

.remote_final_check_exists_hf <- function(
  id,
  label,
  structure,
  path,
  path_append_label,
  version,
  empty
) {
  remote_final <- .remote_final_get(
    "hf",
    id,
    label,
    structure,
    path,
    path_append_label,
    version,
    FALSE,
    empty
  )
  .remote_final_check_exists_direct_hf(remote_final)
}

.remote_final_check_exists_direct_hf <- function(remote) {
  .assert_string(remote, TRUE)
  empty_label <- attr(remote, "empty_label")
  if (isTRUE(attr(remote, "label_at_root"))) {
    has_files <- length(.remote_file_ls_hf(remote)) > 0L
    if (is.null(empty_label)) {
      return(has_files)
    }
    if (has_files) {
      return(FALSE)
    }
    root <- as.character(remote)
    latest <- .remote_get_version_latest_label_non_project_file(
      root,
      "hf",
      empty_label
    )
    return(
      length(latest) > 0L &&
        identical(
          .remote_get_manifest("hf", root, empty_label, latest)$fn,
          ""
        )
    )
  }
  if (!is.null(empty_label)) {
    return(identical(.hf_list_rel(remote), .s3_empty_marker))
  }
  .hf_dir_exists(remote)
}

# ========================
# create remote
# ========================

.remote_create_hf <- function(path) {
  .assert_string(path)
  if (!.remote_check_exists_hf(path)) {
    target <- .hf_target()
    stop(
      "Hugging Face ",
      .hf_repo_type(target),
      if (.hf_is_bucket(target)) " '" else " repository '",
      target[["repo"]],
      "'",
      if (!.hf_is_bucket(target)) {
        paste0(" (revision '", .hf_revision(target), "')")
      },
      " does not exist or is not accessible. Create it first.",
      call. = FALSE
    )
  }
  invisible(path)
}

# ========================
# Get remote
# ========================

.remote_get_hf <- function(id) {
  .assert_string(id)
  if (nzchar(.hf_key(id))) .hf_key(id) else "."
}

# ========================
# list all "directories" immediately under the root
# ========================

.remote_ls_final_hf <- function(remote_pre) {
  keys <- .hf_list_rel(remote_pre)
  top <- unique(sub("/.*$", "", keys[grepl("/", keys)]))
  setdiff(top, ".projr")
}

# ========================
# Get final remote
# ========================

.remote_final_get_hf <- function(
  path,
  path_append_label,
  label,
  structure,
  version = NULL,
  pre,
  empty
) {
  key <- .remote_final_get_s3(
    path = path,
    path_append_label = path_append_label,
    label = label,
    structure = structure,
    version = version,
    pre = pre,
    empty = empty
  )
  key
}

# ========================
# Create empty remote marker
# ========================

.remote_final_empty_get_hf <- function(
  path,
  path_append_label,
  label,
  structure,
  version = NULL
) {
  remote_empty <- .remote_final_get_hf(
    path = path,
    label = label,
    structure = structure,
    path_append_label = path_append_label,
    version = version,
    pre = FALSE,
    empty = TRUE
  )
  if (isTRUE(attr(remote_empty, "label_at_root"))) {
    return(remote_empty)
  }
  keys <- .hf_list_rel(remote_empty)
  if (length(keys) && !identical(keys, .s3_empty_marker)) {
    stop(
      "The Hugging Face empty marker path is already occupied: ",
      remote_empty,
      call. = FALSE
    )
  }
  if (!length(keys)) {
    marker <- tempfile()
    file.create(marker)
    on.exit(unlink(marker), add = TRUE)
    .hf_put(marker, .hf_key(remote_empty, .s3_empty_marker))
    .cli_debug("Created Hugging Face empty marker '{remote_empty}'")
  }
  remote_empty
}

# ========================
# Delete remotes
# ========================

.remote_final_rm_if_empty_hf <- function(remote) {
  .assert_string(remote, TRUE)
  # A repository has no empty directories to tidy up.
  invisible(FALSE)
}

.remote_rm_hf <- function(remote) {
  .assert_string(remote, TRUE)
  invisible(.hf_delete_prefix(remote))
}

.remote_final_rm_hf <- function(remote) {
  .assert_string(remote, TRUE)
  if (isTRUE(attr(remote, "label_at_root"))) {
    return(invisible(FALSE))
  }
  if (
    !is.null(attr(remote, "empty_label")) &&
      !.remote_final_check_exists_direct_hf(remote)
  ) {
    return(invisible(FALSE))
  }
  .cli_debug("Hugging Face remote: Removing '{remote}'")
  invisible(.hf_delete_prefix(remote))
}

.remote_final_empty_hf <- function(remote) {
  .assert_string(remote, TRUE)
  keys <- .remote_file_ls_hf(remote)
  .cli_debug("Hugging Face remote: Emptying '{remote}'")
  invisible(.hf_delete(.hf_key_vec(file.path(remote, keys))))
}

# ========================
# List, download, upload and delete files
# ========================

# Payload files under a final remote, relative to it.
.remote_file_ls_hf <- function(remote) {
  .assert_string(remote, TRUE)
  keys <- .hf_list_rel(remote)
  keys <- setdiff(keys, .s3_empty_marker)
  pattern <- .remote_local_metadata_pattern(remote)
  if (!is.null(pattern)) {
    keys <- .path_filter_spec(keys, pattern)
  }
  keys
}

.remote_file_get_all_hf <- function(remote, path_dir_save_local) {
  .assert_string(remote, TRUE)
  if (!is.null(attr(remote, "empty_label"))) {
    return(character(0L))
  }
  keys <- .remote_file_ls_hf(remote)
  .hf_get_many(
    .hf_key_vec(file.path(remote, keys)),
    .path_join_remote(path_dir_save_local, keys)
  )
  invisible(path_dir_save_local)
}

.remote_file_get_hf <- function(remote, fn, path_dir_save_local) {
  .assert_string(remote, TRUE)
  if (!is.null(attr(remote, "empty_label"))) {
    return(character(0L))
  }
  key <- .hf_key(remote, fn)
  if (!.hf_exists(key)) {
    return(character(0L))
  }
  path_fn <- file.path(path_dir_save_local, basename(fn))
  .hf_get(key, path_fn)
  path_fn
}

.remote_file_rm_hf <- function(fn, remote, rm_if_empty = TRUE) {
  .assert_chr_min(fn, TRUE)
  if (!length(fn)) {
    return(invisible(FALSE))
  }
  .assert_string(remote, TRUE)
  .cli_debug(
    "Hugging Face remote: Removing {length(fn)} file(s) from '{remote}'"
  )
  invisible(.hf_delete(.hf_key_vec(file.path(remote, fn))))
}

# Release metadata at a destination root goes in the publication's closing
# commit; payload is uploaded straight away in data commits.
.hf_is_metadata <- function(fn) {
  top <- sub("/.*$", "", fn)
  grepl(
    paste0(
      "^(manifests|manifest[.]csv|version|changelog[.]md|",
      "version-history[.]csv|build-history[.]csv|[.]projr)$"
    ),
    tolower(top)
  ) |
    basename(fn) == .s3_empty_marker
}

.remote_file_add_hf <- function(fn, path_dir_local, remote) {
  .assert_chr_min(fn, TRUE)
  if (!length(fn)) {
    return(invisible(FALSE))
  }
  .assert_string(path_dir_local, TRUE)
  .assert_string(remote, TRUE)
  .hf_writing({
    session <- .hf_session()
    at_root <- !is.null(session$root) &&
      identical(.hf_key(remote), .hf_key(session$root))
    metadata <- if (at_root) .hf_is_metadata(fn) else rep(FALSE, length(fn))
    for (x in fn[metadata]) {
      .hf_put(file.path(path_dir_local, x), .hf_key(remote, x))
    }
    .hf_put_data(
      file.path(path_dir_local, fn[!metadata]),
      .hf_key_vec(file.path(remote, fn[!metadata]))
    )
    # A version that now has files is no longer empty.
    marker <- .hf_key(remote, .s3_empty_marker)
    if (.hf_exists(marker)) {
      .hf_delete(marker)
    }
  })
  invisible(TRUE)
}

# ========================
# Manifests
# ========================

# Download a remote's manifest store (and any legacy `manifest.csv`) into
# `stage`, returning the local store path.
.hf_manifest_stage <- function(remote_pre, stage) {
  store <- file.path(stage, "manifests")
  fs::dir_create(store)
  keys <- .hf_list_rel(.hf_key(remote_pre, "manifests"))
  .hf_get_many(
    .hf_key_vec(file.path(.hf_key(remote_pre, "manifests"), keys)),
    .path_join_remote(store, keys)
  )
  legacy <- .hf_key(remote_pre, "manifest.csv")
  if (.hf_exists(legacy)) {
    .hf_get(legacy, file.path(stage, "manifest.csv"))
  }
  store
}

# Update the remote's manifest store: stage it locally, write there, then
# stage what changed for the closing commit, which replaces it atomically.
.remote_write_manifest_hf <- function(remote_pre, manifest) {
  stage <- .dir_create_tmp_random()
  on.exit(unlink(stage, recursive = TRUE), add = TRUE)
  .hf_writing({
    store <- .hf_manifest_stage(remote_pre, stage)
    before <- .s3_stage_digests(store)
    .manifest_store_write(manifest, store, file.path(stage, "manifest.csv"))
    after <- .s3_stage_digests(store)
    changed <- names(after)[
      is.na(before[names(after)]) | before[names(after)] != after
    ]
    changed <- setdiff(changed, ".versions.lock")
    for (key in changed) {
      .hf_put(file.path(store, key), .hf_key(remote_pre, "manifests", key))
    }
  })
  invisible(TRUE)
}

# An unlabeled latest destination shares its root with release metadata:
# refuse payload names that would collide with it, and refuse to adopt a root
# holding unrelated metadata on first use (see `.remote_s3_check_payload()`).
.remote_hf_check_payload <- function(source, root) {
  pattern <- .remote_local_metadata_pattern(root)
  entries <- list.files(source, all.files = TRUE, no.. = TRUE)
  conflicts <- setdiff(entries, .path_filter_spec(entries, pattern))
  if (!.hf_exists(.hf_key(root, "manifests", "FORMAT"))) {
    keys <- .hf_list_rel(root)
    top <- setdiff(unique(sub("/.*$", "", keys)), ".projr")
    conflicts <- union(conflicts, setdiff(top, .path_filter_spec(top, pattern)))
  }
  if (length(conflicts)) {
    stop(
      "Hugging Face destination '",
      .hf_where(root),
      "' reserves these paths for release metadata: ",
      paste(conflicts, collapse = ", "),
      call. = FALSE
    )
  }
  invisible(TRUE)
}
