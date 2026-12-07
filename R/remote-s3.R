# S3 backend: the local backend's layout over object keys
# =======================================================
#
# Each function mirrors its `_local` counterpart in `R/remote-local.R`, with a
# remote handle that is an object key (relative to the bucket) instead of a
# path. See `R/remote-s3-client.R` for the transport and context.

# Zero-byte object marking an empty version, which object stores cannot
# represent as an empty directory.
.s3_empty_marker <- ".projr-empty"

# ========================
# check existence
# ========================

# The root of an S3 remote is a prefix in an existing bucket; it needs no
# creating.
.remote_check_exists_s3 <- function(path) {
  tryCatch(
    {
      .s3_client()$head_bucket(Bucket = .s3_bucket())
      TRUE
    },
    error = function(e) {
      if (.s3_is_not_found(e)) FALSE else stop(e)
    }
  )
}

.remote_final_check_exists_s3 <- function(
  id,
  label,
  structure,
  path,
  path_append_label,
  version,
  empty
) {
  remote_final <- .remote_final_get(
    "s3",
    id,
    label,
    structure,
    path,
    path_append_label,
    version,
    FALSE,
    empty
  )
  .remote_final_check_exists_direct_s3(remote_final)
}

.remote_final_check_exists_direct_s3 <- function(remote) {
  .assert_string(remote, TRUE)
  empty_label <- attr(remote, "empty_label")
  if (isTRUE(attr(remote, "label_at_root"))) {
    has_files <- length(.remote_file_ls_s3(remote)) > 0L
    if (is.null(empty_label)) {
      return(has_files)
    }
    if (has_files) {
      return(FALSE)
    }
    root <- as.character(remote)
    latest <- .remote_get_version_latest_label_non_project_file(
      root,
      "s3",
      empty_label
    )
    return(
      length(latest) > 0L &&
        identical(
          .remote_get_manifest("s3", root, empty_label, latest)$fn,
          ""
        )
    )
  }
  if (!is.null(empty_label)) {
    keys <- .s3_list_rel(remote)
    return(identical(keys, .s3_empty_marker))
  }
  .s3_dir_exists(remote)
}

# ========================
# create remote
# ========================

.remote_create_s3 <- function(path) {
  .assert_string(path)
  if (!.remote_check_exists_s3(path)) {
    stop(
      "S3 bucket '",
      .s3_bucket(),
      "' does not exist or is not accessible. Create it first.",
      call. = FALSE
    )
  }
  invisible(path)
}

# ========================
# Get remote
# ========================

.remote_get_s3 <- function(id) {
  .assert_string(id)
  if (nzchar(.s3_key(id))) .s3_key(id) else "."
}

# ========================
# list all "directories" immediately under the root
# ========================

.remote_ls_final_s3 <- function(remote_pre) {
  keys <- .s3_list_rel(remote_pre)
  top <- unique(sub("/.*$", "", keys[grepl("/", keys)]))
  setdiff(top, ".projr")
}

# ========================
# Get final remote
# ========================

.remote_final_get_s3 <- function(
  path,
  path_append_label,
  label,
  structure,
  version = NULL,
  pre,
  empty
) {
  .assert_string(path)
  .assert_flag(path_append_label)
  .assert_in(label, .opt_dir_get_label_send(NULL))
  .assert_in_single(structure, .opt_remote_get_structure())
  .assert_string(version)
  .assert_flag(pre, TRUE)
  key <- .remote_get_path_rel(
    path = path,
    path_append_label = path_append_label,
    label = label,
    structure = structure,
    type = "local",
    version = version,
    pre = pre,
    empty = empty
  )
  key <- .s3_key(key)
  # The bucket root is "." in handles, so they are never empty strings.
  if (!nzchar(key)) {
    key <- "."
  }
  if (!pre && isTRUE(empty)) {
    attr(key, "empty_label") <- label
  }
  if (!path_append_label && (pre || structure == "latest")) {
    attr(key, "label_at_root") <- TRUE
  }
  key
}

# ========================
# Create empty remote marker
# ========================

.remote_final_empty_get_s3 <- function(
  path,
  path_append_label,
  label,
  structure,
  version = NULL
) {
  remote_empty <- .remote_final_get_s3(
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
  keys <- .s3_list_rel(remote_empty)
  if (length(keys) && !identical(keys, .s3_empty_marker)) {
    stop(
      "The S3 empty marker path is already occupied: ",
      remote_empty,
      call. = FALSE
    )
  }
  if (!length(keys)) {
    marker <- tempfile()
    file.create(marker)
    on.exit(unlink(marker), add = TRUE)
    .s3_put(marker, .s3_key(remote_empty, .s3_empty_marker))
    .cli_debug("Created S3 empty marker '{remote_empty}'")
  }
  remote_empty
}

# ========================
# Delete remotes
# ========================

.remote_final_rm_if_empty_s3 <- function(remote) {
  .assert_string(remote, TRUE)
  # An object store has no empty directories to tidy up.
  invisible(FALSE)
}

.remote_rm_s3 <- function(remote) {
  .assert_string(remote, TRUE)
  invisible(.s3_delete_prefix(remote))
}

.remote_final_rm_s3 <- function(remote) {
  .assert_string(remote, TRUE)
  if (isTRUE(attr(remote, "label_at_root"))) {
    return(invisible(FALSE))
  }
  if (
    !is.null(attr(remote, "empty_label")) &&
      !.remote_final_check_exists_direct_s3(remote)
  ) {
    return(invisible(FALSE))
  }
  .cli_debug("S3 remote: Removing '{remote}'")
  invisible(.s3_delete_prefix(remote))
}

.remote_final_empty_s3 <- function(remote) {
  .assert_string(remote, TRUE)
  keys <- .remote_file_ls_s3(remote)
  .cli_debug("S3 remote: Emptying '{remote}'")
  invisible(.s3_delete(.s3_key_vec(file.path(remote, keys))))
}

# ========================
# List, download, upload and delete files
# ========================

# Payload files under a final remote, relative to it.
.remote_file_ls_s3 <- function(remote) {
  .assert_string(remote, TRUE)
  keys <- .s3_list_rel(remote)
  keys <- setdiff(keys, .s3_empty_marker)
  pattern <- .remote_local_metadata_pattern(remote)
  if (!is.null(pattern)) {
    keys <- .path_filter_spec(keys, pattern)
  }
  keys
}

.remote_file_get_all_s3 <- function(remote, path_dir_save_local) {
  .assert_string(remote, TRUE)
  if (!is.null(attr(remote, "empty_label"))) {
    return(character(0L))
  }
  keys <- .remote_file_ls_s3(remote)
  for (key in keys) {
    .s3_get(
      .s3_key(remote, key),
      .path_join_remote(path_dir_save_local, key)
    )
  }
  invisible(path_dir_save_local)
}

.remote_file_get_s3 <- function(remote, fn, path_dir_save_local) {
  .assert_string(remote, TRUE)
  if (!is.null(attr(remote, "empty_label"))) {
    return(character(0L))
  }
  key <- .s3_key(remote, fn)
  if (!.s3_exists(key)) {
    return(character(0L))
  }
  path_fn <- file.path(path_dir_save_local, basename(fn))
  .s3_get(key, path_fn)
  path_fn
}

.remote_file_rm_s3 <- function(fn, remote, rm_if_empty = TRUE) {
  .assert_chr_min(fn, TRUE)
  if (!length(fn)) {
    return(invisible(FALSE))
  }
  .assert_string(remote, TRUE)
  .cli_debug("S3 remote: Removing {length(fn)} file(s) from '{remote}'")
  invisible(.s3_delete(.s3_key_vec(file.path(remote, fn))))
}

.remote_file_add_s3 <- function(fn, path_dir_local, remote) {
  .assert_chr_min(fn, TRUE)
  if (!length(fn)) {
    return(invisible(FALSE))
  }
  .assert_string(path_dir_local, TRUE)
  .assert_string(remote, TRUE)
  for (x in fn) {
    .s3_put(file.path(path_dir_local, x), .s3_key(remote, x))
  }
  # A version that now has files is no longer empty.
  marker <- .s3_key(remote, .s3_empty_marker)
  if (.s3_exists(marker)) {
    .s3_delete(marker)
  }
  invisible(TRUE)
}

# ========================
# Manifests
# ========================

# Download a remote's manifest store (and any legacy `manifest.csv`) into
# `stage`, returning the local store path.
.s3_manifest_stage <- function(remote_pre, stage) {
  store <- file.path(stage, "manifests")
  fs::dir_create(store)
  for (key in .s3_list_rel(.s3_key(remote_pre, "manifests"))) {
    .s3_get(
      .s3_key(remote_pre, "manifests", key),
      .path_join_remote(store, key)
    )
  }
  legacy <- .s3_key(remote_pre, "manifest.csv")
  if (.s3_exists(legacy)) {
    .s3_get(legacy, file.path(stage, "manifest.csv"))
  }
  store
}

# Update the remote's manifest store: stage it locally, write there, then
# upload what changed, with `FORMAT` last so a partly written store is never
# read as complete. The publication's claim keeps other writers out.
.remote_write_manifest_s3 <- function(remote_pre, manifest) {
  stage <- .dir_create_tmp_random()
  on.exit(unlink(stage, recursive = TRUE), add = TRUE)
  store <- .s3_manifest_stage(remote_pre, stage)
  before <- .s3_stage_digests(store)
  .manifest_store_write(manifest, store, file.path(stage, "manifest.csv"))
  after <- .s3_stage_digests(store)
  changed <- names(after)[
    is.na(before[names(after)]) | before[names(after)] != after
  ]
  changed <- setdiff(changed, ".versions.lock")
  changed <- c(setdiff(changed, "FORMAT"), intersect(changed, "FORMAT"))
  for (key in changed) {
    .s3_put(file.path(store, key), .s3_key(remote_pre, "manifests", key))
  }
  invisible(TRUE)
}

.s3_stage_digests <- function(store) {
  files <- list.files(store, recursive = TRUE, all.files = TRUE)
  stats::setNames(
    unname(tools::md5sum(file.path(store, files))),
    files
  )
}

# ========================
# Claims
# ========================

# Claim an S3 destination for a whole publication, with the same protocol as
# a local destination and projcli: create `<prefix>/.projr/build.lock` only if
# it does not exist (a conditional `If-None-Match: *` upload), and remove it
# on release only if it still holds this attempt's ID.
.s3_claim <- function(remote_pre) {
  key <- .s3_key(remote_pre, ".projr", "build.lock")
  id <- paste0("attempt-", gsub("-", "", uuid::UUIDgenerate(use.time = FALSE)))
  contents <- as.character(jsonlite::toJSON(
    list(attempt_id = id),
    auto_unbox = TRUE
  ))
  path <- tempfile()
  on.exit(unlink(path), add = TRUE)
  writeLines(contents, path, sep = "")
  if (!.s3_put(path, key, if_none_match = TRUE)) {
    stop(errorCondition(
      paste0(
        "Another build may be publishing to ",
        .pub_where("s3", remote_pre),
        ": ",
        key,
        " exists. Use the original publishing checkout to recover it. ",
        "For a legacy claim, verify and repair the archive before clearing it."
      ),
      class = c("projr_build_locked", "projr_error"),
      call = NULL
    ))
  }
  target <- .s3_target()
  release <- function(keep = FALSE) {
    if (!keep) {
      .with_s3_target(target, .s3_release_claim(remote_pre, contents))
    }
    invisible(NULL)
  }
  attr(release, "claim") <- contents
  release
}

.s3_read_claim <- function(remote_pre) {
  key <- .s3_key(remote_pre, ".projr", "build.lock")
  path <- tempfile()
  on.exit(unlink(path))
  tryCatch(
    {
      .s3_get(key, path)
      rawToChar(.pub_file_bytes(path))
    },
    error = function(e) {
      if (.s3_is_not_found(e)) NULL else stop(e)
    }
  )
}

.s3_release_claim <- function(remote_pre, claim) {
  if (!identical(.s3_read_claim(remote_pre), claim)) {
    stop("The S3 publication claim changed.", call. = FALSE)
  }
  .s3_delete(.s3_key(remote_pre, ".projr", "build.lock"))
}

# An unlabeled latest destination shares its root with release metadata:
# refuse payload names that would collide with it, and refuse to adopt a root
# holding unrelated metadata on first use (see `.remote_local_check_payload()`).
.remote_s3_check_payload <- function(source, root) {
  pattern <- .remote_local_metadata_pattern(root)
  entries <- list.files(source, all.files = TRUE, no.. = TRUE)
  conflicts <- setdiff(entries, .path_filter_spec(entries, pattern))
  if (!.s3_exists(.s3_key(root, "manifests", "FORMAT"))) {
    keys <- .s3_list_rel(root)
    top <- setdiff(unique(sub("/.*$", "", keys)), ".projr")
    conflicts <- union(conflicts, setdiff(top, .path_filter_spec(top, pattern)))
  }
  if (length(conflicts)) {
    stop(
      "S3 destination '",
      .pub_where("s3", root),
      "' reserves these paths for release metadata: ",
      paste(conflicts, collapse = ", "),
      call. = FALSE
    )
  }
  invisible(TRUE)
}
