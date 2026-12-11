# ========================
# check existence
# ========================

# local
.remote_check_exists_local <- function(path) {
  .assert_path_not_file(path)
  dir.exists(path)
}

# ========================
# check existence of final remote
# ========================

.remote_final_check_exists_local <- function(
  id,
  label,
  structure,
  path,
  path_append_label,
  version,
  empty
) {
  remote_final <- .remote_final_get(
    "local",
    id,
    label,
    structure,
    path,
    path_append_label,
    version,
    FALSE,
    empty
  )
  .remote_final_check_exists_direct_local(remote_final)
}

.remote_final_check_exists_direct_local <- function(remote) {
  .assert_string(remote, TRUE)
  exists <- dir.exists(remote)
  empty_label <- attr(remote, "empty_label")
  if (exists && isTRUE(attr(remote, "label_at_root"))) {
    has_files <- length(.remote_file_ls_local(remote)) > 0L
    if (is.null(empty_label)) {
      return(has_files)
    }
    if (has_files) {
      return(FALSE)
    }
    # The shared root's latest manifest confirms an empty build, including for
    # legacy destinations. A missing payload alone cannot authorize a restore.
    root <- as.character(remote)
    latest <- .remote_get_version_latest_label_non_project_file(
      root,
      "local",
      empty_label
    )
    return(
      length(latest) > 0L &&
        identical(
          .remote_get_manifest("local", root, empty_label, latest)$fn,
          ""
        )
    )
  }
  if (exists && !is.null(empty_label)) {
    exists <- !fs::link_exists(remote) &&
      !length(list.files(remote, all.files = TRUE, no.. = TRUE))
  }
  exists
}

# ========================
# create remote
# ========================

# local
.remote_create_local <- function(path) {
  .assert_string(path)
  .dir_create(path)
  invisible(path)
}

# ========================
# Get remote
# =======================

.remote_get_local <- function(id) {
  .assert_string(id, TRUE)
  id
}

# ========================
# list all directories immediately under pre-remote
# ========================

.remote_ls_final_local <- function(remote_pre) {
  # `.projr/` holds a publication's claim (`.pub_claim()`), not a version.
  setdiff(
    list.dirs(remote_pre, full.names = FALSE, recursive = FALSE),
    ".projr"
  )
}

# ========================
# Get final remote
# =======================

.remote_final_get_local <- function(
  path,
  path_append_label,
  label,
  structure,
  version = NULL,
  pre,
  empty
) {
  .assert_string(path, TRUE)
  .assert_path_not_file(path)
  .assert_flag(path_append_label)
  .assert_in(label, .opt_dir_get_label_send(NULL))
  .assert_in_single(structure, .opt_remote_get_structure())
  .assert_string(version)
  .assert_flag(pre, TRUE)

  # the local destination is just the
  # local directory where files are get, so
  # it is just the path.
  # note that `output_run` does not matter,
  # as this is a "remote" in the sense of something
  # interacted without either before or after the build process,
  # unlike the direoctires specified in
  # _projr.yml[["directories"]]`
  path_dir <- .remote_get_path_rel(
    path = path,
    path_append_label = path_append_label,
    label = label,
    structure = structure,
    type = "local",
    version = version,
    pre = pre,
    empty = empty
  )
  .path_check_no_links(path, fs::path_rel(path_dir, path))
  # An unlabeled latest destination shares its root with release metadata.
  # Archive readers also need to know when versions live directly at that root.
  if (!pre && isTRUE(empty)) {
    attr(path_dir, "empty_label") <- label
  }
  if (!path_append_label && (pre || structure == "latest")) {
    attr(path_dir, "label_at_root") <- TRUE
  }
  # Don't automatically create directory here - it will be created when files
  # are actually written via .remote_file_add() -> .dir_copy_file().
  # This prevents creating both empty and full remotes when only checking
  # for existence.
  path_dir
}

# These names belong to the archive when payload files share its root.
.remote_local_metadata_names <- function() {
  c(
    "manifests",
    "manifest.csv",
    "VERSION",
    "CHANGELOG.md",
    unname(.pub_files()),
    ".projr"
  )
}

.remote_local_metadata_pattern <- function(remote) {
  if (isTRUE(attr(remote, "label_at_root"))) {
    paste0(
      "(?i:",
      paste(.regex_escape(.remote_local_metadata_names()), collapse = "|"),
      ")"
    )
  }
}

.remote_local_payload_paths <- function(remote) {
  entries <- list.files(remote, all.files = TRUE, no.. = TRUE)
  file.path(
    remote,
    .path_filter_spec(entries, .remote_local_metadata_pattern(remote))
  )
}

# Even if full paths differ, two parent directories may alias one another.
.remote_local_check_names <- function(remote, files, archive) {
  files <- unique(files[!is.na(files) & nzchar(files)])
  paths <- files
  parents <- setdiff(dirname(files), ".")
  while (length(parents)) {
    paths <- c(paths, parents)
    parents <- setdiff(dirname(parents), c(".", parents))
  }
  paths <- unique(paths)
  keys <- enc2utf8(basename(paths))
  valid <- validUTF8(keys)
  keys[valid] <- .cas_portable_key(keys[valid])
  keys <- file.path(dirname(paths), keys)
  aliases <- duplicated(keys) | duplicated(keys, fromLast = TRUE)
  if (!any(aliases)) {
    return(invisible(TRUE))
  }
  candidates <- paths[aliases]
  .path_join_remote(remote, candidates)
  for (group in split(candidates, keys[aliases])) {
    parent <- fs::path_norm(file.path(remote, dirname(group[[1L]])))
    while (!dir.exists(parent) && !identical(parent, dirname(parent))) {
      parent <- as.character(dirname(parent))
    }
    if (!.path_within(parent, archive)) {
      stop(
        "Cannot check filename aliases outside the local archive at ",
        archive,
        ".",
        call. = FALSE
      )
    }
    .path_check_no_links(archive, setdiff(fs::path_rel(parent, archive), "."))
    if (.remote_local_names_alias(parent, basename(group))) {
      stop(
        "Local archive ",
        archive,
        " cannot keep these paths distinct: ",
        paste(sQuote(group), collapse = ", "),
        ". Rename the paths or choose a compatible archive location.",
        call. = FALSE
      )
    }
  }
  invisible(TRUE)
}

# Only probe when we have candidate aliases, using their actual spellings on
# the archive volume. Filesystems differ in how they fold case and Unicode.
.remote_local_names_alias <- function(parent, names) {
  probe <- tempfile(".case-", tmpdir = parent)
  if (!dir.create(probe, mode = "0700", showWarnings = FALSE)) {
    stop(
      "Cannot check filename aliases in the local archive at ",
      parent,
      ".",
      call. = FALSE
    )
  }
  on.exit(unlink(probe, recursive = TRUE, expand = FALSE))
  for (path in file.path(probe, names)) {
    if (fs::file_exists(path)) {
      return(TRUE)
    }
    if (!file.create(path, showWarnings = FALSE)) {
      stop(
        "Cannot check filename aliases in the local archive at ",
        parent,
        ".",
        call. = FALSE
      )
    }
  }
  FALSE
}

.remote_local_check_payload <- function(source, root) {
  pattern <- .remote_local_metadata_pattern(root)
  top_level <- function(path) list.files(path, all.files = TRUE, no.. = TRUE)
  entries <- top_level(source)
  conflicts <- setdiff(entries, .path_filter_spec(entries, pattern))
  # An existing valid manifest identifies a managed destination. Refuse to
  # adopt an unrelated VERSION, CHANGELOG, or manifests directory on first use.
  legacy <- file.path(root, "manifest.csv")
  store <- file.path(root, "manifests")
  if (
    !.manifest_store_ready(store) && !file.exists(file.path(store, "FORMAT"))
  ) {
    legacy_managed <- file.exists(legacy) &&
      !dir.exists(legacy) &&
      identical(names(.manifest_read(legacy)), names(.zero_tbl_get_manifest()))
    if (!legacy_managed) {
      # This publication's own claim may already be in `.projr/`.
      entries <- setdiff(top_level(root), ".projr")
      conflicts <- union(
        conflicts,
        setdiff(entries, .path_filter_spec(entries, pattern))
      )
    }
  }
  if (length(conflicts)) {
    stop(
      "Local destination '",
      root,
      "' reserves these paths for release metadata: ",
      paste(conflicts, collapse = ", "),
      call. = FALSE
    )
  }
}

# ========================
# Create empty remote directory marker
# ========================

.remote_final_empty_get_local <- function(
  path,
  path_append_label,
  label,
  structure,
  version = NULL
) {
  # Get the path for the empty remote
  remote_empty <- .remote_final_get_local(
    path = path,
    label = label,
    structure = structure,
    path_append_label = path_append_label,
    version = version,
    pre = FALSE,
    empty = TRUE
  )

  if (isTRUE(attr(remote_empty, "label_at_root"))) {
    # The sender publishes this version's empty manifest in the shared root.
    .dir_create(remote_empty)
    return(remote_empty)
  }
  # Check if it already exists
  if (file.exists(remote_empty) || fs::link_exists(remote_empty)) {
    if (!.remote_final_check_exists_direct_local(remote_empty)) {
      stop(
        "The local empty marker path is already occupied: ",
        remote_empty,
        call. = FALSE
      )
    }
    return(remote_empty)
  }

  # Create the empty directory as a marker (like GitHub creates projr-empty file)
  .dir_create(remote_empty)
  .cli_debug("Created local empty marker '{remote_empty}'")
  remote_empty
}

# ========================
# Delete an unused empty remote directory
# ========================

# local
.remote_final_rm_if_empty_local <- function(remote) {
  .assert_string(remote, TRUE)
  if (isTRUE(attr(remote, "label_at_root"))) {
    return(invisible(FALSE))
  }
  if (!dir.exists(remote)) {
    .cli_debug(
      "Local remote: Directory '{remote}' does not exist, returning FALSE"
    )
    return(invisible(FALSE))
  }
  # Check for FILES only (not directories) - empty directories don't count
  all_entries <- list.files(
    remote,
    full.names = TRUE,
    recursive = TRUE,
    all.files = TRUE
  )
  files_only <- all_entries[!dir.exists(all_entries)]

  if (.is_len_pos(files_only)) {
    num_files <- length(files_only)
    .cli_debug(
      "Local remote: Directory '{remote}' has {num_files} file(s), not removing, returning FALSE"
    )
    return(invisible(FALSE))
  }
  .cli_debug(
    "Local remote: Directory '{remote}' is empty (no files), removing it"
  )
  .remote_final_rm_local(remote)
  invisible(TRUE)
}

# ========================
# Delete a remote
# ========================

.remote_rm_local <- function(remote) {
  .assert_string(remote, TRUE)
  .content_cache_protect(remote)
  if (!dir.exists(remote)) {
    return(invisible(FALSE))
  }
  unlink(remote, recursive = TRUE, expand = FALSE)
  invisible(TRUE)
}

# ========================
# Delete a final remote
# ========================

.remote_final_rm_local <- function(remote) {
  .assert_string(remote, TRUE)
  .content_cache_protect(remote)
  if (isTRUE(attr(remote, "label_at_root"))) {
    return(invisible(FALSE))
  }
  if (
    !is.null(attr(remote, "empty_label")) &&
      !.remote_final_check_exists_direct_local(remote)
  ) {
    return(invisible(FALSE))
  }
  if (!dir.exists(remote)) {
    .cli_debug(
      "Local remote: Directory '{remote}' does not exist, cannot remove, returning FALSE"
    )
    return(invisible(FALSE))
  }
  .cli_debug(
    "Local remote: Removing directory '{remote}'"
  )
  unlink(remote, recursive = TRUE, expand = FALSE)
  invisible(TRUE)
}

# ========================
# Empty a final remote
# ========================

.remote_final_empty_local <- function(remote) {
  .assert_string(remote, TRUE)
  .content_cache_protect(remote)
  if (!dir.exists(remote)) {
    .cli_debug(
      "Local remote: Directory '{remote}' does not exist, cannot empty, returning FALSE"
    )
    return(invisible(FALSE))
  }
  .path_check_no_links(remote)
  if (.dest_local_checkout(remote)) {
    .dest_local_layout_conflict(NULL, "a checkout", remote)
  }
  cas <- .cas_local_ancestor(.path_resolve_links(remote))
  if (length(cas)) {
    .dest_local_layout_conflict(NULL, "a CAS store", cas[[1L]])
  }
  payload <- .remote_local_payload_paths(remote)
  .dest_local_protect_payload(payload)
  .cli_debug(
    "Local remote: Emptying directory '{remote}'"
  )
  unlink(payload, recursive = TRUE, expand = FALSE)
  invisible(TRUE)
}

# ========================
# Download all files
# ========================

.remote_file_get_all_local <- function(remote, path_dir_save_local) {
  .assert_string(remote, TRUE)
  if (!is.null(attr(remote, "empty_label"))) {
    .cli_debug(
      "Local remote: Remote is by definition empty, no files to get, returning character(0L)" # nolint
    )
    return(character(0L))
  }
  # Check if remote directory exists
  if (!dir.exists(remote)) {
    .cli_debug(
      "Local remote: Remote directory '{remote}' does not exist, returning character(0L)"
    )
    return(character(0L))
  }
  files <- .remote_file_ls_local(remote)
  if (length(files)) {
    .path_join_remote(path_dir_save_local, files)
    .dir_copy_file(files, remote, path_dir_save_local)
  }
  invisible(TRUE)
}

# ========================
# Download a single file
# ========================

.remote_file_get_local <- function(remote, fn, path_dir_save_local) {
  .assert_string(remote, TRUE)
  if (!is.null(attr(remote, "empty_label"))) {
    .cli_debug(
      "Local remote: Remote is empty, no files to get, returning character(0L)" # nolint
    )
    return(character(0L))
  }
  path_remote_fn <- .path_join_remote(remote, fn)
  if (!file.exists(path_remote_fn)) {
    return(character(0L))
  } else {
    path_fn <- .path_join_remote(path_dir_save_local, basename(fn))
    fs::file_copy(path_remote_fn, path_fn, overwrite = TRUE)
    path_fn
  }
}

# ========================
# List all contents
# ========================

.remote_file_ls_local <- function(remote) {
  .assert_string(remote, TRUE)
  .hash_dir_files(
    remote,
    .remote_local_metadata_pattern(remote),
    allow_links = FALSE
  )
}

# ========================
# Delete individual files
# ========================

.remote_file_rm_local <- function(fn, remote, rm_if_empty = TRUE) {
  .assert_chr_min(fn, TRUE)
  if (length(fn) == 0L) {
    .cli_debug(
      "Local remote: No files specified for removal, returning FALSE"
    )
    return(invisible(FALSE))
  }
  .assert_string(remote, TRUE)
  .content_cache_protect(remote)
  fn_vec <- .file_filter_exists(.path_join_remote(remote, fn))
  if (length(fn_vec) == 0L) {
    .cli_debug(
      "Local remote: No matching files found to remove in '{remote}', returning FALSE"
    )
    return(invisible(FALSE))
  }
  count <- length(fn_vec)
  .cli_debug(
    "Local remote: Removing {count} file(s) from '{remote}'"
  )
  suppressWarnings(file.remove(fn_vec))
  if (rm_if_empty) {
    .remote_final_rm_if_empty("local", remote)
  }
  invisible(TRUE)
}

# ========================
# Add individual files
# ========================

.remote_file_add_local <- function(fn, path_dir_local, remote) {
  .assert_chr_min(fn, TRUE)
  if (.is_len_0(fn)) {
    .cli_debug(
      "Local remote: No files specified for addition, returning FALSE"
    )
    return(invisible(FALSE))
  }
  .assert_string(path_dir_local, TRUE)
  .assert_path_not_file(path_dir_local)
  .assert_string(remote, TRUE)
  .content_cache_protect(remote)

  .path_join_remote(path_dir_local, fn)
  .path_join_remote(remote, fn)
  # This will create the directory if it doesn't exist
  copied <- .dir_copy_file(
    fn = fn,
    path_dir_from = path_dir_local,
    path_dir_to = remote
  )
  if (isTRUE(copied)) {
    .cli_debug(
      "Copied {if (length(fn) == 1L) fn else paste(length(fn), 'files')} to '{remote}'"
    )
  }
  invisible(copied)
}
