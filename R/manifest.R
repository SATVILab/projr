# hashing
# ---------------------------

# Hash all labels in one build phase together, including when each has just one file.
.manifest_hash_label <- function(
  label,
  output_run,
  version = NULL,
  engine = NULL
) {
  if (!length(label)) {
    return(.zero_tbl_get_manifest())
  }
  hashing <- .yml_settings_hashing()
  version <- .version_v_add(version %||% projr_version_get())
  directories <- vapply(
    label,
    projr_path_get_dir,
    character(1),
    safe = !output_run,
    format = "absolute",
    USE.NAMES = FALSE
  )
  files <- Map(
    function(directory, label) {
      .assert_dir_exists(directory, TRUE)
      paths <- .hash_dir_files(
        directory,
        .build_label_get_dir_exc(label, directory)
      )
      # Empty directories have one manifest row with blank filename and hash.
      if (length(paths)) paths else ""
    },
    directories,
    label
  )

  counts <- lengths(files)
  filenames <- unlist(files, use.names = FALSE)
  rows <- data.frame(
    label = rep(label, counts),
    fn = filenames,
    version = version,
    hash = ""
  )
  has_file <- nzchar(filenames)
  if (any(has_file)) {
    paths <- file.path(rep(directories, counts)[has_file], filenames[has_file])
    hashes <- .hash_file(
      unique(paths),
      engine = engine %||% hashing$approach,
      cores = hashing$cores,
      algorithm = hashing$algorithm
    )
    rows$hash[has_file] <- unname(hashes[paths])
  }
  rows
}

.manifest_hash_cache_filter <- function(
  hash_tbl, # nolint
  label
) {
  if (!.yml_dir_label_class_detect_cache(label)) {
    return(hash_tbl)
  }
  hash_tbl[!grepl("^projr/v\\d+", hash_tbl[["fn"]]), , drop = FALSE]
}

.build_label_get_dir_exc <- function(
  label,
  path = NULL,
  exclude_source_staging = TRUE
) {
  # Return directories to exclude when copying or hashing this label.
  if (exclude_source_staging && .yml_dir_label_class_detect_raw(label)) {
    return(.source_stage_exclude)
  }
  if (.yml_dir_label_class_detect_cache(label)) {
    if (is.null(path) && is.null(.path_project_root(required = FALSE))) {
      return("projr")
    }
    path <- path %||% projr_path_get_dir(label, safe = FALSE, create = FALSE)
    reserved <- .content_cache_protect(path, allow_parent = TRUE)
    return(c("projr", if (!is.null(reserved)) .regex_escape(reserved)))
  }
  NULL
}

# misc operations
# ---------------------------

.manifest_filter_label <- function(manifest, label) {
  manifest[manifest[["label"]] == label, ] %@@%
    .zero_tbl_get_manifest()
}

.manifest_filter_version <- function(manifest, version) {
  manifest[manifest[["version"]] == .version_v_add(version), ] %@@%
    .zero_tbl_get_manifest()
}

.manifest_filter_out_version_label <- function(
  manifest, # nolint
  version,
  label
) {
  label_vec_non <- manifest[["label"]] != label
  version_vec_non <- manifest[["version"]] != .version_v_add(version)
  manifest[label_vec_non & version_vec_non, ] %@@%
    .zero_tbl_get_manifest()
}

# get what would be added,
# based on the project
# ---------------------------

.manifest_get_add_project <- function(manifest, label) {
  # nolint
  manifest_add <- .manifest_read_project(label, .version_get_v())
  if (nrow(manifest_add) == 0L) {
    return(.empty_tbl_get_manifest(label, projr::projr_version_get()))
  }
  manifest_add
}

# writing, reading and merging
# ---------------------------

.manifest_write <- function(manifest, path, overwrite = TRUE) {
  rownames(manifest) <- NULL
  manifest |>
    .manifest_remove_duplicate() |>
    .manifest_write_impl(path, overwrite)
}

.manifest_append_previous <- function(manifest, append, path_previous) {
  # nolint
  if (!append) {
    return(manifest)
  }
  if (is.null(path_previous)) {
    path_previous <- .manifest_get_path_file("NULL")
  }
  if (!file.exists(path_previous)) {
    return(manifest)
  }
  manifest_pre <- .manifest_read(path_previous)
  manifest |> .manifest_append_previous_impl(manifest_pre)
}

.manifest_append_previous_impl <- function(manifest, manifest_pre) {
  # nolint
  rownames(manifest_pre) <- NULL
  manifest <- manifest_pre |> rbind(manifest)
  rownames(manifest) <- NULL
  manifest
}

.manifest_remove_duplicate <- function(manifest) {
  # nolint: object_length_linter, line_length_linter.
  unique(manifest)
}

.manifest_write_impl <- function(manifest, path, overwrite) {
  rownames(manifest) <- NULL
  if (file.exists(path)) {
    if (!overwrite) {
      stop("file '", path, "' already exists", call. = FALSE)
    }
    invisible(file.remove(path))
  }
  .dir_create(dirname(path))
  utils::write.csv(
    manifest,
    path,
    row.names = FALSE
  )
  invisible(path)
}

.manifest_read <- function(path = NULL) {
  if (!.is_string(path) || !file.exists(path)) {
    return(.zero_tbl_get_manifest())
  }
  .path_check_no_links(dirname(path), basename(path))
  if (dir.exists(path)) {
    return(.manifest_store_read(path))
  }
  if (basename(path) == "versions.csv") {
    index <- .manifest_store_read_index(path)
    return(.manifest_store_expand(index, dirname(dirname(path))))
  }
  rows <- utils::read.csv(
    path,
    colClasses = "character",
    na.strings = character(),
    stringsAsFactors = FALSE
  )
  # An empty directory is recorded as one row with an empty filename.
  .manifest_check_fn(rows$fn[nzchar(rows$fn)], path)
  rows
}

# Manifests can come from a remote, so their filenames must stay inside the
# directory they describe before any file is read, written or removed.
.manifest_check_fn <- function(fn, path) {
  unsafe <- !.path_rel_is_safe(fn)
  if (any(unsafe)) {
    stop(
      "Unsafe filename '",
      fn[unsafe][[1L]],
      "' in manifest ",
      path,
      call. = FALSE
    )
  }
  invisible(TRUE)
}

.manifest_read_project <- function(label = NULL, version = NULL, fn = NULL) {
  path_dir <- .manifest_project_dir()
  if (.manifest_store_ready(path_dir)) {
    return(.manifest_store_read(path_dir, label, version, fn))
  }
  rows <- .manifest_read(.path_get("manifest.csv"))
  if (!is.null(label)) {
    rows <- rows[rows$label %in% label, , drop = FALSE]
  }
  if (!is.null(version)) {
    rows <- rows[rows$version %in% version, , drop = FALSE]
  }
  if (!is.null(fn)) {
    rows <- rows[rows$fn %in% fn, , drop = FALSE]
  }
  rows
}

.manifest_get_path_dir <- function(path_dir) {
  if (is.null(path_dir)) {
    path_dir <- .path_get()
  }
  path_dir
}

.manifest_get_path_file <- function(path_dir) {
  path_dir |>
    .manifest_get_path_dir() |>
    file.path("manifest.csv")
}

.manifest_version_get_latest <- function(manifest) {
  # nolint: object_length_linter, line_length_linter.
  manifest[["version"]] |> .version_get_earliest()
}

.empty_tbl_get_manifest <- function(label, version) {
  # If version is NULL, use current project version
  if (is.null(version)) {
    version <- projr_version_get()
  }
  out_df <- data.frame(
    label = label,
    fn = character(1),
    version = version |> .version_v_add(),
    hash = character(1)
  )
  rownames(out_df) <- NULL
  out_df
}

.zero_tbl_get_manifest <- function() {
  out_df <- data.frame(
    label = character(0),
    fn = character(0),
    version = character(0),
    hash = character(0)
  )
  rownames(out_df) <- NULL
  out_df
}

.version_file_update_project_version <- function(version_file) {
  # nolint: object_length_linter, line_length_linter.
  if (.is_len_0(version_file)) {
    return(paste0("Project: ", projr_version_get()))
  }
  if (any(grepl("^Project: ", version_file))) {
    version_file <- version_file[!grepl("^Project: ", version_file)]
  }
  c(paste0("Project: ", projr_version_get()), version_file)
}

.version_file_update_label_version <- function(
  version_file, # nolint
  label,
  add_asterisk
) {
  version_add <- if (add_asterisk) {
    .version_get() |> paste0("*")
  } else {
    .version_get()
  }
  if (.is_len_0(version_file)) {
    return(paste0(label, ": ", version_add))
  }
  label_ind <- which(grepl(paste0("^", label, ": "), version_file))
  line_add <- paste0(label, ": ", version_add)
  if (.is_len_0(label_ind)) {
    c(version_file, line_add)
  } else {
    version_file[label_ind[[1]]] <- line_add
    if (length(label_ind) > 1) {
      version_file[-label_ind[-1]]
    } else {
      version_file
    }
  }
}

.version_file_check_update_label <- function(
  fn, # nolint: object_length_linter, line_length_linter.
  version_file,
  label
) {
  is_change <- .is_len_pos(fn) # nolint
  is_label_present <- .version_file_check_update_label_present(
    version_file,
    label
  )
  is_change || !is_label_present
}

.version_file_check_update_label_present <- function(
  version_file, # nolint
  label
) {
  !.is_len_0(which(grepl(paste0("^", label, ": "), version_file)))
}

.version_file_check_label_trusted <- function(
  version_file, # nolint: object_length_linter, line_length_linter.
  label
) {
  version_file <- version_file[grepl(paste0("^", label, ": "), version_file)]
  if (.is_len_0(version_file)) {
    return(FALSE)
  }
  # only care about the top one (may be odd stuff lower down, who knows)
  !grepl(paste0(label, "\\:", ".*\\*$"), version_file[[1]])
}

# get minimum acceptable version
.manifest_get_version_earliest_match <- function(
  label, # nolint
  version_comp
) {
  # begin with latest version (most conservative)
  version_earliest_match <- projr_version_get() |>
    .version_v_rm() |>
    package_version()
  # get lowest version available, if version_comp not provided
  version_comp <-
    .manifest_get_version_earliest_match_get_version_comp(version_comp)
  store <- .manifest_project_dir()
  if (.manifest_store_ready(store)) {
    index <- .manifest_store_index(store, label)
    versions <- package_version(sub("^v", "", index$version))
    current <- match(.version_get_v(), index$version)
    if (is.na(current)) {
      return(version_earliest_match)
    }
    eligible <- which(
      versions >= package_version(version_comp) &
        versions <= version_earliest_match
    )
    if (!length(eligible)) {
      return(version_earliest_match)
    }
    # An archive can be trusted back through consecutive unchanged builds.
    # Reverting to earlier contents starts a new run for this comparison.
    eligible <- eligible[order(versions[eligible], decreasing = TRUE)]
    matches <- index$snapshot[eligible] == index$snapshot[current]
    consecutive <- match(FALSE, matches, nomatch = length(matches) + 1L) - 1L
    if (!consecutive) {
      return(version_earliest_match)
    }
    return(versions[eligible[consecutive]])
  }
  manifest_project <- .manifest_read_project(label)
  rownames(manifest_project) <- NULL
  manifest_latest <- manifest_project |>
    .manifest_filter_version(projr_version_get())
  manifest_latest <- manifest_latest[, c("label", "fn", "hash")]

  # Handle empty manifest case
  version_raw <- manifest_project[["version"]]
  if (.is_len_0(version_raw)) {
    return(version_earliest_match)
  }

  version_vec <- version_raw |>
    vapply(.version_v_rm, character(1), USE.NAMES = FALSE) |>
    package_version() |>
    sort()
  version_vec <- version_vec[version_vec >= package_version(version_comp)]
  if (.is_len_0(version_vec)) {
    return(version_earliest_match)
  }
  version_vec <- version_vec |> rev()
  for (i in seq_along(version_vec)) {
    version_curr <- version_vec[[i]]
    manifest_curr <- manifest_project |>
      .manifest_filter_version(version_curr)
    manifest_curr <- manifest_curr[, c("label", "fn", "hash")]
    change_list <- .change_get_hash(manifest_curr, manifest_latest)
    change_vec <- change_list[-which(names(change_list) == "fn_same")] |>
      unlist()
    is_change <- .is_len_pos(change_vec)
    if (is_change) {
      return(version_earliest_match)
    }
    version_earliest_match <- version_curr
  }
  version_earliest_match
}

.manifest_get_version_earliest_match_get_version_comp <- # nolint
  function(version_comp = NULL) {
    if (!is.null(version_comp)) {
      return(version_comp)
    }
    version_format <- .yml_metadata_get_version_format(NULL)
    # remove dev
    version_format <- gsub(".dev$", "", version_format)
    # swop all but last component for 0, and last for 1,
    # to get earliest possible valid version
    version_format <- gsub("major|minor|patch", "0", version_format)
    gsub("0$", "1", version_format)
  }
