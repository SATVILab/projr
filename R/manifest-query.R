#' @title Query Files Changed Between Versions
#' @rdname projr_manifest_query
#'
#' @description
#' Query which files changed between two project versions based on the manifest.
#' Returns files that were added, modified, or removed between the versions.
#'
#' @details Run these queries in the project checkout whose history you want to
#'   inspect. Production builds record each directory's history under
#'   `.projr/manifests/`. Builds with identical filenames and file contents
#'   share one file list for that directory. Older projects can also be queried
#'   from their root `manifest.csv`.
#'
#'   [projr_manifest_changes()] and [projr_manifest_file_changed()] now
#'   compare the two highest completed production versions in this checkout
#'   by default. Resolve the end first, then its predecessor, before filtering
#'   by label or filename. A build that reused a snapshot still counts.
#'   Without a preceding build the comparison stops with an error. Identical
#'   snapshots yield no changes and matching files are reported as unchanged.
#'   To compare the full history, use
#'   `projr_manifest_changes(version_from = "first", version_to = "latest")`.
#'
#'   The checkout's [projr_version_get()] can be lower than the highest
#'   completed version. [projr_restore()] uses the checkout's stable version
#'   by default, falling back to the build log for a development version.
#'   [projr_buildlog()] selects the highest numbered JSON record by default.
#'
#'   To retrieve the files recorded for a build, use [projr_get_local()] or
#'   [projr_get_github()].
#'
#' @param version_from character. Starting version with an optional `v` prefix,
#'   `"first"`, `"latest"` or `"previous"` (the default). Here `"previous"`
#'   selects the completed build immediately before `version_to`.
#' @param version_to character. Ending version with an optional `v` prefix,
#'   `"first"`, `"latest"` (the default) or `"previous"`. Here `"previous"`
#'   selects the completed build before the latest.
#' @param label character.
#' Optional directory label to filter by (e.g., "output", "raw-data").
#' If NULL, includes all directories.
#'
#' @return A data.frame with columns:
#' \describe{
#'   \item{label}{Directory label}
#'   \item{fn}{File path relative to directory}
#'   \item{change_type}{Type of change: "added", "modified", or "removed"}
#'   \item{hash_from}{File hash in version_from (NA for added files)}
#'   \item{hash_to}{File hash in version_to (NA for removed files)}
#' }
#' Returns a 0-row data.frame if no changes found.
#'
#' @export
#' @examples
#' # A minimal project in the temporary directory
#' dir <- file.path(tempdir(), "projr-example-manifest")
#' dir.create(dir)
#' old_wd <- setwd(dir)
#' writeLines(
#'   c(
#'     "directories:",
#'     "  output:",
#'     "    path: _output",
#'     "build:",
#'     "  git: false",
#'     "  r-packages: {snapshot: false}"
#'   ),
#'   "_projr.yml"
#' )
#' writeLines(
#'   'writeLines("result", projr::projr_path_get("output", "result.txt"))',
#'   "analysis.R"
#' )
#' \donttest{
#' # Builds take a few seconds
#' \dontshow{old_opt <- options(projr.supervise = FALSE, repos = character())}
#' \dontshow{tryCatch(}
#' projr_build_patch(msg = "First build", project = dir)
#' \dontshow{, finally = options(old_opt))}
#' writeLines(
#'   'writeLines("changed", projr::projr_path_get("output", "result.txt"))',
#'   "analysis.R"
#' )
#' \dontshow{old_opt <- options(projr.supervise = FALSE, repos = character())}
#' \dontshow{tryCatch(}
#' projr_build_patch(msg = "Second build", project = dir)
#' \dontshow{, finally = options(old_opt))}
#'
#' # Files added, modified or removed between the two builds
#' projr_manifest_changes()
#' projr_manifest_changes(label = "output")
#' projr_manifest_range(projr_buildlog()$version)
#' projr_manifest_last_change()
#' }
#' setwd(old_wd)
#' unlink(dir, recursive = TRUE)
projr_manifest_changes <- function(
  version_from = NULL,
  version_to = NULL,
  label = NULL
) {
  .manifest_query_comparison(label, NULL, version_from, version_to)
}


#' @title Query Files Changed in Version Range
#' @rdname projr_manifest_query
#'
#' @description
#' List the first and last recorded versions of each file in the range,
#' including builds that reused an earlier directory snapshot.
#'
#' @param version_start character.
#' Starting version (inclusive). If NULL, uses earliest version.
#' @param version_end character.
#' Ending version (inclusive). If NULL, uses current version.
#' @param label character.
#' Optional directory label to filter by.
#'
#' @return A data.frame with columns:
#' \describe{
#'   \item{label}{Directory label}
#'   \item{fn}{File path relative to directory}
#'   \item{version_first}{First version where file appeared}
#'   \item{version_last_change}{Last version in the range that recorded this file}
#'   \item{hash}{File hash at that last version}
#' }
#'
#' @export
projr_manifest_range <- function(
  version_start = NULL,
  version_end = NULL,
  label = NULL
) {
  manifest <- .manifest_query_range_rows(
    version_start,
    version_end,
    label,
    snapshot_bounds = TRUE
  )
  .manifest_query_summarize_range(manifest)
}


#' @title Query Last Change Time for Directories
#' @rdname projr_manifest_query
#'
#' @description
#' Show the most recent version that recorded files in each directory,
#' including builds that reused an earlier directory snapshot.
#'
#' @param version character.
#' Version to query. If NULL, uses current project version.
#'
#' @return A data.frame with columns:
#' \describe{
#'   \item{label}{Directory label}
#'   \item{version_last_change}{Most recent version that recorded files in this directory}
#'   \item{n_files}{Number of files in directory at this version}
#' }
#'
#' @export
projr_manifest_last_change <- function(version = NULL) {
  path_dir <- .manifest_project_dir()
  if (.manifest_store_ready(path_dir)) {
    return(.manifest_query_last_change_by_snapshot(path_dir, version))
  }
  manifest <- .manifest_query_range_rows(NULL, version)
  .manifest_query_last_change_by_label(manifest)
}


# Internal helper functions
# --------------------------------

.manifest_query_comparison <- function(label, fn, version_from, version_to) {
  .assert_string(label)
  path_dir <- .manifest_project_dir()
  stored <- .manifest_store_ready(path_dir)
  rows <- if (stored) {
    .manifest_store_index(path_dir)
  } else {
    .manifest_read(.path_get("manifest.csv"))
  }
  rows$version <- sub("^v?", "v", rows$version)
  versions <- .manifest_query_endpoints(rows$version, version_from, version_to)
  rows <- rows[rows$version %in% versions, , drop = FALSE]
  if (!is.null(label)) {
    rows <- rows[rows$label == label, , drop = FALSE]
  }
  if (stored) {
    rows <- .manifest_store_expand(rows, path_dir, fn)
  } else if (!is.null(fn)) {
    rows <- rows[rows$fn == fn, , drop = FALSE]
  }
  rows <- rows[!is.na(rows$fn) & nzchar(rows$fn), , drop = FALSE]
  .manifest_query_compare_versions(
    rows[rows$version == versions[1L], , drop = FALSE],
    rows[rows$version == versions[2L], , drop = FALSE],
    include_unchanged = !is.null(fn)
  )
}

.manifest_query_endpoints <- function(versions, version_from, version_to) {
  # Records include builds without hashed labels. Older manifests can predate the log.
  legacy <- lapply(.buildlog_legacy_paths, .buildlog_legacy_versions)
  records <- .buildlog_versions()
  logged <- c(records, unlist(legacy))
  versions <- unique(c(logged, versions))
  completed <- grep("^v[0-9]+([.][0-9]+){0,2}$", versions, value = TRUE)
  # A dotted development suffix adds a component in manifest-only history.
  # Keep logged production releases even across older version formats.
  if (length(completed)) {
    components <- lengths(strsplit(completed, ".", fixed = TRUE))
    completed <- completed[
      completed %in% logged | components == min(components)
    ]
  }
  numbers <- numeric_version(sub("^v", "", completed))
  completed <- completed[order(numbers, completed, method = "radix")]

  resolve <- function(version, end = NULL) {
    if (identical(version, "previous")) {
      before <- if (is.null(end)) length(completed) else match(end, completed)
      if (is.na(before) || before < 2L) {
        stop("No previous completed build in this checkout.", call. = FALSE)
      }
      return(completed[before - 1L])
    }
    if (identical(version, "first") || identical(version, "latest")) {
      if (!length(completed)) {
        stop("No completed build in this checkout.", call. = FALSE)
      }
      return(completed[if (version == "first") 1L else length(completed)])
    }
    version <- .version_v_add(version)
    if (!version %in% versions) {
      stop(
        "No recorded build for ",
        version,
        " in this checkout.",
        call. = FALSE
      )
    }
    version
  }
  end <- resolve(version_to %||% "latest")
  endpoints <- c(resolve(version_from %||% "previous", end), end)
  # A corrupt record must not turn a missing index into an empty build.
  for (version in intersect(endpoints, records)) {
    .buildlog_read_record(version)
  }
  endpoints
}

.manifest_query_range_rows <- function(
  version_start,
  version_end,
  label = NULL,
  fn = NULL,
  snapshot_bounds = FALSE
) {
  .assert_string(label)
  path_dir <- .manifest_project_dir()
  stored <- .manifest_store_ready(path_dir)
  # Select the index rows before opening their file lists.
  rows <- if (stored) {
    .manifest_store_index(path_dir, label)
  } else {
    .manifest_read_project(label = label, fn = fn)
  }
  if (!nrow(rows)) {
    return(.zero_tbl_get_manifest())
  }
  version_end <- version_end %||% .version_get_v()
  rows <- .manifest_filter_up_to_version(rows, version_end, version_start)
  if (stored) {
    if (snapshot_bounds) {
      rows <- .manifest_query_snapshot_bounds(rows)
    }
    rows <- .manifest_store_expand(rows, path_dir, fn)
  }
  rows[!is.na(rows$fn) & nzchar(rows$fn), , drop = FALSE]
}

.manifest_query_snapshot_bounds <- function(index) {
  snapshots <- index[c("label", "snapshot")]
  first_seen <- !duplicated(snapshots)
  if (all(first_seen)) {
    return(index)
  }
  versions <- unique(index$version)
  numbers <- numeric_version(sub("^v", "", versions))
  sorted <- order(numbers)
  if (any(numbers[sorted[-1L]] == numbers[sorted[-length(sorted)]])) {
    # Numeric ties use the order in which version strings first appear in file rows.
    return(index)
  }
  by_version <- order(match(index$version, versions[sorted]), method = "radix")
  ordered <- snapshots[by_version, , drop = FALSE]
  # Retain first-seen file order as well as both ends of each snapshot's range.
  keep <- first_seen
  keep[by_version] <- keep[by_version] |
    !duplicated(ordered) |
    !duplicated(ordered, fromLast = TRUE)
  index[keep, , drop = FALSE]
}

.manifest_filter_up_to_version <- function(
  manifest,
  version_end,
  version_start = NULL
) {
  versions <- unique(manifest$version)
  numbers <- numeric_version(sub("^v", "", versions))
  keep <- numbers <= numeric_version(.version_v_rm(version_end))
  if (!is.null(version_start)) {
    keep <- keep & numbers >= numeric_version(.version_v_rm(version_start))
  }
  manifest[manifest$version %in% versions[keep], , drop = FALSE]
}


.manifest_query_compare_versions <- function(
  files_from,
  files_to,
  include_unchanged = FALSE
) {
  from <- .manifest_query_file_key(files_from)
  to <- .manifest_query_file_key(files_to)
  if (anyDuplicated(from) || anyDuplicated(to)) {
    stop(
      "Multiple manifest entries for the same file and label.",
      call. = FALSE
    )
  }
  entries <- c(to, from)
  keep <- !duplicated(entries)
  keys <- entries[keep]
  before <- match(keys, from)
  after <- match(keys, to)
  hash_from <- files_from$hash[before]
  hash_to <- files_to$hash[after]

  change <- rep("unchanged", length(keys))
  change[is.na(before)] <- "added"
  change[is.na(after)] <- "removed"
  modified <- which(nzchar(hash_from) & nzchar(hash_to) & hash_from != hash_to)
  change[modified] <- "modified"

  result <- data.frame(
    label = c(files_to$label, files_from$label)[keep],
    fn = c(files_to$fn, files_from$fn)[keep],
    change_type = change,
    hash_from = hash_from,
    hash_to = hash_to
  )
  if (include_unchanged) {
    result$changed <- change != "unchanged"
    return(result[names(.zero_tbl_get_manifest_file_changed())])
  }
  # Preserve manifest order for additions and removals, key order for modifications.
  indices <- c(
    which(is.na(before)),
    which(is.na(after)),
    modified[order(keys[modified])]
  )
  result <- result[indices, , drop = FALSE]
  rownames(result) <- NULL
  result
}


.manifest_query_file_key <- function(rows) {
  # Including the label length keeps paths and labels containing ":" distinct.
  paste(nchar(rows$label), rows$label, rows$fn, sep = ":", recycle0 = TRUE)
}

.manifest_query_summarize_range <- function(manifest_range) {
  if (!nrow(manifest_range)) {
    return(.zero_tbl_get_manifest_range())
  }

  versions <- unique(manifest_range$version)
  versions <- versions[order(numeric_version(sub("^v", "", versions)))]
  by_version <- order(match(manifest_range$version, versions), method = "radix")
  file <- .manifest_query_file_key(manifest_range)
  files <- unique(file)
  first <- by_version[match(files, file[by_version])]
  reverse <- rev(by_version)
  last <- reverse[match(files, file[reverse])]
  data.frame(
    label = manifest_range$label[first],
    fn = manifest_range$fn[first],
    version_first = manifest_range$version[first],
    version_last_change = manifest_range$version[last],
    hash = manifest_range$hash[last]
  )
}


.manifest_query_last_change_by_snapshot <- function(path_dir, version) {
  index <- .manifest_store_index(path_dir)
  if (!nrow(index)) {
    return(.zero_tbl_get_manifest_last_change())
  }
  version <- version %||% .version_get_v()
  index <- .manifest_filter_up_to_version(index, version)
  labels <- factor(index$label, levels = unique(index$label))
  summaries <- lapply(split(index, labels), function(rows) {
    version_order <- order(
      numeric_version(sub("^v", "", rows$version)),
      decreasing = TRUE
    )
    candidates <- version_order[!duplicated(rows$snapshot[version_order])]
    for (candidate in candidates) {
      current <- rows[candidate, , drop = FALSE]
      files <- .manifest_store_expand(current, path_dir)$fn
      n_files <- sum(!is.na(files) & nzchar(files))
      if (n_files > 0L) {
        return(data.frame(
          label = current$label,
          version_last_change = current$version,
          n_files = n_files
        ))
      }
    }
    NULL
  })
  do.call(rbind, unname(summaries)) %||% .zero_tbl_get_manifest_last_change()
}

.manifest_query_last_change_by_label <- function(manifest_up_to) {
  if (nrow(manifest_up_to) == 0) {
    return(.zero_tbl_get_manifest_last_change())
  }

  labels <- unique(manifest_up_to$label)
  n_labels <- length(labels)

  # Pre-allocate vectors for better performance
  label_vec <- character(n_labels)
  version_last_change_vec <- character(n_labels)
  n_files_vec <- integer(n_labels)

  for (i in seq_along(labels)) {
    lbl <- labels[i]
    label_data <- manifest_up_to[manifest_up_to$label == lbl, , drop = FALSE]

    # Find most recent version for this label
    versions <- unique(label_data$version)
    versions_pkg <- numeric_version(sub("^v", "", versions))
    version_last <- versions[match(max(versions_pkg), versions_pkg)]

    # Count files at this version
    files_at_version <- label_data[
      label_data$version == version_last,
      ,
      drop = FALSE
    ]

    # Store results
    label_vec[i] <- lbl
    version_last_change_vec[i] <- version_last
    n_files_vec[i] <- nrow(files_at_version)
  }

  # Create data.frame once with all pre-allocated vectors
  result <- data.frame(
    label = label_vec,
    version_last_change = version_last_change_vec,
    n_files = n_files_vec,
    stringsAsFactors = FALSE
  )
  rownames(result) <- NULL
  result
}


# Zero table helpers
# --------------------------------

.zero_tbl_get_manifest_changes <- function() {
  data.frame(
    label = character(0),
    fn = character(0),
    change_type = character(0),
    hash_from = character(0),
    hash_to = character(0),
    stringsAsFactors = FALSE
  )
}


.zero_tbl_get_manifest_range <- function() {
  data.frame(
    label = character(0),
    fn = character(0),
    version_first = character(0),
    version_last_change = character(0),
    hash = character(0),
    stringsAsFactors = FALSE
  )
}


.zero_tbl_get_manifest_last_change <- function() {
  data.frame(
    label = character(0),
    version_last_change = character(0),
    n_files = integer(0),
    stringsAsFactors = FALSE
  )
}


# File-specific query functions
# --------------------------------

#' @title Query When a Specific File Last Changed
#' @rdname projr_manifest_file_query
#'
#' @description
#' Query when a specific file last changed in the manifest.
#' Returns the most recent version where the file's hash was different
#' from the previous version, or when it first appeared.
#'
#' @inherit projr_manifest_changes details
#'
#' @param fn character.
#' File path relative to the directory (e.g., "data.csv", "subdir/file.txt").
#' @param label character.
#' Directory label (e.g., "output", "raw-data").
#' If NULL, searches all directories for the file.
#' @param version_end character.
#' End version to search up to. If NULL, uses current project version.
#'
#' @return A data.frame with columns:
#' \describe{
#'   \item{label}{Directory label}
#'   \item{fn}{File path}
#'   \item{version_last_change}{Version when file last changed}
#'   \item{hash}{Current file hash at that version}
#' }
#' Returns a 0-row data.frame if file not found.
#'
#' @export
#' @examples
#' # A minimal project in the temporary directory
#' dir <- file.path(tempdir(), "projr-example-manifest-file")
#' dir.create(dir)
#' old_wd <- setwd(dir)
#' writeLines(
#'   c(
#'     "directories:",
#'     "  output:",
#'     "    path: _output",
#'     "build:",
#'     "  git: false",
#'     "  r-packages: {snapshot: false}"
#'   ),
#'   "_projr.yml"
#' )
#' writeLines(
#'   'writeLines("result", projr::projr_path_get("output", "result.txt"))',
#'   "analysis.R"
#' )
#' \donttest{
#' # Builds take a few seconds
#' \dontshow{old_opt <- options(projr.supervise = FALSE, repos = character())}
#' \dontshow{tryCatch(}
#' projr_build_patch(msg = "First build", project = dir)
#' \dontshow{, finally = options(old_opt))}
#' version <- projr_version_get()
#' projr_manifest_file_last_change("result.txt", label = "output")
#' projr_manifest_file_history("result.txt", label = "output")
#' projr_manifest_file_first("result.txt", label = "output")
#' projr_manifest_file_changed("result.txt", "output", version_from = version)
#' }
#' setwd(old_wd)
#' unlink(dir, recursive = TRUE)
projr_manifest_file_last_change <- function(
  fn,
  label = NULL,
  version_end = NULL
) {
  .assert_string(fn, TRUE)
  manifest <- .manifest_query_range_rows(NULL, version_end, label, fn)
  .manifest_file_query_last_change(manifest)
}


#' @title Check If a Specific File Changed Between Versions
#' @rdname projr_manifest_file_query
#'
#' @description
#' Compare a relative path separately in each label where it occurs at either
#' endpoint. Moving identical bytes between labels gives a removal and an addition.
#'
#' @inheritParams projr_manifest_changes
#'
#' @return A data.frame with columns:
#' \describe{
#'   \item{label}{Directory label}
#'   \item{fn}{File path}
#'   \item{changed}{Logical - TRUE if file changed}
#'   \item{change_type}{Type of change: "added", "modified", "removed", or "unchanged"}
#'   \item{hash_from}{File hash in version_from (NA for added files)}
#'   \item{hash_to}{File hash in version_to (NA for removed files)}
#' }
#' Returns a 0-row data.frame if file not found in either version.
#'
#' @export
projr_manifest_file_changed <- function(
  fn,
  label = NULL,
  version_from = NULL,
  version_to = NULL
) {
  .assert_string(fn, TRUE)
  .manifest_query_comparison(label, fn, version_from, version_to)
}


#' @title Get Version History for a Specific File
#' @rdname projr_manifest_file_query
#'
#' @description
#' Get all versions where a specific file changed or appeared.
#' Returns a chronological list of all versions in the manifest
#' where the file's hash is different from the previous version.
#'
#' @return A data.frame with columns:
#' \describe{
#'   \item{label}{Directory label}
#'   \item{fn}{File path}
#'   \item{version}{Version where file changed or appeared}
#'   \item{hash}{File hash at this version}
#'   \item{change_type}{Type of change: "first_appearance", "modified", or "current"}
#' }
#' Returns a 0-row data.frame if file not found.
#'
#' @export
projr_manifest_file_history <- function(fn, label = NULL) {
  .assert_string(fn, TRUE)
  .assert_string(label)
  manifest <- .manifest_read_project(label = label, fn = fn)
  manifest <- manifest[
    !is.na(manifest$fn) & nzchar(manifest$fn),
    ,
    drop = FALSE
  ]
  .manifest_file_query_history(manifest)
}


#' @title Get When a Specific File First Appeared
#' @rdname projr_manifest_file_query
#'
#' @description
#' Get the version when a specific file first appeared in the manifest.
#'
#' @return A data.frame with columns:
#' \describe{
#'   \item{label}{Directory label}
#'   \item{fn}{File path}
#'   \item{version_first}{Version when file first appeared}
#'   \item{hash}{File hash at first appearance}
#' }
#' Returns a 0-row data.frame if file not found.
#'
#' @export
projr_manifest_file_first <- function(fn, label = NULL) {
  .assert_string(fn, TRUE)
  .assert_string(label)
  manifest <- .manifest_read_project(label = label, fn = fn)
  manifest <- manifest[
    !is.na(manifest$fn) & nzchar(manifest$fn),
    ,
    drop = FALSE
  ]
  .manifest_file_query_first(manifest)
}


# Internal helper functions for file queries
# --------------------------------

.manifest_file_query_last_change <- function(manifest) {
  if (nrow(manifest) == 0) {
    return(.zero_tbl_get_manifest_file_query())
  }

  # Group by label
  labels <- unique(manifest$label)
  n_labels <- length(labels)

  # Pre-allocate vectors for better performance
  label_vec <- character(n_labels)
  fn_vec <- character(n_labels)
  version_last_change_vec <- character(n_labels)
  hash_vec <- character(n_labels)

  for (i in seq_along(labels)) {
    lbl <- labels[i]
    label_data <- manifest[manifest$label == lbl, , drop = FALSE]

    # Sort by version
    label_data <- label_data[
      order(numeric_version(sub("^v", "", label_data$version))),
      ,
      drop = FALSE
    ]

    # Walk back to the first build with the current hash.
    hashes <- label_data$hash
    last_idx <- length(hashes)
    while (last_idx > 1L && hashes[last_idx - 1L] == hashes[last_idx]) {
      last_idx <- last_idx - 1L
    }

    # Store results
    label_vec[i] <- lbl
    fn_vec[i] <- label_data$fn[1]
    version_last_change_vec[i] <- label_data$version[last_idx]
    hash_vec[i] <- label_data$hash[last_idx]
  }

  # Create data.frame once with all pre-allocated vectors
  result <- data.frame(
    label = label_vec,
    fn = fn_vec,
    version_last_change = version_last_change_vec,
    hash = hash_vec,
    stringsAsFactors = FALSE
  )
  rownames(result) <- NULL
  result
}


.manifest_file_query_history <- function(manifest) {
  if (nrow(manifest) == 0) {
    return(.zero_tbl_get_manifest_file_history())
  }

  # Group by label
  labels <- unique(manifest$label)

  # Collect all results into lists, then combine at end
  all_labels <- list()
  all_fns <- list()
  all_versions <- list()
  all_hashes <- list()
  all_change_types <- list()

  for (k in seq_along(labels)) {
    lbl <- labels[k]
    label_data <- manifest[manifest$label == lbl, , drop = FALSE]

    # Sort by version
    label_data <- label_data[
      order(numeric_version(sub("^v", "", label_data$version))),
      ,
      drop = FALSE
    ]

    # Track changes
    versions <- label_data$version
    hashes <- label_data$hash
    n_versions <- length(versions)

    # Pre-allocate with maximum possible size, then trim
    change_indices <- integer(n_versions)
    change_types <- character(n_versions)
    n_changes <- 0

    # First version is always included
    n_changes <- n_changes + 1
    change_indices[n_changes] <- 1
    change_types[n_changes] <- "first_appearance"

    # Find all versions where hash changed (vectorized comparison)
    if (n_versions > 1) {
      hash_changed <- hashes[-1] != hashes[-n_versions]
      changed_idx <- which(hash_changed) + 1 # +1 because we removed first element
      n_new_changes <- length(changed_idx)
      if (n_new_changes > 0) {
        change_indices[
          (n_changes + 1):(n_changes + n_new_changes)
        ] <- changed_idx
        change_types[(n_changes + 1):(n_changes + n_new_changes)] <- "modified"
        n_changes <- n_changes + n_new_changes
      }
    }

    # Trim to actual size
    change_indices <- change_indices[seq_len(n_changes)]
    change_types <- change_types[seq_len(n_changes)]

    # Mark the last one as current if it's the most recent in manifest
    if (n_changes > 0 && change_indices[n_changes] == nrow(label_data)) {
      change_types[n_changes] <- "current"
    }

    # Store in lists
    all_labels[[k]] <- rep(lbl, n_changes)
    all_fns[[k]] <- label_data$fn[change_indices]
    all_versions[[k]] <- label_data$version[change_indices]
    all_hashes[[k]] <- label_data$hash[change_indices]
    all_change_types[[k]] <- change_types
  }

  # Combine all lists efficiently
  result <- data.frame(
    label = unlist(all_labels, use.names = FALSE),
    fn = unlist(all_fns, use.names = FALSE),
    version = unlist(all_versions, use.names = FALSE),
    hash = unlist(all_hashes, use.names = FALSE),
    change_type = unlist(all_change_types, use.names = FALSE),
    stringsAsFactors = FALSE
  )
  rownames(result) <- NULL
  result
}


.manifest_file_query_first <- function(manifest) {
  if (nrow(manifest) == 0) {
    return(.zero_tbl_get_manifest_file_first())
  }

  # Group by label
  labels <- unique(manifest$label)

  result_list <- lapply(labels, function(lbl) {
    label_data <- manifest[manifest$label == lbl, , drop = FALSE]

    # Sort by version and get the first
    label_data <- label_data[
      order(numeric_version(sub("^v", "", label_data$version))),
      ,
      drop = FALSE
    ]

    data.frame(
      label = lbl,
      fn = label_data$fn[1],
      version_first = label_data$version[1],
      hash = label_data$hash[1],
      stringsAsFactors = FALSE
    )
  })

  result <- do.call(rbind, result_list)
  rownames(result) <- NULL
  result
}


# Zero table helpers for file queries
# --------------------------------

.zero_tbl_get_manifest_file_query <- function() {
  data.frame(
    label = character(0),
    fn = character(0),
    version_last_change = character(0),
    hash = character(0),
    stringsAsFactors = FALSE
  )
}


.zero_tbl_get_manifest_file_changed <- function() {
  data.frame(
    label = character(0),
    fn = character(0),
    changed = logical(0),
    change_type = character(0),
    hash_from = character(0),
    hash_to = character(0),
    stringsAsFactors = FALSE
  )
}


.zero_tbl_get_manifest_file_history <- function() {
  data.frame(
    label = character(0),
    fn = character(0),
    version = character(0),
    hash = character(0),
    change_type = character(0),
    stringsAsFactors = FALSE
  )
}


.zero_tbl_get_manifest_file_first <- function() {
  data.frame(
    label = character(0),
    fn = character(0),
    version_first = character(0),
    hash = character(0),
    stringsAsFactors = FALSE
  )
}
