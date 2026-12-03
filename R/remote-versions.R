# ========================
# Update manifest
# ========================

#' @title Write manifest metadata to a remote
#' @description Updates per-directory histories in a local destination or in
#'   the release's manifest.zip asset.
#' @param type Character scalar identifying the remote backend (`project`,
#'   `local`, or `github`).
#' @param remote Backend-specific remote handle (final destination) that will
#'   receive the manifest.
#' @param manifest Tibble/data.frame produced by `.manifest_write()`.
#' @return Invisibly returns `TRUE` after the manifest is uploaded.
#' @keywords internal
#' @noRd
.remote_write_manifest <- function(type, remote, manifest) {
  if (type == "project") {
    return(invisible(TRUE))
  }
  if (type == "local") {
    .manifest_store_write(
      manifest,
      file.path(remote, "manifests"),
      file.path(remote, "manifest.csv")
    )
    return(invisible(TRUE))
  }
  if (type == "s3") {
    return(.remote_write_manifest_s3(remote, manifest))
  }
  if (type == "hf") {
    return(.remote_write_manifest_hf(remote, manifest))
  }
  .assert_in(type, "github", TRUE)
  stage <- .dir_create_tmp_random()
  on.exit(unlink(stage, recursive = TRUE, expand = FALSE), add = TRUE)
  store <- file.path(stage, "manifests")
  repo <- .gh_repo_get()
  tag <- .remote_misc_github_tag_format(remote[["tag"]])
  # GitHub atomically accepts only one asset with a given name per release.
  # A publication claims it once for all its labels (`.pub_claim()`);
  # otherwise claim it here, before reading the ZIP.
  if (!.pub_claimed(repo, tag)) {
    release <- .pub_claim("github", c(tag = remote[["tag"]]))
    on.exit(release(), add = TRUE)
  }
  scope <- .pub_github_scope(repo, tag)
  if (!is.null(scope$store)) {
    store <- scope$store
  } else {
    .remote_manifest_download(repo, tag, store)
  }
  .manifest_store_write(manifest, store, file.path(store, "manifest.csv"))

  # Each release publishes a single archive, including all labels and versions.
  # Keep the local writer's lock and any superseded legacy CSV out of the asset.
  index <- .manifest_store_index(store)
  directories <- vapply(
    unique(index$label),
    .path_encode_component,
    character(1)
  )
  files <- c(
    "FORMAT",
    file.path(directories, "versions.csv"),
    .remote_manifest_snapshots(index)
  )
  zip_path <- file.path(stage, "new-manifest.zip")
  status <- with_dir(store, utils::zip(zip_path, files, flags = "-q"))
  if (status != 0L) {
    stop("Could not create manifest.zip.", call. = FALSE)
  }
  .remote_replace_metadata_zip(
    repo,
    tag,
    zip_path,
    file.path(dirname(store), "manifest.zip")
  )
  invisible(TRUE)
}

.remote_replace_metadata_zip <- function(repo, tag, replacement, previous) {
  name <- basename(previous)
  replacing <- file.exists(previous)
  tryCatch(
    .gh_release_asset_upload_httr(
      repo,
      tag,
      replacement,
      asset_name = name,
      overwrite = replacing
    ),
    error = function(e) {
      # GitHub deletes the old asset before accepting its replacement. Only
      # restore it into a vacant slot; a concurrent upload may have succeeded.
      if (replacing) {
        scope <- .pub_github_scope(repo, tag)
        token <- scope$token %||% .auth_get_github_pat_find()
        current <- .gh_read_release(repo, tag, token)
        if (!is.null(current) && is.null(current$assets[[name]])) {
          .gh_release_asset_upload_httr(
            repo,
            tag,
            previous,
            overwrite = FALSE,
            token = token
          )
        }
      }
      stop(e)
    }
  )
}

# All snapshot paths are derived from validated index entries.
.remote_manifest_snapshots <- function(index) {
  directories <- vapply(
    unique(index$label),
    .path_encode_component,
    character(1)
  )
  unique(file.path(
    directories[index$label],
    paste0("files-", index$snapshot, ".csv")
  ))
}

.remote_manifest_download <- function(
  repo,
  tag,
  store,
  label = NULL,
  version = NULL,
  archive = NULL,
  all_indexes = FALSE
) {
  if (is.null(archive)) {
    if (
      !.remote_check_exists_github_httr(repo, tag) ||
        !"manifest.zip" %in% .remote_ls_final_github_httr(repo, tag)
    ) {
      return(invisible(FALSE))
    }
    archive <- .remote_file_get_all_github_httr(
      repo,
      tag,
      "manifest.zip",
      dirname(store)
    )
  }
  entries <- utils::unzip(archive, list = TRUE)$Name
  fs::dir_create(store)
  extract <- function(files) {
    if (!length(files)) {
      return(invisible(NULL))
    }
    if (!all(files %in% entries)) {
      stop("Incomplete manifest.zip in release '", tag, "'.", call. = FALSE)
    }
    .size_check_zip(archive, files)
    withCallingHandlers(
      utils::unzip(archive, files = files, exdir = store),
      warning = function(w) stop(conditionMessage(w), call. = FALSE)
    )
  }

  if ("FORMAT" %in% entries) {
    indexes <- grep("^[a-z0-9_-]+/versions[.]csv$", entries, value = TRUE)
    if (!all_indexes && !is.null(label)) {
      labels <- vapply(label, .path_encode_component, character(1))
      indexes <- intersect(indexes, file.path(labels, "versions.csv"))
    }
    extract(c("FORMAT", indexes))
    if (!.manifest_store_ready(store)) {
      stop("Incomplete manifest.zip in release '", tag, "'.", call. = FALSE)
    }
    index <- .manifest_store_index(store, label)
    if (!is.null(version)) {
      index <- index[index$version == version, , drop = FALSE]
    }
    extract(.remote_manifest_snapshots(index))
  } else if ("manifest.csv" %in% entries) {
    extract("manifest.csv")
  } else {
    stop("Unrecognized manifest.zip in release '", tag, "'.", call. = FALSE)
  }
  invisible(TRUE)
}

# ========================
# Write CHANGELOG file
# ========================

#' @title Upload CHANGELOG.md to a remote
#' @description Copies the local `CHANGELOG.md` file to the remote destination,
#'   renaming the GitHub asset when required.
#' @param type Character scalar identifying the remote backend.
#' @param remote_pre Backend-specific parent remote (directory path or release tag)
#'   underneath which the changelog will be stored.
#' @return Invisibly returns `TRUE` after the file is uploaded.
#' @keywords internal
#' @noRd
.remote_write_changelog <- function(type, remote_pre) {
  if (type == "project") {
    return(invisible(TRUE))
  }
  if (type == "github") {
    remote_pre[["fn"]] <- "CHANGELOG.zip"
    .remote_file_add_github(
      "CHANGELOG.md",
      .pub_state$frozen %||% .path_get(),
      remote_pre,
      replace = TRUE
    )
  } else {
    .remote_file_add(
      type,
      remote_pre,
      .pub_state$frozen %||% .path_get(),
      "CHANGELOG.md"
    )
  }
  invisible(TRUE)
}

# ========================
# Update VERSION file
# ========================

#' @title Write the VERSION file to a remote
#' @description Persists the provided VERSION file contents to the destination
#'   remote, using a temporary directory and GitHub-compatible asset naming.
#' @param type Character scalar identifying the remote backend.
#' @param remote_pre Backend-specific parent remote (directory path or release
#'   tag).
#' @param version_file Character vector containing the VERSION file lines.
#' @return Invisibly returns `TRUE` after the VERSION file is uploaded.
#' @keywords internal
#' @noRd
.remote_write_version_file <- function(type, remote_pre, version_file) {
  if (type == "project") {
    return(invisible(TRUE))
  }

  path_dir_save <- .dir_create_tmp_random()
  on.exit(unlink(path_dir_save, recursive = TRUE, expand = FALSE), add = TRUE)
  writeLines(version_file, file.path(path_dir_save, "VERSION"))
  if (type == "github") {
    repo <- .gh_repo_get()
    tag <- .remote_misc_github_tag_format(remote_pre[["tag"]])
    previous <- file.path(path_dir_save, "VERSION.zip")
    replacement <- file.path(path_dir_save, "new-version.zip")
    if ("VERSION.zip" %in% .remote_ls_final_github_httr(repo, tag)) {
      scope <- .pub_github_scope(repo, tag)
      if (!is.null(scope$workspace)) {
        previous <- file.path(scope$workspace, "VERSION.zip")
      } else {
        .remote_file_get_all_github_httr(
          repo,
          tag,
          "VERSION.zip",
          path_dir_save
        )
      }
      # Replace just VERSION, retaining any other entries in the original ZIP.
      fs::file_copy(previous, replacement)
    }
    status <- with_dir(
      path_dir_save,
      utils::zip(replacement, "VERSION", flags = "-q")
    )
    if (status != 0L) {
      stop("Could not create VERSION.zip.", call. = FALSE)
    }
    .remote_replace_metadata_zip(repo, tag, replacement, previous)
  } else {
    .remote_file_add(type, remote_pre, path_dir_save, "VERSION")
  }
  invisible(TRUE)
}

# ========================
# Get manifests
# ========================

#' @title Retrieve manifest data from a remote
#' @description Downloads manifest records from the requested remote (or reads them
#'   from the current project) and returns it as a tibble.
#' @param type Character scalar identifying the remote backend.
#' @param remote_pre Backend-specific parent remote used when fetching from a
#'   remote destination.
#' @param label Optional directory label to read.
#' @param version Optional build version to read, with or without a v prefix.
#' @return Tibble containing manifest entries; empty tibble when unavailable.
#' @keywords internal
#' @noRd
.remote_get_manifest <- function(
  type,
  remote_pre = NULL,
  label = NULL,
  version = NULL
) {
  if (!is.null(version)) {
    version <- .version_v_add(version)
  }
  if (type == "project") {
    return(.remote_get_manifest_project(label, version))
  }
  .remote_get_manifest_non_project(type, remote_pre, label, version)
}

#' @title Read the local project manifest
#' @description Convenience helper that loads manifest history from the current
#'   project root.
#' @return Tibble containing the local manifest entries.
#' @keywords internal
#' @noRd
.remote_get_manifest_project <- function(label = NULL, version = NULL) {
  .manifest_read_project(label, version)
}

#' @title Retrieve manifest data from non-project remotes
#' @description Downloads and parses the manifest stored on remote backends,
#'   returning an empty manifest when none is present.
#' @inheritParams .remote_get_manifest
#' @return Tibble containing remote manifest rows (possibly empty).
#' @keywords internal
#' @noRd
.remote_get_manifest_non_project <- function(
  type,
  remote_pre,
  label = NULL,
  version = NULL
) {
  if (!length(remote_pre)) {
    return(.zero_tbl_get_manifest())
  }
  if (type == "local") {
    store <- file.path(remote_pre, "manifests")
    legacy <- file.path(remote_pre, "manifest.csv")
  } else if (type == "s3") {
    stage <- .dir_create_tmp_random()
    on.exit(unlink(stage, recursive = TRUE, expand = FALSE), add = TRUE)
    store <- .s3_manifest_stage(remote_pre, stage)
    legacy <- file.path(stage, "manifest.csv")
  } else if (type == "hf") {
    stage <- .dir_create_tmp_random()
    on.exit(unlink(stage, recursive = TRUE, expand = FALSE), add = TRUE)
    store <- .hf_manifest_stage(remote_pre, stage)
    legacy <- file.path(stage, "manifest.csv")
  } else {
    .assert_in(type, "github", TRUE)
    stage <- .dir_create_tmp_random()
    on.exit(unlink(stage, recursive = TRUE, expand = FALSE), add = TRUE)
    store <- file.path(stage, "manifests")
    tag <- .remote_misc_github_tag_format(remote_pre[["tag"]])
    scope <- .pub_github_scope(.gh_repo_get(), tag)
    if (!is.null(scope$store)) {
      store <- scope$store
    } else if (
      !.remote_manifest_download(.gh_repo_get(), tag, store, label, version)
    ) {
      return(.zero_tbl_get_manifest())
    }
    legacy <- file.path(store, "manifest.csv")
  }
  if (.manifest_store_ready(store)) {
    return(.manifest_store_read(store, label, version))
  }
  rows <- .manifest_read(legacy)
  if (!is.null(label)) {
    rows <- .manifest_filter_label(rows, label)
  }
  if (!is.null(version)) {
    rows <- .manifest_filter_version(rows, version)
  }
  rows
}

# ========================
# Get VERSION
# ========================

#' @title Retrieve VERSION file contents from a remote
#' @description Downloads the VERSION file (when present) from the remote and
#'   returns its contents as a character vector.
#' @inheritParams .remote_get_manifest
#' @return Character vector with VERSION file lines; empty when absent.
#' @keywords internal
#' @noRd
.remote_get_version_file <- function(type, remote_pre) {
  if (type == "project") {
    return(character())
  }
  if (type == "github" && !is.null(remote_pre)) {
    scope <- .pub_github_scope(
      .gh_repo_get(),
      .remote_misc_github_tag_format(remote_pre[["tag"]])
    )
    if (!is.null(scope$version)) return(scope$version)
  }
  .remote_get_version_file_non_project(type, remote_pre)
}


#' @title Download VERSION file from non-project remotes
#' @description Performs the remote download for the VERSION file and returns
#'   its contents.
#' @inheritParams .remote_get_manifest
#' @return Character vector of VERSION lines (possibly length zero).
#' @keywords internal
#' @noRd
.remote_get_version_file_non_project <- function(type, remote_pre) {
  path_dir_save <- .dir_create_tmp_random()

  on.exit(unlink(path_dir_save, recursive = TRUE, expand = FALSE), add = TRUE)

  remote <- if (type == "github") {
    remote_pre[["fn"]] <- "VERSION.zip"
    remote_pre
  } else {
    remote_pre
  }

  path_version <- tryCatch(
    {
      .remote_file_get(
        type,
        remote,
        "VERSION",
        path_dir_save
      )
    },
    error = function(e) {
      .cli_debug(
        "Could not read VERSION from {type} destination: {conditionMessage(e)}"
      )
      NULL
    }
  )
  if (is.null(path_version)) {
    return(character())
  }
  if (!length(path_version) || !file.exists(path_version)) {
    .cli_debug("VERSION is absent from {type} destination")
    return(character())
  }
  .remote_get_version_file_read(path_version)
}

#' @title Read VERSION contents from disk
#' @description Thin wrapper around `readLines()` that returns an empty vector
#'   when the file path is invalid or missing.
#' @param path Character scalar path to the VERSION file on disk.
#' @return Character vector with VERSION lines, or empty when unavailable.
#' @keywords internal
#' @noRd
.remote_get_version_file_read <- function(path) {
  if (!.is_string(path) || !file.exists(path)) {
    return(character(0L))
  }
  .path_check_no_links(dirname(path), basename(path))
  readLines(path, warn = FALSE)
}

# ========================
# Get latest version of a particular label from a remote
# ========================

#' @title Determine the latest version recorded for a label
#' @description Resolves the most recent version recorded for a specific label
#'   across local project or remote destinations, validating manifests when
#'   possible.
#' @param remote_pre Backend-specific parent remote object.
#' @param type Remote backend identifier.
#' @param label Directory label whose version should be queried.
#' @param structure Remote structure (`latest` or `archive`).
#' @return Version string stripped of suffixes, or empty when unavailable.
#' @keywords internal
#' @noRd
.remote_get_version_latest_label <- function(
  remote_pre,
  type,
  label,
  structure
) {
  if (type == "project") {
    .remote_get_version_project()
  } else {
    .remote_get_version_latest_label_non_project(
      remote_pre,
      type,
      label,
      structure
    )
  }
}

#' @title Get the current project version without suffixes
#' @description Helper that returns the project version stripped of any dev
#'   suffix, mirroring what remote version files store.
#' @return Character scalar version string.
#' @keywords internal
#' @noRd
.remote_get_version_project <- function() {
  .version_get() |> .version_v_rm()
}

#' @title Determine the latest trusted version stored on a remote
#' @description Uses remote version files, manifest comparisons, and structure
#'   rules to decide whether a label/version pair can be trusted for
#'   comparisons.
#' @inheritParams .remote_get_version_latest_label
#' @return Character version string or empty vector when no trusted version is
#'   available.
#' @keywords internal
#' @noRd
.remote_get_version_latest_label_non_project <- function(
  remote_pre, # nolint
  type,
  label,
  structure
) {
  # use the versioned files (raw-data-project: v1.0.0)
  version_file <- .remote_get_version_latest_label_non_project_file(
    remote_pre,
    type,
    label
  )

  # if it's not correctly formatted (which may happen because
  # it's not found) or if it does not match version_archive,
  # then return nothing
  if (!.version_check_error_free(version_file)) {
    return(character(0L))
  }

  # check what is the version indicated by the file structure
  if (structure == "archive") {
    version_archive <- .remote_get_version_latest_label_non_project_archive(
      remote_pre,
      type,
      label,
      structure
    )
    if (
      !.is_string(version_archive) ||
        !.version_check_error_free(version_archive)
    ) {
      # nolint
      return(character(0L))
    }
    if (!identical(version_archive, version_file)) {
      return(character(0L))
    }
  }

  # check that the manifest matches
  manifest_project <- .remote_get_manifest(
    "project",
    label = label,
    version = version_file
  )
  manifest_remote <- .remote_get_manifest(type, remote_pre, label, version_file)
  rownames(manifest_project) <- NULL
  rownames(manifest_remote) <- NULL
  # if the relevant version wasn't actually recorded online
  if (nrow(manifest_remote) == 0L) {
    return(character(0L))
  }
  # if they don't match (being recorded as both
  # empty should be a match)
  change_list <- .change_get_hash(manifest_remote, manifest_project)
  change_list <- change_list[-which(names(change_list) == "fn_same")]
  same_contents <- vapply(change_list, .is_len_0, logical(1)) |> all()
  if (!same_contents) {
    return(character(0L))
  }

  version_file
}

#' @title Inspect archive directories for version inference
#' @description Examines archive-style remotes to determine which versions are
#'   available, returning the newest version present.
#' @inheritParams .remote_get_version_latest_label
#' @return Version string (without suffix) or empty vector when unavailable.
#' @keywords internal
#' @noRd
.remote_get_version_latest_label_non_project_archive <- function(
  remote_pre,
  type,
  label,
  structure
) {
  if (structure != "archive") {
    return(character(0L))
  }
  if (!length(remote_pre)) {
    return(character())
  }
  directory <- remote_pre
  hierarchical <- type %in% c("local", "s3", "hf")
  if (hierarchical && !isTRUE(attr(remote_pre, "label_at_root"))) {
    directory <- if (type %in% c("s3", "hf")) {
      .s3_key(remote_pre, label)
    } else {
      file.path(remote_pre, label)
    }
  }
  exists <- switch(
    type,
    "local" = dir.exists(directory),
    "s3" = .s3_dir_exists(directory),
    "hf" = .hf_dir_exists(directory),
    TRUE
  )
  if (!exists) {
    return(character())
  }
  filenames <- .remote_ls_final(type, directory)
  if (hierarchical) {
    filenames <- grep(
      "^v?[0-9]+([.-][0-9]+)*(-empty)?$",
      filenames,
      value = TRUE
    )
  }
  if (!length(filenames)) {
    return(character())
  }
  version <- .remote_version_latest_get(filenames, type, label)
  if (length(version)) .version_v_rm(version) else character()
}

#' @title Determine the newest version represented by filenames
#' @description Parses filenames/asset names to extract semantic versions and
#'   returns the maximum.
#' @param fn Character vector of filenames to inspect.
#' @param type Remote backend identifier (some parsing differs for GitHub).
#' @param label Label associated with the filenames (used for GitHub assets).
#' @return The newest version name or an empty character vector.
#' @keywords internal
#' @noRd
.remote_version_latest_get <- function(fn, type, label) {
  if (.is_len_0(fn)) {
    return(character(0L))
  }
  if (type != "github") {
    versions <- sub("-empty$", "", sub("^v", "", fn))
    # Compare numerically and keep the exact directory name, including a dev hyphen.
    numbers <- numeric_version(versions)
    return(versions[[match(max(numbers), numbers)]])
  }
  fn <- .remote_version_latest_filter(fn, type, label)
  .remote_version_latest_extract(fn, label)
}

#' @title Filter filenames down to ones that match expected version format
#' @description Applies backend-specific glob patterns that describe how version
#'   filenames should look for the provided label.
#' @inheritParams .remote_version_latest_get
#' @return Character vector of filenames that match the expected pattern.
#' @keywords internal
#' @noRd
.remote_version_latest_filter <- function(fn, type, label) {
  if (.is_len_0(fn)) {
    return(character(0L))
  }
  version_format_regex_dev_n <- .remote_version_latest_filter_get_regex(
    type,
    label
  )
  grep(version_format_regex_dev_n, fn, value = TRUE)
}

#' @title Build regex describing versioned filenames
#' @description Converts the configured version format into a regex that can
#'   match filenames/asset names for the requested label.
#' @inheritParams .remote_version_latest_get
#' @return Regex string suitable for `grep()` matching.
#' @keywords internal
#' @noRd
.remote_version_latest_filter_get_regex <- function(type, label) {
  version_format <- .yml_metadata_get_version_format(NULL)
  version_format_regex <- gsub("major", "\\\\d\\+", version_format)
  version_format_regex <- gsub("minor", "\\\\d\\+", version_format_regex)
  version_format_regex <- gsub("patch", "\\\\d\\+", version_format_regex)
  version_format_regex <- gsub("\\.dev$|\\-dev", "", version_format_regex)
  version_format_regex <- paste0(label, "-v", version_format_regex)
  if (type == "github") {
    version_format_regex <- paste0(
      paste0(version_format_regex, ".zip"),
      "|",
      paste0(version_format_regex, "-empty.zip")
    )
  }
  utils::glob2rx(version_format_regex)
}

#' @title Extract semantic versions from filenames
#' @description Pulls the version component out of filenames and validates that
#'   every extracted version matches the configured format.
#' @inheritParams .remote_version_latest_get
#' @return Latest version string or empty vector when parsing fails.
#' @keywords internal
#' @noRd
.remote_version_latest_extract <- function(fn, label) {
  if (.is_len_0(fn)) {
    return(character(0L))
  }
  fn_no_zip <- sub("\\.zip$", "", fn)
  version_vec <- sub(".*-v(.*)", "\\1", fn_no_zip)
  version_vec <- gsub("-empty", "", version_vec)
  version_vec <- setdiff(version_vec, "")
  if (.is_len_0(version_vec)) {
    return(character(0L))
  }
  version_format_correct <- try(
    vapply(
      version_vec,
      function(x) .version_format_check(x),
      logical(1)
    ) |>
      all(),
    silent = TRUE
  )
  if (inherits(version_format_correct, "try-error")) {
    return(character(0L))
  }
  .version_get_latest(version_vec)
}

#' @title Read remote VERSION file entries for a specific label
#' @description Parses the remote VERSION file and extracts the line matching
#'   the supplied label.
#' @param remote_pre Backend-specific parent remote.
#' @param type Remote backend identifier.
#' @param label Directory label whose VERSION entry should be retrieved.
#' @return Character version string (without suffix) or empty vector.
#' @keywords internal
#' @noRd
.remote_get_version_latest_label_non_project_file <- function(
  remote_pre,
  type,
  label
) {
  version_file <- .remote_get_version_file(type, remote_pre)
  .remote_get_version_latest_label_non_project_file_extract(
    version_file,
    label
  )
}

#' @title Extract a single label entry from a VERSION file
#' @description Finds the VERSION line matching the label and returns the
#'   version (without any trust asterisks).
#' @param version_file Character vector representing the remote VERSION file.
#' @param label Directory label to match.
#' @return Version string (without suffix) or empty vector when missing.
#' @keywords internal
#' @noRd
.remote_get_version_latest_label_non_project_file_extract <-
  function(version_file, label) {
    match_str <- utils::glob2rx(label) |>
      (\(x) gsub("\\$", "", x))() |>
      paste0(": ")
    label_regex <- grep(match_str, version_file, value = TRUE)
    if (.is_len_0(label_regex)) {
      return(character(0L))
    }
    # Extract version, removing the asterisk if present
    version_with_possible_asterisk <-
      gsub(match_str, "", label_regex) |> trimws()
    # Remove asterisk for version comparison purposes but don't mark as trusted
    gsub("\\*$", "", version_with_possible_asterisk) |> .version_v_rm()
  }


# ==========================
# Get the most recent remote
# ==========================

#' @title Retrieve metadata for the most recently modified remote asset
#' @description Delegates to backend-specific helpers that locate the newest
#'   remote object when multiple candidates exist.
#' @param remote_final Backend-specific final remote handle.
#' @param type Remote backend identifier.
#' @return Backend-specific object describing the newest remote.
#' @keywords internal
#' @noRd
.remote_get_recent <- function(remote_final, type) {
  switch(
    type,
    "local" = ,
    "s3" = ,
    "hf" = .remote_get_recent_local(remote_final),
    "github" = .remote_get_recent_github(remote_final)
  )
}

#' @title Placeholder for local recent-remote detection
#' @description Currently unimplemented; calling will throw an error.
#' @param remote_final Backend-specific remote handle.
#' @return No return value; always errors.
#' @keywords internal
#' @noRd
.remote_get_recent_local <- function(remote_final) {
  stop("Not defined yet")
}

#' @title Placeholder for GitHub recent-remote detection
#' @description Currently unimplemented; calling will throw an error.
#' @param remote_final Backend-specific remote handle.
#' @return No return value; always errors.
#' @keywords internal
#' @noRd
.remote_get_recent_github <- function(remote_final) {
  stop("Not defined yet")
}

# ========================
# Detect whether a remote is version or latest
# based on the remote itself
# ========================

#' @title Detect whether a remote handle represents a versioned or latest structure
#' @description Dispatches to backend-specific helpers that inspect the remote
#'   handle and attempt to classify it as `version` or `latest`.
#' @param remote Backend-specific remote handle.
#' @param type Remote backend identifier.
#' @return Character scalar: "version" or "latest".
#' @keywords internal
#' @noRd
.remote_detect_structure <- function(remote, type) {
  switch(
    type,
    "local" = ,
    "s3" = ,
    "hf" = .remote_detect_structure_local(remote),
    "osf" = .remote_detect_structure_osf(remote),
    "github" = .remote_detect_structure_github(remote)
  )
}

#' @title Detect structure for local remotes
#' @description Uses the basename of the remote path to decide whether it looks
#'   like a semantic version.
#' @param remote Character path to the local remote.
#' @return "version" or "latest" depending on format.
#' @keywords internal
#' @noRd
.remote_detect_structure_local <- function(remote) {
  version_format_correct <- try(
    .version_format_check(basename(remote)),
    silent = TRUE
  )
  if (inherits(version_format_correct, "try-error")) {
    return("latest")
  }
  "archive"
}

#' @title Detect structure for OSF remotes
#' @description This function has been removed as OSF support is no longer available.
#' @param remote OSF remote object (deprecated).
#' @return Always errors indicating OSF is not supported.
#' @keywords internal
#' @noRd
.remote_detect_structure_osf <- function(remote) {
  stop("OSF remote support has been removed from projr")
}

#' @title Detect structure for GitHub remotes
#' @description Uses the stored asset name to decide whether the asset
#'   represents a specific version archive.
#' @param remote GitHub remote object.
#' @return "version" or "latest".
#' @keywords internal
#' @noRd
.remote_detect_structure_github <- function(remote) {
  version_remote <- .version_get_remote_github(remote)
  if (is.null(version_remote)) "latest" else "archive"
}

#' @title Extract version string embedded in a remote handle
#' @description Dispatches to backend-specific helpers that can parse version
#'   identifiers directly from remote handles.
#' @param remote Backend-specific remote object.
#' @param type Remote backend identifier.
#' @return Character version string or `NULL` when parsing fails.
#' @keywords internal
#' @noRd
.version_get_remote <- function(remote, type) {
  switch(
    type,
    "github" = .version_get_remote_github(remote),
    "local" = ,
    "s3" = ,
    "hf" = .version_get_remote_local(remote),
    stop("type not recognized")
  )
}

#' @title Extract version from a local remote path
#' @description Parses the basename of a local remote path and validates it as a
#'   version string.
#' @param remote Character path representing the remote directory.
#' @return Character version string or `NULL` when invalid.
#' @keywords internal
#' @noRd
.version_get_remote_local <- function(remote) {
  version <- basename(remote)
  version_format_correct <- try(
    .version_format_check(version),
    silent = TRUE
  )
  if (inherits(version_format_correct, "try-error")) {
    return(NULL)
  }
  version
}

#' @title Extract version from a GitHub asset name
#' @description Pulls the semantic version out of a GitHub asset filename such
#'   as `label-v1.2.3.zip`.
#' @param remote GitHub remote object (list with `fn`).
#' @return Character version string or `NULL` when invalid.
#' @keywords internal
#' @noRd
.version_get_remote_github <- function(remote) {
  version <- sub(".*-v(.*)\\.zip$", "\\1", remote[["fn"]])
  version_format_correct <- try(
    .version_format_check(version),
    silent = TRUE
  )
  if (inherits(version_format_correct, "try-error")) {
    return(NULL)
  }
  version
}
