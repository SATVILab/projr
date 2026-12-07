# Verify every selected label in private before writing to the destination.
# Install by rename once the archive and local destination have been checked.
# `option`
# names the caller's argument that allows replacing local changes.
.get_install <- function(
  sources,
  labels,
  version,
  producer,
  out,
  overwrite,
  workspace,
  paths = file.path(out, labels),
  option = "overwrite",
  existing_hashes = NULL,
  select = NULL,
  require_archive = FALSE
) {
  hashing <- producer$hashing %||%
    list(approach = "cpp", cores = 1L, algorithm = "blake3")
  if (any(fs::link_exists(paths))) {
    stop("Destination is a symbolic link.", call. = FALSE)
  }
  paths <- stats::setNames(vapply(paths, .path_resolve_links, ""), labels)
  protected <- character()
  for (source in sources) {
    if (!is.null(source$cas) && !is.null(source$project)) {
      protected <- c(
        protected,
        file.path(source$project, c(".projr", "_projr", ".git"))
      )
    }
    if (source$type == "local") {
      protected <- c(protected, source$root)
    }
    if (source$type == "project") {
      if (any(fs::path_has_parent(source$root, paths))) {
        stop(
          "The download destination overlaps the source project.",
          call. = FALSE
        )
      }
      dirs <- c(source$dirs, producer$yml$directories)
      for (dir in dirs) {
        if (is.null(dir$path)) {
          next
        }
        path <- .get_remote_target(
          "local",
          "",
          dir,
          NULL,
          version,
          producer$head,
          optional = TRUE
        )
        if (!is.null(path)) {
          protected <- c(
            protected,
            fs::path_abs(fs::path_expand(path), start = source$root)
          )
        }
      }
      protected <- c(
        protected,
        file.path(source$root, c(".git", ".projr", "_projr", "data"))
      )
    }
  }
  for (path in unique(protected)) {
    path <- .path_resolve_links(path)
    if (
      fs::path_has_parent(out, path) ||
        any(fs::path_has_parent(path, paths) | fs::path_has_parent(paths, path))
    ) {
      stop(
        "The download destination overlaps the source: ",
        path,
        call. = FALSE
      )
    }
  }
  local_snapshot <- function(path) {
    .stage_directory(path, hashing$algorithm, hashing$approach, hashing$cores)
  }
  before <- lapply(paths, local_snapshot)
  stages <- moved <- installed <- character()
  snapshots <- if (require_archive) {
    stats::setNames(rep(NA_character_, length(labels)), labels)
  }
  done <- FALSE
  on.exit(
    {
      kept <- character()
      if (!done) {
        unlink(paths[installed], recursive = TRUE, expand = FALSE)
        for (label in moved) {
          backup <- file.path(stages[[label]], "original")
          if (!file.rename(backup, paths[[label]])) {
            warning("Original files retained in ", backup, call. = FALSE)
            kept <- c(kept, label)
          }
        }
      }
      unlink(
        stages[setdiff(names(stages), kept)],
        recursive = TRUE,
        expand = FALSE
      )
    },
    add = TRUE,
    after = FALSE
  )
  for (label in labels) {
    path <- paths[[label]]
    if (file.exists(path) && !dir.exists(path)) {
      stop("Destination is a file or link: ", path, call. = FALSE)
    }
    existing_cached <- existing_hashes[[label]]
    existing_for <- function(target) {
      if (
        !is.null(existing_cached) &&
          (!length(existing_cached) ||
            !length(target) ||
            identical(
              .hash_spec_detect(existing_cached),
              .hash_spec_detect(target)
            ))
      ) {
        return(existing_cached)
      }
      .restore_build_hashes(path, hashing, expected = target)
    }
    # CAS records directory shape as well as file membership. Verify the
    # selected remote before an empty or matching file list can bypass it.
    archives <- Filter(function(source) !is.null(source$cas), sources)
    cas <- Filter(
      function(source) !is.null(.cas_get_reference(source, version, label)),
      archives
    )
    if (length(cas)) {
      roots <- vapply(
        cas,
        function(source) {
          id <- .cas_get_reference(source, version, label)
          index <- source$index
          index$tree[index$reference == id & index$label == label][[1L]]
        },
        ""
      )
      if (length(unique(roots)) > 1L) {
        stop(
          "CAS sources disagree about ",
          label,
          " at ",
          version,
          ".",
          call. = FALSE
        )
      }
      source <- cas[[1L]]
      stages[[label]] <- .dir_create_private(".projr-get-", workspace)
      dest <- file.path(stages[[label]], "new")
      project_sources <- Filter(
        function(s) s$type %in% c("metadata", "project"),
        sources
      )
      expected_hint <- NULL
      for (project in project_sources) {
        candidate <- .restore_build_snapshot(
          project$store,
          project$csv,
          label,
          version
        )
        if (length(candidate$files)) {
          expected_hint <- candidate$files
          break
        }
      }
      snap <- .cas_get_stage(
        source,
        label,
        version,
        dest,
        hashing,
        expected = expected_hint
      )
      for (project in project_sources) {
        expected <- .restore_build_snapshot(
          project$store,
          project$csv,
          label,
          version
        )
        if (
          (!is.null(expected$id) && !identical(expected$id, snap$id)) ||
            (!is.null(expected$files) && !identical(expected$files, snap$files))
        ) {
          stop(
            "Sources disagree about ",
            label,
            " at ",
            version,
            ".",
            call. = FALSE
          )
        }
      }
      existing <- existing_for(snap$files)
      dirs <- .cas_read_dirs(path)
      selected <- .cas_read_dirs(dest)
      if (
        identical(existing, snap$files) &&
          identical(dirs, selected) &&
          dir.exists(path)
      ) {
        unlink(dest, recursive = TRUE, expand = FALSE)
      } else if (
        !overwrite &&
          ((length(existing) &&
            !identical(
              unname(existing),
              unname(snap$files[names(existing)])
            )) ||
            length(setdiff(dirs, selected)))
      ) {
        stop(
          "Local files in ",
          path,
          " differ from ",
          version,
          ". Use ",
          option,
          " = TRUE to replace them.",
          call. = FALSE
        )
      }
      if (require_archive) {
        snapshots[[label]] <- roots[[1L]]
      }
      next
    }
    if (
      length(archives) &&
        all(vapply(
          sources,
          function(s) !is.null(s$cas) || s$type == "metadata",
          TRUE
        ))
    ) {
      stop("No CAS snapshot for ", label, " at ", version, ".", call. = FALSE)
    }
    expected <- NULL
    project_snapshot <- NULL
    found <- FALSE
    preferred <- (producer$record$yml %||% producer$yml)$directories[[
      label
    ]]$source
    priority <- vapply(
      sources,
      function(source) {
        if (source$type == "zenodo") {
          return(5L)
        }
        if (source$type %in% c("metadata", "project")) {
          return(1L)
        }
        selected <- preferred[[source$type]]
        if (
          source$key %in%
            c(names(selected), unlist(selected, use.names = FALSE))
        ) {
          return(2L)
        }
        if (isTRUE(source$preferred) || label %in% source$preferred) {
          return(3L)
        }
        4L
      },
      integer(1)
    )
    for (source in sources[order(priority)]) {
      if (
        !is.null(source$cas) ||
          (source$type == "zenodo" && !identical(source$label, label))
      ) {
        next
      }
      snap <- .restore_build_snapshot(source$store, source$csv, label, version)
      if (source$type %in% c("metadata", "project")) {
        project_snapshot <- snap
      }
      if (
        !is.null(snap$id) &&
          !is.null(project_snapshot$id) &&
          snap$id != project_snapshot$id
      ) {
        stop(
          "Sources disagree about ",
          label,
          " at ",
          version,
          ".",
          call. = FALSE
        )
      }
      if (is.null(snap$files)) {
        if (
          is.null(project_snapshot$files) ||
            (require_archive && !length(project_snapshot$files))
        ) {
          next
        }
        snap <- project_snapshot
      } else {
        snap$versions <- unique(c(snap$versions, project_snapshot$versions))
      }
      if (!is.null(expected) && !identical(expected, snap$files)) {
        stop(
          "Sources disagree about ",
          label,
          " at ",
          version,
          ".",
          call. = FALSE
        )
      }
      expected <- snap$files
      # Only these remote paths are fetched; the full list is still checked.
      snap$fetch <- select[[label]]
      # An empty checkout snapshot needs no payload, except when the caller
      # requires evidence that it was archived.
      if (source$type == "metadata" && (require_archive || length(expected))) {
        next
      }
      if (!source$type %in% c("metadata", "project")) {
        snap$versions <- unique(c(
          snap$versions,
          .restore_matching_versions(source$store, label, snap)
        ))
      }
      existing <- existing_for(expected)
      if (dir.exists(path) && identical(existing, expected)) {
        found <- TRUE
        break
      }
      if (
        !overwrite &&
          length(existing) &&
          !identical(unname(existing), unname(expected[names(existing)]))
      ) {
        stop(
          "Local files in ",
          path,
          " differ from ",
          version,
          ". Use ",
          option,
          " = TRUE to replace them.",
          call. = FALSE
        )
      }
      if (is.na(stages[label])) {
        files <- snap$fetch %||% names(expected)
        .path_assert_length(c(
          file.path(path, files),
          file.path(dirname(path), ".projr-get-00000000", "new", files)
        ))
        stages[[label]] <- .dir_create_private(".projr-get-", workspace)
      }
      dest <- file.path(stages[[label]], "new")
      fs::dir_create(dest)
      if (source$type == "metadata") {
        found <- TRUE
      } else if (source$type == "zenodo") {
        target <- .download_target("zenodo", source$definition)
        if (!identical(target$id, source$version)) {
          stop(
            "Zenodo did not return the recorded version for ",
            label,
            ".",
            call. = FALSE
          )
        }
        if (is.null(source$root) && is.null(source$files)) {
          .download_fetch(target, dest, source$definition$extract)
        } else {
          # Re-apply the recorded selection, as the build installed it.
          full <- file.path(stages[[label]], "download")
          .download_fetch(target, full, source$definition$extract)
          .get_select_move(full, dest, source$root, source$files, label)
        }
        if (
          !identical(
            .restore_build_hashes(dest, hashing, expected = snap$files),
            snap$files
          )
        ) {
          stop(
            "Zenodo ",
            source$version,
            " files for ",
            label,
            " do not match the build manifest.",
            call. = FALSE
          )
        }
        found <- TRUE
      } else if (source$type == "s3") {
        found <- .with_s3_target(
          source$target,
          .get_s3_label(source, label, version, snap, dest, hashing)
        )
      } else if (source$type == "hf") {
        found <- .with_hf_target(
          source$target,
          .get_hf_label(source, label, version, snap, dest, hashing),
          snapshot = source$hf_snapshot
        )
      } else if (source$type == "github") {
        found <- .with_github_token(
          source$token,
          .get_github_label(
            source,
            label,
            version,
            snap,
            dest,
            workspace,
            hashing
          )
        )
      } else {
        found <- .get_local_label(
          source,
          producer,
          label,
          version,
          snap,
          dest,
          hashing,
          archived_empty = require_archive && !length(expected)
        )
      }
      if (found) {
        break
      }
      unlink(dest, recursive = TRUE, expand = FALSE)
    }
    if (!found) {
      stop(
        "No matching files for ",
        label,
        " at ",
        version,
        ". No matching archive was found.",
        call. = FALSE
      )
    }
    if (require_archive) {
      snapshots[[label]] <- snap$id %||% NA_character_
    }
  }
  .pub_check_source_generations(sources)
  install <- names(stages)[dir.exists(file.path(stages, "new"))]
  if (length(install)) {
    fs::dir_create(out)
    lockpath <- file.path(out, ".projr-get.lock")
    .path_check_no_links(out, ".projr-get.lock")
    lock <- filelock::lock(lockpath)
    on.exit(filelock::unlock(lock), add = TRUE)
    if (!identical(before[install], lapply(paths[install], local_snapshot))) {
      stop(
        "The local destination changed while the archive was being read.",
        call. = FALSE
      )
    }
  }
  for (label in install) {
    path <- paths[[label]]
    fs::dir_create(dirname(path))
    stage <- file.path(stages[[label]], "new")
    stages[[label]] <- .dir_create_private(".projr-get-", dirname(path))
    beside <- file.path(stages[[label]], "new")
    # The private workspace and caller-selected directory may be on distinct
    # filesystems. Copy beside the target before the final atomic rename.
    if (!suppressWarnings(file.rename(stage, beside))) {
      fs::dir_copy(stage, beside)
    }
  }
  for (label in install) {
    path <- paths[[label]]
    if (dir.exists(path)) {
      if (!file.rename(path, file.path(stages[[label]], "original"))) {
        stop("Could not move existing ", path, call. = FALSE)
      }
      moved <- c(moved, label)
    }
    if (!file.rename(file.path(stages[[label]], "new"), path)) {
      stop("Could not install ", path, call. = FALSE)
    }
    installed <- c(installed, label)
  }
  done <- TRUE
  .cli_success("Verified {paste(labels, collapse = ', ')} for build {version}")
  if (require_archive) {
    attr(paths, "snapshots") <- snapshots
  }
  paths
}

.get_local_label <- function(
  source,
  producer,
  label,
  version,
  snap,
  dest,
  hashing,
  archived_empty = FALSE
) {
  if (source$type == "project") {
    path <- if (label == "data") "data" else source$dirs[[label]]$path
    if (is.null(path)) {
      return(FALSE)
    }
    path <- .get_remote_target(
      "local",
      label,
      list(path = path),
      NULL,
      version,
      producer$head,
      optional = TRUE
    )
    if (is.null(path)) {
      return(FALSE)
    }
    candidates <- fs::path_abs(fs::path_expand(path), start = source$root)
  } else {
    candidates <- vapply(
      unique(c(version, snap$versions)),
      function(v) {
        .remote_get_path_rel_hierarchy(
          source$root,
          source$append,
          label,
          source$structure,
          v,
          pre = FALSE,
          empty = !length(snap$files)
        )
      },
      character(1)
    )
  }
  for (path in unique(candidates)) {
    if (
      source$type == "project" &&
        !length(snap$files) &&
        !file.exists(path) &&
        !fs::link_exists(path)
    ) {
      return(TRUE)
    }
    if (!dir.exists(path) || fs::link_exists(path)) {
      next
    }
    if (source$type == "local") {
      .path_check_no_links(source$root, fs::path_rel(path, source$root))
    }
    path <- as.character(fs::path_real(path))

    if (
      source$type == "local" && !source$append && source$structure == "latest"
    ) {
      if (!length(snap$files)) {
        latest <- .remote_get_version_latest_label_non_project_file_extract(
          .remote_get_version_file_read(file.path(path, "VERSION")),
          label
        )
        if (
          length(latest) != 1L || !.version_v_add(latest) %in% snap$versions
        ) {
          next
        }
      }
      root <- structure(path, label_at_root = TRUE)
      files <- .remote_file_ls_local(root)
    } else {
      files <- .hash_dir_files(
        path,
        .build_label_get_dir_exc(label),
        allow_links = FALSE
      )
    }
    if (!setequal(files, names(snap$files))) {
      next
    }
    if (length(files)) {
      .dir_copy_file(snap$fetch %||% files, path, dest)
    }
    expected_snap <- .get_expected(snap)
    if (
      identical(
        .restore_build_hashes(dest, hashing, expected = expected_snap),
        expected_snap
      )
    ) {
      return(TRUE)
    }
    unlink(
      file.path(dest, list.files(dest, all.files = TRUE, no.. = TRUE)),
      recursive = TRUE,
      expand = FALSE
    )
  }
  # A versioned archive can record an empty snapshot without a payload
  # directory. Accept this only with a matching archive manifest and no
  # files or links at the corresponding payload paths.
  if (
    archived_empty && source$type == "local" && source$structure == "archive"
  ) {
    paths <- c(candidates, sub("-empty$", "", candidates))
    return(!any(file.exists(paths) | fs::link_exists(paths)))
  }
  FALSE
}

.get_github_label <- function(
  source,
  label,
  version,
  snap,
  dest,
  workspace,
  hashing
) {
  # A recorded empty directory has no payload to transfer.
  if (!length(snap$files)) {
    return(TRUE)
  }
  versions <- unique(c(version, snap$versions))
  candidates <- vapply(
    versions,
    function(v) {
      .remote_get_path_rel_github(
        source$prefix,
        source$append,
        label,
        source$structure,
        v,
        FALSE
      )
    },
    character(1)
  )
  # A concrete tag identifies a release directly, including its latest layout.
  if (isTRUE(source$direct_tag)) {
    candidates <- c(
      candidates,
      .remote_get_path_rel_github(NULL, TRUE, label, "latest", version, FALSE)
    )
  }
  asset <- intersect(candidates, source$assets)
  if (!length(asset)) {
    return(FALSE)
  }
  zip <- .remote_file_get_all_github_httr(
    source$repo,
    source$tag,
    asset[1L],
    workspace,
    token = source$credential,
    asset = source$release$assets[[asset[1L]]]
  )
  .restore_build_unpack(zip, dest, snap$files, hashing, snap$fetch)
  TRUE
}

# Move the files `root` and `files` select from `from` into `to`, removing
# `root` from their paths.
.get_select_move <- function(from, to, root, files, label) {
  paths <- list.files(from, recursive = TRUE, all.files = TRUE)
  picked <- .source_select(paths, root, files, paste0("Restoring ", label))
  for (i in seq_along(picked)) {
    target <- file.path(to, names(picked)[[i]])
    fs::dir_create(dirname(target))
    fs::file_move(file.path(from, picked[[i]]), target)
  }
  invisible(to)
}

# The hashes a fetch must produce: the snapshot, or its selected files.
.get_expected <- function(snap) {
  if (is.null(snap$fetch)) {
    return(snap$files)
  }
  snap$files[names(snap$files) %in% snap$fetch]
}

# Read a label's files for `version` (or an earlier matching snapshot) from an
# S3 source, then verify names and hashes against the snapshot.
.get_s3_label <- function(source, label, version, snap, dest, hashing) {
  # A recorded empty directory has no payload to transfer.
  if (!length(snap$files)) {
    return(TRUE)
  }
  for (v in unique(c(version, snap$versions))) {
    key <- .s3_key(.remote_get_path_rel_hierarchy(
      source$root,
      source$append,
      label,
      source$structure,
      v,
      pre = FALSE,
      empty = FALSE
    ))
    if (!source$append && source$structure == "latest") {
      attr(key, "label_at_root") <- TRUE
    }
    files <- .remote_file_ls_s3(if (nzchar(key)) key else ".")
    if (!setequal(files, names(snap$files))) {
      next
    }
    for (file in snap$fetch %||% files) {
      .s3_get(.s3_key(key, file), .path_join_remote(dest, file))
    }
    expected_snap <- .get_expected(snap)
    if (
      identical(
        .restore_build_hashes(dest, hashing, expected = expected_snap),
        expected_snap
      )
    ) {
      return(TRUE)
    }
    unlink(
      file.path(dest, list.files(dest, all.files = TRUE, no.. = TRUE)),
      recursive = TRUE,
      expand = FALSE
    )
  }
  FALSE
}

# As `.get_s3_label()`, for a Hugging Face repository.
.get_hf_label <- function(source, label, version, snap, dest, hashing) {
  .hf_check_not_publishing(source$root)
  if (!length(snap$files)) {
    return(TRUE)
  }
  for (v in unique(c(version, snap$versions))) {
    key <- .hf_key(.remote_get_path_rel_hierarchy(
      source$root,
      source$append,
      label,
      source$structure,
      v,
      pre = FALSE,
      empty = FALSE
    ))
    if (!source$append && source$structure == "latest") {
      attr(key, "label_at_root") <- TRUE
    }
    files <- .remote_file_ls_hf(if (nzchar(key)) key else ".")
    if (!setequal(files, names(snap$files))) {
      next
    }
    files <- snap$fetch %||% files
    .hf_get_many(
      .hf_key_vec(file.path(key, files)),
      .path_join_remote(dest, files)
    )
    expected_snap <- .get_expected(snap)
    if (
      identical(
        .restore_build_hashes(dest, hashing, expected = expected_snap),
        expected_snap
      )
    ) {
      return(TRUE)
    }
    unlink(
      file.path(dest, list.files(dest, all.files = TRUE, no.. = TRUE)),
      recursive = TRUE,
      expand = FALSE
    )
  }
  FALSE
}
