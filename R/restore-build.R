#' Restore the files used by a checked-out build
#'
#' `projr_restore()` restores raw inputs from the GitHub release published by
#' `projr_build_patch(archive_github = TRUE)` and the other production builds,
#' or from a registered local, GitHub, S3 or Hugging Face archive.
#' Run it inside the checked-out project. It verifies file paths and hashes before
#' installing the inputs. Files already matching the recorded snapshot are kept.
#' With no explicit destination, it can also retrieve inputs from the exact
#' Zenodo record or draft logged by the build. A draft requires a token with
#' access to that deposition. If its current files differ from the recorded
#' names or hashes, restoration from the draft stops before installing them,
#' including with `clear = TRUE`.
#'
#' On Windows without long-path support, projr stops before downloading if a
#' planned file path would reach 260 characters (248 for its folder). Move the
#' project to a shorter location or enable long paths (`LongPathsEnabled` in
#' the registry, with R 4.2 or later, and `git config core.longpaths true`).
#' Set `PROJR_CHECK_PATH_LENGTH=FALSE` to skip the check.
#'
#' @param label Character vector of directory or file group labels, such as
#'   `"raw-data"` or `"files-raw"`. Defaults to all raw directories and raw file groups.
#' @param version Character. An exact production build version. By default projr
#'   reads the checkout's version. On the follow-up development commit it uses
#'   the most recent completed build record in the checkout.
#' @param destination Character. A unique archive title registered in the
#'   checkout or the selected build's configuration. Use `"local:reports"` or
#'   `"github:reports"` when more than one backend registers `reports`. The
#'   recorded path or release tag for that build takes precedence. Omit this
#'   argument to use the one remote whose `content` lists the labels, or else
#'   the GitHub release `archive` (the local `archive` if registered without a
#'   GitHub `archive`). To migrate a bare GitHub tag, register the tag with
#'   [projr_yml_remote_add_github()] and supply its title. For a direct
#'   download, use [projr_get_github()] with `repo` and `tag`.
#' @param clear Logical. Allow replacement of existing input files that differ
#'   from the snapshot, including extra files. The default fills missing files
#'   and stops if local changes would be lost.
#' @return Invisibly returns `TRUE` after restoring and verifying the selected
#'   directories and file groups, or `FALSE` if no labels are selected.
#' @rdname projr_restore
#' @export
#' @examples
#' # A minimal project in the temporary directory
#' dir <- file.path(tempdir(), "projr-example-restore")
#' dir.create(dir)
#' old_wd <- setwd(dir)
#' writeLines(
#'   c(
#'     "directories:",
#'     "  raw-data:",
#'     "    path: _raw_data",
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
#' # Archive the raw data and output in a local folder
#' projr_yml_dest_add_local("archive", content = c("raw-data", "output"), path = "_archive")
#' dir.create("_raw_data")
#' writeLines("a,b", "_raw_data/data.csv")
#' \donttest{
#' # Builds take a few seconds
#' \dontshow{old_opt <- options(projr.supervise = FALSE, repos = character())}
#' \dontshow{tryCatch(}
#' projr_build_patch(msg = "First build", project = dir)
#' \dontshow{, finally = options(old_opt))}
#' # Delete the raw data, then restore it from the archive
#' unlink("_raw_data", recursive = TRUE)
#' projr_restore(label = "raw-data", destination = "archive")
#' list.files("_raw_data")
#' }
#' setwd(old_wd)
#' unlink(dir, recursive = TRUE)
projr_restore <- function(
  label = NULL,
  version = NULL,
  destination = NULL,
  clear = FALSE
) {
  .restore_run(label, version, destination, clear)
}

.restore_run <- function(
  label,
  version,
  destination,
  clear,
  patterns = NULL,
  if_empty = FALSE
) {
  restore_clients <- .s3_client_scope()
  on.exit(restore_clients(), add = TRUE)
  .assert_chr(label)
  .assert_string(destination)
  .assert_flag(clear, TRUE)
  root <- .path_get()
  restore <- function(check_only) {
    .restore_checkout(
      label,
      version,
      destination,
      clear,
      check_only,
      patterns,
      if_empty
    )
  }
  if (!.build_lock_is_own(.build_lock_path(root))) {
    current <- restore(check_only = TRUE)
    if (!is.null(current)) return(invisible(current))
  }
  release <- .build_lock_acquire(root)
  on.exit(release(), add = TRUE)
  .project_state_upgrade(root)
  restore(check_only = FALSE)
}

.restore_labels <- function(
  label,
  version,
  destination,
  groups = .yml_files_get(expand = FALSE)
) {
  labels <- label %||% .files_raw_labels()
  if (!length(labels) && !is.null(destination)) {
    # Even a no-op restore must reject a misspelled or ambiguous archive.
    record <- .buildlog_record(version %||% .version_completed_file())
    .restore_destination(labels, destination, .restore_recorded_remotes(record))
  }
  if (length(label)) {
    .assert_directory_labels(labels)
    .assert_in(
      labels,
      c(names(.yml_get(NULL)[["directories"]]), names(groups)),
      TRUE
    )
  }
  unique(labels)
}

# An in-place restore may touch only names recorded for this version. Extra
# matches in the checkout are independent even when clear = TRUE.
.restore_group_paths <- function(label, files) {
  paths <- names(files) %||% character()
  allowed <- .files_check(candidates = paths)[[label]]$paths
  if (!all(paths %in% allowed)) {
    stop("Archive contains undeclared paths for ", label, ".", call. = FALSE)
  }
  paths
}

.restore_checkout <- function(
  label,
  version,
  destination,
  clear,
  check_only,
  patterns,
  if_empty
) {
  groups <- .yml_files_get(expand = FALSE)
  labels <- .restore_labels(label, version, destination, groups)
  if (!length(labels)) {
    return(invisible(FALSE))
  }
  virtual <- intersect(labels, names(groups))
  if (!is.null(patterns) && !length(virtual)) {
    stop(
      'version = "current" supports files only for a file group.',
      call. = FALSE
    )
  }
  .dir_require_writable_labels(setdiff(labels, virtual), "restore")
  version <- .restore_build_version(version)
  record <- .buildlog_record(version)
  recorded <- .restore_recorded_remotes(record)
  use_recorded_source <- is.null(destination)
  missing_version <- !.version_exists()
  if (missing_version) {
    .project_write_path(.path_get("VERSION"))
  }
  if (
    missing_version &&
      is.na(Sys.getenv("PROJR_BUILD_VERSION", unset = NA_character_))
  ) {
    # Resolve @version in directory paths before the recovered VERSION is installed.
    Sys.setenv(PROJR_BUILD_VERSION = version)
    on.exit(Sys.unsetenv("PROJR_BUILD_VERSION"), add = TRUE)
  }

  # The checkout's own manifest records what each label should contain.
  project <- list(
    type = "metadata",
    store = .manifest_project_dir(),
    csv = .path_get("manifest.csv")
  )
  snapshots <- lapply(labels, function(label) {
    .restore_build_snapshot(project$store, project$csv, label, version)
  })
  if (is.null(patterns) && !if_empty) {
    for (i in which(labels %in% virtual)) {
      name <- labels[[i]]
      groups[[name]]$paths <- .restore_group_paths(name, snapshots[[i]]$files)
    }
  }
  paths <- vapply(
    labels,
    function(label) {
      if (label %in% virtual) {
        .path_get()
      } else {
        projr_path_get_dir(
          label,
          staged = FALSE,
          format = "absolute",
          create = FALSE
        )
      }
    },
    character(1)
  )
  .restore_build_check_paths(
    paths[setdiff(labels, virtual)],
    cache_parents = .yml_dir_get_label_cache(NULL)
  )
  select <- list()
  if (!is.null(patterns) || if_empty) {
    keep <- rep(TRUE, length(labels))
    for (i in seq_along(labels)) {
      name <- labels[[i]]
      if (!name %in% virtual) {
        keep[i] <- !length(.source_local_files(name, path = paths[[i]]))
        next
      }
      files <- snapshots[[i]]$files
      if (is.null(files)) {
        stop(
          "Selecting files requires the checkout manifest for ",
          name,
          ".",
          call. = FALSE
        )
      }
      picked <- unname(.source_select(
        names(files),
        files = patterns,
        context = name
      ))
      picked <- .restore_group_paths(name, files[picked])
      if (if_empty) {
        picked <- setdiff(picked, .build_files_present(picked))
      }
      keep[i] <- length(picked) > 0L
      select[[name]] <- picked
      groups[[name]]$paths <- picked
    }
    if (!any(keep)) {
      return(invisible(TRUE))
    }
    labels <- labels[keep]
    paths <- paths[keep]
    snapshots <- snapshots[keep]
  }
  # Populated labels skipped by if-empty can belong to another archive.
  destination <- .restore_destination(
    labels,
    destination,
    recorded
  )
  archive <- recorded[[destination$type]][[destination$title]] %||%
    .yml_get(NULL)$remotes[[destination$type]][[destination$title]]
  cas <- identical(archive$structure, "cas")
  # CAS verifies the complete tree before installing a subset.
  if (!cas && length(select)) {
    for (i in which(labels %in% names(select))) {
      picked <- select[[labels[[i]]]]
      snapshots[[i]]$files <- snapshots[[i]]$files[picked]
    }
  }
  stores <- .content_cache_roots()
  reserved <- lapply(
    labels,
    function(label) {
      if (!label %in% virtual) {
        .content_cache_protect(
          paths[[label]],
          allow_parent = TRUE,
          stores = stores
        )
      }
    }
  )
  local_hashes <- function(i) {
    label <- labels[[i]]
    files <- snapshots[[i]]$files
    if (label %in% virtual) {
      .restore_build_hashes(
        paths[[i]],
        expected = files,
        only = .build_files_present(unname(groups[[label]]$paths))
      )
    } else {
      .restore_checkout_hashes(paths[[i]], files, reserved[[i]])
    }
  }
  if (check_only) {
    if (cas || missing_version || !all(dir.exists(paths))) {
      return(NULL)
    }
    for (i in seq_along(labels)) {
      files <- snapshots[[i]]$files
      if (
        is.null(files) ||
          (length(files) &&
            !all(file.exists(file.path(paths[[i]], names(files))))) ||
          !identical(
            local_hashes(i),
            files
          )
      ) {
        return(NULL)
      }
    }
    .cli_success(
      "Verified {paste(labels, collapse = ', ')} for build {version}"
    )
    return(TRUE)
  }
  for (i in seq_along(labels)) {
    .path_assert_length(file.path(paths[[i]], names(snapshots[[i]]$files)))
  }
  workspace <- tempfile("projr-restore-")
  fs::dir_create(workspace)
  on.exit(unlink(workspace, recursive = TRUE, expand = FALSE), add = TRUE)
  .cli_info("Checking {paste(labels, collapse = ', ')} against build {version}")
  existing <- stats::setNames(
    lapply(seq_along(labels), local_hashes),
    labels
  )
  todo <- cas |
    !vapply(
      seq_along(labels),
      function(i) {
        dir.exists(paths[i]) && identical(existing[[i]], snapshots[[i]]$files)
      },
      logical(1)
    )
  # Recorded empty directories need no release access.
  release <- cas |
    todo &
      vapply(
        snapshots,
        function(snapshot) {
          is.null(snapshot$files) || length(snapshot$files) > 0L
        },
        logical(1)
      )
  cache_enabled <- .content_cache_enabled(labels)
  cache_root <- if (any(cache_enabled)) .content_cache_root()
  cached <- misses <- cache_records <- list()
  cache_stages <- character()
  on.exit(
    unlink(
      cache_stages[!dir.exists(file.path(cache_stages, "original"))],
      recursive = TRUE,
      expand = FALSE
    ),
    add = TRUE
  )
  if (!is.null(cache_root)) {
    for (i in which(release & cache_enabled)) {
      label <- labels[[i]]
      files <- snapshots[[i]]$files
      shape <- NULL
      if (cas) {
        identity <- .source_remote_identity(
          destination$type,
          destination$title,
          archive,
          record,
          version
        )
        if (is.null(identity)) {
          next
        }
        key <- .stage_digest(list(identity, label, version))
        cache_records[[label]] <- .content_cache_record("restore", key)
        shape <- .content_cache_record_read(cache_records[[label]])
        if (is.null(shape)) {
          # An exact, unfiltered source fetch from the same CAS archive may
          # already have verified the entire tree, including empty folders.
          source_key <- .stage_digest(list(identity, label, version, NULL))
          shape <- .content_cache_record_read(.content_cache_record(
            "source",
            source_key
          ))
        }
        if (is.null(shape$tree) || !identical(shape$files, files)) {
          next
        }
      }
      if (is.null(files)) {
        next
      }
      path <- paths[[i]]
      # Stage on the destination filesystem for the install's final rename.
      parent <- if (label %in% virtual) path else dirname(path)
      fs::dir_create(parent)
      stage <- .dir_create_private(".projr-get-", parent)
      cache_stages <- c(cache_stages, stage)
      dest <- file.path(stage, "new")
      missing <- .content_cache_stage(
        cache_root,
        dest,
        files,
        shape$directories,
        shape$tree
      )
      if (length(missing)) {
        misses[[label]] <- missing
        next
      }
      .content_cache_check_payload(dest, reserved[[i]])
      cached[[label]] <- list(
        stage = stage,
        files = files,
        tree = shape$tree,
        directories = shape$directories
      )
      release[[i]] <- FALSE
    }
  }
  sources <- list(project)
  producer <- list()
  tryCatch(
    {
      if (any(release)) {
        origins <- if (use_recorded_source && !cas) {
          .restore_zenodo_sources(record, project, labels[release])
        }
        registered <- destination$registered
        resolved <- tryCatch(
          .get_resolve(
            destination$type,
            if (!registered) .gh_repo_get(),
            if (registered) destination$title,
            if (!registered) destination$title,
            labels[release],
            version,
            workspace,
            metadata = project
          ),
          error = function(e) {
            if (
              inherits(e, "projr_remote_pruned") ||
                !all(labels[release] %in% names(origins))
            ) {
              stop(e)
            }
            .cli_debug("Archive unavailable: {conditionMessage(e)}")
            NULL
          }
        )
        resolved_sources <- resolved$sources %||% sources
        unavailable <- vapply(
          resolved_sources,
          function(source) source$type == "local" && !dir.exists(source$root),
          TRUE
        )
        if (any(unavailable) && !all(labels[release] %in% names(origins))) {
          stop(
            "Local archive ",
            destination$title,
            " not found at ",
            resolved_sources[[which(unavailable)[1L]]]$root,
            ". Make it available on this machine or choose another destination.",
            call. = FALSE
          )
        }
        sources <- c(resolved_sources[!unavailable], unname(origins))
        producer <- resolved$producer %||% producer
      }
      # A missing checkout snapshot can be supplied by the archive.
      for (i in which(release & labels %in% virtual)) {
        if (!is.null(snapshots[[i]]$files)) {
          next
        }
        label <- labels[[i]]
        archive <- utils::tail(
          Filter(function(s) s$type != "zenodo", sources),
          1L
        )[[1L]]
        recovered <- .restore_build_snapshot(
          archive$store,
          archive$csv,
          label,
          version
        )
        groups[[label]]$paths <- .restore_group_paths(label, recovered$files)
        existing[[label]] <- NULL
      }
      producer$hashing <- .yml_settings_hashing()
      if (any(todo)) {
        .get_install(
          sources,
          labels[todo],
          version,
          producer,
          workspace,
          clear && !if_empty,
          workspace,
          paths = paths[todo],
          option = "clear",
          existing_hashes = if (!if_empty && !length(select)) existing,
          select = select,
          cached = cached,
          cache_root = cache_root,
          cache_labels = labels[cache_enabled],
          cache_records = cache_records,
          preserve_source_stages = TRUE,
          file_groups = groups[intersect(virtual, labels[todo])]
        )
      }
    },
    error = function(e) .content_cache_error(e, misses)
  )
  # Record snapshots recovered from the release in the checkout's manifest.
  recovered <- list()
  for (i in which(release & vapply(snapshots, \(x) is.null(x$files), TRUE))) {
    archive <- utils::tail(
      Filter(function(source) source$type != "zenodo", sources),
      1L
    )[[1L]]
    snapshot <- .restore_build_snapshot(
      archive$store,
      archive$csv,
      labels[i],
      version
    )
    rows <- snapshot$rows
    first <- snapshot$versions[1L]
    if (
      first != version &&
        is.null(.restore_build_snapshot(
          project$store,
          project$csv,
          labels[i],
          first
        ))
    ) {
      original <- rows
      original$version <- first
      rows <- rbind(original, rows)
    }
    recovered[[labels[i]]] <- rows
  }
  if (length(recovered)) {
    .manifest_store_write(do.call(rbind, recovered), project$store, project$csv)
  }
  if (missing_version) {
    # The format in this checkout can differ from the recorded release.
    writeLines(version, .path_get("VERSION"))
  }
  if (!any(todo)) {
    .cli_success(
      "Verified {paste(labels, collapse = ', ')} for build {version}"
    )
  }
  invisible(TRUE)
}

# Only the concrete record used by the original build is eligible. The build's
# checkout manifest still decides exactly which paths and bytes may be installed.
.restore_zenodo_sources <- function(record, project, labels) {
  sources <- list()
  for (label in labels) {
    origin <- record$raw_sources[[label]]
    if (
      !.is_string(origin$remote) ||
        !startsWith(origin$remote, "zenodo:") ||
        !.is_string(origin$version) ||
        !grepl("^(draft:)?[0-9]+$", origin$version)
    ) {
      next
    }
    title <- sub("^zenodo:", "", origin$remote)
    definition <- record$yml$remotes$zenodo[[title]]
    if (is.null(definition)) {
      next
    }
    if (startsWith(origin$version, "draft:")) {
      draft <- sub("^draft:", "", origin$version)
      if (!identical(as.character(definition$draft), draft)) {
        next
      }
      definition$draft <- draft
    } else {
      definition$record <- origin$version
      definition$draft <- NULL
    }
    definition$concept <- NULL
    sources[[label]] <- list(
      type = "zenodo",
      label = label,
      definition = definition,
      version = origin$version,
      root = origin$root,
      files = if (length(origin$files)) unlist(origin$files),
      store = project$store,
      csv = project$csv
    )
  }
  sources
}

.restore_build_version <- function(version) {
  # Recover old releases by their recorded spelling. A later format can
  # mistake a completed release for a development version, or reject it.
  history <- .version_history_releases()
  recorded <- sub("^v?", "v", history)
  if (is.null(version) && .version_exists()) {
    current <- .version_v_add(.version_read_desc() %||% .version_read_file())
    if (current %in% recorded) {
      return(current)
    }
    if (!.version_check_error_free(current)) {
      base <- sub("[.-][0-9]+$", "", current)
      if (base %in% recorded) {
        return(base)
      }
    }
    version <- .version_completed_file()
  }
  version <- version %||% .buildlog_last_version()
  if (is.null(version)) {
    stop(
      "No completed build recorded in this checkout. Supply version.",
      call. = FALSE
    )
  }
  version <- .version_v_add(version)
  if (!version %in% recorded) {
    .version_check(version)
  }
  version
}

.version_completed_file <- function() {
  if (.version_exists()) {
    components <- .version_format_list_get(NULL)$component
    if (length(.version_current_vec_get()) != length(components)) {
      return(.version_get_v())
    }
  }
  NULL
}

.buildlog_last_version <- function() {
  versions <- .buildlog_versions()
  if (length(versions)) {
    return(versions[[1L]])
  }
  for (path in .buildlog_legacy_paths) {
    versions <- .buildlog_legacy_versions(path)
    if (length(versions)) {
      return(versions[[1L]])
    }
  }
  NULL
}

.buildlog_legacy_versions <- function(path, read = .buildlog_read_legacy) {
  text <- read(path)
  if (is.null(text)) {
    return(character())
  }
  lines <- strsplit(text, "\n", fixed = TRUE)[[1L]]
  headers <- lines[.buildlog_legacy_headers(lines)]
  sub("^#{2,4} (v[0-9.-]+):.*$", "\\1", headers)
}

.restore_build_snapshot <- function(store, csv, label, version) {
  id <- NULL
  if (.manifest_store_ready(store)) {
    index <- .manifest_store_index(store, label)
    hit <- match(version, index$version)
    if (is.na(hit)) {
      return(NULL)
    }
    id <- index$snapshot[hit]
    versions <- index$version[index$snapshot == id]
    row <- index[hit, , drop = FALSE]
    if (!file.exists(file.path(store, .remote_manifest_snapshots(row)))) {
      return(list(id = id))
    }
    rows <- .manifest_store_expand(row, store)
  } else {
    history <- .manifest_read(csv)
    history <- history[history$label == label, , drop = FALSE]
    rows <- history[history$version == version, , drop = FALSE]
    if (!nrow(rows)) {
      return(NULL)
    }
    files <- .restore_build_files(rows)
    canonical <- tempfile()
    on.exit(unlink(canonical, expand = FALSE))
    .manifest_store_write_files(
      rows[nzchar(rows$fn), , drop = FALSE],
      canonical
    )
    id <- digest::digest(file = canonical, algo = "sha256")
    groups <- split(history, history$version)
    versions <- names(Filter(
      function(x) identical(.restore_build_files(x), files),
      groups
    ))
  }
  numbers <- numeric_version(sub("^v", "", versions))
  versions <- versions[order(numbers, versions, method = "radix")]
  selected <- match(version, versions)
  list(
    files = .restore_build_files(rows),
    versions = versions[seq_len(selected)],
    later_versions = versions[-seq_len(selected)],
    rows = rows,
    id = id
  )
}

# A later upload can repair an archive when its index identifies the exact
# snapshot independently recorded by the requested build.
.restore_matching_versions <- function(store, label, snapshot) {
  if (is.null(snapshot$id) || !.manifest_store_ready(store)) {
    return(character())
  }
  index <- .manifest_store_index(store, label)
  index$version[index$snapshot == snapshot$id]
}

.restore_build_files <- function(rows) {
  files <- rows$fn
  if (identical(files, "") && identical(rows$hash, "")) {
    return(character())
  }
  if (
    !is.character(files) ||
      !is.character(rows$hash) ||
      anyNA(files) ||
      any(!nzchar(files)) ||
      anyDuplicated(files) ||
      !all(.path_rel_is_safe(files)) ||
      anyNA(rows$hash) ||
      any(!.hash_is_valid(rows$hash))
  ) {
    stop("Invalid file list in build snapshot.", call. = FALSE)
  }
  hashes <- stats::setNames(rows$hash, files)
  hashes[order(files, method = "radix")]
}

.restore_source_stages <- function(path, expected, reserved) {
  if (!dir.exists(path)) {
    return(character())
  }
  expected <- expected %||% character()
  walk <- function(directory, prefix) {
    children <- as.character(fs::dir_ls(
      directory,
      type = "directory",
      all = TRUE
    ))
    paths <- paste0(prefix, basename(children), recycle0 = TRUE)
    keep <- !paths %in% reserved
    paths <- paths[keep]
    children <- children[keep]
    stages <- startsWith(basename(paths), ".projr-source-")
    for (i in which(stages)) {
      # A legacy snapshot may explicitly include files or empty directories here.
      stages[i] <- !paths[i] %in% expected &&
        !any(startsWith(expected, paste0(paths[i], "/")))
    }
    c(
      paths[stages],
      unlist(
        Map(
          walk,
          children[!stages],
          paste0(paths[!stages], "/", recycle0 = TRUE)
        ),
        use.names = FALSE
      )
    )
  }
  walk(path, "")
}

.restore_checkout_hashes <- function(path, expected, reserved) {
  stages <- .restore_source_stages(path, names(expected), reserved)
  exclude <- .regex_escape(c(reserved, stages))
  .restore_build_hashes(
    path,
    expected = expected,
    dir_exc = if (length(exclude)) exclude
  )
}

.restore_build_hashes <- function(
  path,
  hashing = .yml_settings_hashing(),
  expected = NULL,
  dir_exc = NULL,
  only = NULL
) {
  if (!dir.exists(path)) {
    return(character())
  }
  files <- only %||% .hash_dir_files(path, dir_exc, allow_links = FALSE)
  if (!length(files)) {
    return(character())
  }
  files <- sort(files, method = "radix")
  engine <- hashing$approach %||% "cpp"
  cores <- hashing$cores %||% 1L
  algorithm <- hashing$algorithm %||% "blake3"
  prefix <- TRUE
  spec <- if (!is.null(expected)) .hash_spec_detect(expected)
  if (!is.null(spec) && !isTRUE(spec$mixed)) {
    algorithm <- spec$algorithm
    prefix <- spec$prefix
  } else if (isTRUE(spec$mixed) && !is.null(names(expected))) {
    out <- character(length(files))
    names(out) <- files
    specs <- lapply(match(files, names(expected)), function(i) {
      if (!is.na(i)) .hash_spec_one(expected[[i]]) else NULL
    })
    keys <- vapply(
      specs,
      function(s) {
        if (is.null(s)) {
          paste0(algorithm, ":", prefix)
        } else {
          paste0(s$algorithm, ":", s$prefix)
        }
      },
      character(1)
    )
    for (key in unique(keys)) {
      idx <- which(keys == key)
      parts <- strsplit(key, ":", fixed = TRUE)[[1L]]
      out[idx] <- unname(.hash_file(
        file.path(path, files[idx]),
        engine = engine,
        cores = cores,
        algorithm = parts[[1L]],
        prefix = identical(parts[[2L]], "TRUE")
      ))
    }
    return(out)
  }
  stats::setNames(
    unname(.hash_file(
      file.path(path, files),
      engine = engine,
      cores = cores,
      algorithm = algorithm,
      prefix = prefix
    )),
    files
  )
}

.restore_build_check_paths <- function(
  paths,
  action = "restore files into",
  cache_parents = character()
) {
  if (length(cache_parents)) {
    .staging_check_caches()
  }
  .path_write_require(paths, action)
  root <- as.character(fs::path_real(.path_get()))
  paths <- vapply(
    paths,
    function(path) {
      if (file.exists(path) && !dir.exists(path) || fs::link_exists(path)) {
        stop("Restore destination is a file or link: ", path, call. = FALSE)
      }
      parent <- path
      while (!dir.exists(parent)) {
        if (identical(parent, dirname(parent))) {
          stop("No accessible parent for ", path, ".", call. = FALSE)
        }
        parent <- dirname(parent)
      }
      as.character(fs::path_abs(
        fs::path_rel(path, parent),
        start = fs::path_real(parent)
      ))
    },
    character(1)
  )
  stores <- .content_cache_roots()
  direct <- unname(.config_direct_inputs())
  for (i in seq_along(paths)) {
    if (
      length(direct) &&
        any(.path_within(paths[i], direct) | .path_within(direct, paths[i]))
    ) {
      stop(
        "Cannot ",
        action,
        " ",
        paths[i],
        ". It overlaps a read-only direct input.",
        call. = FALSE
      )
    }
    .content_cache_protect(
      paths[i],
      allow_parent = names(paths)[i] %in% cache_parents,
      stores = stores
    )
    if (
      .path_within(root, paths[i]) ||
        .path_within(paths[i], file.path(root, ".git")) ||
        .path_within(paths[i], file.path(root, ".projr")) ||
        .path_within(paths[i], file.path(root, "_projr")) ||
        any(.path_within(paths[-i], paths[i]))
    ) {
      stop(
        "Cannot ",
        action,
        " an overlapping or protected directory: ",
        paths[i],
        call. = FALSE
      )
    }
  }
  invisible(paths)
}

.restore_build_unpack <- function(
  zip,
  directory,
  expected,
  hashing = .yml_settings_hashing(),
  fetch = NULL
) {
  if (length(zip) != 1L || !file.exists(zip)) {
    stop("Missing archive download.", call. = FALSE)
  }
  entries <- if (dir.exists(zip)) {
    list.files(zip, recursive = TRUE, all.files = TRUE)
  } else {
    utils::unzip(zip, list = TRUE)$Name
  }
  files <- entries[!endsWith(entries, "/")]
  if (anyDuplicated(files) || !setequal(files, names(expected))) {
    stop(
      "Archive file list does not match the selected build snapshot.",
      call. = FALSE
    )
  }
  # Extract only the exact, validated paths recorded in the manifest, or the
  # selected ones among them.
  if (!is.null(fetch)) {
    files <- intersect(files, fetch)
    expected <- expected[names(expected) %in% fetch]
  }
  if (dir.exists(zip)) {
    .dir_move_file(files, zip, directory)
  } else {
    .size_check_zip(zip, files)
    .path_assert_length(file.path(directory, files))
    withCallingHandlers(
      utils::unzip(zip, files = files, exdir = directory),
      warning = function(w) stop(conditionMessage(w), call. = FALSE)
    )
  }
  if (
    !identical(
      .restore_build_hashes(directory, hashing, expected = expected),
      expected
    )
  ) {
    stop(
      "Archive file hash does not match the selected build snapshot.",
      call. = FALSE
    )
  }
}

# Historical configurations can declare archives under build.<type>, as in
# .yml_remote_definition(). Resolve the same names before retrieving any data.
.restore_recorded_remotes <- function(record) {
  remotes <- record$yml$remotes
  for (type in .opt_remote_get_type()) {
    legacy <- record$yml$build[[type]]
    extra <- setdiff(names(legacy), names(remotes[[type]]))
    if (length(extra)) {
      remotes[[type]] <- c(remotes[[type]], legacy[extra])
    }
  }
  remotes
}

# Resolve `destination` to a remote type and title. A remote's declared
# `content` lists the labels it holds. Use it to pick the remote, and to stop
# before contacting a remote that cannot supply a label. `recorded` holds the
# remotes in the build's own configuration. Only omission permits an implicit
# GitHub archive.
.restore_destination <- function(labels, destination = NULL, recorded = NULL) {
  remotes <- .yml_get(NULL)[["remotes"]]
  types <- .opt_remote_get_type()
  registry <- recorded %||% list()
  for (type in c(types, .opt_remote_source_type())) {
    extra <- setdiff(names(remotes[[type]]), names(registry[[type]]))
    registry[[type]] <- c(registry[[type]], remotes[[type]][extra])
  }
  known <- unlist(lapply(types, function(type) {
    titles <- names(registry[[type]])
    if (length(titles)) paste0(type, ":", titles)
  }))
  # Discovery uses current declarations. A named historical archive uses
  # the selected build's definition, just as .get_resolve() does.
  if (!is.null(destination)) {
    remotes <- registry
  }
  definition <- function(id) {
    remotes[[sub(":.*$", "", id)]][[sub("^[^:]+:", "", id)]]
  }
  declared <- Filter(function(id) "content" %in% names(definition(id)), known)
  held <- stats::setNames(
    lapply(declared, function(id) {
      def <- definition(id)
      if (identical(def$structure, "cas") && isTRUE(def$content)) {
        labels
      } else {
        .glob_select(unlist(def$content, use.names = FALSE), labels)
      }
    }),
    declared
  )
  if (is.null(destination)) {
    holders <- names(held)[vapply(
      held,
      function(x) all(labels %in% x),
      logical(1L)
    )]
    if (length(holders) > 1L) {
      stop(
        paste(labels, collapse = ", "),
        " is held by ",
        paste(holders, collapse = " and "),
        ". Choose one with destination.",
        call. = FALSE
      )
    }
    if (length(holders)) {
      id <- holders
    } else {
      # Historical default: the GitHub archive, unless only a local one exists.
      id <- if ("local:archive" %in% known && !"github:archive" %in% known) {
        "local:archive"
      } else {
        "github:archive"
      }
    }
    return(list(
      type = sub(":.*$", "", id),
      title = sub("^[^:]+:", "", id),
      registered = id %in% known
    ))
  }
  ref <- .yml_remote_ref_resolve(destination, registry, "destination")
  if (!ref$type %in% types) {
    stop(
      "The ",
      ref$type,
      " remote ",
      ref$title,
      " is read-only. Use projr_source() to fetch from it.",
      call. = FALSE
    )
  }
  id <- paste0(ref$type, ":", ref$title)
  # An empty declaration holds nothing.
  missing <- if (id %in% names(held)) setdiff(labels, held[[id]])
  if (length(missing)) {
    stop(
      "remotes.",
      ref$type,
      ".",
      ref$title,
      ".content does not list ",
      paste(missing, collapse = ", "),
      ".",
      call. = FALSE
    )
  }
  list(type = ref$type, title = ref$title, registered = TRUE)
}
