# Stage on the destination filesystem without creating the destination.
# Install by rename once the archive and local destination have been checked.
# `option` names the caller's argument that allows replacing local changes.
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
  require_archive = FALSE,
  cached = list(),
  cache_root = NULL,
  cache_labels = character(),
  cache_records = list(),
  preserve_source_stages = FALSE,
  file_groups = list(),
  source_staging = FALSE
) {
  hashing <- producer$hashing %||%
    list(approach = "cpp", cores = 1L, algorithm = "blake3")
  if (any(fs::link_exists(paths))) {
    stop("Destination is a symbolic link.", call. = FALSE)
  }
  paths <- stats::setNames(vapply(paths, .path_resolve_links, ""), labels)
  stores <- .content_cache_roots()
  reserved <- lapply(
    paths[setdiff(labels, names(file_groups))],
    .content_cache_protect,
    allow_parent = TRUE,
    stores = stores
  )
  file_paths <- lapply(file_groups, function(group) unname(group$paths))
  physical <- paths[setdiff(labels, names(file_groups))]
  targets <- c(
    physical,
    if (length(file_paths)) {
      .files_targets(unlist(file_paths, use.names = FALSE))
    }
  )
  stage_path <- function(label) {
    path <- paths[[label]]
    if (label %in% names(file_groups)) file.path(path, ".projr") else path
  }
  protected_entries <- function(label, expected) {
    exclude <- reserved[[label]]
    if (preserve_source_stages && !label %in% names(file_groups)) {
      exclude <- c(
        exclude,
        .restore_source_stages(paths[[label]], expected, exclude)
      )
    }
    if (length(exclude)) exclude
  }
  protected <- character()
  for (source in sources) {
    if (!is.null(source$cas) && !is.null(source$project)) {
      # The consumer's registered CAS uses its checkout for lookup. A
      # private download directly under its staging root is expected there.
      staging <- .path_resolve_links(file.path(
        source$project,
        .staging_subtree
      ))
      private <- source_staging &&
        startsWith(basename(out), ".projr-source-") &&
        identical(.path_resolve_links(dirname(out)), staging)
      protected <- c(
        protected,
        file.path(source$project, c(if (!private) ".projr", "_projr", ".git"))
      )
    }
    if (source$type == "local") {
      protected <- c(protected, source$root)
    }
    if (source$type == "project") {
      if (any(fs::path_has_parent(source$root, targets))) {
        stop(
          "The download destination overlaps the source project.",
          call. = FALSE
        )
      }
      dirs <- if (is.null(source$path_version)) {
        c(source$dirs, producer$yml$directories)
      } else {
        source$dirs
      }
      for (dir in dirs) {
        if (is.null(dir$path)) {
          next
        }
        path <- .get_remote_target(
          "local",
          "",
          dir,
          NULL,
          source$path_version %||% version,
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
        any(
          fs::path_has_parent(path, targets) |
            fs::path_has_parent(targets, path)
        )
    ) {
      stop(
        "The download destination overlaps the source: ",
        path,
        call. = FALSE
      )
    }
  }
  local_snapshot <- function(label) {
    if (label %in% names(file_groups)) {
      return(.restore_build_hashes(
        paths[[label]],
        hashing,
        only = .build_files_present(file_paths[[label]])
      ))
    }
    .stage_directory(
      paths[[label]],
      algorithm = hashing$algorithm,
      engine = hashing$approach,
      cores = hashing$cores,
      exclude = protected_entries(label, names(existing_hashes[[label]]))
    )
  }
  stage_for <- function(path) {
    parent <- dirname(path)
    while (!dir.exists(parent)) {
      parent <- dirname(parent)
    }
    .dir_create_private(".projr-get-", parent)
  }
  before <- stats::setNames(lapply(labels, local_snapshot), labels)
  stages <- installed <- installed_files <- keep_existing <- character()
  moved <- list()
  snapshots <- if (require_archive) {
    stats::setNames(rep(NA_character_, length(labels)), labels)
  }
  done <- FALSE
  on.exit(
    {
      kept <- character()
      if (!done) {
        restore <- function(entries) {
          for (entry in rev(entries)) {
            safe <- !entry$label %in% names(file_groups) ||
              tryCatch(
                {
                  .files_targets(.path_force_rel(entry$path, .path_get()))
                  TRUE
                },
                error = function(e) FALSE
              )
            if (!safe || !file.rename(entry$backup, entry$path)) {
              warning(
                "Original files retained in ",
                entry$backup,
                call. = FALSE
              )
              kept <<- c(kept, entry$label)
            }
          }
        }
        is_virtual <- vapply(
          moved,
          function(x) x$label %in% names(file_groups),
          logical(1)
        )
        unlink(installed, recursive = TRUE, expand = FALSE)
        # Directory backups can contain files installed earlier by a file group.
        restore(moved[!is_virtual])
        for (path in rev(unique(installed_files))) {
          try(
            .build_files_clear(.path_force_rel(path, .path_get())),
            silent = TRUE
          )
        }
        restore(moved[is_virtual])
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
  prepared <- list()
  for (label in labels) {
    path <- paths[[label]]
    if (file.exists(path) && !dir.exists(path)) {
      stop("Destination is a file or link: ", path, call. = FALSE)
    }
    group <- file_groups[[label]]
    existing_cached <- existing_hashes[[label]]
    existing_for <- function(target, directories = character()) {
      expected <- c(names(target), directories) %||% character()
      if (
        !is.null(existing_cached) &&
          (!preserve_source_stages ||
            identical(
              .path_filter_spec(expected, .source_stage_exclude),
              expected
            )) &&
          (!length(existing_cached) ||
            !length(target) ||
            identical(
              .hash_spec_detect(existing_cached),
              .hash_spec_detect(target)
            ))
      ) {
        return(existing_cached)
      }
      exclude <- protected_entries(label, expected)
      .restore_build_hashes(
        path,
        hashing,
        expected = target,
        dir_exc = if (length(exclude)) .regex_escape(exclude),
        only = if (!is.null(group)) .build_files_present(file_paths[[label]])
      )
    }
    check_changes <- function(existing, expected, extra_dirs = character()) {
      if (
        !overwrite &&
          ((length(existing) &&
            !identical(unname(existing), unname(expected[names(existing)]))) ||
            length(extra_dirs))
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
    }
    read_dirs <- function(files, directories) {
      if (!is.null(group)) {
        return(directories)
      }
      exclude <- protected_entries(label, c(names(files), directories))
      actual <- .cas_read_dirs(path, exclude)
      if (preserve_source_stages && length(exclude)) {
        # A recorded empty parent can contain only a retained backup locally.
        parents <- Filter(
          function(dir) {
            any(startsWith(exclude, paste0(dir, "/")))
          },
          directories
        )
        actual <- sort(unique(c(actual, parents)), method = "radix")
      }
      actual
    }
    cached_label <- cached[[label]]
    if (!is.null(cached_label)) {
      existing <- existing_for(cached_label$files, cached_label$directories)
      is_cas <- !is.null(cached_label$tree)
      dirs <- if (is_cas) {
        read_dirs(cached_label$files, cached_label$directories)
      }
      check_changes(
        existing,
        cached_label$files,
        setdiff(dirs, cached_label$directories)
      )
      if (
        !dir.exists(path) ||
          !identical(existing, cached_label$files) ||
          (is_cas && !identical(dirs, cached_label$directories))
      ) {
        stages[[label]] <- cached_label$stage
      }
      next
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
      stages[[label]] <- stage_for(stage_path(label))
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
      selected <- .cas_read_dirs(dest)
      existing <- existing_for(snap$files, selected)
      dirs <- read_dirs(snap$files, selected)
      .content_cache_check_payload(dest, reserved[[label]])
      prepared[[label]] <- list(
        path = dest,
        files = snap$files,
        tree = roots[[1L]],
        directories = selected
      )
      if (
        identical(existing, snap$files) &&
          identical(dirs, selected) &&
          dir.exists(path)
      ) {
        keep_existing <- c(keep_existing, label)
      } else {
        check_changes(existing, snap$files, setdiff(dirs, selected))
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
      archived_empty <- !is.null(snap$files) && !length(snap$files)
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
      check_changes(existing, expected)
      if (is.na(stages[label])) {
        files <- snap$fetch %||% names(expected)
        .path_assert_length(c(
          file.path(path, files),
          file.path(dirname(path), ".projr-get-00000000", "new", files)
        ))
        stages[[label]] <- stage_for(stage_path(label))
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
          archived_empty = archived_empty
        )
      }
      if (found) {
        .content_cache_check_payload(dest, reserved[[label]])
        prepared[[label]] <- list(path = dest, files = .get_expected(snap))
        break
      }
      unlink(dest, recursive = TRUE, expand = FALSE)
    }
    if (!found) {
      stop(errorCondition(
        paste0(
          "No matching files for ",
          label,
          " at ",
          version,
          ". No matching archive was found."
        ),
        class = "projr_no_matching_archive",
        call = NULL
      ))
    }
    if (require_archive) {
      snapshots[[label]] <- snap$id %||% NA_character_
    }
  }
  .pub_check_source_generations(sources)
  if (!is.null(cache_root)) {
    for (label in intersect(names(prepared), cache_labels)) {
      entry <- prepared[[label]]
      retained <- dir.exists(entry$path) &&
        isTRUE(.content_cache_retain(cache_root, entry$path, entry$files))
      if (retained && !is.null(entry$tree)) {
        entry$path <- NULL
        entry$files <- as.list(entry$files)
        entry$directories <- as.list(entry$directories)
        .content_cache_record_write(cache_records[[label]], entry)
      }
    }
  }
  replace <- setdiff(
    names(stages)[dir.exists(file.path(stages, "new"))],
    keep_existing
  )
  if (length(replace)) {
    fs::dir_create(out)
    lockpath <- file.path(out, ".projr-get.lock")
    .path_check_no_links(out, ".projr-get.lock")
    lock <- filelock::lock(lockpath)
    on.exit(filelock::unlock(lock), add = TRUE)
    current <- stats::setNames(lapply(replace, local_snapshot), replace)
    if (!identical(before[replace], current)) {
      stop(
        "The local destination changed while the archive was being read.",
        call. = FALSE
      )
    }
  }
  replacement_exclusions <- lapply(
    stats::setNames(replace, replace),
    function(label) {
      payload <- cached[[label]] %||% prepared[[label]]
      exclude <- protected_entries(
        label,
        c(names(payload$files), payload$directories)
      )
      for (entry in exclude) {
        .content_cache_check_payload(
          file.path(stages[[label]], "new"),
          entry,
          description = if (entry %in% reserved[[label]]) {
            "content cache directory"
          } else {
            "source staging directory"
          },
          destination = paths[[label]]
        )
      }
      exclude
    }
  )
  replacing_virtual <- intersect(replace, names(file_groups))
  writes <- if (length(replacing_virtual)) {
    lapply(stats::setNames(replace, replace), function(label) {
      files <- .hash_dir_files(
        file.path(stages[[label]], "new"),
        allow_links = FALSE
      )
      # A CAS or Zenodo download may have staged the full snapshot.
      if (!is.null(select[[label]])) {
        files <- intersect(files, select[[label]])
        if (!setequal(files, select[[label]])) {
          stop("Archive missing selected files for ", label, ".", call. = FALSE)
        }
      }
      if (
        label %in% names(file_groups) && !all(files %in% file_paths[[label]])
      ) {
        stop(
          "Archive contains undeclared paths for ",
          label,
          ".",
          call. = FALSE
        )
      }
      files
    })
  }
  # Compare files that both a physical and a virtual label would replace.
  for (label in replacing_virtual) {
    for (file in file_paths[[label]]) {
      target <- .files_targets(file)
      overlaps <- replace[
        replace != label &
          vapply(
            replace,
            function(other) {
              if (other %in% names(file_groups)) {
                file %in% file_paths[[other]]
              } else {
                .path_within(target, paths[[other]])
              }
            },
            logical(1)
          )
      ]
      for (other in overlaps) {
        other_file <- .path_force_rel(target, paths[[other]])
        a <- if (file %in% writes[[label]]) {
          file.path(stages[[label]], "new", file)
        }
        b <- if (other_file %in% writes[[other]]) {
          file.path(stages[[other]], "new", other_file)
        }
        if (
          !identical(
            unname(.hash_file(a %||% character())),
            unname(.hash_file(b %||% character()))
          )
        ) {
          stop("Archives disagree at ", file, ".", call. = FALSE)
        }
      }
    }
  }
  backup <- function(path, to, label) {
    if (!file.rename(path, to)) {
      stop("Could not move existing ", path, call. = FALSE)
    }
    moved[[length(moved) + 1L]] <<- list(
      path = path,
      backup = to,
      label = label
    )
  }
  install <- function(from, path) {
    if (!file.rename(from, path)) {
      stop("Could not install ", path, call. = FALSE)
    }
    installed <<- c(installed, path)
  }
  handled <- character()
  for (label in c(replacing_virtual, setdiff(replace, replacing_virtual))) {
    path <- paths[[label]]
    fs::dir_create(dirname(path))
    new <- file.path(stages[[label]], "new")
    original <- file.path(stages[[label]], "original")
    if (label %in% names(file_groups)) {
      for (file in setdiff(file_paths[[label]], handled)) {
        target <- .files_targets(file, path)
        handled <- c(handled, file)
        from <- file.path(new, file)
        if (file.exists(target)) {
          save <- file.path(original, file)
          fs::dir_create(dirname(save))
          backup(.files_targets(file, path), save, label)
        }
        if (file %in% writes[[label]]) {
          fs::dir_create(dirname(target))
          target <- .files_targets(file, path)
          if (!file.rename(from, target)) {
            stop("Could not install ", target, call. = FALSE)
          }
          installed_files <- c(installed_files, target)
        }
      }
      next
    }
    exclude <- replacement_exclusions[[label]]
    if (dir.exists(path) && length(exclude)) {
      # Keep protected directories in place and journal the ordinary entries.
      for (entry in .content_cache_entries(path, exclude)) {
        to <- file.path(original, entry)
        fs::dir_create(dirname(to))
        backup(file.path(path, entry), to, label)
      }
      for (entry in .content_cache_entries(new, exclude)) {
        target <- file.path(path, entry)
        install_parent <- dirname(target)
        parent <- install_parent
        missing <- character()
        while (!dir.exists(parent)) {
          missing <- c(parent, missing)
          parent <- dirname(parent)
        }
        fs::dir_create(install_parent)
        installed <- c(installed, missing)
        install(file.path(new, entry), target)
      }
    } else {
      if (dir.exists(path)) {
        backup(path, original, label)
      }
      install(new, path)
    }
  }
  done <- TRUE
  .cli_success("Verified {paste(labels, collapse = ', ')} for build {version}")
  if (require_archive) {
    attr(paths, "snapshots") <- snapshots
  }
  paths
}

.get_project_group_paths <- function(source, label, recorded) {
  if (!startsWith(label, "files-")) {
    return(NULL)
  }
  key <- substring(label, 7L)
  group <- source$groups[[key]]
  if (is.null(group)) {
    return(NULL)
  }
  paths <- unname(.yml_files_paths(group$paths, key))
  recorded <- recorded %||% character()
  candidates <- recorded[!.files_excluded(recorded)]
  paths <- .files_expand(list(paths = paths), candidates)$paths
  paths <- intersect(recorded, paths)
  targets <- .files_targets(paths, source$root)
  paths[file.exists(targets)]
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
    expected <- .get_expected(snap)
    files <- .get_project_group_paths(source, label, names(expected))
    if (!is.null(files)) {
      if (!setequal(files, names(expected))) {
        return(FALSE)
      }
      fs::dir_create(dest)
      if (length(files) && !.dir_copy_file(files, source$root, dest)) {
        return(FALSE)
      }
      return(identical(
        .restore_build_hashes(dest, hashing, expected = expected),
        expected
      ))
    }
    path <- if (label == "data") "data" else source$dirs[[label]]$path
    if (is.null(path)) {
      return(FALSE)
    }
    path <- .get_remote_target(
      "local",
      label,
      list(path = path),
      NULL,
      source$path_version %||% version,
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
  verify_archive <- isTRUE(source$project_archive) &&
    source$structure == "archive"
  for (path in unique(candidates)) {
    if (isTRUE(source$project_archive)) {
      .get_check_archive_access(path)
      .path_check_no_links(source$root, fs::path_rel(path, source$root))
    }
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
    if (source$type == "local" && !isTRUE(source$project_archive)) {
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
        .get_local_dir_exc(source, label, path, names(snap$files)),
        allow_links = FALSE
      )
    }
    if (!setequal(files, names(snap$files))) {
      if (verify_archive && length(files)) {
        stop(
          "Archive file list does not match the manifest at ",
          path,
          call. = FALSE
        )
      }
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
    if (verify_archive) {
      stop("Archive hashes do not match the manifest at ", path, call. = FALSE)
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
    return(
      .get_local_empty_absent(candidates) &&
        .get_local_empty_recorded(source, version)
    )
  }
  FALSE
}

.get_local_dir_exc <- function(source, label, path, expected) {
  # Verify archives and older snapshots against their complete recorded lists.
  expected <- expected %||% character()
  .build_label_get_dir_exc(
    label,
    path,
    exclude_source_staging = source$type == "project" &&
      identical(.path_filter_spec(expected, .source_stage_exclude), expected)
  )
}

.get_local_empty_absent <- function(markers) {
  paths <- c(markers, sub("-empty$", "", markers))
  !any(file.exists(paths) | fs::link_exists(paths))
}

.get_local_empty_recorded <- function(source, version) {
  version <- .version_v_rm(version)
  summary <- source$pub_generation$version
  if (identical(version, .pub_version_line(summary, "Project")$version)) {
    return(TRUE)
  }
  key <- .pub_files()[["builds"]]
  path <- .path_join_remote(source$root, key)
  if (!file.exists(path)) {
    return(FALSE)
  }
  builds <- .manifest_store_read_csv(path, .pub_build_cols())
  version %in% sub("^v", "", builds$build_version)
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
  entry <- source$release$assets[[asset[1L]]]
  if (!is.null(entry$parts)) {
    # The joined file may be larger than the session's temporary filesystem.
    workspace <- .dir_create_private("parts-", dirname(dest))
    on.exit(unlink(workspace, recursive = TRUE, expand = FALSE))
  }
  zip <- .remote_file_get_all_github_httr(
    source$repo,
    source$tag,
    asset[1L],
    workspace,
    token = source$credential,
    asset = entry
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

# Only the listing uses "." for the empty prefix. Mark that exact string
# when the label shares the root with metadata. Keep download keys unchanged.
.get_listing_root <- function(key, source) {
  root <- if (nzchar(key)) key else "."
  if (!source$append && source$structure == "latest") {
    attr(root, "label_at_root") <- TRUE
  }
  root
}

# Latest layouts share one key. Archive versions can alias after normalisation.
.get_remote_keys <- function(source, label, version, snap, key_fn) {
  versions <- if (source$structure == "archive") {
    unique(c(version, snap$versions))
  } else {
    version
  }
  keys <- vapply(
    versions,
    function(v) {
      key_fn(.remote_get_path_rel_hierarchy(
        source$root,
        source$append,
        label,
        source$structure,
        v,
        pre = FALSE,
        empty = FALSE
      ))
    },
    character(1L),
    USE.NAMES = FALSE
  )
  unique(keys)
}

# Read a label's files for `version` (or an earlier matching snapshot) from an
# S3 source, then verify names and hashes against the snapshot.
.get_s3_label <- function(source, label, version, snap, dest, hashing) {
  # A recorded empty directory has no payload to transfer.
  if (!length(snap$files)) {
    return(TRUE)
  }
  for (key in .get_remote_keys(source, label, version, snap, .s3_key)) {
    files <- .remote_file_ls_s3(.get_listing_root(key, source))
    if (!setequal(files, names(snap$files))) {
      next
    }
    .s3_get_files(key, snap$fetch %||% files, dest)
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
  for (key in .get_remote_keys(source, label, version, snap, .hf_key)) {
    files <- .remote_file_ls_hf(.get_listing_root(key, source))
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
