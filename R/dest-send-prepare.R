# Prepare GitHub releases before sending to destinations
.dest_prepare_github_releases <- function(
  bump_component,
  archive_github,
  archive_local,
  always_archive,
  strict,
  only = NULL
) {
  # Early exit if not an output build
  if (!.dest_send_check(bump_component)) {
    return(invisible(FALSE))
  }

  # Check if GitHub is one of the destination types
  type_vec <- .dest_send_get_type(archive_github, archive_local)

  if (!"github" %in% type_vec) {
    return(invisible(FALSE))
  }

  archive_type <- .dest_send_get_archive_type(
    "github",
    archive_github,
    archive_local
  )
  titles <- .dest_send_publish_titles(
    "github",
    bump_component,
    archive_type,
    always_archive
  )
  if (!is.null(only)) {
    titles <- intersect(titles, only)
  }
  targets <- .dest_github_targets(
    archive_github,
    always_archive,
    NULL,
    titles,
    check_auth = strict
  )
  if (.is_len_0(targets)) {
    return(invisible(FALSE))
  }

  # Creation is an archive write: it belongs at send time, after Git accepts
  # the build commit, so a failed build leaves no release behind. The early
  # pass only checks credentials.
  if (strict) {
    return(invisible(TRUE))
  }

  for (target in targets) {
    .with_github_repo(
      target[["repo"]],
      token = target[["token"]],
      prefix = target[["prefix"]],
      transport = target[["transport"]],
      {
        tag <- target[["tag"]]
        if (isTRUE(target$build_release)) {
          .build_release_ensure(tag)
        } else if (!.remote_check_exists("github", id = tag)) {
          .cli_debug("GitHub release preparation: Creating missing tag '{tag}'")
          if (is.null(target[["branch"]])) {
            .remote_create("github", tag)
          } else {
            .remote_create("github", tag, branch = target[["branch"]])
          }
        } else {
          .cli_debug("GitHub release preparation: Tag '{tag}' already exists")
        }
      }
    )
  }
}

.dest_github_check_auth <- function(target, title) {
  if (identical(target[["transport"]], "zenodo")) {
    if (is.null(.zenodo_token(target[["token"]]))) {
      stop("Set ZENODO_TOKEN to send to Zenodo (", title, ").", call. = FALSE)
    }
    return(invisible(TRUE))
  }
  found <- .with_github_token(
    target[["token"]],
    nzchar(.auth_get_github_pat_find())
  )
  if (!found) {
    stop(
      "Publishing a GitHub release requires a token with write access to ",
      "the destination repository",
      if (.is_string(target[["token"]])) {
        paste0(
          ". The remote's token '",
          target[["token"]],
          "' was not found: ",
          "set ",
          .auth_github_token_env_name(target[["token"]]),
          " or run projr_init_github()"
        )
      },
      ".",
      call. = FALSE
    )
  }
}

# Derive needed GitHub tags from configuration
.dest_github_tags_needed <- function(
  archive_github,
  always_archive,
  profile = NULL
) {
  targets <- .dest_github_targets(archive_github, always_archive, profile)
  unique(vapply(targets, `[[`, character(1), "tag", USE.NAMES = FALSE))
}

.dest_github_targets <- function(
  archive_github,
  always_archive,
  profile,
  titles = .dest_send_type_get_title("github", archive_github, profile),
  check_auth = FALSE
) {
  yml_github <- .yml_dest_get_type("github", profile)

  targets <- list()
  for (title in titles) {
    archive_type <- if (title %in% names(yml_github)) FALSE else archive_github
    yml_title <- .yml_dest_get_title_complete(
      title = title,
      type = "github",
      profile = profile,
      archive_type = archive_type,
      always_archive = always_archive
    )

    # Several prefixes can share a release while using different tokens.
    if (check_auth) {
      .dest_github_check_auth(yml_title, title)
    }
    tag <- yml_title[["id"]]
    repo <- yml_title[["repo"]]
    key <- .dest_github_target_key(repo, tag)
    target <- list(
      tag = tag,
      repo = repo,
      branch = yml_title[["branch"]],
      token = yml_title[["token"]],
      prefix = yml_title[["prefix"]],
      transport = yml_title[["transport"]]
    )
    if (
      key %in%
        names(targets) &&
        !identical(targets[[key]][["branch"]], target[["branch"]])
    ) {
      stop(
        "Conflicting target branches for GitHub release '",
        tag,
        "'.",
        call. = FALSE
      )
    }
    content <- .dest_send_title_get_content(title, "github", archive_type)
    if (
      (length(.dest_github_release_items(
        "github",
        content,
        yml_title$structure,
        yml_title$transport
      )) &&
        identical(tag, .template_git_tag())) ||
        isTRUE(targets[[key]]$build_release)
    ) {
      target$build_release <- TRUE
    }
    targets[[key]] <- target
  }
  targets
}

.dest_github_target_key <- function(repo, tag) {
  paste(tolower(repo %||% ""), tag, sep = ":")
}

# Stop before building if two selected remotes would publish the same
# directory to the same GitHub release or local path. Different directories
# may share a destination, and one directory may go to several.
.dest_check_overlap <- function(
  bump_component,
  archive_github,
  archive_local,
  always_archive
) {
  if (!.dest_send_check(bump_component)) {
    return(invisible(TRUE))
  }
  plan <- .dest_send_plan(
    bump_component,
    archive_github,
    archive_local,
    always_archive
  )
  seen <- places <- list()
  for (type in .dest_send_get_type(archive_github, archive_local)) {
    archive_type <- .dest_send_get_archive_type(
      type,
      archive_github,
      archive_local
    )
    titles <- .dest_send_publish_titles(
      type,
      bump_component,
      archive_type,
      always_archive
    )
    for (title in titles) {
      target <- .yml_dest_get_title_complete(
        title,
        type,
        NULL,
        archive_type,
        always_archive
      )
      content <- .dest_send_title_get_content(title, type, archive_type)
      artifacts <- setdiff(
        intersect(content, c("code", "package")),
        .opt_dir_get_label(NULL)
      )
      if (length(artifacts)) {
        .build_release_check(type, target, artifacts)
      }
      if (type == "local") {
        .content_cache_protect(target$id)
      }
      place <- .dest_overlap_place(type, target)
      bucket <- .dest_hf_bucket_address(type, target)
      address <- if (!is.null(bucket)) {
        paste0("hf-bucket:", bucket)
      } else if (type %in% c("s3", "hf")) {
        .dest_overlap_place(type, utils::modifyList(target, list(id = ".")))
      } else if (type == "github") {
        place
      } else {
        "local"
      }
      path <- switch(
        type,
        local = .path_resolve_links(target$id),
        github = "/",
        paste0("/", .s3_key(target$id))
      )
      for (other in places[[address]]) {
        nested <- fs::path_has_parent(path, other$path) ||
          fs::path_has_parent(other$path, path)
        if (
          !is.null(bucket) &&
            ("hf" %in% c(type, other$type)) &&
            (identical(path, other$path) || nested) &&
            (!identical(type, other$type) || !identical(path, other$path))
        ) {
          stop(
            "Selected remotes overlap in Hugging Face bucket ",
            bucket,
            ": ",
            place,
            " and ",
            other$place,
            ". Use one transport and disjoint prefixes.",
            call. = FALSE
          )
        }
        if (
          (identical(target$structure, "cas") || other$cas) &&
            nested
        ) {
          stop(
            "The CAS destination overlaps another selected archive: ",
            place,
            " and ",
            other$place,
            ". Use disjoint paths or releases.",
            call. = FALSE
          )
        }
      }
      places[[address]] <- c(
        places[[address]],
        list(list(
          path = path,
          type = type,
          place = place,
          cas = identical(target$structure, "cas")
        ))
      )
      if (
        identical(target$structure, "cas") &&
          (!target$send$strategy %in% c("sync-diff", "sync-purge") ||
            identical(target$send$inspect, "none"))
      ) {
        stop(
          "CAS records a verified full snapshot. Use sync-diff or sync-purge with manifest or file inspection for ",
          title,
          ".",
          call. = FALSE
        )
      }
      if (identical(target$structure, "cas") && type == "local") {
        directories <- names(.yml_get(NULL)$directories)
        paths <- vapply(
          directories,
          projr_path_get_dir,
          "",
          create = FALSE,
          staged = FALSE
        )
        .cas_store_preflight(target$id, paths, .path_get())
        if (dir.exists(target$id)) {
          allowed <- c(".projr", "objects", "trees", "tree-snapshots")
          other <- setdiff(
            list.files(target$id, all.files = TRUE, no.. = TRUE),
            allowed
          )
          if (length(other)) {
            stop(
              "Cannot publish a tree CAS into a directory containing other files or archive formats (",
              other[[1L]],
              "). Choose a separate CAS path.",
              call. = FALSE
            )
          }
        }
      }
      for (label in content) {
        name <- label
        if (
          type == "github" &&
            !label %in%
              .dest_github_release_items(
                type,
                content,
                target$structure,
                target$transport
              )
        ) {
          name <- .remote_get_path_rel_github(
            target[["path"]],
            target[["path-append-label"]],
            label,
            "latest",
            version = NULL,
            empty = FALSE
          )
          if (identical(target$structure, "latest")) {
            .gh_split_check_name(name, target$prefix)
          }
          name <- sub("[.]zip$", "", name)
          if (!is.null(target$prefix)) {
            name <- paste(target$prefix, name, sep = "-")
          }
        }
        # Also retain the logical label collision check below for aliases
        # within one metadata namespace, even when asset paths differ.
        key <- paste(place, name, sep = "\r")
        other <- seen[[key]]
        if (!is.null(other)) {
          stop(
            "Remotes ",
            other,
            " and ",
            type,
            ":",
            title,
            " would both publish ",
            label,
            " to ",
            sub("^[a-z]+:", "", place),
            ". Send it from one of them.",
            call. = FALSE
          )
        }
        seen[[key]] <- paste0(type, ":", title)
      }
    }
  }
  groups <- .dest_send_groups(plan)
  for (group in groups) {
    if (length(group) < 2L) {
      next
    }
    type <- group[[1L]]$type
    targets <- lapply(group, `[[`, "target")
    labels <- unlist(lapply(group, `[[`, "labels"), use.names = FALSE)
    if (anyDuplicated(labels)) {
      stop(
        "Remotes ",
        paste(names(group), collapse = ", "),
        " would both publish ",
        labels[anyDuplicated(labels)],
        " to the same archive.",
        call. = FALSE
      )
    }
    if (
      length(unique(vapply(targets, `[[`, "", "structure"))) != 1L ||
        (type != "github" &&
          any(!vapply(targets, `[[`, TRUE, "path-append-label")))
    ) {
      stop(
        "Remotes ",
        paste(names(group), collapse = ", "),
        " sharing an archive must use the same structure and separate label paths.",
        call. = FALSE
      )
    }
  }
  invisible(TRUE)
}

.dest_check_local_layout <- function(plan) {
  archives <- Filter(function(entry) entry$type == "local", plan)
  directories <- .yml_dir_get(NULL)
  if (!length(archives)) {
    return(invisible(TRUE))
  }
  paths <- vapply(
    names(directories),
    function(label) {
      .path_resolve_links(.path_resolve_root(.yml_dir_get_path(label, NULL)))
    },
    ""
  )
  published <- unlist(lapply(plan, `[[`, "labels"), use.names = FALSE)
  hashed <- c(.build_manifest_pre_get_label(), .build_manifest_post_get_label())
  labels <- names(paths)
  project <- .path_resolve_links(.path_get())
  state <- vapply(
    c(
      file.path(project, c(".projr", "_projr", ".git")),
      .analysis_library(),
      .path_resolve_root(.dir_get_build_root(NULL))
    ),
    .path_resolve_links,
    ""
  )
  root_docs <- labels == "docs" &
    .path_within(paths, project) &
    .path_within(project, paths)
  # Root-level docs are hashed and sent from the final directory, which
  # contains the checkout. They can share it with an archive only when the
  # docs label is neither hashed nor published.
  protected <- labels %in%
    c(published, hashed, .content_cache_label(directories)) |
    (!.yml_dir_label_class_detect_cache(labels) & !root_docs)

  groups <- .yml_files_get()
  declared <- file.path(project, .files_paths(groups))
  for (entry in archives) {
    archive <- .path_resolve_links(entry$target$id)
    writable <- .dest_local_writable_paths(entry, archive)
    .dest_check_local_files(entry, writable, declared, groups)
    for (i in seq_along(paths)) {
      directory <- paths[[i]]
      inside <- .path_within(archive, directory)
      if (inside && protected[[i]]) {
        overlap <- archive
      } else {
        # A plain scratch directory (or unpublished root-level docs) may
        # contain an archive in its own subdirectory.
        contains_archive <- inside && !.path_within(directory, archive)
        conflict <- .path_within(directory, writable) |
          (!contains_archive & .path_within(writable, directory))
        overlap <- writable[conflict]
      }
      if (length(overlap)) {
        stop(
          "Local archive ",
          sQuote(entry$title),
          " would write at ",
          overlap[[1L]],
          ", which overlaps directories.",
          labels[[i]],
          " (",
          directory,
          "). ",
          "Set remotes.local.",
          entry$title,
          ".path so the archive writes separately.",
          call. = FALSE,
          class = "projr_config_error"
        )
      }
    }
    if (
      .path_within(project, archive) ||
        any(vapply(
          state,
          function(path) {
            .path_within(archive, path) ||
              any(.path_within(writable, path) | .path_within(path, writable))
          },
          TRUE
        ))
    ) {
      .dest_local_layout_conflict(entry$title, "project state", archive)
    }
    .dest_check_local_existing_layout(entry, archive, writable)
  }
  invisible(TRUE)
}

.dest_check_local_files <- function(entry, writable, declared, groups) {
  declared <- tolower(declared)
  for (dir in tolower(writable)) {
    if (
      length(declared) &&
        any(
          .path_within(declared, dir) |
            startsWith(dir, paste0(declared, "/"))
        )
    ) {
      .dest_local_layout_conflict(entry$title, "a declared file", dir)
    }
  }
  if (
    entry$target$structure == "latest" && !entry$target[["path-append-label"]]
  ) {
    files <- .files_paths(groups[entry$labels[
      entry$labels %in% names(groups)
    ]])
    conflicts <- files[
      tolower(sub("/.*", "", files)) %in%
        tolower(.remote_local_metadata_names())
    ]
    if (length(conflicts)) {
      stop(
        "Local destination ",
        entry$title,
        " reserves these paths for release metadata: ",
        paste(conflicts, collapse = ", "),
        call. = FALSE
      )
    }
  }
}

.dest_local_layout_conflict <- function(title, kind, path) {
  if (is.null(title)) {
    stop(
      "Cannot clear the local archive because it overlaps ",
      kind,
      " at ",
      path,
      ". Choose a separate archive directory.",
      call. = FALSE,
      class = "projr_config_error"
    )
  }
  stop(
    "Local archive ",
    sQuote(title),
    " overlaps ",
    kind,
    " at ",
    path,
    ". Set remotes.local.",
    title,
    ".path to a separate archive directory.",
    call. = FALSE,
    class = "projr_config_error"
  )
}

.dest_local_checkout <- function(paths) {
  vapply(
    paths,
    function(path) {
      file.exists(file.path(path, ".git")) ||
        .path_has_project_config(path)
    },
    TRUE,
    USE.NAMES = FALSE
  )
}

.dest_check_local_existing_layout <- function(entry, archive, writable) {
  title <- entry$title
  checkout <- c(archive, writable)
  checkout <- checkout[.dest_local_checkout(checkout)]
  if (length(checkout)) {
    .dest_local_layout_conflict(title, "a checkout", checkout[[1L]])
  }

  cas <- unique(unlist(lapply(
    unique(c(archive, writable)),
    .cas_local_ancestor
  )))
  if (entry$target$structure == "cas") {
    cas <- setdiff(cas, archive)
  }
  if (length(cas)) {
    .dest_local_layout_conflict(title, "a CAS store", cas[[1L]])
  }
  if (entry$target$structure != "latest") {
    return(.dest_local_protect_archive_version(
      entry,
      archive,
      .template_version()
    ))
  }

  payloads <- writable
  if (!entry$target[["path-append-label"]]) {
    root <- structure(archive, label_at_root = TRUE)
    payloads <- .remote_local_payload_paths(root)
  }
  .dest_local_protect_payload(payloads, title)
}

.dest_local_protect_archive_version <- function(entry, archive, version) {
  if (entry$target$structure != "archive" || is.null(version)) {
    return(invisible(TRUE))
  }
  for (label in entry$labels) {
    for (empty in c(FALSE, TRUE)) {
      path <- .remote_final_get_local(
        archive,
        entry$target[["path-append-label"]],
        label,
        "archive",
        version,
        pre = FALSE,
        empty = empty
      )
      store <- .cas_local_ancestor(path)
      if (length(store)) {
        .dest_local_layout_conflict(entry$title, "a CAS store", store)
      }
      .dest_local_protect_payload(path, entry$title)
    }
  }
  invisible(TRUE)
}

.dest_local_protect_payload <- function(payloads, title = NULL) {
  payloads <- payloads[dir.exists(payloads)]
  roots <- .path_marker_roots(
    payloads[!fs::link_exists(payloads)],
    c(
      .cas_local_markers(),
      ".git",
      "_projr.yml",
      .path_project_config_markers()
    )
  )
  cas <- roots[.cas_local_marked(roots)]
  if (length(cas)) {
    .dest_local_layout_conflict(title, "a CAS store", cas[[1L]])
  }
  checkout <- roots[.dest_local_checkout(roots)]
  if (length(checkout)) {
    .dest_local_layout_conflict(title, "a checkout", checkout[[1L]])
  }
  invisible(TRUE)
}

.dest_local_writable_paths <- function(entry, archive) {
  target <- entry$target
  # An unlabeled archive shares the root across payloads. A CAS store also
  # owns its root, including the object and tree namespaces.
  if (!target[["path-append-label"]] || target$structure == "cas") {
    return(archive)
  }
  labels <- entry$labels
  if (target$structure == "latest") {
    labels <- c(labels, paste0(labels, "-empty"))
  }
  vapply(
    file.path(archive, c(labels, .remote_local_metadata_names())),
    .path_resolve_links,
    ""
  )
}

.dest_overlap_place <- function(type, target) {
  if (type == "github") {
    repo <- target[["repo"]] %||%
      tryCatch(.gh_repo_get(), error = function(e) "")
    return(paste0(
      "github:",
      .dest_github_target_key(repo, target[["id"]])
    ))
  }
  if (type == "s3") {
    return(paste0(
      "s3:",
      target[["endpoint"]] %||% "aws",
      "/",
      target[["bucket"]],
      "/",
      .s3_key(target[["id"]])
    ))
  }
  if (type == "hf") {
    return(paste0(
      "hf:",
      target[["repo-type"]] %||% "dataset",
      "/",
      target[["repo"]],
      "@",
      target[["revision"]] %||% "main",
      "/",
      .hf_key(target[["id"]])
    ))
  }
  paste0("local:", .path_resolve_links(target[["id"]]))
}

# The standard HF S3 endpoint exposes the same keys as the native bucket API.
.dest_hf_bucket_address <- function(type, target) {
  if (type == "hf" && .hf_is_bucket(target)) {
    return(tolower(target[["repo"]]))
  }
  if (type == "s3") {
    endpoint <- tolower(target[["endpoint"]] %||% "")
    pattern <- "^https?://([a-z0-9][a-z0-9-]*)[.]s3[.]hf[.]co/?$"
    if (grepl(pattern, endpoint)) {
      return(paste(
        sub(pattern, "\\1", endpoint),
        tolower(target[["bucket"]]),
        sep = "/"
      ))
    }
  }
  NULL
}
