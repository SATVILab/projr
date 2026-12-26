#' Download directories from another projr analysis
#'
#' @description Copy whole directories from a completed build into
#'   `out/<label>/`. projr verifies each file against the build manifest
#'   before installing any of the selected directories.
#' @details To inspect an archive's records, open `manifests/<label>/versions.csv`
#'   at a local destination. On GitHub, download the release's `projr.zip`,
#'   and open `<label>/versions.csv` in the `manifest.zip` inside it. The `snapshot` column
#'   identifies the matching `files-<snapshot>.csv`, which
#'   lists the expected paths and hashes. Several builds can share a file list.
#'   To query build history in a checkout, use [projr_manifest_changes()] or
#'   [projr_manifest_file_history()].
#' @param type A source type, `"local"`, `"github"`, `"s3"` or `"hf"`. For
#'   `"s3"` and `"hf"`, pass `remote` (a title under `remotes.s3` or
#'   `remotes.hf` in the current project) and optionally `label`, `version`,
#'   `snapshot`, `out` and `overwrite`.
#' @param ... Arguments for `projr_get_local()` or `projr_get_github()`, or for
#'   an S3 or Hugging Face remote as described for `type`.
#' @param path Path to the producing analysis or a local tree-v1 CAS store.
#' @param repo A producing GitHub project in `owner/repo` or
#'   `owner/repo@branch` form. Without a branch, use its default branch.
#' @param remote Title of a remote in the current project's configuration.
#'   Supply exactly one of this title and the direct source (`path` or `repo`).
#' @param tag Concrete GitHub release tag. With a direct repository, a tag
#'   identifies an ordinary release directly. For a CAS release, omit `tag`
#'   or supply it alongside `snapshot` to use the producer's tracked locator.
#' @param label Directory labels to copy. By default, copy the labels recorded
#'   for the selected build at the source.
#' @param version Exact build version, with or without a leading `v`. Defaults
#'   to the producer's completed build or the release's recorded project version.
#' @param snapshot Optional 64-character, lowercase BLAKE3 identifier of an
#'   exact tree-v1 CAS snapshot. It selects one immutable reference even when
#'   multiple references share a version. If supplied, `version` must match.
#' @param out Directory to receive a subdirectory for each label.
#' @param overwrite Allow replacement of changed or extra files in the selected
#'   output directories. Matching files can be reused with either setting.
#' @return A named character vector of absolute paths to the verified directories.
#' @export
#' @examples
#' # A minimal project in the temporary directory
#' dir <- file.path(tempdir(), "projr-example-get")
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
#' # Copy the output of the latest build of a local project
#' out <- file.path(tempdir(), "projr-example-get-out")
#' projr_get_local(path = dir, label = "output", out = out)
#' unlink(out, recursive = TRUE)
#' }
#' setwd(old_wd)
#' unlink(dir, recursive = TRUE)
#'
#' \dontrun{
#' # Need network access to GitHub
#' projr_get_github(repo = "owner/analysis@main", label = "raw-data")
#' projr_get("github", remote = "reports", version = "1.2.0", out = "downloads")
#' }
projr_get <- function(type, ...) {
  .assert_in_single(type, .opt_remote_get_type(), TRUE)
  switch(
    type,
    local = projr_get_local(...),
    github = projr_get_github(...),
    s3 = .projr_get_s3(...),
    hf = .projr_get_hf(...)
  )
}

#' @rdname projr_get
#' @export
projr_get_local <- function(
  path = NULL,
  remote = NULL,
  label = NULL,
  version = NULL,
  out = ".",
  overwrite = FALSE,
  snapshot = NULL
) {
  .get_content(
    "local",
    path,
    remote,
    NULL,
    label,
    version,
    out,
    overwrite,
    snapshot
  )
}

#' @rdname projr_get
#' @export
projr_get_github <- function(
  repo = NULL,
  remote = NULL,
  tag = NULL,
  label = NULL,
  version = NULL,
  out = ".",
  overwrite = FALSE,
  snapshot = NULL
) {
  .get_content(
    "github",
    repo,
    remote,
    tag,
    label,
    version,
    out,
    overwrite,
    snapshot
  )
}

# S3 reads a remote registered under `remotes.s3` by name.
.projr_get_s3 <- function(
  remote,
  label = NULL,
  version = NULL,
  out = ".",
  overwrite = FALSE,
  snapshot = NULL
) {
  .assert_string(remote, TRUE)
  .get_content(
    "s3",
    NULL,
    remote,
    NULL,
    label,
    version,
    out,
    overwrite,
    snapshot
  )
}

# Hugging Face reads a remote registered under `remotes.hf` by name.
.projr_get_hf <- function(
  remote,
  label = NULL,
  version = NULL,
  out = ".",
  overwrite = FALSE,
  snapshot = NULL
) {
  .assert_string(remote, TRUE)
  .get_content(
    "hf",
    NULL,
    remote,
    NULL,
    label,
    version,
    out,
    overwrite,
    snapshot
  )
}

.get_content <- function(
  type,
  direct,
  remote,
  tag,
  label,
  version,
  out,
  overwrite,
  snapshot = NULL
) {
  restore_clients <- .s3_client_scope()
  on.exit(restore_clients(), add = TRUE)
  .assert_string(out, TRUE)
  .assert_flag(overwrite, TRUE)
  workspace <- tempfile("projr-get-")
  fs::dir_create(workspace)
  on.exit(unlink(workspace, recursive = TRUE, expand = FALSE), add = TRUE)
  resolved <- .get_resolve(
    type,
    direct,
    remote,
    tag,
    label,
    version,
    workspace,
    snapshot = snapshot
  )
  .get_install(
    resolved$sources,
    resolved$label,
    resolved$version,
    resolved$producer,
    .path_resolve_links(fs::path_abs(out)),
    overwrite,
    workspace
  )
}

# An inaccessible ancestor can make a complete archive appear absent.
.get_check_archive_access <- function(path) {
  while (!file.exists(path) && dirname(path) != path) {
    path <- dirname(path)
  }
  mode <- if (.Platform$OS.type == "windows") 4L else 5L
  if (!dir.exists(path) || file.access(path, mode) != 0L) {
    stop("Cannot access archive ", path, call. = FALSE)
  }
}

# Find the manifest sources, completed version and labels a read uses,
# downloading only metadata into `workspace`. Caller `metadata` (a checkout's
# own manifests) is consulted first and keeps a release without a manifest.
.get_resolve <- function(
  type,
  direct,
  remote,
  tag,
  label,
  version,
  workspace,
  metadata = NULL,
  all_versions = FALSE,
  reads = new.env(parent = emptyenv()),
  snapshot = NULL,
  all_snapshots = FALSE,
  pinned_project = NULL,
  relocated = NULL
) {
  if (type == "project") {
    return(.get_resolve_project(
      remote,
      label,
      version,
      workspace,
      all_versions,
      reads
    ))
  }
  # Each GitHub remote below sets its own token name; restore it on exit.
  previous_token <- options(
    projr.github.token_name = NULL,
    projr.github.transport = NULL
  )
  on.exit(options(previous_token), add = TRUE)
  .assert_string(direct)
  .assert_string(remote)
  if (is.null(direct) == is.null(remote)) {
    stop(
      "Supply exactly one of ",
      if (type == "local") "path" else "repo",
      " and remote.",
      call. = FALSE
    )
  }
  if (!is.null(snapshot)) {
    .cas_digests(.cas_string(snapshot))
  }
  .assert_string(tag)
  .assert_directory_labels(label)
  .assert_string(version)
  if (!is.null(version)) {
    if (is.null(snapshot)) {
      .assert_detect_single(version, "^v?[0-9]+([.-][0-9]+)*$", TRUE)
    }
    version <- .cas_version(version)
  }
  # A pin on build.source names a build in the input archive. The consumer's
  # own build log can have an unrelated entry with the same version number.
  archive_version <- if (all_versions && !is.null(remote)) version
  if (!is.null(archive_version)) {
    version <- NULL
  }
  if (
    type == "local" &&
      !is.null(direct) &&
      dir.exists(file.path(direct, "tree-snapshots", "v1"))
  ) {
    source <- .cas_get_source(
      "local",
      "archive",
      list(),
      direct,
      list(),
      workspace,
      project = NULL,
      snapshot = snapshot
    )
    if (!is.null(snapshot)) {
      version <- .cas_pinned_version(source, version)
    }
    version <- version %||% .get_archive_version(source, workspace)
    labels <- label %||%
      unique(source$index$label[source$index$version == version])
    if (!length(labels)) {
      stop("No published CAS labels for this build.", call. = FALSE)
    }
    .assert_directory_labels(labels)
    return(list(
      sources = list(source),
      label = labels,
      version = version,
      producer = list()
    ))
  }
  if (!is.null(pinned_project)) {
    producer <- pinned_project
    root <- producer$root
  } else if (!is.null(remote) || type == "local") {
    root <- if (is.null(remote)) fs::path_real(direct) else .path_get()
    producer <- with_dir(root, {
      if (!identical(fs::path_real(.path_get()), fs::path_real(root))) {
        stop(
          "path must be the root of the producing projr analysis.",
          call. = FALSE
        )
      }
      record <- if (
        is.null(version) || grepl(.buildlog_version_pattern, version)
      ) {
        .buildlog_record(version)
      } else {
        # CAS versions can be names outside projr's numeric record filenames.
        list(version = version)
      }
      list(
        root = root,
        archive_root = .config_current()$archive_root,
        yml = .yml_get(NULL),
        record = record,
        version = record$version %||%
          tryCatch(.restore_build_version(version), error = function(e) NULL),
        head = .template_checkout_head(),
        store = .manifest_project_dir(),
        hashing = .yml_settings_hashing()
      )
    })
  } else {
    if (
      !grepl(
        "^[a-zA-Z0-9][a-zA-Z0-9-]*/[a-zA-Z0-9_.-]+(@[^[:space:]]+)?$",
        direct
      ) ||
        basename(sub("@.*$", "", direct)) %in% c(".", "..")
    ) {
      stop("repo must be owner/repo or owner/repo@branch.", call. = FALSE)
    }
    repo <- sub("@.*$", "", direct)
    if (is.null(tag) || !is.null(snapshot)) {
      branch <- if (repo != direct) substring(direct, nchar(repo) + 2L)
      producer <- .get_github_project(
        repo,
        branch,
        version,
        label,
        workspace,
        .gh_read_token(reads),
        source_pin = all_versions && !is.null(version)
      )
      if (all_versions) version <- producer$version
    } else {
      producer <- list(repo = repo)
    }
  }
  producer$metadata <- producer$metadata %||% metadata

  sources <- list()
  record <- producer$record
  if (is.null(snapshot) && is.null(remote) && is.null(tag)) {
    version <- version %||% producer$version
  }
  if (type == "local" && is.null(remote)) {
    sources <- list(list(
      type = if (is.null(relocated)) "project" else "metadata",
      store = producer$store,
      csv = file.path(root, "manifest.csv"),
      root = root,
      dirs = (record$yml %||% producer$yml)$directories,
      groups = (record$yml %||% producer$yml)$files
    ))
  }
  if (!is.null(producer$metadata)) {
    sources <- list(producer$metadata)
  }
  yml <- if (is.null(remote)) record$yml %||% producer$yml else producer$yml
  titles <- if (!is.null(remote)) {
    remote
  } else if (!is.null(tag) && is.null(snapshot)) {
    tag
  } else {
    unique(c(
      names(yml$remotes[[type]]),
      names(yml$build[[type]]),
      names(producer$yml$remotes[[type]]),
      "archive"
    ))
  }
  moved <- character()
  for (key in relocated %||% titles) {
    current <- .yml_remote_definition(type, key, yml = producer$yml)
    def <- .yml_remote_definition(type, key, yml = yml) %||% current
    if (!is.null(relocated)) {
      def <- current
    } else if (
      all_versions &&
        is.null(remote) &&
        !is.null(current) &&
        .source_address_changed(type, def, current, payload = TRUE)
    ) {
      moved <- c(moved, key)
    }
    if (!is.null(remote) && !is.null(version)) {
      def <- .yml_remote_definition(type, key, record$yml) %||% def
    }
    if (!is.null(snapshot) && !identical(def$structure, "cas")) {
      if (!is.null(remote)) {
        stop("snapshot requires a CAS remote.", call. = FALSE)
      }
      next
    }
    if (
      !is.null(snapshot) && !is.null(tag) && !identical(def$tag %||% key, tag)
    ) {
      next
    }
    if (is.null(def) && !is.null(remote)) {
      stop("Unknown ", type, " remote: ", remote, call. = FALSE)
    }
    if (is.null(remote) && is.null(tag) && identical(def$source, FALSE)) {
      next
    }
    # Skip a remote whose declared content cannot supply the labels.
    held <- if (all_versions && is.null(remote)) {
      def
    } else {
      .yml_remote_definition(type, key, yml = producer$yml)
    }
    if (is.null(remote) && is.null(tag) && "content" %in% names(held)) {
      if (identical(held$structure, "cas") && isTRUE(held$content)) {
        held$content <- label %||% TRUE
      }
      held <- unlist(held[["content"]], use.names = FALSE)
      if (
        !length(held) || (!is.null(label) && !length(.glob_select(held, label)))
      ) {
        next
      }
    }
    if (type == "github") {
      # This remote's named token (remotes.github.<title>.token), if any.
      options(
        projr.github.token_name = def$token,
        projr.github.transport = if (identical(def$transport, "zenodo")) {
          if (startsWith(def$tag %||% "", "draft-")) "zenodo" else "zenodo-read"
        }
      )
    }
    target <- .get_remote_target(
      type,
      key,
      def,
      if (all_versions && (!is.null(remote) || !is.null(relocated))) {
        .source_target_record(type, key, def, record)
      } else {
        record
      },
      version %||% producer$version,
      producer$head,
      tag,
      optional = is.null(remote) && is.null(tag)
    )
    if (is.null(target)) {
      next
    }
    if (type == "local" && !is.null(producer$archive_root)) {
      target <- as.character(fs::path_abs(
        fs::path_expand(target),
        start = producer$archive_root
      ))
    }
    if (identical(def$structure, "cas")) {
      source <- .cas_get_source(
        type,
        key,
        def,
        target,
        producer,
        workspace,
        snapshot = snapshot
      )
      if (length(source$refs) || !is.null(remote)) {
        sources[[length(sources) + 1L]] <- source
      }
      next
    }
    source <- list(
      type = type,
      key = key,
      structure = def$structure %||% "archive",
      append = def[["path-append-label"]] %||% TRUE,
      prefix = def$path,
      preferred = def$source
    )
    if (type == "local") {
      source$root <- as.character(fs::path_abs(
        fs::path_expand(target),
        start = root
      ))
      if (all_versions && is.null(remote)) {
        # The default archive is only a discovery hint. A regular file
        # there is unrelated unless the producer selected that destination.
        if (
          key == "archive" &&
            is.null(def) &&
            is.null(record$destinations[[type]][[key]]$destination) &&
            isTRUE(fs::is_file(source$root, follow = FALSE))
        ) {
          next
        }
        source$project_archive <- TRUE
        .get_check_archive_access(file.path(source$root, "manifests"))
      }
      source$pub_generation <- .pub_read_generation(type, source$root)
      requested <- archive_version %||% version
      if (any(.prune_is_retired(requested, source$pub_generation$retired))) {
        if (is.null(remote)) {
          next
        }
        .prune_assert_active(
          requested,
          source$pub_generation$retired,
          source$root
        )
      }
      source$store <- file.path(source$root, "manifests")
      source$csv <- file.path(source$root, "manifest.csv")
    } else if (type == "s3") {
      # Stage the metadata locally; payload is read by key at install time.
      source$target <- utils::modifyList(def, list(prefix = target))
      source$root <- if (nzchar(.s3_key(target))) .s3_key(target) else "."
      metadata <- tempfile(tmpdir = workspace)
      fs::dir_create(metadata)
      source$pub_generation <- .with_s3_target(
        source$target,
        .pub_read_generation(type, source$root)
      )
      source$store <- .with_s3_target(
        source$target,
        .s3_manifest_stage(source$root, metadata)
      )
      source$csv <- file.path(metadata, "manifest.csv")
    } else if (type == "hf") {
      # As for S3, at the head of the configured revision. A repository in
      # mid-publication may be partly updated, so it is not read.
      source$target <- utils::modifyList(def, list(prefix = target))
      source$root <- if (nzchar(.hf_key(target))) .hf_key(target) else "."
      metadata <- tempfile(tmpdir = workspace)
      fs::dir_create(metadata)
      source$store <- .with_hf_target(source$target, {
        .hf_helper_check()
        .hf_check_not_publishing(source$root)
        if (.hf_is_bucket()) {
          source$hf_snapshot <- .hf_snapshot()
        } else {
          # Use the same commit for the completion record, manifests and payload.
          source$target$revision <- .hf_snapshot()$oid
        }
        .hf_manifest_stage(source$root, metadata)
      })
      source$csv <- file.path(metadata, "manifest.csv")
    } else {
      source$token <- def$token
      source$repo <- def$repo %||% producer$repo %||% .gh_repo_get()
      .assert_string(source$repo, TRUE)
      if (
        !grepl("^[A-Za-z0-9][A-Za-z0-9-]*/[A-Za-z0-9_.-]+$", source$repo) ||
          basename(source$repo) %in% c(".", "..")
      ) {
        stop("Invalid GitHub repository: ", source$repo, call. = FALSE)
      }
      source$tag <- target
      source$direct_tag <- !is.null(tag) && is.null(remote)
      source$credential <- .gh_read_token(reads)
      source$release <- .gh_read_release_prefixed(
        source$repo,
        target,
        source$credential,
        def$prefix,
        reads = reads
      )
      if (is.null(source$release)) {
        next
      }
      .pub_check_read_claim(type, assets = source$release$assets)
      source$assets <- names(source$release$assets)
      if (
        isTRUE(source$direct_tag) &&
          any(startsWith(source$assets %||% character(), "proj-cas-store-")) &&
          !any(c("manifest.zip", "manifest.csv") %in% source$assets)
      ) {
        stop(
          "For a CAS release, supply the producer repository and branch without a tag, ",
          "or pass snapshot with the tag to select its tracked locator.",
          call. = FALSE
        )
      }
      metadata <- tempfile(tmpdir = workspace)
      fs::dir_create(metadata)
      source$store <- file.path(metadata, "manifests")
      source$csv <- file.path(source$store, "manifest.csv")
      if ("manifest.zip" %in% source$assets) {
        .remote_manifest_download(
          source$repo,
          target,
          source$store,
          label,
          if (!all_versions && !all_snapshots) version,
          archive = .get_github_metadata(source, "manifest.zip", metadata),
          all_indexes = all_versions
        )
      } else if ("manifest.csv" %in% source$assets) {
        .remote_file_get_all_github_httr(
          source$repo,
          target,
          "manifest.csv",
          source$store,
          token = source$credential,
          asset = source$release$assets[["manifest.csv"]]
        )
      }
    }
    if (
      .manifest_store_ready(source$store) ||
        file.exists(source$csv) ||
        !is.null(metadata)
    ) {
      sources[[length(sources) + 1L]] <- source
    }
  }
  if (!length(sources)) {
    stop("No published manifest found for the selected source.", call. = FALSE)
  }
  if (!is.null(snapshot)) {
    archives <- Filter(function(s) !is.null(s$cas), sources)
    if (!length(archives)) {
      stop("No CAS remote found for this snapshot.", call. = FALSE)
    }
    version <- .cas_pinned_version(archives[[1L]], version)
    available <- archives[[1L]]$index$label
    label <- label %||% available
    if (!all(label %in% available)) {
      stop(
        "No such directory in the requested CAS snapshot: ",
        paste(setdiff(label, available), collapse = ", "),
        ".",
        call. = FALSE
      )
    }
  }
  version <- archive_version %||%
    version %||%
    .get_archive_version(sources[[1L]], workspace)
  if (is.null(version)) {
    stop(
      "No completed build recorded at this source. Supply version.",
      call. = FALSE
    )
  }
  # The version can be resolved only after loading the sources. Keep eligible
  # alternatives in an implicit search, even if an optional archive pruned it.
  retired <- vapply(
    sources,
    function(source) {
      .prune_is_retired(version, source$pub_generation$retired)
    },
    logical(1L)
  )
  if (any(retired)) {
    if (!is.null(remote) || all(retired)) {
      source <- sources[[which(retired)[[1L]]]]
      .prune_assert_active(version, source$pub_generation$retired, source$root)
    }
    sources <- sources[!retired]
  }
  if (is.null(label)) {
    indexes <- lapply(sources, .get_source_index)
    actual <- indexes[vapply(
      sources,
      function(s) s$type != "metadata",
      logical(1)
    )]
    label <- unique(unlist(
      lapply(actual, function(index) {
        keep <- if (all_versions) {
          numeric_version(sub("^v", "", index$version)) <=
            numeric_version(sub("^v", "", version))
        } else {
          index$version == version
        }
        index$label[keep]
      }),
      use.names = FALSE
    ))
    if (!is.null(producer$metadata)) {
      project <- indexes[[1L]]
      for (key in setdiff(
        unique(project$label[project$version == version]),
        label
      )) {
        snapshot <- .restore_build_snapshot(
          producer$metadata$store,
          producer$metadata$csv,
          key,
          version
        )
        present <- vapply(
          sources,
          function(source) {
            source$type != "metadata" &&
              length(.restore_matching_versions(source$store, key, snapshot)) >
                0L
          },
          logical(1)
        )
        if (!any(present)) {
          present <- vapply(
            actual,
            function(index) {
              any(index$label == key & index$version %in% snapshot$versions)
            },
            logical(1)
          )
        }
        if (any(present)) label <- c(label, key)
      }
    }
  }
  if (!length(label)) {
    stop("No published labels for ", version, ".", call. = FALSE)
  }
  .pub_check_source_generations(sources)
  .assert_directory_labels(label)
  list(
    sources = sources,
    label = unique(label),
    moved = moved,
    version = version,
    producer = producer
  )
}

# A project remote reads its producer as projr_get_local(path = ) or
# projr_get_github(repo = ) would, with its profile(s) active for a local path.
.get_resolve_project <- function(
  title,
  label,
  version,
  workspace,
  all_versions,
  reads
) {
  def <- .yml_get(NULL)[["remotes"]][["project"]][[title]]
  if (is.null(def)) {
    stop("Unknown project remote: ", title, call. = FALSE)
  }
  if (!is.null(def[["repo"]])) {
    return(.get_resolve(
      "github",
      def[["repo"]],
      NULL,
      NULL,
      label,
      version,
      workspace,
      all_versions = all_versions,
      reads = reads
    ))
  }
  .project_remote_with(def, {
    if (all_versions && !is.null(version)) {
      version <- .source_version_match(
        list(store = .manifest_project_dir(), csv = .path_get("manifest.csv")),
        version,
        paste0("project:", title),
        c(
          .buildlog_versions(),
          unlist(lapply(.buildlog_legacy_paths, .buildlog_legacy_versions))
        )
      )
    }
    resolved <- .get_resolve(
      "local",
      .path_get(),
      NULL,
      NULL,
      label,
      version,
      workspace,
      all_versions = all_versions,
      reads = reads
    )
    # A checkout can retain the requested bytes after its layout has changed.
    # Associate each path with its own build, independently of the label row
    # used for verification.
    if (all_versions && resolved$sources[[1L]]$type == "project") {
      resolved$sources[[1L]]$path_version <- resolved$version
      checkout <- resolved$sources[[1L]]
      checkout$dirs <- resolved$producer$yml$directories
      checkout$groups <- resolved$producer$yml$files
      if (!identical(checkout, resolved$sources[[1L]])) {
        resolved$sources <- c(resolved$sources, list(checkout))
      }
      requested <- checkout$path_version
      checkout$path_version <- .buildlog_last_version() %||%
        tryCatch(.restore_build_version(NULL), error = function(e) {
          resolved$version
        })
      resolved$current_version <- checkout$path_version
      if (!identical(checkout$path_version, requested)) {
        resolved$sources <- c(resolved$sources, list(checkout))
      }
    }
    resolved
  })
}

.get_archive_version <- function(source, workspace) {
  if (!is.null(source$cas)) {
    id <- .cas_store_select(source$cas, snapshots = source$refs)
    if (is.null(id)) {
      return(NULL)
    }
    return(.cas_version(source$refs[[id]]$version))
  }
  if (source$type == "github") {
    previous <- options(projr.github.token_name = source$token)
    on.exit(options(previous), add = TRUE)
    if (!"VERSION.zip" %in% source$assets) {
      return(NULL)
    }
    zip <- .get_github_metadata(source, "VERSION.zip", workspace)
    entries <- utils::unzip(zip, list = TRUE)
    if (sum(entries$Name == "VERSION") != 1L) {
      return(NULL)
    }
    .size_check_zip(zip, "VERSION", entries)
    con <- unz(zip, "VERSION")
    on.exit(close(con), add = TRUE)
    text <- readLines(con, warn = FALSE)
  } else if (source$type == "s3") {
    text <- .with_s3_target(
      source$target,
      .remote_get_version_file("s3", source$root)
    )
  } else if (source$type == "hf") {
    text <- .with_hf_target(
      source$target,
      {
        .hf_check_not_publishing(source$root)
        .remote_get_version_file("hf", source$root)
      },
      snapshot = source$hf_snapshot
    )
  } else {
    text <- source$pub_generation$version %||%
      .remote_get_version_file_read(file.path(source$root, "VERSION"))
  }
  # Older VERSION files can contain just the version instead of labelled lines.
  text <- trimws(text)
  if (length(text) != 1L || grepl(":", text, fixed = TRUE)) {
    text <- sub(
      "^Project:[[:space:]]*",
      "",
      grep("^Project:", text, value = TRUE)
    )
  }
  value <- sub("\\*$", "", text)
  if (
    length(value) == 1L &&
      grepl("^v?[0-9]+([.-][0-9]+)*$", value) &&
      !is.na(numeric_version(sub("^v", "", value), strict = FALSE))
  ) {
    .version_v_add(value)
  }
}
