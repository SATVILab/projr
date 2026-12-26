#' Check whether directories can be retrieved from a source
#'
#' `projr_get_check()` inspects a source without writing to any local output
#' directory. With `verify = FALSE` (the default), it checks that the source,
#' build manifest and required files or archive assets are present and listed.
#' With `verify = TRUE`, it downloads into a temporary staging directory and
#' verifies every file's bytes against the recorded hashes, reporting any
#' missing file, missing recorded hash, hash mismatch or extra file.
#'
#' @inheritParams projr_get
#' @param verify Logical. If `FALSE` (default), check manifest and file/asset
#'   availability without downloading payload bytes (`verified` is `FALSE`).
#'   If `TRUE`, stage and hash every file to verify its bytes.
#' @return A list with:
#'   - `ok`: logical scalar, `TRUE` when every checked directory is available
#'     (and verified when `verify = TRUE`) with no issues.
#'   - `verify`: logical scalar matching the `verify` argument.
#'   - `version`: resolved build version string, or `NA_character_`.
#'   - `directories`: a data frame with one row per checked directory (`label`,
#'     `archive`, `version`, `manifest`, `available`, `verified`, `status`,
#'     `detail`).
#'   - `issues`: a data frame of file-level problems (`label`, `file`, `issue`,
#'     `expected`, `actual`), where `issue` is one of `"missing_file"`,
#'     `"missing_hash"`, `"hash_mismatch"`, `"extra_file"` or `"error"`.
#' @seealso [projr_get()], [projr_restore_check()], [projr_restore()]
#' @export
#' @examples
#' # A minimal project in the temporary directory
#' dir <- file.path(tempdir(), "projr-example-get-check")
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
#' projr_get_check("local", path = dir, label = "output", verify = TRUE)
#' }
#' setwd(old_wd)
#' unlink(dir, recursive = TRUE)
#'
#' \dontrun{
#' # Needs network access to GitHub
#' projr_get_check("github", repo = "owner/analysis@main", verify = TRUE)
#' }
projr_get_check <- function(type, ..., verify = FALSE) {
  restore_clients <- .s3_client_scope()
  on.exit(restore_clients(), add = TRUE)
  .assert_in_single(type, .opt_remote_get_type(), TRUE)
  .assert_flag(verify, TRUE)
  switch(
    type,
    local = .get_check_local(..., verify = verify),
    github = .get_check_github(..., verify = verify),
    s3 = .get_check_s3(..., verify = verify),
    hf = .get_check_hf(..., verify = verify)
  )
}

#' Check whether recorded raw inputs for a build can be restored
#'
#' `projr_restore_check()` inspects whether a colleague can restore the raw
#' inputs for a selected build in the current checkout, without modifying any
#' local input directories or project metadata.
#'
#' @inheritParams projr_restore
#' @param verify Logical. If `FALSE` (default), report archive, manifest and
#'   file/asset availability without verifying downloaded bytes. If `TRUE`,
#'   download into a temporary staging directory and verify each file's bytes
#'   against the recorded hashes.
#' @inherit projr_get_check return
#' @seealso [projr_restore()], [projr_get_check()]
#' @export
#' @examples
#' # A minimal project in the temporary directory
#' dir <- file.path(tempdir(), "projr-example-restore-check")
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
#' projr_restore_check(destination = "archive", verify = TRUE)
#' }
#' setwd(old_wd)
#' unlink(dir, recursive = TRUE)
projr_restore_check <- function(
  label = NULL,
  version = NULL,
  destination = NULL,
  verify = FALSE
) {
  restore_clients <- .s3_client_scope()
  on.exit(restore_clients(), add = TRUE)
  .assert_chr(label)
  .assert_string(destination)
  .assert_flag(verify, TRUE)

  labels <- .restore_labels(label, version, destination)
  if (!length(labels)) {
    return(.check_result_build(list(), list(), NA_character_, verify))
  }
  version <- .restore_build_version(version)
  record <- .buildlog_record(version)
  recorded <- .restore_recorded_remotes(record)
  use_recorded_source <- is.null(destination)
  destination <- .restore_destination(labels, destination, recorded)
  archive_name <- paste0(destination$type, ":", destination$title)
  archive_def <- recorded[[destination$type]][[destination$title]] %||%
    .yml_get(NULL)$remotes[[destination$type]][[destination$title]]
  cas <- identical(archive_def$structure, "cas")

  project <- list(
    type = "metadata",
    store = .manifest_project_dir(),
    csv = .path_get("manifest.csv")
  )
  workspace <- tempfile("projr-restore-check-")
  fs::dir_create(workspace)
  on.exit(unlink(workspace, recursive = TRUE, expand = FALSE), add = TRUE)

  origins <- if (use_recorded_source && !cas) {
    .restore_zenodo_sources(record, project, labels)
  } else {
    list()
  }
  registered <- destination$registered
  resolve_err <- NULL
  pruned <- FALSE
  resolved <- tryCatch(
    .get_resolve(
      destination$type,
      if (!registered) .gh_repo_get(),
      if (registered) destination$title,
      if (!registered) destination$title,
      labels,
      version,
      workspace,
      metadata = project
    ),
    error = function(e) {
      resolve_err <<- conditionMessage(e)
      pruned <<- inherits(e, "projr_remote_pruned")
      NULL
    }
  )
  sources <- resolved$sources %||% list(project)
  unavailable <- vapply(
    sources,
    function(source) source$type == "local" && !dir.exists(source$root),
    TRUE
  )
  if (any(unavailable)) {
    missing_root <- sources[[which(unavailable)[1L]]]$root
    resolve_err <- paste0(
      "Local archive ",
      destination$title,
      " not found at ",
      missing_root,
      "."
    )
    sources <- sources[!unavailable]
  }
  sources <- if (pruned) list() else c(sources, unname(origins))
  producer <- resolved$producer %||% list()
  producer$hashing <- .yml_settings_hashing()

  result <- .get_check_sources(
    sources = sources,
    labels = labels,
    version = version,
    producer = producer,
    workspace = workspace,
    verify = verify,
    fallback_archive = archive_name,
    resolve_error = resolve_err
  )
  if (pruned) {
    result$directories$status <- "pruned"
  }
  result
}

.get_check_local <- function(
  path = NULL,
  remote = NULL,
  label = NULL,
  version = NULL,
  snapshot = NULL,
  verify = FALSE
) {
  .get_check_content(
    "local",
    path,
    remote,
    NULL,
    label,
    version,
    snapshot,
    verify
  )
}

.get_check_github <- function(
  repo = NULL,
  remote = NULL,
  tag = NULL,
  label = NULL,
  version = NULL,
  snapshot = NULL,
  verify = FALSE
) {
  .get_check_content(
    "github",
    repo,
    remote,
    tag,
    label,
    version,
    snapshot,
    verify
  )
}

.get_check_s3 <- function(
  remote,
  label = NULL,
  version = NULL,
  snapshot = NULL,
  verify = FALSE
) {
  .assert_string(remote, TRUE)
  .get_check_content(
    "s3",
    NULL,
    remote,
    NULL,
    label,
    version,
    snapshot,
    verify
  )
}

.get_check_hf <- function(
  remote,
  label = NULL,
  version = NULL,
  snapshot = NULL,
  verify = FALSE
) {
  .assert_string(remote, TRUE)
  .get_check_content(
    "hf",
    NULL,
    remote,
    NULL,
    label,
    version,
    snapshot,
    verify
  )
}

.get_check_content <- function(
  type,
  direct,
  remote,
  tag,
  label,
  version,
  snapshot,
  verify
) {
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
  .assert_string(tag)
  .assert_directory_labels(label)
  .assert_string(version)
  if (!is.null(snapshot)) {
    .cas_digests(.cas_string(snapshot))
  }

  workspace <- tempfile("projr-get-check-")
  fs::dir_create(workspace)
  on.exit(unlink(workspace, recursive = TRUE, expand = FALSE), add = TRUE)

  fallback_archive <- paste0(
    type,
    ":",
    direct %||% remote,
    if (!is.null(tag)) paste0("@", tag) else ""
  )
  resolve_err <- NULL
  pruned <- FALSE
  resolved <- tryCatch(
    .get_resolve(
      type,
      direct,
      remote,
      tag,
      label,
      version,
      workspace,
      snapshot = snapshot
    ),
    error = function(e) {
      resolve_err <<- conditionMessage(e)
      pruned <<- inherits(e, "projr_remote_pruned")
      NULL
    }
  )
  if (is.null(resolved)) {
    check_labels <- label %||% NA_character_
    ver <- if (is.null(version)) NA_character_ else .cas_version(version)
    rows <- lapply(check_labels, function(lbl) {
      .check_dir_row(
        label = lbl,
        archive = fallback_archive,
        version = ver,
        manifest = FALSE,
        available = FALSE,
        verified = FALSE,
        status = if (pruned) "pruned" else "error",
        detail = resolve_err
      )
    })
    issues <- lapply(check_labels, function(lbl) {
      .check_issue_row(lbl, "", "error", NA_character_, NA_character_)
    })
    return(.check_result_build(rows, issues, ver, verify))
  }

  .get_check_sources(
    sources = resolved$sources,
    labels = resolved$label,
    version = resolved$version,
    producer = resolved$producer,
    workspace = workspace,
    verify = verify,
    fallback_archive = fallback_archive
  )
}

.get_check_sources <- function(
  sources,
  labels,
  version,
  producer,
  workspace,
  verify,
  fallback_archive = "",
  resolve_error = NULL
) {
  hashing <- producer$hashing %||%
    list(approach = "cpp", cores = 1L, algorithm = "blake3")
  dir_rows <- vector("list", length(labels))
  issue_rows <- list()

  for (i in seq_along(labels)) {
    lbl <- labels[[i]]
    res <- .check_one_label(
      sources = sources,
      label = lbl,
      version = version,
      producer = producer,
      workspace = workspace,
      hashing = hashing,
      verify = verify,
      fallback_archive = fallback_archive,
      resolve_error = resolve_error
    )
    dir_rows[[i]] <- res$dir
    if (length(res$issues)) {
      issue_rows <- c(issue_rows, res$issues)
    }
  }

  fence_error <- tryCatch(
    {
      .pub_check_source_generations(sources)
      NULL
    },
    error = identity
  )
  if (!is.null(fence_error)) {
    dir_rows <- lapply(dir_rows, function(row) {
      row$available <- row$verified <- FALSE
      row$status <- "error"
      row$detail <- conditionMessage(fence_error)
      row
    })
    issue_rows <- lapply(labels, function(label) {
      .check_issue_row(label, "", "error")
    })
  }
  .check_result_build(dir_rows, issue_rows, version, verify)
}

.check_one_label <- function(
  sources,
  label,
  version,
  producer,
  workspace,
  hashing,
  verify,
  fallback_archive,
  resolve_error = NULL
) {
  archives <- Filter(function(s) !is.null(s$cas), sources)
  cas <- Filter(
    function(s) !is.null(.cas_get_reference(s, version, label)),
    archives
  )
  if (length(cas)) {
    return(.check_one_label_cas(
      cas,
      sources,
      label,
      version,
      workspace,
      hashing,
      verify
    ))
  }
  if (
    length(archives) &&
      all(vapply(
        sources,
        function(s) !is.null(s$cas) || s$type == "metadata",
        TRUE
      ))
  ) {
    arch_name <- paste(
      vapply(archives, .check_source_name, character(1)),
      collapse = ", "
    )
    return(list(
      dir = .check_dir_row(
        label,
        arch_name,
        version,
        FALSE,
        FALSE,
        FALSE,
        "missing_manifest",
        paste0("No CAS snapshot for ", label, " at ", version, ".")
      ),
      issues = list()
    ))
  }

  ordered <- .check_order_sources(sources, producer, label)
  project_snap <- NULL
  expected_snap <- NULL
  checked_archives <- character()
  best_failure <- NULL

  for (source in ordered) {
    if (
      !is.null(source$cas) ||
        (source$type == "zenodo" && !identical(source$label, label))
    ) {
      next
    }
    snap_err <- NULL
    snap <- tryCatch(
      .check_snapshot(source$store, source$csv, label, version),
      error = function(e) {
        snap_err <<- conditionMessage(e)
        NULL
      }
    )
    if (!is.null(snap_err)) {
      return(list(
        dir = .check_dir_row(
          label,
          .check_source_name(source),
          version,
          FALSE,
          FALSE,
          FALSE,
          "error",
          snap_err
        ),
        issues = list(.check_issue_row(label, "", "error"))
      ))
    }
    archived_empty <- source$type == "local" &&
      identical(source$structure, "archive") &&
      !is.null(snap$files) &&
      !length(snap$files) &&
      !length(snap$missing_hash)
    if (source$type %in% c("metadata", "project")) {
      project_snap <- snap
    }
    if (
      !is.null(snap$id) &&
        !is.null(project_snap$id) &&
        !identical(snap$id, project_snap$id)
    ) {
      return(list(
        dir = .check_dir_row(
          label,
          .check_source_name(source),
          version,
          TRUE,
          FALSE,
          FALSE,
          "error",
          paste0("Sources disagree about ", label, " at ", version, ".")
        ),
        issues = list(.check_issue_row(label, "", "error"))
      ))
    }
    if (is.null(snap) || (is.null(snap$files) && !length(snap$missing_hash))) {
      if (
        is.null(project_snap) ||
          (is.null(project_snap$files) && !length(project_snap$missing_hash))
      ) {
        if (!source$type %in% c("metadata")) {
          checked_archives <- unique(c(
            checked_archives,
            .check_source_name(source)
          ))
        }
        next
      }
      snap <- project_snap
    } else if (!is.null(project_snap)) {
      snap$versions <- unique(c(snap$versions, project_snap$versions))
    }
    if (
      !is.null(expected_snap) &&
        (!identical(expected_snap$files, snap$files) ||
          !identical(expected_snap$missing_hash, snap$missing_hash))
    ) {
      return(list(
        dir = .check_dir_row(
          label,
          .check_source_name(source),
          version,
          TRUE,
          FALSE,
          FALSE,
          "error",
          paste0("Sources disagree about ", label, " at ", version, ".")
        ),
        issues = list(.check_issue_row(label, "", "error"))
      ))
    }
    expected_snap <- snap

    # Check the physical empty witnesses for an ordinary local archive.
    if (!archived_empty && !length(snap$files) && !length(snap$missing_hash)) {
      arch <- if (source$type == "metadata") {
        "checkout"
      } else {
        .check_source_name(source)
      }
      return(list(
        dir = .check_dir_row(
          label,
          arch,
          version,
          TRUE,
          TRUE,
          isTRUE(verify),
          if (verify) "verified" else "available",
          ""
        ),
        issues = list()
      ))
    }
    if (source$type == "metadata") {
      next
    }

    if (!source$type %in% c("metadata", "project")) {
      snap$versions <- unique(c(
        snap$versions,
        .restore_matching_versions(source$store, label, snap)
      ))
    }

    arch <- .check_source_name(source)
    checked_archives <- unique(c(checked_archives, arch))
    snap$archived_empty <- archived_empty
    attempt <- .check_source_payload(
      source,
      producer,
      label,
      version,
      snap,
      workspace,
      hashing,
      verify
    )
    if (isTRUE(attempt$ok)) {
      return(list(
        dir = .check_dir_row(
          label,
          arch,
          version,
          TRUE,
          TRUE,
          isTRUE(attempt$verified),
          if (isTRUE(attempt$verified)) "verified" else "available",
          ""
        ),
        issues = list()
      ))
    }
    if (
      is.null(best_failure) ||
        (length(attempt$issues) && !.check_has_mismatch(best_failure$issues))
    ) {
      best_failure <- attempt
      best_failure$archive <- arch
    }
  }

  arch_str <- if (length(checked_archives)) {
    paste(checked_archives, collapse = ", ")
  } else {
    fallback_archive
  }

  if (is.null(expected_snap)) {
    detail <- resolve_error %||%
      paste0("No manifest snapshot recorded for ", label, " at ", version, ".")
    return(list(
      dir = .check_dir_row(
        label,
        arch_str,
        version,
        FALSE,
        FALSE,
        FALSE,
        "missing_manifest",
        detail
      ),
      issues = list()
    ))
  }

  if (!is.null(best_failure)) {
    return(list(
      dir = .check_dir_row(
        label,
        best_failure$archive,
        version,
        TRUE,
        isTRUE(best_failure$available),
        FALSE,
        best_failure$status,
        best_failure$detail
      ),
      issues = best_failure$issues
    ))
  }

  # Manifest found (e.g. in checkout), but no payload source was available.
  missing_issues <- c(
    lapply(expected_snap$missing_hash, function(f) {
      .check_issue_row(label, f, "missing_hash")
    }),
    lapply(names(expected_snap$files), function(f) {
      .check_issue_row(label, f, "missing_file", expected_snap$files[[f]])
    })
  )
  detail <- resolve_error %||%
    paste0("No matching archive found for ", label, " at ", version, ".")
  list(
    dir = .check_dir_row(
      label,
      arch_str,
      version,
      TRUE,
      FALSE,
      FALSE,
      "missing_files",
      detail
    ),
    issues = missing_issues
  )
}

.check_one_label_cas <- function(
  cas,
  sources,
  label,
  version,
  workspace,
  hashing,
  verify
) {
  roots <- vapply(
    cas,
    function(source) {
      id <- .cas_get_reference(source, version, label)
      index <- source$index
      index$tree[index$reference == id & index$label == label][[1L]]
    },
    ""
  )
  source <- cas[[1L]]
  arch <- .check_source_name(source)
  if (length(unique(roots)) > 1L) {
    return(list(
      dir = .check_dir_row(
        label,
        arch,
        version,
        TRUE,
        FALSE,
        FALSE,
        "error",
        paste0("CAS sources disagree about ", label, " at ", version, ".")
      ),
      issues = list(.check_issue_row(label, "", "error"))
    ))
  }
  if (!verify) {
    return(list(
      dir = .check_dir_row(
        label,
        arch,
        version,
        TRUE,
        TRUE,
        FALSE,
        "available",
        ""
      ),
      issues = list()
    ))
  }

  project_sources <- Filter(
    function(s) s$type %in% c("metadata", "project"),
    sources
  )
  expected_hint <- NULL
  project_snap <- NULL
  for (project in project_sources) {
    candidate <- .check_snapshot(project$store, project$csv, label, version)
    if (!is.null(candidate)) {
      project_snap <- candidate
      if (length(candidate$files)) {
        expected_hint <- candidate$files
        break
      }
    }
  }
  stage <- tempfile("projr-check-cas-", tmpdir = workspace)
  fs::dir_create(stage)
  on.exit(unlink(stage, recursive = TRUE, expand = FALSE), add = TRUE)
  err <- NULL
  snap <- tryCatch(
    .cas_get_stage(
      source,
      label,
      version,
      stage,
      hashing,
      expected = expected_hint
    ),
    error = function(e) {
      err <<- conditionMessage(e)
      NULL
    }
  )
  if (!is.null(err)) {
    return(list(
      dir = .check_dir_row(
        label,
        arch,
        version,
        TRUE,
        FALSE,
        FALSE,
        "verification_failed",
        err
      ),
      issues = list(.check_issue_row(label, "", "error"))
    ))
  }
  if (!is.null(project_snap)) {
    issues <- .check_compare_dir(
      stage,
      project_snap$files,
      hashing,
      label,
      project_snap$missing_hash
    )
    if (length(issues)) {
      return(list(
        dir = .check_dir_row(
          label,
          arch,
          version,
          TRUE,
          TRUE,
          FALSE,
          "verification_failed",
          paste0("CAS contents differ from recorded manifest for ", label, ".")
        ),
        issues = issues
      ))
    }
  }
  list(
    dir = .check_dir_row(
      label,
      arch,
      version,
      TRUE,
      TRUE,
      TRUE,
      "verified",
      ""
    ),
    issues = list()
  )
}

.check_source_payload <- function(
  source,
  producer,
  label,
  version,
  snap,
  workspace,
  hashing,
  verify
) {
  tryCatch(
    {
      if (source$type %in% c("local", "project")) {
        .check_local_payload(
          source,
          producer,
          label,
          version,
          snap,
          hashing,
          verify
        )
      } else if (source$type == "github") {
        .with_github_token(
          source$token,
          .check_github_payload(
            source,
            label,
            version,
            snap,
            workspace,
            hashing,
            verify
          )
        )
      } else if (source$type == "s3") {
        .with_s3_target(
          source$target,
          .check_remote_files_payload(
            source,
            label,
            version,
            snap,
            workspace,
            hashing,
            verify,
            kind = "s3"
          )
        )
      } else if (source$type == "hf") {
        .with_hf_target(
          source$target,
          .check_remote_files_payload(
            source,
            label,
            version,
            snap,
            workspace,
            hashing,
            verify,
            kind = "hf"
          ),
          snapshot = source$hf_snapshot
        )
      } else if (source$type == "zenodo") {
        .check_zenodo_payload(source, label, snap, workspace, hashing, verify)
      } else {
        list(
          ok = FALSE,
          available = FALSE,
          verified = FALSE,
          status = "error",
          detail = paste0("Unsupported source type: ", source$type),
          issues = list(.check_issue_row(label, "", "error"))
        )
      }
    },
    error = function(e) {
      list(
        ok = FALSE,
        available = FALSE,
        verified = FALSE,
        status = "error",
        detail = conditionMessage(e),
        issues = list(.check_issue_row(label, "", "error"))
      )
    }
  )
}

# Keep searching for a valid copy. If none works, report changed bytes
# ahead of an absent copy, both across sources and within one archive.
.check_has_mismatch <- function(issues) {
  any(vapply(issues, function(row) row$issue == "hash_mismatch", logical(1)))
}

.check_local_payload <- function(
  source,
  producer,
  label,
  version,
  snap,
  hashing,
  verify
) {
  group_files <- NULL
  if (source$type == "project") {
    group_files <- .get_project_group_paths(
      source,
      label,
      c(names(snap$files), snap$missing_hash)
    )
    path <- if (!is.null(group_files)) {
      "."
    } else if (label == "data") {
      "data"
    } else {
      source$dirs[[label]]$path
    }
    if (is.null(path)) {
      return(list(
        ok = FALSE,
        available = FALSE,
        verified = FALSE,
        status = "missing_files",
        detail = paste0(
          "Directory ",
          label,
          " not declared in source project."
        ),
        issues = .check_missing_issues(label, snap)
      ))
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
      return(list(
        ok = FALSE,
        available = FALSE,
        verified = FALSE,
        status = "missing_files",
        detail = paste0("Cannot resolve path for ", label, "."),
        issues = .check_missing_issues(label, snap)
      ))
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

  expected_names <- unique(c(names(snap$files), snap$missing_hash))
  best <- NULL
  for (path in unique(candidates)) {
    if (!dir.exists(path) || fs::link_exists(path)) {
      next
    }
    if (source$type == "local") {
      .path_check_no_links(source$root, fs::path_rel(path, source$root))
    }
    path <- as.character(fs::path_real(path))
    files <- if (!is.null(group_files)) {
      group_files
    } else if (
      source$type == "local" && !source$append && source$structure == "latest"
    ) {
      .remote_file_ls_local(structure(path, label_at_root = TRUE))
    } else {
      .hash_dir_files(
        path,
        .get_local_dir_exc(source, label, path, expected_names),
        allow_links = FALSE
      )
    }

    if (!verify) {
      issues <- .check_compare_names(files, snap, label)
      if (!length(issues)) {
        return(list(ok = TRUE, available = TRUE, verified = FALSE, path = path))
      }
      if (is.null(best)) {
        best <- list(
          ok = FALSE,
          available = FALSE,
          verified = FALSE,
          status = "missing_files",
          detail = .check_issue_summary(issues),
          issues = issues
        )
      }
      next
    }

    issues <- .check_compare_dir(
      path,
      snap$files,
      hashing,
      label,
      snap$missing_hash,
      files = files
    )
    if (!length(issues)) {
      return(list(ok = TRUE, available = TRUE, verified = TRUE, path = path))
    }
    if (
      is.null(best) ||
        (.check_has_mismatch(issues) && !.check_has_mismatch(best$issues))
    ) {
      best <- list(
        ok = FALSE,
        available = all(expected_names %in% files),
        verified = FALSE,
        status = "verification_failed",
        detail = .check_issue_summary(issues),
        issues = issues
      )
    }
  }

  if (
    isTRUE(snap$archived_empty) &&
      .get_local_empty_absent(candidates) &&
      .get_local_empty_recorded(source, version)
  ) {
    return(list(ok = TRUE, available = TRUE, verified = verify))
  }
  best %||%
    list(
      ok = FALSE,
      available = FALSE,
      verified = FALSE,
      status = "missing_files",
      detail = paste0(
        "No matching directory found for ",
        label,
        " at ",
        version,
        "."
      ),
      issues = .check_missing_issues(label, snap)
    )
}

.check_github_payload <- function(
  source,
  label,
  version,
  snap,
  workspace,
  hashing,
  verify
) {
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
  if (isTRUE(source$direct_tag)) {
    candidates <- c(
      candidates,
      .remote_get_path_rel_github(NULL, TRUE, label, "latest", version, FALSE)
    )
  }
  asset <- intersect(candidates, source$assets)
  if (!length(asset)) {
    return(list(
      ok = FALSE,
      available = FALSE,
      verified = FALSE,
      status = "missing_files",
      detail = paste0(
        "No release asset listed for ",
        label,
        " at ",
        version,
        "."
      ),
      issues = .check_missing_issues(label, snap)
    ))
  }
  if (!verify) {
    if (length(snap$missing_hash)) {
      issues <- lapply(snap$missing_hash, function(f) {
        .check_issue_row(label, f, "missing_hash")
      })
      return(list(
        ok = FALSE,
        available = TRUE,
        verified = FALSE,
        status = "verification_failed",
        detail = .check_issue_summary(issues),
        issues = issues
      ))
    }
    return(list(ok = TRUE, available = TRUE, verified = FALSE))
  }

  zip <- .remote_file_get_all_github_httr(
    source$repo,
    source$tag,
    asset[1L],
    workspace,
    token = source$credential,
    asset = source$release$assets[[asset[1L]]]
  )
  if (length(zip) != 1L || !file.exists(zip)) {
    return(list(
      ok = FALSE,
      available = FALSE,
      verified = FALSE,
      status = "missing_files",
      detail = "Missing archive download.",
      issues = .check_missing_issues(label, snap)
    ))
  }
  if (dir.exists(zip)) {
    stage <- zip
    on.exit(unlink(stage, recursive = TRUE, expand = FALSE), add = TRUE)
  } else {
    entries <- utils::unzip(zip, list = TRUE)$Name
    files <- entries[!endsWith(entries, "/")]
    if (anyDuplicated(files) || !all(.path_rel_is_safe(files))) {
      return(list(
        ok = FALSE,
        available = TRUE,
        verified = FALSE,
        status = "verification_failed",
        detail = "Archive contains duplicate or unsafe file paths.",
        issues = list(.check_issue_row(label, "", "error"))
      ))
    }
    stage <- tempfile("projr-check-gh-", tmpdir = workspace)
    fs::dir_create(stage)
    on.exit(unlink(stage, recursive = TRUE, expand = FALSE), add = TRUE)
    if (length(files)) {
      .size_check_zip(zip, files)
      withCallingHandlers(
        utils::unzip(zip, files = files, exdir = stage),
        warning = function(w) stop(conditionMessage(w), call. = FALSE)
      )
    }
  }
  issues <- .check_compare_dir(
    stage,
    snap$files,
    hashing,
    label,
    snap$missing_hash
  )
  if (!length(issues)) {
    return(list(ok = TRUE, available = TRUE, verified = TRUE))
  }
  list(
    ok = FALSE,
    available = TRUE,
    verified = FALSE,
    status = "verification_failed",
    detail = .check_issue_summary(issues),
    issues = issues
  )
}

.check_remote_files_payload <- function(
  source,
  label,
  version,
  snap,
  workspace,
  hashing,
  verify,
  kind
) {
  if (kind == "hf") {
    .hf_check_not_publishing(source$root)
  }
  key_fn <- if (kind == "s3") .s3_key else .hf_key
  ls_fn <- if (kind == "s3") .remote_file_ls_s3 else .remote_file_ls_hf
  best <- NULL
  for (v in unique(c(version, snap$versions))) {
    key <- key_fn(.remote_get_path_rel_hierarchy(
      source$root,
      source$append,
      label,
      source$structure,
      v,
      pre = FALSE,
      empty = FALSE
    ))
    files <- ls_fn(.get_listing_root(key, source))
    if (!length(files)) {
      next
    }
    if (!verify) {
      issues <- .check_compare_names(files, snap, label)
      if (!length(issues)) {
        return(list(ok = TRUE, available = TRUE, verified = FALSE))
      }
      if (is.null(best)) {
        best <- list(
          ok = FALSE,
          available = FALSE,
          verified = FALSE,
          status = "missing_files",
          detail = .check_issue_summary(issues),
          issues = issues
        )
      }
      next
    }
    stage <- tempfile("projr-check-remote-", tmpdir = workspace)
    fs::dir_create(stage)
    on.exit(unlink(stage, recursive = TRUE, expand = FALSE), add = TRUE)
    if (kind == "s3") {
      .s3_get_files(key, files, stage)
    } else {
      .hf_get_many(
        .hf_key_vec(file.path(key, files)),
        .path_join_remote(stage, files)
      )
    }
    issues <- .check_compare_dir(
      stage,
      snap$files,
      hashing,
      label,
      snap$missing_hash
    )
    if (!length(issues)) {
      return(list(ok = TRUE, available = TRUE, verified = TRUE))
    }
    if (
      is.null(best) ||
        (.check_has_mismatch(issues) && !.check_has_mismatch(best$issues))
    ) {
      best <- list(
        ok = FALSE,
        available = TRUE,
        verified = FALSE,
        status = "verification_failed",
        detail = .check_issue_summary(issues),
        issues = issues
      )
    }
  }
  best %||%
    list(
      ok = FALSE,
      available = FALSE,
      verified = FALSE,
      status = "missing_files",
      detail = paste0(
        "No matching remote files for ",
        label,
        " at ",
        version,
        "."
      ),
      issues = .check_missing_issues(label, snap)
    )
}

.check_zenodo_payload <- function(
  source,
  label,
  snap,
  workspace,
  hashing,
  verify
) {
  target <- .download_target("zenodo", source$definition)
  if (!identical(target$id, source$version)) {
    return(list(
      ok = FALSE,
      available = FALSE,
      verified = FALSE,
      status = "missing_files",
      detail = paste0(
        "Zenodo did not return recorded version ",
        source$version,
        "."
      ),
      issues = .check_missing_issues(label, snap)
    ))
  }
  if (!verify) {
    if (length(snap$missing_hash)) {
      issues <- lapply(snap$missing_hash, function(f) {
        .check_issue_row(label, f, "missing_hash")
      })
      return(list(
        ok = FALSE,
        available = TRUE,
        verified = FALSE,
        status = "verification_failed",
        detail = .check_issue_summary(issues),
        issues = issues
      ))
    }
    return(list(ok = TRUE, available = TRUE, verified = FALSE))
  }
  stage <- tempfile("projr-check-zenodo-", tmpdir = workspace)
  fs::dir_create(stage)
  on.exit(unlink(stage, recursive = TRUE, expand = FALSE), add = TRUE)
  if (is.null(source$root) && is.null(source$files)) {
    .download_fetch(target, stage, source$definition$extract)
  } else {
    full <- tempfile("projr-check-zenodo-full-", tmpdir = workspace)
    fs::dir_create(full)
    on.exit(unlink(full, recursive = TRUE, expand = FALSE), add = TRUE)
    .download_fetch(target, full, source$definition$extract)
    .get_select_move(full, stage, source$root, source$files, label)
  }
  issues <- .check_compare_dir(
    stage,
    snap$files,
    hashing,
    label,
    snap$missing_hash
  )
  if (!length(issues)) {
    return(list(ok = TRUE, available = TRUE, verified = TRUE))
  }
  list(
    ok = FALSE,
    available = TRUE,
    verified = FALSE,
    status = "verification_failed",
    detail = .check_issue_summary(issues),
    issues = issues
  )
}

# Read a manifest snapshot like `.restore_build_snapshot()`, but tolerate
# missing/invalid recorded hashes so checks can report them as `missing_hash`.
.check_snapshot <- function(store, csv, label, version) {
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
      return(list(id = id, files = NULL, missing_hash = character()))
    }
    rows <- .manifest_store_expand(row, store)
  } else {
    history <- .manifest_read(csv)
    history <- history[history$label == label, , drop = FALSE]
    rows <- history[history$version == version, , drop = FALSE]
    if (!nrow(rows)) {
      return(NULL)
    }
    parsed <- .check_snapshot_files(rows)
    if (length(parsed$missing_hash)) {
      versions <- version
    } else {
      groups <- split(history, history$version)
      versions <- names(Filter(
        function(x) identical(.check_snapshot_files(x)$files, parsed$files),
        groups
      ))
    }
  }
  if (.manifest_store_ready(store)) {
    parsed <- .check_snapshot_files(rows)
  }
  numbers <- numeric_version(sub("^v", "", versions))
  versions <- versions[order(numbers, versions, method = "radix")]
  hit_v <- match(version, versions)
  if (!is.na(hit_v)) {
    versions <- versions[seq_len(hit_v)]
  }
  list(
    files = parsed$files,
    missing_hash = parsed$missing_hash,
    versions = versions,
    id = id
  )
}

.check_snapshot_files <- function(rows) {
  files <- rows$fn
  hashes <- rows$hash
  if (identical(files, "") && identical(hashes, "")) {
    return(list(files = character(), missing_hash = character()))
  }
  missing_hash <- character()
  valid <- !is.na(hashes) & nzchar(hashes) & .hash_is_valid(hashes)
  if (any(!valid)) {
    missing_hash <- sort(
      unique(files[!valid & !is.na(files) & nzchar(files)]),
      method = "radix"
    )
  }
  keep <- valid & !is.na(files) & nzchar(files)
  out <- stats::setNames(hashes[keep], files[keep])
  out <- out[order(names(out), method = "radix")]
  list(files = out, missing_hash = missing_hash)
}

.check_compare_names <- function(actual_files, snap, label) {
  issues <- list()
  for (f in snap$missing_hash) {
    issues[[length(issues) + 1L]] <- .check_issue_row(label, f, "missing_hash")
  }
  expected_names <- unique(c(names(snap$files), snap$missing_hash))
  missing <- sort(setdiff(expected_names, actual_files), method = "radix")
  hashes <- snap$files[match(missing, names(snap$files))]
  for (i in seq_along(missing)) {
    f <- missing[[i]]
    exp_hash <- hashes[[i]]
    issues[[length(issues) + 1L]] <- .check_issue_row(
      label,
      f,
      "missing_file",
      expected = exp_hash
    )
  }
  for (f in sort(setdiff(actual_files, expected_names), method = "radix")) {
    issues[[length(issues) + 1L]] <- .check_issue_row(label, f, "extra_file")
  }
  issues
}

.check_compare_dir <- function(
  path,
  expected,
  hashing,
  label,
  missing_hash = character(),
  files = NULL
) {
  actual_files <- files %||% .hash_dir_files(path, allow_links = FALSE)
  issues <- .check_compare_names(
    actual_files,
    list(files = expected, missing_hash = missing_hash),
    label
  )
  present <- sort(intersect(actual_files, names(expected)), method = "radix")
  if (!length(present)) {
    return(issues)
  }
  exp_present <- expected[present]
  # The caller may have selected just a few files in an entire checkout.
  # Both vectors follow the same sorted names. Only differences need rows.
  actual_hashes <- .restore_build_hashes(
    path,
    hashing,
    expected = exp_present,
    only = present
  )
  if (!identical(names(actual_hashes), present)) {
    stop(
      "Files changed during verification of ",
      label,
      ". Retry the check.",
      call. = FALSE
    )
  }
  for (i in which(is.na(actual_hashes) | exp_present != actual_hashes)) {
    issues[[length(issues) + 1L]] <- .check_issue_row(
      label,
      present[[i]],
      "hash_mismatch",
      expected = exp_present[[i]],
      actual = actual_hashes[[i]]
    )
  }
  issues
}

.check_missing_issues <- function(label, snap) {
  c(
    lapply(snap$missing_hash, function(f) {
      .check_issue_row(label, f, "missing_hash")
    }),
    lapply(seq_along(snap$files), function(i) {
      .check_issue_row(
        label,
        names(snap$files)[[i]],
        "missing_file",
        expected = snap$files[[i]]
      )
    })
  )
}

.check_order_sources <- function(sources, producer, label) {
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
  sources[order(priority)]
}

.check_source_name <- function(source) {
  if (source$type == "local") {
    paste0("local:", source$root)
  } else if (source$type == "project") {
    paste0("project:", source$root)
  } else if (source$type == "github") {
    paste0("github:", source$repo, "@", source$tag)
  } else if (source$type == "s3") {
    paste0("s3:", source$key)
  } else if (source$type == "hf") {
    paste0("hf:", source$key)
  } else if (source$type == "zenodo") {
    paste0("zenodo:", source$version)
  } else {
    source$type
  }
}

.check_dir_row <- function(
  label,
  archive,
  version,
  manifest,
  available,
  verified,
  status,
  detail
) {
  data.frame(
    label = as.character(label),
    archive = as.character(archive),
    version = as.character(version),
    manifest = as.logical(manifest),
    available = as.logical(available),
    verified = as.logical(verified),
    status = as.character(status),
    detail = as.character(detail),
    stringsAsFactors = FALSE
  )
}

.check_issue_row <- function(
  label,
  file,
  issue,
  expected = NA_character_,
  actual = NA_character_
) {
  data.frame(
    label = as.character(label),
    file = as.character(file),
    issue = as.character(issue),
    expected = as.character(expected),
    actual = as.character(actual),
    stringsAsFactors = FALSE
  )
}

.check_issue_summary <- function(issues) {
  tbl <- do.call(rbind, issues)
  counts <- table(tbl$issue)
  paste(
    paste0(names(counts), ": ", as.integer(counts)),
    collapse = ", "
  )
}

.check_result_build <- function(dir_rows, issue_rows, version, verify) {
  directories <- if (length(dir_rows)) {
    do.call(rbind, dir_rows)
  } else {
    .check_dir_row(
      character(),
      character(),
      character(),
      logical(),
      logical(),
      logical(),
      character(),
      character()
    )
  }
  rownames(directories) <- NULL
  issues <- if (length(issue_rows)) {
    do.call(rbind, issue_rows)
  } else {
    .check_issue_row(
      character(),
      character(),
      character(),
      character(),
      character()
    )
  }
  rownames(issues) <- NULL
  ok <- all(directories$available & (!verify | directories$verified)) &&
    nrow(issues) == 0L

  .check_cli_report(directories, issues, verify)

  list(
    ok = ok,
    verify = verify,
    version = version,
    directories = directories,
    issues = issues
  )
}

.check_cli_report <- function(directories, issues, verify) {
  if (!nrow(directories)) {
    .cli_info("No directories to check.")
    return(invisible(NULL))
  }
  for (i in seq_len(nrow(directories))) {
    row <- directories[i, , drop = FALSE]
    msg <- paste0(
      row$label,
      " [",
      row$archive,
      "]: ",
      row$status,
      if (nzchar(row$detail)) paste0(" (", row$detail, ")") else ""
    )
    if (row$status %in% c("verified", "available")) {
      .cli_success("{msg}")
    } else {
      .cli_message(
        "{msg}",
        log_type = "warning",
        console_level = "std",
        console_fn = cli::cli_alert_warning
      )
    }
  }
  if (nrow(issues)) {
    for (i in seq_len(nrow(issues))) {
      row <- issues[i, , drop = FALSE]
      if (nzchar(row$file)) {
        .cli_message(
          "  {row$label}/{row$file}: {row$issue}",
          log_type = "warning",
          console_level = "std",
          console_fn = cli::cli_alert_warning
        )
      }
    }
  }
  invisible(NULL)
}
