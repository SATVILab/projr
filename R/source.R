#' @title Fetch raw inputs from their sources
#' @description
#' Checks and fetches directories from the remotes that supply them, outside a
#' build. Without `remote`, `projr_source()` uses the remotes selected under
#' `build.source`, or else every remote registered under `remotes`. A label
#' offered by more than one registered remote must be fetched with `remote`.
#'
#' `mode: direct` applies to development builds. To copy files from a source
#' configured for direct reads, select a profile that sets `mode: copy` for
#' that source before calling `projr_source()`.
#'
#' Arguments override the configured `get` settings for this call. Files that
#' still match the last fetch are updated. Files changed locally since then
#' are conflicts: an interactive session asks whether to keep or replace them,
#' and otherwise `conflict` decides. Nothing changes until every selected label
#' has been checked.
#'
#' Downloads use private directories under `.projr/staging/` in the checkout
#' or its configured build cache. On another filesystem or when this location
#' is unavailable, projr stages near the target. A later transfer in the same
#' location can remove interrupted downloads with a matching checkout receipt
#' and a released lock. Unmarked directories and rollback backups are kept.
#'
#' On Windows without long-path support, projr stops before downloading if a
#' planned file path would reach 260 characters (248 for its folder). Move the
#' project to a shorter location or enable long paths (`LongPathsEnabled` in
#' the registry, with R 4.2 or later, and `git config core.longpaths true`).
#' Set `PROJR_CHECK_PATH_LENGTH=FALSE` to skip the check.
#'
#' @param label Character. Directory or file group labels. Defaults to each
#'   source's selection, which is every declared raw directory unless
#'   `build.source` lists content.
#' @param remote Character. A remote registered under `remotes`, named by its
#'   title or as `<type>:<title>` when the title is used by both types.
#' @param version Character. `"latest"`, a major version (`"1"`), a minor
#'   version (`"1.2"`), an exact build (`"1.2.3"`), or `"current"` to restore
#'   the inputs recorded for this checkout's completed build (see
#'   [projr_restore()]). Defaults to the configured version, or `"latest"`.
#'   Development project, URL and Zenodo sources accept only `"latest"`.
#'   Pin a URL by checksum or a Zenodo download by record in the remote definition.
#' @param cue Character. `"if-change"` (the default here), `"always"`,
#'   `"if-empty"` or `"never"`. `"if-empty"` fills missing file group members,
#'   preserves existing members and skips populated directories. `"never"`
#'   skips the request before remote discovery.
#' @param strategy Character. `"sync-diff"`, `"sync-purge"`, `"download-all"`
#'   or `"download-missing"`.
#' @param inspect Character. `"manifest"`, `"file"` or `"none"`.
#' @param conflict Character. `"error"`, `"local"` (keep changed local files)
#'   or `"remote"` (replace them).
#' @param log Logical. Write a detailed log of this call, including the
#'   progress of each download, to `.projr/logs/source/`. Default is `FALSE`.
#' @param from,root,files Select files within the remote label for this call,
#'   replacing the configured `content` entry for `label`, which must name one
#'   label. `from` is the remote's label (default: the configured one, else
#'   `label`). `root` is a folder inside it whose contents are installed
#'   without the `root` prefix. `files` lists globs relative to `root`: `*`
#'   and `?` match within a folder, `**` across folders, and a leading `!`
#'   excludes. Files outside the selection stay on disk. Changing a pattern
#'   or the receiving group can require a new manifest lookup at the same
#'   version. See the `content` settings in `vignette("configuration")`.
#'   With `version = "current"`, `files` filters one file group using the
#'   checkout's manifest. Only matching files can be replaced. This restore
#'   keeps recorded paths and rejects `from`, `root`, directory filters and
#'   the strategies `"download-all"` and `"download-missing"`.
#' @return Invisibly returns `TRUE`.
#' @seealso [projr_restore()], [projr_get_local()], [projr_get_github()]
#' @export
#' @examples
#' # A producer project with one completed build
#' producer <- file.path(tempdir(), "projr-example-producer")
#' dir.create(producer)
#' old_wd <- setwd(producer)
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
#'   'writeLines("a,b", projr::projr_path_get("output", "data.csv"))',
#'   "make.R"
#' )
#' \donttest{
#' # Builds take a few seconds
#' \dontshow{old_opt <- options(projr.supervise = FALSE, repos = character())}
#' \dontshow{tryCatch(}
#' projr_build_patch(project = producer)
#' \dontshow{, finally = options(old_opt))}
#'
#' # A consumer project that reads the producer's output as raw data
#' consumer <- file.path(tempdir(), "projr-example-consumer")
#' dir.create(consumer)
#' setwd(consumer)
#' writeLines(
#'   c("directories:", "  raw-data:", "    path: _raw_data"),
#'   "_projr.yml"
#' )
#' projr_yml_remote_add_project("producer", path = producer)
#' projr_yml_source_add("producer", content = c("raw-data" = "output"))
#' projr_source()
#' list.files("_raw_data")
#' setwd(producer)
#' unlink(consumer, recursive = TRUE)
#' }
#' setwd(old_wd)
#' unlink(producer, recursive = TRUE)
projr_source <- function(
  label = NULL,
  remote = NULL,
  version = NULL,
  cue = NULL,
  strategy = NULL,
  inspect = NULL,
  conflict = NULL,
  log = FALSE,
  from = NULL,
  root = NULL,
  files = NULL
) {
  restore_clients <- .s3_client_scope()
  on.exit(restore_clients(), add = TRUE)
  .assert_flag(log, TRUE)
  .log_session(
    "source",
    log,
    .source_run(
      label,
      remote,
      version,
      cue,
      strategy,
      inspect,
      conflict,
      list(from = from, root = root, files = files)
    )
  )
}

.source_run <- function(
  label,
  remote,
  version,
  cue,
  strategy,
  inspect,
  conflict,
  select = list()
) {
  select <- Filter(Negate(is.null), select)
  if (length(select) && length(label) != 1L) {
    stop("from, root and files require exactly one label.", call. = FALSE)
  }
  fetch <- .opt_remote_fetch_get()
  .assert_chr(label)
  .assert_string(remote)
  .assert_string(version)
  if (
    !is.null(version) &&
      !version %in% c("latest", "current") &&
      !grepl("^[0-9]+(\\.[0-9]+){0,2}$", version)
  ) {
    stop(
      "version must be latest, current or an x, x.y or x.y.z version.",
      call. = FALSE
    )
  }
  .assert_in_single(cue, fetch[["cue"]])
  .assert_in_single(strategy, fetch[["strategy"]])
  .assert_in_single(inspect, fetch[["inspect"]])
  .assert_in_single(conflict, fetch[["conflict"]])
  if (isTRUE(cue == "never")) {
    return(invisible(TRUE))
  }
  if (isTRUE(version == "current")) {
    return(.source_current(label, remote, conflict, cue, strategy, select))
  }
  overrides <- Filter(
    Negate(is.null),
    list(
      version = version,
      cue = cue %||% "if-change",
      strategy = strategy,
      inspect = inspect,
      conflict = conflict
    )
  )
  workspace <- tempfile("projr-source-")
  fs::dir_create(workspace)
  on.exit(unlink(workspace, recursive = TRUE, expand = FALSE), add = TRUE)
  reads <- new.env(parent = emptyenv())
  sources <- lapply(
    .source_targets(label, remote, workspace, version, reads),
    function(source) {
      source <- utils::modifyList(source, overrides)
      .yml_check_remote_fetch(source, paste0(source$type, ":", source$title))
      if (length(select) && label %in% source[["content"]]) {
        select[["from"]] <- select[["from"]] %||% .source_from(source, label)
        parsed <- .source_select_parse(select, label, "projr_source()")
        source[["from"]][[label]] <- parsed[["from"]]
        source[["select"]][label] <- list(
          if (!is.null(parsed[["root"]]) || !is.null(parsed[["files"]])) {
            parsed
          }
        )
      }
      source
    }
  )
  # Offline skips can succeed in a read-only checkout. If any write is
  # possible, plan again under the build claim using the current local files.
  direct <- names(Filter(.source_is_direct, sources))
  if (length(direct)) {
    stop(
      "projr_source() copies files. Set mode: copy for ",
      paste(direct, collapse = ", "),
      " to fetch them, or use projr_build_dev() to read them in place.",
      call. = FALSE
    )
  }
  .source_check_paths(sources)
  if (
    all(vapply(
      names(sources),
      function(ref) {
        source <- sources[[ref]]
        !is.null(.source_offline_status(source, ref, .source_hashes(source)))
      },
      logical(1L)
    ))
  ) {
    return(invisible(TRUE))
  }
  release <- .build_lock_acquire(.path_get())
  on.exit(release(), add = TRUE)
  plans <- tryCatch(
    .source_plan(workspace, sources, reads),
    projr_source_conflict = function(e) {
      if (!is.null(conflict) || !.is_interactive_and_not_test()) {
        stop(e)
      }
      choice <- .source_conflict_choice(conditionMessage(e))
      if (is.null(choice)) {
        stop("Cancelled. No files were changed.", call. = FALSE)
      }
      sources <- lapply(sources, function(source) {
        utils::modifyList(source, list(conflict = choice))
      })
      .source_plan(file.path(workspace, "resolved"), sources, reads)
    }
  )
  on.exit(.source_stages_clear(plans), add = TRUE)
  .source_install(plans)
  invisible(TRUE)
}

.source_conflict_choice <- function(message) {
  cli::cli_alert_warning("{message}")
  choice <- utils::menu(
    c("Keep my local files", "Replace them with the remote's", "Cancel"),
    title = "How should these files be handled?"
  )
  switch(as.character(choice), "1" = "local", "2" = "remote", NULL)
}

# version = "current" restores the inputs this checkout recorded.
.source_current <- function(label, remote, conflict, cue, strategy, select) {
  if (!is.null(select$from) || !is.null(select$root)) {
    stop(
      'version = "current" restores recorded paths and cannot remap from or root.',
      call. = FALSE
    )
  }
  if (!is.null(strategy) && startsWith(strategy, "download-")) {
    stop('version = "current" cannot apply ', strategy, ".", call. = FALSE)
  }
  patterns <- if (length(select)) {
    .source_select_parse(select, label, "projr_source()")$files
  }
  destination <- NULL
  if (!is.null(remote)) {
    ref <- .yml_remote_ref_resolve(
      remote,
      .yml_get(NULL)[["remotes"]],
      "remote"
    )
    if (!ref$type %in% .opt_remote_get_type()) {
      stop('version = "current" requires an archive remote.', call. = FALSE)
    }
    destination <- paste0(ref[["type"]], ":", ref[["title"]])
  }
  if (identical(conflict, "local")) {
    stop(
      "version = \"current\" restores the recorded files; use conflict = ",
      "\"error\" or \"remote\".",
      call. = FALSE
    )
  }
  .restore_run(
    label = label,
    version = NULL,
    destination = destination,
    clear = identical(conflict, "remote"),
    patterns = patterns,
    if_empty = isTRUE(cue == "if-empty")
  )
}

# The sources a call fetches from, in the shape `.yml_build_source_get()` returns.
.source_targets <- function(label, remote, workspace, version, reads) {
  yml <- .yml_get(NULL)
  configured <- .yml_build_source_get(NULL)
  if (!is.null(remote)) {
    ref <- .yml_remote_ref_resolve(remote, yml[["remotes"]], "remote")
    id <- paste0(ref[["type"]], ":", ref[["title"]])
    source <- configured[[id]] %||%
      .yml_build_source_get(NULL, stats::setNames(list(NULL), id))[[id]]
    if (!is.null(label)) {
      source[["content"]] <- label
      source[["explicit"]] <- TRUE
    }
    return(stats::setNames(list(source), id))
  }
  if (length(configured)) {
    if (is.null(label)) {
      return(configured)
    }
    sources <- lapply(configured, function(source) {
      source[["content"]] <- intersect(source[["content"]], label)
      source[["explicit"]] <- TRUE
      source
    })
    sources <- Filter(function(source) length(source[["content"]]), sources)
    missing <- setdiff(label, unlist(lapply(sources, `[[`, "content")))
    if (length(missing)) {
      stop(
        "build.source does not supply ",
        paste(missing, collapse = ", "),
        ". Name a remote.",
        call. = FALSE
      )
    }
    return(sources)
  }
  .source_targets_discover(label, yml, workspace, version, reads)
}

# Without build.source, assign each label to the one registered remote that
# has published it.
.source_targets_discover <- function(
  label,
  yml,
  workspace = NULL,
  version = NULL,
  reads = new.env(parent = emptyenv())
) {
  labels <- label %||% .files_raw_labels()
  ids <- unlist(lapply(.opt_remote_get_type(), function(type) {
    if (length(names(yml[["remotes"]][[type]]))) {
      paste0(type, ":", names(yml[["remotes"]][[type]]))
    }
  }))
  if (!length(ids)) {
    stop("No remotes are registered under remotes.", call. = FALSE)
  }
  if (is.null(workspace)) {
    workspace <- tempfile("projr-source-discover-")
    on.exit(unlink(workspace, recursive = TRUE, expand = FALSE), add = TRUE)
  }
  resolved <- list()
  holders <- list()
  for (id in ids) {
    ref <- .yml_remote_ref_resolve(id, yml[["remotes"]], "remote")
    definition <- yml[["remotes"]][[ref[["type"]]]][[ref[["title"]]]]
    # A remote that declares its content is trusted; others are checked.
    if (
      "content" %in%
        names(definition) &&
        !(identical(definition$structure, "cas") && isTRUE(definition$content))
    ) {
      published <- unlist(definition[["content"]], use.names = FALSE)
      for (x in intersect(labels, .glob_select(published, labels))) {
        holders[[x]] <- c(holders[[x]], id)
      }
      next
    }
    requested <- version %||% definition$get$version
    exact <- length(requested) && grepl("^[0-9]+[.][0-9]+[.][0-9]+$", requested)
    # A recorded pin already identifies its publisher when this is the sole
    # registered remote. Planning still verifies the local files before use.
    if (
      exact &&
        length(ids) == 1L &&
        all(vapply(
          labels,
          function(label) {
            record <- .source_record_read(label)
            identical(record$remote, id) &&
              identical(record$version, .version_v_add(requested))
          },
          logical(1L)
        ))
    ) {
      for (key in labels) {
        holders[[key]] <- id
      }
      next
    }
    ws <- tempfile("discover-", tmpdir = workspace)
    fs::dir_create(ws)
    resolved[[id]] <- tryCatch(
      .get_resolve(
        ref[["type"]],
        NULL,
        ref[["title"]],
        NULL,
        NULL,
        if (exact) requested,
        ws,
        all_versions = TRUE,
        reads = reads
      ),
      error = function(e) {
        if (inherits(e, "projr_remote_pruned")) {
          stop(e)
        }
        stop("Cannot inspect ", id, ": ", conditionMessage(e), call. = FALSE)
      }
    )
    published <- resolved[[id]][["label"]]
    for (x in intersect(labels, published)) {
      holders[[x]] <- c(holders[[x]], id)
    }
  }
  missing <- setdiff(labels, names(holders))
  if (!is.null(label) && length(missing)) {
    stop(
      "No registered remote has published ",
      paste(missing, collapse = ", "),
      ".",
      call. = FALSE
    )
  }
  shared <- Filter(function(x) length(x) > 1L, holders)
  if (length(shared)) {
    stop(
      paste0(
        names(shared),
        " is published by ",
        vapply(shared, paste, character(1L), collapse = " and "),
        collapse = "; "
      ),
      ". Choose one with remote.",
      call. = FALSE
    )
  }
  if (!length(holders)) {
    stop("No registered remote has published these labels.", call. = FALSE)
  }
  assigned <- split(names(holders), unlist(holders))
  sources <- lapply(names(assigned), function(id) {
    value <- stats::setNames(list(list(content = as.list(assigned[[id]]))), id)
    source <- .yml_build_source_get(NULL, value)[[id]]
    source[["explicit"]] <- !is.null(label)
    source[["resolved"]] <- resolved[[id]]
    source
  })
  stats::setNames(sources, names(assigned))
}

# build.source: check and fetch raw inputs before hooks and scripts run.
#
# `.source_plan()` resolves each selected remote, compares its files with the
# local copy and the last fetch, downloads what is needed into `workspace` and
# stops on conflicts before changing inputs. `.source_install()` then
# applies the plan and writes the fetch records.

.source_plan <- function(
  workspace,
  sources = .yml_build_source_get(NULL),
  reads = new.env(parent = emptyenv())
) {
  sources <- Filter(function(source) source[["cue"]] != "never", sources)
  if (!length(sources)) {
    return(list())
  }
  .cli_step("Checking raw-input sources")
  targets <- as.list(.source_check_paths(sources))
  .source_check_download_tokens(sources)
  .ignore_source_staging()
  stages <- list()
  complete <- FALSE
  on.exit(if (!complete) .source_stages_release(stages))
  root <- .path_get()
  stage <- function(path) {
    if (identical(path, root)) {
      path <- file.path(path, ".projr")
    }
    .source_check_target(path)
    dir <- .source_stage_dir(path)
    if (!dirname(dir) %in% dirname(names(stages) %||% character())) {
      .source_stages_reclaim(dirname(dir))
    }
    stages[[dir]] <<- .source_download_claim(dir)
    dir
  }
  plans <- list()
  conflicts <- character()
  for (ref in names(sources)) {
    # Keep the physical directories approved before any remote lookup.
    sources[[ref]]$targets <- targets
    remote <- .source_plan_remote(
      sources[[ref]],
      ref,
      tempfile("source-", tmpdir = workspace),
      stage,
      reads
    )
    plans <- c(plans, remote[["plans"]])
    conflicts <- c(conflicts, remote[["conflicts"]])
  }
  if (length(conflicts)) {
    stop(errorCondition(
      paste0(
        paste(conflicts, collapse = "\n"),
        "\nRun projr_source() to choose, or set conflict: local to keep ",
        "these files or conflict: remote to replace them."
      ),
      class = "projr_source_conflict"
    ))
  }
  .source_check_file_collisions(plans)
  complete <- TRUE
  attr(plans, "stages") <- stages
  plans
}

# One label per directory, and no directory inside another.
.source_check_paths <- function(sources) {
  labels <- .source_check_labels(sources)
  if (!length(labels)) {
    return(invisible(character()))
  }
  virtual <- intersect(labels, .files_labels())
  if (length(virtual)) {
    .files_check()
  }
  labels <- setdiff(labels, virtual)
  .dir_require_writable_labels(labels)
  paths <- vapply(
    labels,
    function(label) {
      as.character(fs::path_abs(
        projr_path_get_dir(label, create = FALSE, staged = FALSE)
      ))
    },
    character(1L)
  )
  .restore_build_check_paths(paths, action = "fetch raw inputs into")
}

.source_check_labels <- function(sources) {
  labels <- unlist(lapply(sources, `[[`, "content"), use.names = FALSE)
  if (!length(labels)) {
    return(character())
  }
  .assert_directory_labels(labels)
  for (source in sources) {
    .assert_directory_labels(.source_from(source))
  }
  repeated <- unique(labels[duplicated(labels)])
  if (length(repeated)) {
    stop(
      "build.source selects ",
      paste(repeated, collapse = ", "),
      " from more than one remote.",
      call. = FALSE
    )
  }
  labels
}

# Check required tokens before any source starts a transfer. A satisfied
# offline cue must still work without credentials.
.source_check_download_tokens <- function(sources) {
  for (ref in names(sources)) {
    source <- sources[[ref]]
    if (source$type != "zenodo" || source$cue == "never") {
      next
    }
    def <- .yml_remote_definition("zenodo", source$title)
    if (is.null(def$draft) && is.null(def$token)) {
      next
    }
    # Zenodo only supports latest. Its offline cue checks presence, so
    # leave hashing to the fetch itself.
    if (
      source$cue != "if-empty" ||
        is.null(.source_offline_status(
          source,
          ref,
          .source_hashes(source)
        ))
    ) {
      .zenodo_download_token(def)
    }
  }
  invisible(NULL)
}

.source_hashes <- function(source) {
  labels <- source[["content"]]
  lapply(stats::setNames(labels, labels), function(label) {
    files <- .source_local_files(label)
    if (label %in% .files_labels() || source$cue != "if-empty") {
      files <- .source_scope(source, label, files)
    }
    if (source$cue == "if-empty") {
      return(stats::setNames(rep(NA_character_, length(files)), files))
    }
    .restore_build_hashes(.source_input_path(label), only = files)
  })
}

# Old fetches could save a missing list as empty, retaining the ID of a
# nonempty manifest. Never reuse that result as a complete directory.
.source_empty_mismatch <- function(record) {
  !length(record$files) &&
    !isTRUE(record$cas) &&
    !identical(
      record$snapshot,
      .source_files_snapshot(stats::setNames(character(), character()))
    )
}

# Reuse the installed subset only while its exclusions still apply. A CAS
# tree ID describes the whole tree, so it cannot validate an empty filter.
.source_record_reusable <- function(record, source, label) {
  if (!.source_selection_matches(record, source, label)) {
    return(FALSE)
  }
  if (length(record$managed)) {
    return(identical(record$managed, .source_managed_files(label)))
  }
  if (length(record$files) || isTRUE(record$empty_group)) {
    return(TRUE)
  }
  if (isTRUE(record$cas)) {
    return(isTRUE(record$verified_empty))
  }
  !.source_empty_mismatch(record)
}

.source_pinned_record <- function(source, ref, label, version) {
  record <- .source_record_read(label)
  recorded_key <- record$source_key %||% record$cache_key
  # Legacy records still describe local edits. Verify the producer once
  # before trusting an exact pin when no concrete identity was saved.
  if (
    is.null(recorded_key) ||
      !identical(record$remote, ref) ||
      !identical(record$version, version) ||
      !.source_record_reusable(record, source, label)
  ) {
    return(NULL)
  }
  key <- .source_identity_key(source, label, version)
  if (is.null(key) || !identical(recorded_key, key)) {
    return(NULL)
  }
  if (isTRUE(record$cas) && !label %in% .files_labels()) {
    path <- .source_input_path(label)
    if (
      !dir.exists(path) ||
        !all(unlist(record$directories) %in% .cas_read_dirs(path))
    ) {
      return(NULL)
    }
  }
  record
}

.source_offline_status <- function(source, ref, local) {
  if (source$cue == "if-empty") {
    present <- vapply(
      source$content,
      function(label) {
        .source_present(source, ref, label, local[[label]])
      },
      logical(1)
    )
    if (all(present)) {
      return("present")
    }
    return(NULL)
  }
  requested <- source[["version"]]
  if (
    source[["cue"]] == "always" ||
      !grepl("^[0-9]+[.][0-9]+[.][0-9]+$", requested)
  ) {
    return(NULL)
  }
  version <- .version_v_add(requested)
  matches <- vapply(
    source[["content"]],
    function(label) {
      record <- .source_pinned_record(source, ref, label, version)
      if (is.null(record)) {
        return(FALSE)
      }
      files <- record[["files"]]
      local_for_record <- .source_local_for(label, local[[label]], files)
      if (!is.null(.source_select_for(source, label))) {
        local_for_record <- local_for_record[intersect(
          names(local_for_record),
          names(files)
        )]
      }
      identical(
        local_for_record[sort(names(local_for_record))],
        files[sort(names(files))]
      )
    },
    logical(1L)
  )
  if (all(matches)) "pinned"
}

.source_plan_remote <- function(source, ref, workspace, stage, reads) {
  local <- .source_hashes(source)
  status <- .source_offline_status(source, ref, local)
  if (!is.null(status)) {
    plans <- lapply(source[["content"]], function(label) {
      list(label = label, remote = ref, status = status, files = local[[label]])
    })
    return(list(plans = stats::setNames(plans, source[["content"]])))
  }
  if (identical(.source_project_def(source)[["stage"]], "dev")) {
    return(.source_plan_dev(source, ref, stage, local))
  }
  if (source[["type"]] %in% c("url", "zenodo")) {
    return(.source_plan_download(source, ref, workspace, stage, local))
  }
  requested <- source[["version"]]
  exact <- grepl("^[0-9]+[.][0-9]+[.][0-9]+$", requested)
  labels <- source[["content"]]
  enabled <- .content_cache_enabled(labels)
  root <- if (any(enabled)) .content_cache_root()
  misses <- plans <- list()
  if (!is.null(root) && exact && source$cue != "always") {
    for (label in labels[enabled]) {
      key <- .source_identity_key(source, label, .version_v_add(requested))
      record_path <- .content_cache_record("source", key)
      record <- .content_cache_record_read(record_path) %||%
        .source_cached_subset(source, label, .version_v_add(requested))
      if (is.null(record) || .source_empty_mismatch(record)) {
        next
      }
      if (
        isTRUE(record$cas) &&
          !identical(
            .stage_digest(as.list(record$directories %||% character())),
            record$shape
          )
      ) {
        misses[[label]] <- "<directory tree>"
        next
      }
      path <- source$targets[[label]] %||% .source_input_path(label)
      record$staging <- file.path(stage(path), "cached")
      needed <- record$files
      group <- .source_receiver(
        source,
        label,
        candidates = names(needed) %||% character()
      )
      if (!is.null(group) && !isTRUE(record$cas)) {
        paths <- intersect(names(needed), group)
        if (source$cue == "if-empty") {
          paths <- setdiff(paths, names(local[[label]]))
        }
        needed <- needed[paths]
      }
      missing <- .content_cache_stage(
        root,
        record$staging,
        needed,
        record$directories,
        record$tree
      )
      if (length(missing)) {
        misses[[label]] <- missing
        next
      }
      plans[[label]] <- .source_plan_label(
        source,
        ref,
        label,
        .version_v_add(requested),
        NULL,
        NULL,
        workspace,
        local[[label]],
        stage,
        cached = record,
        source_key = key
      )
    }
  }
  todo <- setdiff(labels, names(plans))
  if (length(todo)) {
    plans <- tryCatch(
      c(
        plans,
        .source_plan_archive(
          source,
          ref,
          workspace,
          stage,
          reads,
          local,
          todo,
          root,
          enabled
        )
      ),
      error = function(e) .content_cache_error(e, misses)
    )
  }
  plans <- plans[intersect(labels, names(plans))]
  list(
    plans = plans,
    conflicts = unlist(lapply(plans, `[[`, "conflict"), use.names = FALSE)
  )
}

.source_plan_archive <- function(
  source,
  ref,
  workspace,
  stage,
  reads,
  local,
  labels,
  root,
  enabled
) {
  fs::dir_create(workspace)
  resolved <- .source_archive_resolve(
    source,
    ref,
    workspace,
    .source_from(source, labels),
    reads
  )
  resolved$reads <- reads
  store <- resolved[["sources"]][[1L]]
  version <- resolved[["version"]]
  explicit <- isTRUE(source[["explicit"]])
  plans <- list()
  for (label in labels) {
    from <- .source_from(source, label)
    label_version <- .source_label_version(store, from, version)
    if (is.null(label_version)) {
      message <- paste0(ref, " has no ", from, " in build ", version, ".")
      if (explicit) {
        stop("build.source: ", message, call. = FALSE)
      }
      .cli_info("Skipping {label}: {message}")
      next
    }
    if (label_version != version) {
      .cli_info(
        "{ref} last published {from} in {label_version}; using it for build {version}."
      )
    }
    if (
      label_version != version && !is.null(resolved$producer$fetch_snapshot)
    ) {
      resolved$producer$fetch_snapshot(label_version, from)
    }
    key <- if (grepl("^v[0-9]+[.][0-9]+[.][0-9]+$", version)) {
      .source_identity_key(source, label, version)
    }
    record <- if (enabled[[label]]) .content_cache_record("source", key)
    plan <- .source_plan_label(
      source,
      ref,
      label,
      label_version,
      store,
      resolved,
      workspace,
      local[[label]],
      stage,
      cache_root = if (enabled[[label]]) root,
      cache_record = record,
      source_key = key
    )
    plan[["version"]] <- version
    plans[[label]] <- plan
  }
  .pub_check_source_generations(resolved$sources)
  plans
}

# Resolve another destination from the same producer history only when the
# selected build could not supply the payload.
.source_project_label <- function(source, resolved, label, version, workspace) {
  producer <- resolved$producer
  if (!is.null(producer$repo)) {
    # Read the build record from the commit pinned for the producer index.
    producer$version <- version
    producer$record <- producer$read_record(version) %||%
      list(version = version)
    .get_resolve(
      "github",
      producer$repo,
      NULL,
      NULL,
      label,
      version,
      workspace,
      all_versions = TRUE,
      reads = resolved$reads,
      pinned_project = producer
    )
  } else {
    .get_resolve_project(
      source$title,
      label,
      .version_v_rm(version),
      workspace,
      TRUE,
      resolved$reads
    )
  }
}

.source_archive_resolve <- function(
  source,
  ref,
  workspace,
  from = .source_from(source),
  reads = new.env(parent = emptyenv())
) {
  requested <- source[["version"]]
  exact <- grepl("^[0-9]+[.][0-9]+[.][0-9]+$", requested)
  # Read the whole history so an earlier row can stand for an unchanged label.
  resolved <- source[["resolved"]] %||%
    .get_resolve(
      source[["type"]],
      NULL,
      source[["title"]],
      NULL,
      from,
      if (exact || (source$type == "project" && requested != "latest")) {
        requested
      },
      workspace,
      all_versions = TRUE,
      reads = reads
    )
  store <- resolved[["sources"]][[1L]]
  if (requested != "latest" && source$type != "project") {
    resolved[["version"]] <- .source_version_match(store, requested, ref)
  }
  .prune_assert_active(
    resolved[["version"]],
    store$pub_generation$retired,
    store$root
  )
  resolved
}

# The latest completed version within a requested major (`x`) or minor (`x.y`).
.source_version_match <- function(store, requested, ref, builds = NULL) {
  retired <- store$pub_generation$retired
  .prune_assert_active(requested, retired, store$root)
  versions <- union(.get_source_index(store)$version, builds)
  versions <- versions[!.prune_is_retired(versions, retired)]
  numbers <- numeric_version(sub("^v", "", versions), strict = FALSE)
  prefix <- as.integer(strsplit(requested, ".", fixed = TRUE)[[1L]])
  exact <- length(prefix) == 3L
  keep <- vapply(
    unclass(numbers),
    function(parts) {
      if (exact) {
        return(identical(as.integer(parts), prefix))
      }
      length(parts) >= length(prefix) &&
        identical(as.integer(parts[seq_along(prefix)]), prefix)
    },
    logical(1L)
  )
  if (!any(keep)) {
    stop(
      "build.source: ",
      ref,
      " has no completed build matching version ",
      requested,
      ".",
      call. = FALSE
    )
  }
  versions <- versions[keep]
  versions[[order(numbers[keep], decreasing = TRUE)[[1L]]]]
}

# The label's state at `version`: its own row, or the latest earlier row when
# that build did not resend an unchanged label.
.source_label_version <- function(store, label, version) {
  versions <- unique(.get_source_index(store, label)$version)
  numbers <- numeric_version(sub("^v", "", versions), strict = FALSE)
  earlier <- versions[numbers <= numeric_version(.version_v_rm(version))]
  if (!length(earlier)) {
    return(NULL)
  }
  # order() rather than which.max(): R < 4.6 cannot coerce numeric_version.
  earlier[[order(
    numeric_version(sub("^v", "", earlier)),
    decreasing = TRUE
  )[[1L]]]]
}

.source_plan_label <- function(
  source,
  ref,
  label,
  version,
  store,
  resolved,
  workspace,
  local,
  stage,
  cached = NULL,
  cache_root = NULL,
  cache_record = NULL,
  source_key = NULL
) {
  path <- source$targets[[label]] %||% .source_input_path(label)
  file_group <- .yml_files_get(expand = FALSE)[[label]]
  record <- .source_record_read(label, path)
  base <- .source_baseline(record)
  from <- .source_from(source, label)
  select <- .source_select_for(source, label)
  selection <- .source_selection_digest(source, label)
  # Remote paths to fetch when only some of the label is selected.
  fetch <- NULL
  plan <- list(
    label = label,
    from = if (from != label) from,
    remote = ref,
    path = path,
    version = version,
    previous = record[["version"]],
    previous_record = record,
    identity = .source_origin_key(source, label),
    source_key = source_key,
    selection = selection,
    receiver = .source_receiver(source, label, request = TRUE),
    root = select[["root"]],
    files_selected = select[["files"]],
    write = character(),
    delete = character()
  )
  if (
    source[["cue"]] == "if-empty" && .source_present(source, ref, label, local)
  ) {
    plan[["files"]] <- local
    plan[["status"]] <- "present"
    return(plan)
  }
  exclude <- if (!is.null(store[["dir"]])) {
    .content_cache_protect(
      store[["dir"]],
      .yml_dir_label_class_detect_cache(from)
    )
  }
  staging <- cached$staging
  download <- function() {
    if (is.null(staging)) {
      out <- stage(path)
      if (!is.null(store[["dir"]])) {
        .path_assert_length(
          file.path(out, from, fetch %||% names(snapshot$files))
        )
        if (is.null(fetch) && is.null(exclude)) {
          fs::dir_copy(store[["dir"]], file.path(out, from))
        } else {
          fs::dir_create(file.path(out, from))
          .dir_copy_file(
            fetch %||% names(snapshot$files),
            store[["dir"]],
            file.path(out, from)
          )
        }
        # The source can change between hashing and copying: install only a
        # copy that matches what was planned.
        expected <- snapshot$files
        if (!is.null(fetch)) {
          expected <- expected[names(expected) %in% fetch]
        }
        if (
          !identical(
            .restore_build_hashes(file.path(out, from), expected = expected),
            expected
          )
        ) {
          stop(
            "build.source: files in ",
            store[["dir"]],
            " changed while projr copied them. Try again when nothing is ",
            "writing to them.",
            call. = FALSE
          )
        }
      } else {
        later <- character()
        install <- function(candidate) {
          # A later release may contain unrelated data. Only use its archive
          # when it independently identifies the producer's pinned snapshot.
          if (candidate$version %in% later) {
            candidate$sources <- Filter(
              function(s) {
                if (s$type %in% c("metadata", "project")) {
                  return(TRUE)
                }
                if (!is.null(s$cas)) {
                  return(!is.null(.cas_get_reference(s, version, from)))
                }
                if (!.manifest_store_ready(s$store)) {
                  entry <- .restore_build_snapshot(
                    s$store,
                    s$csv,
                    from,
                    version
                  )
                  return(!is.null(entry$id) && identical(entry$id, snapshot$id))
                }
                # The archive can first publish these bytes at a different
                # version from the producer. Match the snapshot ID itself.
                copies <- .restore_matching_versions(s$store, from, snapshot)
                length(copies) > 0L
              },
              candidate$sources
            )
          }
          tryCatch(
            .get_install(
              candidate$sources,
              from,
              version,
              candidate$producer,
              out,
              TRUE,
              workspace,
              source_staging = TRUE,
              select = if (!is.null(fetch)) stats::setNames(list(fetch), from)
            ),
            projr_no_matching_archive = identity
          )
        }
        try_project <- function(candidate) {
          result <- install(candidate)
          if (
            !inherits(result, "projr_no_matching_archive") ||
              !length(candidate$moved)
          ) {
            return(result)
          }
          # Reuse the pinned producer metadata. Only the destination changes.
          producer <- candidate$producer
          relocated <- .get_resolve(
            if (is.null(producer$repo)) "local" else "github",
            producer$repo %||% producer$root,
            NULL,
            NULL,
            from,
            candidate$version,
            workspace,
            all_versions = TRUE,
            reads = resolved$reads,
            pinned_project = producer,
            relocated = candidate$moved
          )
          install(relocated)
        }
        result <- try_project(resolved)
        if (
          inherits(result, "projr_no_matching_archive") &&
            source$type == "project" &&
            !isTRUE(plan$cas)
        ) {
          # A consolidated archive at the latest destination can still hold
          # the pinned payload, even if its newest payload is different.
          builds <- unique(c(
            .get_source_index(store, from)$version,
            resolved$current_version,
            if (!is.null(resolved$producer$build_versions)) {
              resolved$producer$build_versions()
            }
          ))
          current <- builds[order(
            numeric_version(sub("^v", "", builds)),
            decreasing = TRUE
          )[[1L]]]
          later <- setdiff(
            c(snapshot$later_versions, current),
            snapshot$versions
          )
          versions <- setdiff(
            c(version, snapshot$versions, later),
            resolved$version
          )
          for (v in versions) {
            candidate <- .source_project_label(
              source,
              resolved,
              from,
              v,
              workspace
            )
            result <- try_project(candidate)
            if (!inherits(result, "projr_no_matching_archive")) break
          }
        }
        if (inherits(result, "projr_no_matching_archive")) stop(result)
      }
      staging <<- if (is.null(select[["root"]])) {
        file.path(out, from)
      } else {
        file.path(out, from, select[["root"]])
      }
    }
    staging
  }
  if (isTRUE(cached$cas) || !is.null(store$cas)) {
    plan$cas <- TRUE
    if (is.null(cached)) {
      .cas_store_preflight(
        store$cas,
        if (is.null(file_group)) path else workspace
      )
      id <- .cas_get_reference(store, version, from)
      tree <- store$index$tree[
        store$index$reference == id & store$index$label == from
      ]
      if (!length(tree)) {
        stop(
          "CAS archive has no directory ",
          from,
          " at ",
          version,
          ".",
          call. = FALSE
        )
      }
      plan$snapshot <- tree[[1L]]
      if (
        source$inspect == "manifest" &&
          source$cue != "if-empty" &&
          isTRUE(record$cas) &&
          identical(record$remote, ref) &&
          identical(record$snapshot, plan$snapshot) &&
          .source_record_reusable(record, source, label) &&
          identical(
            .source_local_for(label, local, record$files),
            record$files
          ) &&
          (!is.null(file_group) ||
            (dir.exists(path) &&
              all(unlist(record$directories) %in% .cas_read_dirs(path))))
      ) {
        plan$files <- record$files
        plan$managed <- record$managed
        plan$empty_group <- record$empty_group
        plan$verified_empty <- record$verified_empty
        plan$directories <- unlist(record$directories, use.names = FALSE)
        plan$status <- "current"
        return(plan)
      }
      download()
      # A file filter selects files, not the folders around them.
      plan$directories <- if (is.null(select[["files"]])) {
        .cas_read_dirs(staging)
      } else {
        character()
      }
    } else {
      plan$snapshot <- cached$snapshot
      plan$directories <- cached$directories
    }
    if (is.null(file_group)) {
      plan$make_dirs <- if (!dir.exists(path)) {
        c(".", plan$directories)
      } else {
        setdiff(plan$directories, .cas_read_dirs(path))
      }
      if (startsWith(source$strategy, "sync-")) {
        plan$prune_dirs <- intersect(
          setdiff(unlist(record$directories), plan$directories),
          .cas_read_dirs(path)
        )
      }
    } else {
      plan$directories <- character()
    }
  }
  if (is.null(cached)) {
    snapshot <- if (!is.null(store[["dir"]])) {
      if (is.null(exclude)) {
        .source_dir_snapshot(store[["dir"]])
      } else {
        .source_dir_snapshot(store[["dir"]], exclude)
      }
    } else {
      .restore_build_snapshot(store$store, store$csv, from, version)
    }
    # Only a verified empty file list can justify removing every input.
    if (is.null(snapshot$files)) {
      stop(
        "build.source: ",
        ref,
        " has no complete snapshot for ",
        from,
        " in build ",
        version,
        ".",
        call. = FALSE
      )
    }
    if (!isTRUE(plan$cas)) {
      plan$snapshot <- snapshot$id
    }
    remote <- snapshot$files
    if (!is.null(select)) {
      picked <- .source_select(
        names(remote),
        select[["root"]],
        select[["files"]],
        paste0("build.source: ", ref, " ", from, " at ", version)
      )
      fetch <- unname(picked)
      remote <- stats::setNames(remote[fetch], names(picked))
      plan$label_snapshot <- plan$snapshot
      if (!isTRUE(plan$cas)) {
        plan$snapshot <- .source_files_snapshot(remote)
      }
      .cli_debug(
        "{label}: selected {length(remote)} of {length(snapshot$files)} files in {from}"
      )
    }
  } else {
    plan$snapshot <- cached$snapshot
    plan$label_snapshot <- cached$label_snapshot
    remote <- cached$files
  }
  .path_assert_length(file.path(path, names(remote)))
  # Ordinary file inspection verifies the archive even for an empty label.
  if (
    source$inspect != "manifest" || (!is.null(cache_root) && !length(remote))
  ) {
    download()
  }
  verified <- remote
  if (isTRUE(plan$cas) && !length(remote)) {
    plan$verified_empty <- TRUE
  }
  inputs <- .path_filter_spec(
    names(remote) %||% character(),
    .source_stage_exclude
  )
  managed <- .source_managed_files(label)
  remote <- remote[setdiff(inputs, managed)]
  # A license setting alone does not prove the archive held only a license.
  excluded <- intersect(inputs, managed)
  if (length(excluded)) {
    plan$managed <- excluded
  }
  if (!is.null(file_group)) {
    incoming <- names(remote) %||% character()
    allowed <- .source_receiver(source, label, candidates = incoming)
    remote <- remote[intersect(incoming, allowed)]
    .files_check(candidates = names(remote) %||% character())
    plan$virtual <- TRUE
    if (!length(remote)) plan$empty_group <- TRUE
  }
  plan[["files"]] <- remote
  retain <- function() {
    if (!is.null(cache_root) && is.null(cached) && !is.null(staging)) {
      .content_cache_source_write(
        cache_root,
        cache_record,
        staging,
        verified,
        plan
      )
    }
  }
  missing_only <- source$cue == "if-empty" ||
    source$strategy == "download-missing"
  local_remote <- if (missing_only) {
    local
  } else {
    .source_local_for(label, local, remote)
  }
  if (!is.null(select)) {
    local_remote <- local_remote[intersect(names(local_remote), names(remote))]
  }
  if (
    source[["cue"]] == "if-change" &&
      source[["inspect"]] != "none" &&
      !length(plan$make_dirs) &&
      !length(plan$prune_dirs) &&
      identical(local_remote, remote)
  ) {
    plan[["status"]] <- "current"
    retain()
    return(plan)
  }

  changed <- names(remote)[
    is.na(local_remote[names(remote)]) | local_remote[names(remote)] != remote
  ]
  write <- if (missing_only) {
    setdiff(names(remote), names(local_remote))
  } else {
    changed
  }
  # ponytail: sync-purge behaves as sync-diff; the resulting files are the same.
  delete <- if (
    !missing_only &&
      startsWith(source$strategy, "sync-") &&
      (is.null(record) || .source_selection_matches(record, source, label))
  ) {
    setdiff(names(local_remote), names(remote))
  } else {
    character()
  }
  touched <- c(intersect(write, names(local_remote)), delete)
  local_base <- if (length(touched)) .source_local_for(label, local, base)
  edited <- if (is.null(base)) {
    touched
  } else {
    touched[is.na(base[touched]) | base[touched] != local_base[touched]]
  }
  if (length(edited)) {
    if (source[["conflict"]] == "error") {
      plan[["conflict"]] <- paste0(
        label,
        " (",
        ref,
        "): local changes would be overwritten or deleted: ",
        paste(utils::head(edited, 5L), collapse = ", "),
        if (length(edited) > 5L) paste0(" and ", length(edited) - 5L, " more"),
        "."
      )
    } else if (source[["conflict"]] == "local") {
      write <- setdiff(write, edited)
      delete <- setdiff(delete, edited)
      plan[["kept"]] <- edited
    }
  }
  if (length(plan$make_dirs)) {
    # download-missing and local conflict resolution retain blocking local files.
    retained <- setdiff(names(local), delete)
    plan$make_dirs <- Filter(
      function(dir) {
        !any(
          dir == retained | startsWith(dir, paste0(retained, "/"))
        )
      },
      plan$make_dirs
    )
  }
  plan[["write"]] <- write
  plan[["delete"]] <- delete
  plan$before <- local[intersect(c(write, delete), names(local))]
  plan$missing_only <- missing_only
  plan[["status"]] <- if (
    length(write) ||
      length(delete) ||
      length(plan$make_dirs) ||
      length(plan$prune_dirs)
  ) {
    "update"
  } else {
    "current"
  }
  # A verified listing can explain missing group members or an empty
  # directory even when no files were written. Preserve retained origins.
  remember_listing <- !is.null(source_key) &&
    (!is.null(file_group) || !length(remote))
  if (
    source$cue == "if-empty" &&
      !length(write) &&
      !length(plan$make_dirs) &&
      !remember_listing
  ) {
    plan$status <- "present"
    return(plan)
  }
  if (length(write) && is.null(plan[["conflict"]])) {
    if (source$cue == "if-empty" && !is.null(file_group) && is.null(staging)) {
      fetch <- if (is.null(select)) write else unname(picked[write])
      verified <- remote[write]
      # The partial download cannot stand for the complete source manifest.
      cache_record <- NULL
    } else if (
      !is.null(store[["dir"]]) &&
        identical(source[["type"]], "project") &&
        identical(source[["cue"]], "if-change") &&
        identical(source[["inspect"]], "manifest") &&
        identical(source[["strategy"]], "sync-diff")
    ) {
      # The full snapshot remains the basis of the fetch record and conflict checks.
      fetch <- if (is.null(select)) write else unname(picked[write])
    }
    plan[["staging"]] <- download()
  }
  if (is.null(plan[["conflict"]])) {
    retain()
  }
  plan
}

# The remote's label for each of ours (`content: {ours: theirs}`).
.source_from <- function(source, labels = source[["content"]]) {
  from <- unname(source[["from"]][labels])
  if (is.null(from)) labels else ifelse(is.na(from), labels, from)
}

.source_project_def <- function(source, profile = NULL) {
  if (identical(source[["type"]], "project")) {
    .yml_get(profile)[["remotes"]][["project"]][[source[["title"]]]]
  }
}

# Run `code` in a local producer's root with the remote's profile(s) active,
# and nothing of the consumer's PROJR_PROFILE.
.project_remote_with <- function(def, code) {
  root <- fs::path_abs(def[["path"]], start = .path_get())
  if (!dir.exists(root)) {
    stop("Producer project not found: ", root, call. = FALSE)
  }
  profile <- if (length(def[["profile"]])) {
    paste(unlist(def[["profile"]]), collapse = ",")
  } else {
    NA
  }
  previous <- .set_envvar(c(
    PROJR_PROFILE = profile,
    PROJR_RUN_CONFIG = NA_character_,
    PROJR_BUILD_VERSION = NA_character_,
    PROJR_BUILD_UUID = NA_character_,
    PROJR_BUILD_HEAD = NA_character_,
    PROJR_BUILD_GIT_TAG = NA_character_
  ))
  on.exit(.set_envvar(previous), add = TRUE)
  with_dir(root, {
    if (!identical(fs::path_real(.path_get()), fs::path_real(root))) {
      stop(root, " is not the root of a projr project.", call. = FALSE)
    }
    code
  })
}

# stage: dev copies a local producer's latest dev build output. There is no
# manifest, so the files are hashed as found.
.source_plan_dev <- function(source, ref, stage, local) {
  # Allocate file group staging before switching to the producer's project.
  workspace <- if (any(startsWith(.source_from(source), "files-"))) {
    stage(.path_get())
  }
  producer <- .source_dev_outputs(source, ref, workspace)
  cache <- .content_cache_enabled(source[["content"]])
  cache_root <- if (any(cache)) .content_cache_root()
  plans <- list()
  conflicts <- character()
  for (label in source[["content"]]) {
    plan <- .source_plan_label(
      source,
      ref,
      label,
      producer$version,
      list(dir = producer$dirs[[label]]),
      NULL,
      NULL,
      local[[label]],
      stage
    )
    if (cache[[label]] && !is.null(plan[["staging"]])) {
      # The install staging area can omit unchanged files. Verify any missing
      # objects against the snapshot while caching directly from the producer.
      .content_cache_retain(
        cache_root,
        file.path(producer$dirs[[label]], plan[["root"]] %||% ""),
        plan[["files"]]
      )
    }
    conflicts <- c(conflicts, plan[["conflict"]])
    plans[[label]] <- plan
  }
  list(plans = plans, conflicts = conflicts)
}

# The caller orders the builds and keeps the producer output stable while the
# report runs. Resolve each directory once without enumerating its files.
.source_dev_outputs <- function(source, ref, workspace = NULL) {
  .project_remote_with(.source_project_def(source), {
    root <- as.character(fs::path_real(.path_get()))
    version <- .version_get_v(required = FALSE)
    if (!is.null(version)) {
      Sys.setenv(PROJR_BUILD_VERSION = version)
    }
    dirs <- vapply(
      .source_from(source),
      function(label) {
        group <- .yml_files_get()[[label]]
        if (!is.null(group)) {
          if (is.null(workspace)) {
            stop(
              "Use mode: copy for producer file group ",
              label,
              ".",
              call. = FALSE
            )
          }
          dest <- file.path(workspace, label)
          files <- .build_files_present(unname(group$paths))
          fs::dir_create(dest)
          if (length(files) && !.dir_copy_file(files, root, dest)) {
            stop("Cannot stage producer file group ", label, ".", call. = FALSE)
          }
          return(dest)
        }
        dir <- projr_path_get_dir(
          label,
          create = FALSE,
          staged = TRUE,
          format = "absolute"
        )
        resolved <- .path_resolve_links(dir, allow_broken = TRUE)
        # Only staged labels can use the producer's external staging cache.
        if (!.dir_label_is_staged(label) && !.path_within(resolved, root)) {
          stop(
            "build.source: the producer's ",
            label,
            " directory (",
            dir,
            ") is outside the producer project.",
            call. = FALSE
          )
        }
        if (!dir.exists(resolved)) {
          stop(
            "build.source: ",
            ref,
            " has no dev build of ",
            label,
            " (expected ",
            dir,
            "). Run projr_build_dev() there first.",
            call. = FALSE
          )
        }
        resolved
      },
      character(1L)
    )
    list(
      version = version %||% "dev",
      dirs = stats::setNames(dirs, source[["content"]])
    )
  })
}

.source_is_direct <- function(source) {
  identical(source[["mode"]], "direct")
}

.source_direct_dev <- function(source, ref) {
  root <- as.character(fs::path_real(.path_get()))
  producer <- .path_resolve_root(.source_project_def(source)[["path"]])
  if (
    dir.exists(producer) &&
      identical(root, as.character(fs::path_real(producer)))
  ) {
    stop(
      "Direct inputs require a separate producer checkout: ",
      ref,
      call. = FALSE
    )
  }
  .source_dev_outputs(source, ref)
}

.source_direct_inputs <- function(sources, output_run) {
  active <- Filter(function(source) source[["cue"]] != "never", sources)
  direct <- Filter(.source_is_direct, active)
  if (!length(direct)) {
    return(list())
  }
  if (output_run) {
    stop(
      "build.source mode: direct is for development builds. Use mode: copy for production.",
      call. = FALSE
    )
  }
  .source_check_labels(active)
  plans <- lapply(names(direct), function(ref) {
    source <- direct[[ref]]
    .yml_check_remote_fetch(source, paste0("build.source.", ref))
    plan <- if (source[["type"]] == "local") {
      .source_direct_local(source, ref)
    } else {
      .source_direct_dev(source, ref)
    }
    paths <- plan$dirs
    unreadable <- paths[file.access(paths, 5L) != 0L]
    if (length(unreadable)) {
      stop(
        "Cannot read direct inputs for ",
        ref,
        " in ",
        paste(unreadable, collapse = ", "),
        ".",
        call. = FALSE
      )
    }
    plan$remote <- ref
    plan
  })
  # Each plan can observe a different generation of the same archive.
  .pub_check_source_generations(lapply(plans, `[[`, "archive"))
  plans
}

# url and zenodo: one download serves every selected label. A pinned URL or a
# Zenodo selection already fetched, with local files unchanged, needs no download.
.source_plan_download <- function(source, ref, workspace, stage, local) {
  def <- .yml_get(NULL)[["remotes"]][[source[["type"]]]][[source[["title"]]]]
  target <- .download_target(source[["type"]], def)
  version <- target$id %||% "latest"
  selection <- if (source[["type"]] == "zenodo") {
    digest::digest(list(target$files$path, isTRUE(def$extract)))
  }
  current <- !isTRUE(target$mutable) &&
    !is.null(target$id) &&
    source[["cue"]] == "if-change" &&
    all(vapply(
      source[["content"]],
      function(label) {
        record <- .source_record_read(label)
        local_for_record <- .source_local_for(
          label,
          local[[label]],
          record$files
        )
        identical(record$remote, ref) &&
          identical(record$version, version) &&
          identical(record$download_selection, selection) &&
          .source_selection_matches(record, source, label) &&
          identical(
            local_for_record[sort(names(local_for_record))],
            record$files[sort(names(record$files))]
          )
      },
      logical(1L)
    ))
  if (current) {
    plans <- lapply(source[["content"]], function(label) {
      list(
        label = label,
        remote = ref,
        status = "pinned",
        files = local[[label]]
      )
    })
    return(list(plans = stats::setNames(plans, source[["content"]])))
  }
  dir <- file.path(workspace, "download")
  .download_fetch(target, dir, def[["extract"]])
  enabled <- .content_cache_enabled(source[["content"]])
  root <- if (any(enabled)) .content_cache_root()
  plans <- list()
  conflicts <- character()
  for (label in source[["content"]]) {
    plan <- .source_plan_label(
      source,
      ref,
      label,
      version,
      list(dir = dir),
      NULL,
      NULL,
      local[[label]],
      stage,
      cache_root = if (enabled[[label]]) root
    )
    plan$from <- NULL
    plan$download_selection <- selection
    conflicts <- c(conflicts, plan[["conflict"]])
    plans[[label]] <- plan
  }
  list(plans = plans, conflicts = conflicts)
}

# The file list and snapshot ID a manifest would record for `path`.
.source_dir_snapshot <- function(path, exclude = NULL) {
  files <- .restore_build_hashes(
    path,
    dir_exc = if (!is.null(exclude)) .regex_escape(exclude)
  )
  canonical <- tempfile()
  on.exit(unlink(canonical, expand = FALSE))
  .manifest_store_write_files(
    data.frame(fn = names(files), hash = unname(files)),
    canonical
  )
  list(files = files, id = digest::digest(file = canonical, algo = "sha256"))
}

# A parent can be replaced by a link while a transfer or hash is running.
.source_check_target <- function(path) {
  parent <- dirname(path)
  linked <- if (.is_windows()) {
    fs::link_exists(path)
  } else {
    isTRUE(nzchar(Sys.readlink(path), keepNA = TRUE))
  }
  if (linked || !identical(parent, .path_resolve_links(parent))) {
    stop("Refusing to change inputs through a link: ", path, call. = FALSE)
  }
}

# Only rename into our private journal. A public path can be recreated
# while the previous file is being verified.
.source_save <- function(from, to) {
  if (!suppressWarnings(file.rename(from, to))) {
    # Copying then unlinking a public name could delete a newer save.
    stop(
      "Could not move ",
      from,
      " into the recovery journal at ",
      to,
      ". Keep the input and journal on the same filesystem.",
      call. = FALSE
    )
  }
}

.source_move <- function(from, to) {
  .source_check_target(to)
  if (file.exists(to)) {
    stop("Could not move ", from, " to ", to, ".", call. = FALSE)
  }
  if (dir.exists(from)) {
    if (length(list.files(from, all.files = TRUE, no.. = TRUE))) {
      stop("Cannot move nonempty directory ", from, call. = FALSE)
    }
    if (!dir.create(to, mode = fs::file_info(from)$permissions)) {
      stop("Could not create ", to, ".", call. = FALSE)
    }
    Sys.setFileTime(to, file.mtime(from))
    fs::dir_delete(from)
  } else {
    # Both operations create a new name exclusively, even across mount points.
    if (!suppressWarnings(file.link(from, to))) {
      .cas_copy_hash(from, to)
      Sys.setFileTime(to, file.mtime(from))
    }
    if (!file.remove(from)) {
      stop("Could not remove ", from, ".", call. = FALSE)
    }
  }
  invisible(TRUE)
}

.source_file_matches <- function(path, expected) {
  !is.na(expected) &&
    !fs::link_exists(path) &&
    !dir.exists(path) &&
    identical(
      unname(expected),
      unname(.restore_build_hashes(
        dirname(path),
        expected = expected,
        only = basename(path)
      ))
    )
}

.source_rollback <- function(entry) {
  path <- entry$path
  .source_check_target(path)
  if (isTRUE(entry$virtual)) {
    .files_targets(.path_force_rel(path, .path_get()))
  }
  if (file.exists(path)) {
    if (!is.null(entry$installed)) {
      if (is.na(entry$installed) || dir.exists(path)) {
        return(FALSE)
      }
      # Verify the file we removed, never a path someone can save over.
      current <- tempfile(tmpdir = entry$backup)
      .source_save(path, current)
      if (
        !tryCatch(
          .source_file_matches(current, entry$installed),
          error = function(e) FALSE
        )
      ) {
        .source_move(current, path)
        return(FALSE)
      }
      unlink(current, expand = FALSE)
    } else if (isTRUE(entry$directory) || dir.exists(path)) {
      if (!dir_remove_empty(path)) {
        return(FALSE)
      }
    } else {
      unlink(path, expand = FALSE)
    }
  }
  if (!is.null(entry$original)) {
    .source_move(entry$original, path)
  }
  TRUE
}

.source_install <- function(plans) {
  shared <- .source_check_file_collisions(plans)
  installed <- new.env(parent = emptyenv())
  # Record every move, including fetch records, so a later label can fail
  # without leaving earlier labels partly updated.
  journal <- list()
  backups <- list()
  complete <- FALSE
  on.exit({
    keep <- character()
    if (!complete) {
      for (entry in rev(journal)) {
        path <- entry$path
        if (!tryCatch(.source_rollback(entry), error = function(e) FALSE)) {
          keep <- c(keep, entry$backup)
          if (!is.null(entry$original)) {
            warning(
              "Could not roll back ",
              path,
              ". Original retained at ",
              entry$original,
              call. = FALSE
            )
          } else {
            warning(
              "Could not roll back ",
              path,
              " safely.",
              if (!is.null(entry$backup)) paste0(" Check ", entry$backup, "."),
              call. = FALSE
            )
          }
        }
      }
    }
    .source_stages_release(backups[setdiff(names(backups), keep)])
    .source_stages_clear(plans)
  })
  remember <- function(
    path,
    original = NULL,
    virtual = FALSE,
    installed = NULL,
    directory = FALSE
  ) {
    journal[[length(journal) + 1L]] <<- list(
      path = path,
      original = original,
      virtual = virtual,
      installed = installed,
      directory = directory,
      backup = if (!is.null(installed) || !is.null(original)) backup
    )
  }
  make_dir <- function(path) {
    if (dir.exists(path)) {
      return()
    }
    make_dir(dirname(path))
    .source_check_target(path)
    if (!dir.create(path)) {
      stop("Could not create ", path, call. = FALSE)
    }
    remember(path, directory = TRUE)
  }
  save_path <- function(path, backup, virtual = FALSE, installed = NULL) {
    original <- NULL
    .source_check_target(path)
    if (file.exists(path)) {
      if (
        dir.exists(path) &&
          length(list.files(path, all.files = TRUE, no.. = TRUE))
      ) {
        stop("Cannot replace nonempty directory ", path, call. = FALSE)
      }
      original <- tempfile(tmpdir = backup)
      .source_save(path, original)
    }
    remember(path, original, virtual, installed)
    original
  }
  # Inspect the actual file moved into the rollback journal, not an earlier
  # lookup of a path that could change while a large transfer is in progress.
  save_input <- function(file, target) {
    original <- save_path(
      target,
      backup,
      virtual,
      if (!is.null(plan$before)) NA_character_
    )
    if (is.null(plan$before)) {
      return()
    }
    expected <- plan$before[file]
    if (is.na(expected)) {
      if (!is.null(original) && !dir.exists(original)) {
        stop("An input appeared during the fetch: ", target, ".", call. = FALSE)
      }
    } else if (is.null(original) || !.source_file_matches(original, expected)) {
      stop("An input changed during the fetch: ", target, ".", call. = FALSE)
    }
  }
  for (plan in plans) {
    if (!plan[["status"]] %in% c("present", "pinned")) {
      .path_assert_length(file.path(plan[["path"]], plan[["write"]]))
    }
  }
  for (plan in plans) {
    if (plan[["status"]] %in% c("present", "pinned")) {
      next
    }
    path <- as.character(fs::path_abs(plan[["path"]]))
    if (
      length(plan[["write"]]) ||
        length(plan[["delete"]]) ||
        length(plan$make_dirs) ||
        length(plan$prune_dirs)
    ) {
      virtual <- isTRUE(plan$virtual)
      .source_check_target(path)
      backup <- .source_stage_dir(
        if (virtual) file.path(path, ".projr") else path
      )
      backups[[backup]] <- list(key = .source_stage_key(backup))
      target_for <- function(file) {
        if (virtual) .files_targets(file, path) else file.path(path, file)
      }
      for (file in plan[["delete"]]) {
        target <- target_for(file)
        if (!file.exists(target)) {
          next
        }
        save_input(file, target)
        if (virtual) {
          next
        }
        dir <- dirname(file)
        while (
          dir != "." &&
            !length(list.files(
              file.path(path, dir),
              all.files = TRUE,
              no.. = TRUE
            ))
        ) {
          save_path(file.path(path, dir), backup, installed = NA_character_)
          dir <- dirname(dir)
        }
      }
      for (dir in rev(plan$prune_dirs)) {
        target <- file.path(path, dir)
        if (dir.exists(target) && !length(fs::dir_ls(target, all = TRUE))) {
          save_path(target, backup, installed = NA_character_)
        }
      }
      for (dir in plan$make_dirs) {
        make_dir(if (dir == ".") path else file.path(path, dir))
      }
      hashes <- plan$files[plan$write]
      for (i in seq_along(plan$write)) {
        file <- plan$write[[i]]
        target <- target_for(file)
        # The collision check verified identical bytes for these labels.
        # Install the shared file once, but keep both fetch records.
        if (length(shared) && tolower(target) %in% shared) {
          if (isTRUE(installed[[target]])) {
            next
          }
          installed[[target]] <- TRUE
        }
        make_dir(dirname(target))
        if (isTRUE(plan$missing_only) && file.exists(target)) {
          stop(
            "An input appeared during the fetch: ",
            target,
            ".",
            call. = FALSE
          )
        }
        save_input(file, target)
        source <- file.path(plan[["staging"]], file)
        .source_move(source, target_for(file))
        if (!is.null(plan$before)) {
          journal[[length(journal)]]$installed <- hashes[[i]]
        }
      }
    }
    record <- .source_record_path(plan[["label"]], path)
    plan[["record_path"]] <- record
    make_dir(dirname(record))
    backup <- .source_stage_dir(record)
    backups[[backup]] <- list(key = .source_stage_key(backup))
    save_path(record, backup)
    .source_record_write(plan)
  }
  complete <- TRUE
  for (plan in plans) {
    if (plan[["status"]] %in% c("present", "pinned")) {
      next
    }
    if (identical(plan[["status"]], "update")) {
      update <- paste0(
        "Updated ",
        plan[["label"]],
        " from ",
        plan[["remote"]],
        ": ",
        plan[["previous"]] %||% "none",
        " -> ",
        plan[["version"]],
        " (",
        length(plan[["write"]]),
        " written, ",
        length(plan[["delete"]]),
        " removed",
        if (length(plan[["kept"]])) {
          paste0(", ", length(plan[["kept"]]), " local kept")
        },
        ")."
      )
      .cli_info("{update}")
    }
    detail <- paste0(
      "Source ",
      plan[["label"]],
      ": ",
      plan[["status"]],
      " from ",
      plan[["remote"]],
      " at ",
      plan[["version"]],
      " (snapshot ",
      plan[["snapshot"]] %||% "unknown",
      ")."
    )
    .cli_debug("{detail}")
  }
  invisible(TRUE)
}

# Exclude source staging and any LICENSE written by projr.
.source_local_files <- function(label, path = .source_input_path(label)) {
  group <- .yml_files_get()[[label]]
  files <- if (is.null(group)) {
    .hash_dir_files(path, .source_stage_exclude, allow_links = FALSE)
  } else {
    .build_files_present(unname(group$paths))
  }
  setdiff(files, .source_managed_files(label))
}

.source_local_hashes <- function(label, expected = NULL, path = NULL) {
  path <- path %||% .source_input_path(label)
  .restore_build_hashes(
    path,
    expected = expected,
    only = .source_local_files(label, path)
  )
}

.source_local_for <- function(label, local, target) {
  if (!length(local) || !length(target)) {
    return(local)
  }
  if (identical(.hash_spec_detect(local), .hash_spec_detect(target))) {
    return(local)
  }
  .restore_build_hashes(
    .source_input_path(label),
    expected = target,
    only = intersect(.source_local_files(label), names(local))
  )
}

.source_managed_files <- function(label) {
  if (!is.null(.yml_dir_get_license(label, NULL))) "LICENSE" else character()
}

# Profile and template paths keep one fetch record per destination. The old per-label
# record remains available when it still matches a versioned directory.
.source_record_path <- function(label, path = NULL, legacy = FALSE) {
  .assert_directory_labels(label)
  root <- .path_get()
  name <- paste0(label, ".json")
  if (!legacy) {
    template <- .yml_dir_get_path_raw(label, NULL) %||% ""
    tokens <- regmatches(
      template,
      gregexpr(.template_token_pattern, template, perl = TRUE)
    )[[1L]]
    if (
      length(tokens) ||
        !identical(template, .yml_dir_get_path_raw(label, "default") %||% "")
    ) {
      path <- path %||% .path_resolve_root(.dir_get(label, staged = FALSE))
      path <- .path_resolve_links(as.character(fs::path_abs(path)))
      if (.path_within(path, root)) {
        path <- as.character(fs::path_rel(path, start = root))
      }
      name <- file.path(
        "versioned",
        paste0(.stage_digest(list(label, path)), ".json")
      )
    }
  }
  .path_join_remote(root, file.path(".projr", "source", name))
}

.source_record_read <- function(label, path = NULL, check_legacy = TRUE) {
  record_path <- .source_record_path(label, path)
  fallback <- !file.exists(record_path)
  if (fallback) {
    legacy <- .source_record_path(label, legacy = TRUE)
    if (identical(record_path, legacy) || !file.exists(legacy)) {
      return(NULL)
    }
    record_path <- legacy
  }
  record <- jsonlite::read_json(record_path, simplifyVector = TRUE)
  record[["files"]] <- unlist(record[["files"]]) %||% character()
  if (!is.null(record$location)) {
    if (
      !identical(
        record$location,
        .source_location(path %||% .source_input_path(label))
      )
    ) {
      return(NULL)
    }
  } else if (fallback) {
    if (!check_legacy) {
      return(NULL)
    }
    path <- path %||% .path_resolve_root(.dir_get(label, staged = FALSE))
    if (
      !dir.exists(path) ||
        !identical(
          .source_local_hashes(label, record$files, path),
          record$files
        ) ||
        (isTRUE(record$cas) &&
          !setequal(.cas_read_dirs(path), unlist(record$directories)))
    ) {
      return(NULL)
    }
  }
  record
}

.source_record_write <- function(plan) {
  path <- plan[["record_path"]] %||%
    .source_record_path(plan[["label"]], plan[["path"]])
  fs::dir_create(dirname(path))
  jsonlite::write_json(
    list(
      label = plan[["label"]],
      from = plan[["from"]],
      remote = plan[["remote"]],
      version = plan[["version"]],
      snapshot = plan[["snapshot"]],
      label_snapshot = plan[["label_snapshot"]],
      root = plan[["root"]],
      select = if (!is.null(plan[["files_selected"]])) {
        as.list(plan[["files_selected"]])
      },
      selection = plan[["selection"]],
      fetched = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
      kept = plan[["kept"]],
      written = as.list(plan[["write"]]),
      history = .source_retained_history(plan),
      identity = plan[["identity"]],
      location = if (!is.null(plan$path)) .source_location(plan$path),
      files = as.list(plan[["files"]])
    ) |>
      c(
        if (!is.null(plan$receiver)) list(receiver = as.list(plan$receiver)),
        if (length(plan$managed)) list(managed = as.list(plan$managed)),
        if (isTRUE(plan$empty_group)) list(empty_group = TRUE),
        if (isTRUE(plan$verified_empty)) list(verified_empty = TRUE),
        if (!is.null(plan$source_key)) list(source_key = plan$source_key),
        if (!is.null(plan$download_selection)) {
          list(download_selection = plan$download_selection)
        },
        if (isTRUE(plan$cas)) {
          list(cas = TRUE, directories = as.list(plan$directories))
        }
      ),
    path,
    auto_unbox = TRUE,
    pretty = TRUE,
    null = "null"
  )
}

# Each selected label's recorded source, for the build log.
.buildlog_get_sources <- function(
  reuse = .source_reuse(.yml_build_source_get()),
  plans = list()
) {
  entries <- list()
  for (label in names(reuse)) {
    decision <- reuse[[label]]
    record <- .source_reuse_record(label)
    plan <- plans[[label]]
    fetched <- length(plan$write) > 0L
    group <- .yml_files_get(expand = FALSE)[[label]]
    # A retained input may predate the most recent request. Do not attribute
    # another source's snapshot to a group or directory containing it.
    files <- union(decision$present, names(plan$files))
    if (length(record$history) && is.null(group)) {
      files <- .source_local_files(label)
    }
    retained <- any(files %in% names(record$history))
    origins <- if (!is.null(group) || retained) {
      lapply(.source_origins(record, files), function(origin) {
        origin[c("remote", "version")]
      })
    }
    if (retained) {
      record <- NULL
    }
    entries[[label]] <- Filter(
      Negate(is.null),
      list(
        configured_remote = decision$configured_remote,
        requested_version = decision$requested_version,
        cue = decision$cue,
        fetched = fetched,
        skip_reason = if (!fetched) {
          if (decision$cue %in% c("never", "if-empty")) {
            decision$cue
          } else {
            plan$status
          }
        },
        mismatch = decision$mismatch,
        written = if (!is.null(group)) as.list(plan$write),
        reused = if (!is.null(group)) as.list(decision$present),
        file_sources = origins,
        remote = record$remote,
        from = record$from,
        root = record$root,
        files = if (length(record$select)) as.list(unlist(record$select)),
        version = record$version,
        snapshot = record$snapshot,
        label_snapshot = record$label_snapshot
      )
    )
  }
  entries
}

.source_input_path <- function(label) {
  if (label %in% .files_labels()) {
    return(.path_get())
  }
  projr_path_get_dir(label, create = FALSE, staged = FALSE)
}

.source_check_file_collisions <- function(plans) {
  if (length(plans) < 2L || !any(names(plans) %in% .files_labels())) {
    return(invisible(NULL))
  }
  # A source that already matches the checkout still claims its files.
  targets <- lapply(plans, function(plan) {
    path <- plan$path %||% .source_input_path(plan$label)
    kept <- setdiff(names(plan[["files"]]), plan$write)
    paths <- c(plan$write, plan$delete, kept)
    if (!length(paths)) {
      return(character())
    }
    sources <- c(
      file.path(plan$staging, plan$write),
      rep(NA_character_, length(plan$delete)),
      file.path(path, kept)
    )
    stats::setNames(sources, tolower(fs::path_abs(paths, start = path)))
  })
  targets <- unlist(unname(targets), use.names = TRUE)
  paths <- names(targets)
  shared <- unique(paths[duplicated(paths)])
  for (path in shared) {
    sources <- unique(targets[paths == path])
    if (
      length(sources) > 1L &&
        (anyNA(sources) || length(unique(.hash_file(sources))) > 1L)
    ) {
      stop("Sources disagree at ", path, ".", call. = FALSE)
    }
  }
  invisible(shared)
}
