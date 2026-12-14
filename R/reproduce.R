#' Rebuild an analysis and compare its files with a completed build
#'
#' Run every selected production stage and compare raw inputs, analytical
#' outputs and documents with one completed build. By default use the current
#' working files, including uncommitted edits. Supply `repo`, `path` or
#' `commit` for a fresh clone with restored inputs and dependencies.
#' Use only trusted analyses. Scripts and hooks run with your usual permissions.
#' The replay creates no version, commit or release.
#'
#' @param repo A GitHub repository in `owner/repo` form, optionally followed
#'   by `@branch`, or a local Git repository. Previously required.
#'   Even `repo = "."` makes a fresh clone.
#' @param branch Branch to search in a clone. Defaults to the repository's
#'   default branch. A local replay uses the current branch.
#' @param version Exact completed build version, with or without a leading v.
#'   Defaults to the latest completed production build. On its own this
#'   changes only the reference for the current working files.
#' @param commit Full or abbreviated commit SHA on the selected branch. Alone,
#'   it selects the last completed build at or before this commit and runs that
#'   build's code. With `version`, it selects the code to run against that
#'   version's inputs and expected outputs.
#' @param path New or empty directory for the clone. With `path` or `commit`
#'   alone, clone the current repository. Omit `path` to make any requested
#'   clone in the R session's temporary directory.
#' @param destination Registered archive title for missing reference manifests,
#'   a clone's raw inputs and requested caches. As in [projr_restore()], the title
#'   must be unique across the checkout and selected build's configurations
#'   or qualified by type, for example `"local:reports"`. Omit for automatic
#'   discovery, including the GitHub release `archive`. Register any custom
#'   release tag under `remotes.github` and pass its title.
#' @param cache Character vector of cache directory labels to restore from
#'   `destination` for the selected build. By default (`"none"`), replay clears
#'   caches before running the production scripts. Every requested label must
#'   be available in the archive and pass filename and hash verification
#'   before the replay runs. Cache-assisted reproduction can reuse results
#'   from earlier steps. An exact output match in this mode establishes
#'   agreement with those cached results available.
#' @param project Explicit checkout root for one unattended local run without
#'   saved build approval, as in [projr_build()]. Omit for clones.
#' @details A local replay reads the active project configuration, uses the
#'   study library selected by `settings.r.library` or the usual installed
#'   R libraries, and honours any managed Python environment. It leaves the
#'   current version in place. It runs on a private temporary copy of the
#'   working files and local inputs. The copy excludes Git history, production
#'   outputs, caches, archive directories and installed project libraries.
#'   The working copy size is subject to `PROJR_MAX_DOWNLOAD_SIZE`.
#'   Use project-relative directories and regular files. A replay cannot
#'   protect you from code that explicitly writes outside its working directory.
#'
#'   A fresh clone runs the reference build's code unless both `commit` and
#'   `version` select different code. It restores the recorded inputs, verifies
#'   the recorded R snapshot and restores it with renv or
#'   pak. A failed snapshot cannot select a stale lockfile. For older builds
#'   projr checks the active renv lockfile, including a recorded profile
#'   under `renv/profiles/<name>/renv.lock`. With only
#'   a DESCRIPTION, pak installs its dependencies and their versions are
#'   unpinned. With neither file, the analysis uses the available R libraries.
#'   When the build recorded a Python environment, replay verifies the lockfile
#'   and restores its dependencies into the clone's `.venv` before running hooks
#'   or scripts.
#'   Input, output and cache paths must stay inside the replay directory.
#'   Archives can be stored elsewhere. When cloning a local repository,
#'   resolve relative local archive paths from that repository.
#'
#'   For a comparison of recorded files without running scripts, use
#'   [projr_manifest_changes()] or [projr_manifest_file_changed()].
#' @return A list with overall `exact` and separate `inputs`, `outputs` and
#'   `documents` comparisons. Each has `exact` (`NA` when no labels apply),
#'   `directories` with counts per label and `files` with statuses
#'   `identical`, `changed`, `missing` or `extra` per path. An `unrecorded`
#'   label lacks reference evidence. Differences return a result. Failures
#'   to restore required files or run the analysis raise errors.
#'   Top-level `directories` and `files` cover outputs and documents together.
#'   `checkout` is `"current"` or `"clone"`. `path` identifies that checkout,
#'   `version` the reference, and `code_commit` the code revision (the base
#'   HEAD for working files when available). A clone also reports the build
#'   and metadata commits. `dependencies$method` identifies the environment,
#'   `dependencies$interpreter_versions` the runtimes and `dependencies$r_analysis`
#'   the packages observed in R steps. `dependencies$packages` lists available versions,
#'   `dependencies$pinned` indicates whether the R dependencies used a lockfile, and
#'   `dependencies$renv_profile` records any renv profile used.
#'   `dependencies$python_environment` identifies any verified Python lockfile.
#'   A missing baseline cannot produce an exact match. `replay_mode` is
#'   `"cold"` or `"cache-assisted"`. `restored_cache` has one row per restored
#'   cache, with columns `label` and `snapshot` (the verified manifest snapshot
#'   ID or CAS tree ID, or `NA` if unavailable). Cold results have zero rows.
#'   Overall `exact` requires recorded results and matching inputs and results.
#' @export
#' @examples
#' \dontrun{
#' # Runs project code and needs a completed build for comparison
#' edited <- projr_reproduce()
#' subset(edited$inputs$files, status != "identical")
#' edited$outputs$exact
#' edited$documents$exact
#' clean <- projr_reproduce(repo = ".")
#' # Needs Git and network access to GitHub
#' result <- projr_reproduce("owner/study", branch = "analysis", version = "1.2.3")
#' result$exact
#' subset(result$files, status != "identical")
#' }
projr_reproduce <- function(
  repo = NULL,
  branch = NULL,
  version = NULL,
  commit = NULL,
  path = NULL,
  destination = NULL,
  cache = "none",
  project = NULL
) {
  .reproduce(
    repo,
    branch,
    version,
    commit,
    path,
    destination,
    cache,
    project = project,
    finish = function(
      build,
      baseline,
      scratch,
      renv_profile,
      lockfile,
      cached,
      interpreter_versions,
      python_environment,
      quarto
    ) {
      dependencies <- .reproduce_run(
        build$version,
        scratch,
        renv_profile = renv_profile,
        lockfile = lockfile,
        cached = cached,
        input_baseline = baseline[.reproduce_raw(names(baseline))],
        interpreter_versions = interpreter_versions,
        python_environment = python_environment,
        quarto = quarto
      )
      .reproduce_result(build, baseline, dependencies, cached)
    }
  )
}

.reproduce <- function(
  repo,
  branch,
  version,
  commit,
  path,
  destination,
  cache = "none",
  finish,
  inspect_sources = TRUE,
  project = NULL
) {
  restore_clients <- .s3_client_scope()
  on.exit(restore_clients(), add = TRUE)
  .assert_string(destination)
  .assert_chr(cache, TRUE)
  .assert_directory_labels(cache)
  if (length(cache) == 1L && cache == "none") {
    cache <- character()
  } else if (
    !all(.yml_dir_label_class_detect_cache(cache)) ||
      any(endsWith(cache, "-empty"))
  ) {
    stop(
      'cache must be "none" or a vector of cache directory labels.',
      call. = FALSE
    )
  }
  cache <- unique(cache)
  current <- is.null(repo) && is.null(path) && is.null(commit)
  if (!current || nzchar(Sys.which("git"))) {
    git_environment <- .reproduce_git_environment()
    on.exit(.set_envvar(git_environment), add = TRUE)
  }
  if (current) {
    return(.reproduce_current(project, branch, version, destination, cache))
  }
  if (!is.null(project)) {
    stop("Use project only for the current checkout.", call. = FALSE)
  }
  repo <- repo %||% .path_get()
  build <- .reproduce_checkout(
    repo,
    branch,
    commit,
    version,
    path %||% tempfile("projr-reproduce-")
  )
  local_root <- if (dir.exists(repo)) as.character(fs::path_real(repo))
  build$checkout <- "clone"
  path <- build$path
  parent <- dirname(path)
  # Leave room for the tracked CAS metadata paths on Windows.
  scratch <- .dir_create_private(
    "repro-",
    tmpdir = if (file.access(parent, 2L) == 0L) parent else tempdir()
  )
  on.exit(unlink(scratch, recursive = TRUE, expand = FALSE), add = TRUE)

  baseline_path <- path
  if (build$code_commit != build$metadata_commit) {
    baseline_path <- file.path(scratch, "meta")
    worktree <- function(...) {
      .git_run_write(
        c("-C", path, "worktree", ...),
        stdout = TRUE,
        stderr = TRUE
      )
    }
    worktree("add", "--quiet", "--detach", baseline_path, build$metadata_commit)
    on.exit(
      worktree("remove", "--force", baseline_path),
      add = TRUE,
      after = FALSE
    )
  }
  old <- setwd(baseline_path)
  on.exit(setwd(old), add = TRUE, after = FALSE)
  restore_context <- .template_context_start(build$version)
  on.exit(restore_context(), add = TRUE)
  Sys.setenv(PROJR_BUILD_HEAD = paste0("ref: refs/heads/", build$branch))
  record <- .buildlog_record(build$version)
  quarto <- list(
    profiles = record[["quarto_profiles"]],
    environment = record[["quarto_environment"]]
  )
  selection <- c(PROJR_PROFILE = paste(record$profile, collapse = ","))
  if (length(quarto$environment) || length(quarto$profiles)) {
    variable <- quarto$environment$variable %||% ""
    selection["QUARTO_PROFILE"] <- if (nzchar(variable)) {
      variable
    } else {
      NA_character_
    }
  }
  selection["PROJR_REPRODUCE_PIPELINE"] <- .reproduce_steps(record)
  old_selection <- .set_envvar(selection)
  on.exit(.set_envvar(old_selection), add = TRUE)

  # A Git-ignored local archive stays beside the source analysis. Keep
  # the clone's own declarations, recorded targets and verification rules.
  if (!is.null(local_root)) {
    config <- .config_current()
    config$archive_root <- local_root
    restore_config <- .config_scope(config)
    on.exit(restore_config(), add = TRUE)
  }
  baseline <- .reproduce_baseline(
    build$version,
    destination,
    include_raw = TRUE
  )
  check_dirs <- function() {
    if (inspect_sources) {
      .reproduce_check_dirs(.reproduce_sources(
        quarto_profile = quarto$profiles[["quarto_project"]]
      ))
    } else {
      .reproduce_check_dirs(sources = character())
    }
  }
  dirs <- check_dirs()
  raw <- names(dirs)[.yml_dir_label_class_detect_raw(names(dirs))]
  .reproduce_cache_check(cache, dirs, "recorded build")
  cached <- .reproduce_cache_stage(cache, build$version, destination, scratch)
  groups <- .yml_files_get(expand = FALSE)
  raw_files <- groups[.files_class(names(groups)) == "raw"]
  inputs <- .reproduce_inputs(dirs[raw], build$version, destination, scratch)
  if (length(raw_files)) {
    original <- stats::setNames(
      rep(.path_get(), length(raw_files)),
      names(raw_files)
    )
    file_inputs <- .reproduce_inputs(
      original,
      build$version,
      destination,
      scratch
    )
    # The restore fallback verified files in the recorded checkout itself.
    for (label in names(raw_files)[file_inputs == .path_get()]) {
      stage <- file.path(scratch, "inputs", label)
      fs::dir_create(stage)
      snapshot <- .restore_build_snapshot(
        .manifest_project_dir(),
        .path_get("manifest.csv"),
        label,
        build$version
      )
      files <- .restore_group_paths(label, snapshot$files)
      if (length(files)) {
        .dir_copy_file(files, .path_get(), stage)
      }
      file_inputs[[label]] <- stage
    }
  }

  if (!is.null(local_root)) {
    restore_config()
  }
  setwd(path)
  dirs <- check_dirs()
  .reproduce_cache_check(cache, dirs, "selected code")
  code_raw <- names(dirs)[.yml_dir_label_class_detect_raw(names(dirs))]
  # Restore only into declared targets. Added and dropped selections are
  # reported by comparing the selected code's members with the recorded list.
  for (label in intersect(raw, code_raw)) {
    target <- dirs[[label]]
    if (dir.exists(target)) {
      if (identical(fs::path_real(inputs[[label]]), fs::path_real(target))) {
        next
      }
      fs::dir_delete(target)
    }
    fs::dir_create(dirname(target))
    if (!suppressWarnings(file.rename(inputs[[label]], target))) {
      fs::dir_copy(inputs[[label]], target)
    }
  }
  if (length(raw_files)) {
    groups <- .files_check()
    code_files <- groups[.files_class(names(groups)) == "raw"]
    for (label in intersect(names(raw_files), names(code_files))) {
      files <- .hash_dir_files(file_inputs[[label]], allow_links = FALSE)
      files <- intersect(files, .files_check(candidates = files)[[label]]$paths)
      if (length(files)) {
        .files_targets(files)
        .dir_copy_file(files, file_inputs[[label]], .path_get())
      }
    }
  }
  renv_profile <- if (.is_string(record$renv_profile)) {
    record$renv_profile
  } else {
    cfg <- .profile_config("renv")$profile
    if (length(cfg)) cfg[[1L]]
  }
  if (inspect_sources) {
    .interpreter_report_differences(
      record$interpreter_versions,
      list(r = as.character(getRversion()))
    )
  }
  finish(
    build,
    baseline,
    scratch,
    renv_profile = renv_profile,
    lockfile = .reproduce_lockfile(
      renv_profile,
      record$r_packages$snapshot,
      baseline_path
    ),
    cached = cached,
    interpreter_versions = record$interpreter_versions,
    python_environment = record$python_environment,
    quarto = quarto
  )
}

.reproduce_inputs <- function(paths, version, destination, scratch) {
  labels <- names(paths)
  if (!length(labels)) {
    return(character())
  }
  # Discovery can use tracked files and any configured local archive.
  if (is.null(destination)) {
    local <- tryCatch(
      projr_get_local(
        path = getwd(),
        label = labels,
        version = version,
        out = file.path(scratch, "inputs")
      ),
      error = function(e) {
        .cli_debug("Local input retrieval: {conditionMessage(e)}")
        NULL
      }
    )
    if (!is.null(local)) return(local)
  }
  # Restore verifies matching files in place and fills gaps from the selected archive.
  projr_restore(
    label = labels,
    version = version,
    destination = destination,
    clear = TRUE
  )
  paths
}

.reproduce_cache_check <- function(labels, dirs, context) {
  missing <- setdiff(labels, names(dirs))
  if (length(missing)) {
    stop(
      "The ",
      context,
      " does not declare cache label(s): ",
      paste(missing, collapse = ", "),
      ".",
      call. = FALSE
    )
  }
}

.reproduce_cache_stage <- function(labels, version, destination, scratch) {
  if (!length(labels)) {
    return(character())
  }
  metadata <- list(
    type = "metadata",
    store = .manifest_project_dir(),
    csv = .path_get("manifest.csv")
  )
  tryCatch(
    {
      ref <- .restore_destination(
        labels,
        destination,
        .restore_recorded_remotes(.buildlog_record(version))
      )
      resolved <- .get_resolve(
        ref$type,
        if (!ref$registered) .gh_repo_get(),
        if (ref$registered) ref$title,
        if (!ref$registered) ref$title,
        labels,
        version,
        scratch,
        metadata = metadata
      )
      cached <- .get_install(
        resolved$sources,
        labels,
        version,
        resolved$producer,
        file.path(scratch, "cache"),
        overwrite = FALSE,
        workspace = scratch,
        require_archive = TRUE
      )
      for (path in cached) {
        .content_cache_check_payload(path, ".projr/content/cache")
        .content_cache_check_payload(path, .content_cache_subtree)
      }
      cached
    },
    error = function(e) {
      stop(
        "Could not restore archived cache ",
        paste(labels, collapse = ", "),
        " for build ",
        version,
        if (!is.null(destination)) paste0(" from ", destination),
        ": ",
        conditionMessage(e),
        call. = FALSE
      )
    }
  )
}

.reproduce_cache_report <- function(cached = character()) {
  labels <- names(cached) %||% character()
  snapshots <- attr(cached, "snapshots")[labels]
  list(
    replay_mode = if (length(labels)) "cache-assisted" else "cold",
    restored_cache = data.frame(
      label = labels,
      snapshot = unname(snapshots %||% rep(NA_character_, length(labels)))
    )
  )
}

# Reuse resolved names and preserve automatic selection (null), no steps ([])
# and legacy records that left selection to the checkout.
.reproduce_steps <- function(record) {
  steps <- record[["steps"]]
  if (is.null(steps)) {
    if ("steps" %in% names(record)) {
      return("null")
    }
    if (!length(record$pipeline)) {
      return(NA_character_)
    }
    steps <- list(list(pipeline = record$pipeline))
  }
  as.character(jsonlite::toJSON(as.list(steps), auto_unbox = TRUE))
}
