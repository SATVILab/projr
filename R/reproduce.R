#' Rebuild an analysis and compare its files with a completed build
#'
#' Clone a trusted analysis, restore its recorded inputs and run its production
#' scripts from empty output folders. projr compares the resulting files with
#' the build's recorded filenames and hashes. The scripts and hooks run with
#' your usual R permissions. The replay itself creates no version or release.
#'
#' @param repo A GitHub repository in `owner/repo` form, optionally followed by `@branch`, or a local Git repository.
#' @param branch Branch to search. Defaults to the repository's default branch.
#' @param version Exact completed build version, with or without a leading v.
#' @param commit Full or abbreviated commit SHA on the selected branch. Alone,
#'   it selects the last completed build at or before this commit and runs that
#'   build's code. With `version`, it selects the code to run against that
#'   version's inputs and expected outputs.
#' @param path New or empty directory for the clone. By default it is created
#'   in the R session's temporary directory. Supply a path to keep the results.
#' @param destination Registered archive title for missing output manifests,
#'   raw inputs and requested caches. As in [projr_restore()], the title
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
#' @details With neither selector, reproduce the latest completed build on the
#'   branch. A version on its own selects that build and its code.
#'   Replay verifies the recorded R snapshot and restores it with renv or
#'   pak. A failed snapshot cannot select a stale lockfile. For older builds
#'   projr checks the active renv lockfile, including a recorded profile
#'   under `renv/profiles/<name>/renv.lock`. With only
#'   a DESCRIPTION, pak installs its dependencies and their versions are
#'   unpinned. With neither file, the analysis uses the available R libraries.
#'   When the build recorded a Python environment, replay verifies the lockfile
#'   and restores its dependencies into the clone's `.venv` before running hooks
#'   or scripts.
#'   The input, output and cache paths used during replay must be inside the
#'   clone. Archives can be stored elsewhere.
#' @return A list with `exact` for the whole comparison, a `directories` data
#'   frame with one row per output or documentation directory and counts of
#'   identical, changed, missing and extra files, and a `files` data frame
#'   with each label, relative path and status. The result also identifies the
#'   checkout path, version, code commit, build record commit, archive metadata
#'   commit and dependency method. `dependencies$packages` lists package names and versions,
#'   `dependencies$pinned` indicates whether the R dependencies used a lockfile, and
#'   `dependencies$renv_profile` records any renv profile used.
#'   `dependencies$python_environment` identifies any verified Python lockfile.
#'   A missing baseline cannot produce an exact match. `replay_mode` is
#'   `"cold"` or `"cache-assisted"`. `restored_cache` has one row per restored
#'   cache, with columns `label` and `snapshot` (the verified manifest snapshot
#'   ID or CAS tree ID, or `NA` if unavailable). Cold results have zero rows.
#'   `exact` describes the output comparison in either mode.
#' @export
#' @examples
#' \dontrun{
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
  build <- .reproduce_checkout(
    repo %||% .path_get(),
    branch,
    commit,
    version,
    path %||% tempfile("projr-reproduce-")
  )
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
