#' @rdname projr_build
#' @title Build project to output
#'
#' @description Run a production build, record its input and output hashes,
#'   and publish to the selected archives. `projr_build_major()`,
#'   `projr_build_minor()` and `projr_build_patch()` select the version
#'   component to increment.
#'
#' @param project Path to the project root. The default discovers the project
#'   from the working directory. By default the first interactive build asks to
#'   run its scripts and hooks, change project files and publish configured
#'   outputs. projr remembers approval for this checkout in the user's R
#'   configuration directory. In a noninteractive session, pass the root
#'   explicitly (for example, `project = "."`) to authorize this build without
#'   saving approval. Configured external directories used for build cleanup
#'   may also need approval through [projr_path_allow()].
#' @param approve Logical. Set `TRUE` to authorize this build once without
#'   prompting or saving approval. Run from the checkout root or specify
#'   the root in `project`. The default `FALSE` keeps the usual approval
#'   rules, including saved approvals and explicit unattended roots.
#'   Separate checks for external paths, recovery and publication still apply.
#' @param bump_component "major", "minor", "patch" or missing.
#' Specifies version component to increment.
#' If missing, then is set equal to the lowest version component
#' in used version format.
#' No default (i.e. is missing by default).
#' @param msg character.
#' Message to append to Git commit messages.
#' Default is \code{NULL}, in which
#' case the user is prompted for a message or,
#' if the session is not interactive, it is
#' left empty.
#' Default is \code{NULL}.
#' Note that the Git messages in this case would not be blank -
#' they would simply consist of details as to the version
#' being bumped to and the stage in the build process
#' at which the commit was made.
#' @param profile character.
#' `projr` profile to use. Sets `PROJR_PROFILE` for the build, so it
#' overrides that variable and the `profile` key in `_projr-local.yml` and
#' `_projr.yml`.
#' @param pipeline Character vector. Run only the named pipelines, in order.
#'   Globs match definitions in declaration order. Each pipeline runs once.
#'   Use either `pipeline` or `steps` for a one-off selection.
#' @param steps Character vector or list. Replace the entire configured sequence
#'   for this build. For example, `list("prepare.R", list(pipeline = "fit"),
#'   "report.qmd")`. Use `character()` to record a build without running steps.
#'   Use `"@quarto-project"` to render a Quarto project once at that point.
#'   Without Quarto project settings, the marker creates a temporary default
#'   project. To select specific chapters of a configured book, list its
#'   documents instead. Books keep their appendices.
#'   Lifecycle hooks remain independent. The default `NULL` uses `build.steps`
#'   or automatic discovery. To group independent pipelines, use a step such
#'   as `list(parallel = list(list(pipeline = "fit"), list(pipeline = "checks")))`.
#' @param force_stages Run all selected stages afresh with `TRUE`, or supply
#'   exact pipeline-qualified names such as `"primary:fit"`. The default
#'   `FALSE` permits reuse only for stages with `reuse: true` and matching inputs and outputs.
#' @param archive_github `TRUE`, `FALSE` or a character vector of
#' directory labels.
#' If `TRUE`, then all directories (`raw-data`, `output`, etc)
#' are uploaded to a GitHub release named `archive`
#' as versioned files (e.g. `output-v0.1.2.zip`).
#' If `FALSE`, then no directories are uploaded.
#' If a character vector, then only the directories
#' specified are uploaded.
#' Default is `FALSE`.
#' Ignored if a release named `archive`
#' is already selected under `build.dest` in
#' the `projr` configuration file.
#' Otherwise, `remotes.github.archive` is registered in `_projr.yml`
#' if absent, without adding it to `build.dest`.
#' @param archive_local `TRUE`, `FALSE` or character vector of
#' directory labels.
#' If `TRUE`, then all directories (`raw-data`, `output`, etc)
#' are archived to a local directory.
#' If `FALSE`, then no directories are archived locally.
#' If a character vector, then only the directories
#' specified are archived.
#' Default is `FALSE`.
#' When used, `remotes.local.archive` (with `path: _archive`) is registered
#' in `_projr.yml` if absent, without adding it to `build.dest`.
#' @param always_archive logical.
#' If `TRUE`, then the directories are uploaded
#' regardless of whether the directory to be uploaded
#' has exactly the same contents as the latest version
#' of the directory on the GitHub release.
#' Default is `TRUE`.
#' Ignored if a release named `archive`
#' is already selected under `build.dest` in
#' the `projr` configuration file.
#' @param args_engine List of options for the selected build engines. For one
#'   engine, use its native arguments directly, e.g. `list(quiet = TRUE)` for
#'   one or more standalone R Markdown documents. When multiple engines run,
#'   group options by engine, e.g.
#'   `list(quarto_project = list(profile = "print"), rmd = list(quiet = TRUE))`.
#'   Use `quarto_project`, `quarto_document` or `notebook` for [quarto::quarto_render()],
#'   `rmd` for [rmarkdown::render()] and `bookdown` for [bookdown::render_book()].
#'   The `typst`, `latex` and `pandoc` engines accept a character vector under
#'   `args` for extra command-line options.
#'   Plain R (`r`) and Python (`python`) scripts take no render options. Omit any engine to use its
#'   defaults. The default `list()` works for any selection.
#'   Quarto renders in the foreground so later scripts and hooks see its output.
#' @param clear_output character.
#' When to clear output directories: "pre" (before build), "post" (after
#' build) or "never". The default `NULL` uses the `PROJR_CLEAR_OUTPUT`
#' environment variable, then `build.clear-output` in `_projr.yml`, then
#' "never".
#'
#' @return Invisibly returns `TRUE` when the build completes.
#' @export
#' @examples
#' # A minimal project in the temporary directory
#' dir <- file.path(tempdir(), "projr-example-build")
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
#'
#' \donttest{
#' # Run analysis.R, bump the patch version and move its output to _output
#' \dontshow{old_opt <- options(projr.supervise = FALSE, repos = character())}
#' \dontshow{tryCatch(}
#' projr_build_patch(msg = "First build", project = dir)
#' \dontshow{, finally = options(old_opt))}
#' projr_version_get()
#' list.files("_output")
#' }
#' setwd(old_wd)
#' unlink(dir, recursive = TRUE)
projr_build <- function(
  bump_component,
  msg = NULL,
  args_engine = list(),
  profile = NULL,
  pipeline = NULL,
  archive_github = FALSE,
  archive_local = FALSE,
  always_archive = TRUE,
  clear_output = NULL,
  project = NULL,
  force_stages = FALSE,
  steps = NULL,
  approve = FALSE
) {
  old_wd <- setwd(.build_prepare_project(
    project,
    defer_writes = TRUE,
    approve = approve
  ))
  on.exit(setwd(old_wd), add = TRUE)
  msg <- .build_output_get_msg(msg)

  .build(
    steps = steps,
    bump_component = bump_component,
    msg = msg,
    args_engine = args_engine,
    profile = profile,
    pipeline = pipeline,
    archive_github = archive_github,
    archive_local = archive_local,
    always_archive = always_archive,
    clear_output = clear_output,
    force_stages = force_stages,
    caller_dir = old_wd
  )
}

#' @rdname projr_build
#' @export
projr_build_major <- function(
  msg = NULL,
  args_engine = list(),
  profile = NULL,
  pipeline = NULL,
  archive_github = FALSE,
  archive_local = FALSE,
  always_archive = TRUE,
  clear_output = NULL,
  project = NULL,
  force_stages = FALSE,
  steps = NULL,
  approve = FALSE
) {
  projr_build(
    bump_component = "major",
    msg = msg,
    args_engine = args_engine,
    profile = profile,
    pipeline = pipeline,
    archive_github = archive_github,
    archive_local = archive_local,
    always_archive = always_archive,
    clear_output = clear_output,
    project = project,
    force_stages = force_stages,
    steps = steps,
    approve = approve
  )
}

#' @rdname projr_build
#' @export
projr_build_minor <- function(
  msg = NULL,
  args_engine = list(),
  profile = NULL,
  pipeline = NULL,
  archive_github = FALSE,
  archive_local = FALSE,
  always_archive = TRUE,
  clear_output = NULL,
  project = NULL,
  force_stages = FALSE,
  steps = NULL,
  approve = FALSE
) {
  projr_build(
    bump_component = "minor",
    msg = msg,
    args_engine = args_engine,
    profile = profile,
    pipeline = pipeline,
    archive_github = archive_github,
    archive_local = archive_local,
    always_archive = always_archive,
    clear_output = clear_output,
    project = project,
    force_stages = force_stages,
    steps = steps,
    approve = approve
  )
}

#' @rdname projr_build
#' @export
projr_build_patch <- function(
  msg = NULL,
  args_engine = list(),
  profile = NULL,
  pipeline = NULL,
  archive_github = FALSE,
  archive_local = FALSE,
  always_archive = TRUE,
  clear_output = NULL,
  project = NULL,
  force_stages = FALSE,
  steps = NULL,
  approve = FALSE
) {
  projr_build(
    bump_component = "patch",
    msg = msg,
    args_engine = args_engine,
    profile = profile,
    pipeline = pipeline,
    archive_github = archive_github,
    archive_local = archive_local,
    always_archive = always_archive,
    clear_output = clear_output,
    project = project,
    force_stages = force_stages,
    steps = steps,
    approve = approve
  )
}

#' @title Build dev project
#' @inheritParams projr_build
#'
#' @description Runs the selected scripts and renders documents for development.
#' Development builds preserve the project's version and can run before its
#' first versioned build. The exception: if the version is that of the last
#' completed production build, the build first sets its development successor,
#' such as `0.0.2-1`. Use [projr_path_get_staging_dir()] to locate the
#' staged outputs for this checkout and branch.
#'
#' @param steps Character vector of paths or a list of script selections.
#' Paths or glob patterns for scripts to build, relative to the project root
#' or absolute. Supported types are `.R` and `.py` scripts and `.Rmd`, `.qmd`,
#' `.ipynb`, `.typ`, `.tex` and `.md` documents. Select `.typ`, `.tex` and
#' `.md` by exact path or with an extension-specific glob. Notebooks execute
#' by default. Set `build.execute-notebooks: false` to use Quarto's execution
#' settings. Python scripts use the project's `.venv` when `build.python`
#' selects an environment. Otherwise they use `PROJR_PYTHON`,
#' `settings.python.path`, `python3` or `python`, in that order.
#' Prefix a pattern with `!` to exclude matches. Use an empty
#' character vector to skip all steps, including pipelines. A one-off selection
#' replaces the entire configured list. With `NULL`, use `dev.steps`, then
#' `build.steps`. Inherited pipelines skip their hooks in development. Explicitly
#' selected pipelines run theirs. If neither sequence is set, a
#' Quarto or Bookdown project renders before automatically detected R and
#' Python scripts.
#' Without a project, scripts are detected in the project root and run
#' alphabetically. When every entry is an exclusion, use these automatic rules
#' and skip the matching files. In a YAML steps list, use an entry such
#' as `- exclude: scratch.R` or a quoted string such as `"!scratch.R"`.
#' A `parallel` entry groups independent script branches or named pipelines.
#' Each branch retains its order. Enable concurrent branches with
#' `settings.parallel.enabled`. Pipelines and any script groups inside them
#' share one `settings.parallel.workers` limit.
#'
#' Explicit selections run in order, with each glob expanded alphabetically. Listing an R or Python
#' script or standalone document twice runs it twice. A repeated project document is an error.
#' If a selection includes Quarto or Bookdown project documents, those
#' documents render together at the position of the last selected project
#' document. Use `"@quarto-project"` to place one project render between scripts.
#' The marker uses `_quarto.yml` or `_quarto.yaml` with overrides from the
#' `quarto-project` mapping in `_projr.yml` and its profiles. Without either,
#' Quarto discovers documents in a temporary default project. Selected
#' chapters retain book appendices. Projr restores the project YAML after
#' collection and post-output hooks, including on failure.
#' @param profile character.
#' `projr` profile to use. Sets `PROJR_PROFILE` for the build, so it
#' overrides that variable and the `profile` key in `_projr-local.yml` and
#' `_projr.yml`.
#' @param clear_staging `NULL`, a logical scalar, or a character vector of
#'   regular expressions matching directory paths relative to the current
#'   development staging directory, with forward slashes. `NULL` uses
#'   `dev.clear-staging`, defaulting to `TRUE` (the existing cleanup).
#'   `FALSE` retains staging. Positive patterns select directory subtrees;
#'   prefix a pattern with `!` to protect matching subtrees, even inside a
#'   selected parent. With only exclusions, start with the default eligible
#'   directories. An explicit empty vector clears nothing. The staging
#'   root, its root-level files and the reserved `old` directory are never
#'   selected. Explicit positive patterns can select `docs`. Production
#'   builds always use their existing staging cleanup.
#' @param fetch logical or character. `TRUE` keeps the active profile's
#'   `build.source` cues. `FALSE` skips discovery and transfer for all copy
#'   sources. Use `"if-empty"`, `"if-change"` or `"always"` to override their
#'   cues for one run, retaining pins, selections and conflict checks. Direct
#'   inputs still resolve in place unless disabled by `cue: never`. Hooks and
#'   scripts can still download files themselves.
#'
#' @return Invisibly returns `TRUE` after a successful build.
#' @export
#' @examples
#' # A minimal project in the temporary directory
#' dir <- file.path(tempdir(), "projr-example-build-dev")
#' dir.create(dir)
#' old_wd <- setwd(dir)
#' writeLines(
#'   c(
#'     "directories:",
#'     "  output:",
#'     "    path: _output",
#'     "build:",
#'     "  git: false"
#'   ),
#'   "_projr.yml"
#' )
#' writeLines(
#'   'writeLines("result", projr::projr_path_get("output", "result.txt"))',
#'   "analysis.R"
#' )
#'
#' \donttest{
#' # Run analysis.R; the output stays in staging
#' \dontshow{old_opt <- options(projr.supervise = FALSE, repos = character())}
#' \dontshow{tryCatch(}
#' projr_build_dev(project = dir)
#' \dontshow{, finally = options(old_opt))}
#' projr_path_get("output", "result.txt")
#' }
#' setwd(old_wd)
#' unlink(dir, recursive = TRUE)
projr_build_dev <- function(
  steps = NULL,
  args_engine = list(),
  profile = NULL,
  pipeline = NULL,
  project = NULL,
  force_stages = FALSE,
  clear_staging = NULL,
  fetch = TRUE,
  approve = FALSE
) {
  .build_fetch_check(fetch)
  old_wd <- setwd(.build_prepare_project(
    project,
    defer_writes = TRUE,
    approve = approve
  ))
  on.exit(setwd(old_wd), add = TRUE)
  .build(
    steps = steps,
    bump_component = NULL,
    args_engine = args_engine,
    profile = profile,
    pipeline = pipeline,
    force_stages = force_stages,
    caller_dir = old_wd,
    clear_staging = clear_staging,
    fetch = fetch
  )
}

.build_starter_config <- function(root) {
  starter <- system.file(
    "project_structure",
    "_projr.yml",
    package = "projr",
    mustWork = TRUE
  )
  config <- yaml::read_yaml(starter, eval.expr = FALSE, readLines.warn = FALSE)
  if (!file.exists(file.path(root, ".git"))) {
    config$build$git <- FALSE
  } else if (!.build_has_upstream(root)) {
    config$build$git <- list(push = FALSE)
  }
  config
}

.build_init_config <- function(root, config = .build_starter_config(root)) {
  # Never overwrite configuration created by another process during discovery.
  tmp <- tempfile(tmpdir = root)
  on.exit(unlink(tmp), add = TRUE)
  yaml::write_yaml(config, tmp)
  fs::file_copy(tmp, file.path(root, "_projr.yml"))
  .init_ignore_starter(root)
  invisible(TRUE)
}

.build_has_upstream <- function(root) {
  if (.git_system_get() == "git") {
    return(.git_remote_check_upstream_git(root))
  }
  upstream <- gert::git_info(repo = root)$upstream
  length(upstream) == 1L && !is.na(upstream) && nzchar(upstream)
}

.build <- function(
  steps = NULL,
  bump_component,
  msg = "",
  args_engine,
  profile,
  pipeline = NULL,
  archive_github = FALSE,
  archive_local = FALSE,
  always_archive = TRUE,
  clear_output = NULL,
  force_stages = FALSE,
  caller_dir = getwd(),
  clear_staging = NULL,
  fetch = TRUE
) {
  restore_clients <- .s3_client_scope()
  on.exit(restore_clients(), add = TRUE)
  restore_prepared <- .pub_prepared_scope()
  on.exit(restore_prepared(), add = TRUE)
  # A build in another checkout needs its own profile and version settings.
  restore_context <- .template_context_start()
  on.exit(restore_context(), add = TRUE, after = FALSE)
  if (!is.null(profile)) {
    .assert_string(profile, TRUE)
    old_profile <- .set_envvar(c(PROJR_PROFILE = unname(profile)))
    on.exit(.set_envvar(old_profile), add = TRUE, after = FALSE)
  }
  steps <- .build_steps(steps, pipeline)
  root <- getwd()
  mode <- .pipeline_mode(bump_component)
  recovery <- .build_recovery_guard(root, mode == "build")
  starter <- if (is.null(.path_project_root(FALSE))) .build_starter_config(root)
  restore_planning <- .config_scope(.config_live(root, starter))
  on.exit(restore_planning(), add = TRUE, after = FALSE)
  restore_environment <- .build_env_start(ignore = FALSE)
  on.exit(restore_environment(), add = TRUE, after = FALSE)
  config <- .config_live(root, starter)
  if (!is.null(steps)) {
    config$steps[[mode]] <- steps
  }
  restore_planning()
  restore_planning <- .config_scope(config)
  bump_component <- .build_output_get_bump_component(bump_component)
  r_settings <- .interpreter_settings("r")
  r_version <- as.character(getRversion())
  .interpreter_check(r_version, r_settings, "Calling R")
  child_r <- .r_interpreter(r_settings)
  .interpreter_check(child_r$version, r_settings, "Child R")
  child_r$library <- .analysis_library(r_settings$library)
  versions <- .build_versions(bump_component)
  current_version <- versions$current
  output_run <- versions$output_run
  version_run_on_list <- versions$release
  dev_successor <- versions$successor
  version <- versions$proposed
  if (!is.null(version)) {
    Sys.setenv(PROJR_BUILD_VERSION = .version_v_add(version))
  }
  clear_output <- .build_get_clear_output(clear_output, output_run)
  clear_staging <- .build_get_clear_staging(clear_staging, output_run)
  sources <- .build_sources(fetch)
  direct_sources <- .source_direct_inputs(sources, output_run)
  direct_inputs <- unlist(
    lapply(direct_sources, `[[`, "dirs"),
    use.names = TRUE
  )
  if (length(direct_inputs)) {
    config$direct_inputs <- direct_inputs
    restore_planning()
    restore_planning <- .config_scope(config)
  }
  sources <- Filter(Negate(.source_is_direct), sources)
  # Physical stage paths depend on this build's version, including the
  # versioned staging folder. Validate them before changing the checkout.
  pipeline_plan <- .pipeline_plan(mode)
  stages <- .stage_plan(
    pipeline_plan,
    .build_quarto_override(args_engine),
    sources = sources
  )
  .build_check_writable_paths(clear_output)
  forced <- .stage_forced(stages, force_stages)
  .pipeline_report(pipeline_plan)
  engines <- tryCatch(
    .build_planned_engines(
      stages,
      steps,
      bump_component,
      profile = NULL,
      quarto_profile = .build_quarto_override(args_engine)
    ),
    error = identity
  )
  if (!inherits(engines, "error")) {
    args_by_engine <- .build_args_by_engine(engines, args_engine)
    config$quarto_output <- .quarto_output_override(args_by_engine[[
      "quarto_project"
    ]])
    restore_planning()
    restore_planning <- .config_scope(config)
  }
  preflight <- .build_files_preflight(
    engines,
    stages,
    !output_run,
    if (!inherits(engines, "error")) args_by_engine,
    readme = .build_readme_rmd_render_check(output_run)
  )
  if (!output_run && length(.build_files_outputs())) {
    .cli_info(
      "This development build can overwrite declared output files in the checkout."
    )
  }
  if (length(direct_inputs)) {
    .build_check_direct_write_paths(
      direct_inputs,
      clear_output,
      stages,
      if (!inherits(engines, "error")) engines
    )
  }
  projr_yml_check(NULL)
  python <- .build_python_check(
    if (!inherits(engines, "error")) engines,
    .is_dev_build(bump_component),
    stages,
    prepare = TRUE
  )
  # Claim and verify the state used for the read-only plan before changing files.
  release_lock <- .build_lock_acquire(reuse = FALSE)
  on.exit(release_lock(), add = TRUE, after = TRUE)
  if (!identical(recovery, .build_recovery_tokens(root))) {
    stop(
      "Checkout recovery changed during preparation. Run projr_build_recover() and retry.",
      call. = FALSE
    )
  }
  .version_history_check()
  if (
    !identical(current_version, .version_get_v(required = FALSE)) ||
      !identical(config$layers, .config_live(root, starter)$layers) ||
      (!output_run &&
        !identical(dev_successor, .build_pending_dev_version()))
  ) {
    stop(
      "The project version or configuration changed during preflight. Retry the build.",
      call. = FALSE
    )
  }
  if (output_run) {
    completed <- .version_v_add(version_run_on_list$desc[["success"]])
    .buildlog_new_record_path(completed)
  }
  restore_planning()
  restore_planning <- function() NULL
  if (!is.null(starter)) {
    .build_init_config(root, starter)
  }
  .project_state_upgrade(root, preserve = caller_dir)
  restore_config <- .config_start_run(
    direct_inputs,
    config$steps,
    preflight$excluded,
    config$quarto_output
  )
  on.exit(restore_config(), add = TRUE, after = FALSE)
  if (file.exists("_environment.local")) {
    .env_file_activate_ind_ignore("_environment.local")
  }
  if (!is.null(dev_successor)) {
    .cli_step(
      "{.version_get_v()} is a completed build; setting development version to {dev_successor}"
    )
    projr_version_set(dev_successor)
  }
  original_libraries <- .libPaths()
  on.exit(
    .libPaths(original_libraries, include.site = FALSE),
    add = TRUE,
    after = FALSE
  )
  restore_library <- .build_renv_library_start()
  on.exit(restore_library(), add = TRUE, after = FALSE)
  restore_session <- .build_user_start(
    libraries = .analysis_library_paths(child_r$library),
    r = child_r,
    python = python$path,
    versions = list(
      r = r_version,
      r_child = child_r$version,
      python = python$version
    ),
    python_environment = python$environment
  )
  on.exit(restore_session(), add = TRUE, after = FALSE)
  run <- .build_user_state$current
  run$native_inputs <- preflight$native_inputs
  run$quarto_environment <- attr(restore_environment, "quarto")
  run$check_uv <- python$check_uv
  git_prompt <- .build_git_unattended()
  on.exit(.set_envvar(git_prompt), add = TRUE, after = FALSE)

  build_type <- if (output_run) "output" else "dev"

  # Script selection can fail before the normal build ignore refresh.
  .ignore_project_state()
  .log_build_init(
    build_type = build_type,
    bump_component = bump_component,
    msg = msg
  )
  .cli_debug(
    "projr profiles: {paste(projr_profile_get(), collapse = ', ')} (from {if (is.null(profile)) .profile_get_source() else 'the profile argument'})"
  )
  if (!inherits(engines, "error")) {
    args_by_engine <- .build_args_quarto_profile(args_by_engine, names(engines))
  }

  # Track build success for logging
  build_success <- FALSE
  hook_error <- NULL
  time_start <- Sys.time()

  finish_log <- function(success) {
    for (message in run$package_warnings) {
      warning(message, call. = FALSE)
    }
    .log_build_finalize(success, time_start)
    .log_history_add(build_type, bump_component, msg, success)
  }
  record_failure <- function(condition) {
    tryCatch(
      restore_session(),
      error = function(error) {
        message(
          "Could not close the build R session: ",
          conditionMessage(error)
        )
      }
    )
    tryCatch(
      .build_recovery_restore(),
      error = function(restore_error) {
        message(
          "Could not restore the files from before the build: ",
          conditionMessage(restore_error),
          ". A copy may remain in .projr/recovery/. Inspect it with projr_build_recover()."
        )
      }
    )
    detail <- conditionMessage(condition)
    if (
      inherits(condition, "interrupt") && (!length(detail) || !nzchar(detail))
    ) {
      detail <- "Build interrupted"
    }
    tryCatch(
      {
        .log_build_append(detail, "error")
        finish_log(FALSE)
      },
      error = function(log_error) {
        message("Could not finish the build log: ", conditionMessage(log_error))
      }
    )
    stop(condition)
  }
  tryCatch(
    withCallingHandlers(
      {
        .cli_stage_header("Pre-execution", build_type)

        # Report script-selection errors through the normal build log.
        if (inherits(engines, "error")) {
          stop(engines)
        }
        .build_cpu_check(engines, stages)
        restore_project <- .build_engines_backup_project(engines)
        on.exit(restore_project(), add = TRUE, after = FALSE)
        quarto_profiles <- .build_quarto_profiles(
          names(engines),
          args_by_engine
        )
        documents <- .build_document_sources(
          engines,
          quarto_profiles[["quarto_project"]]
        )
        for (source in direct_sources) {
          for (label in names(source$dirs)) {
            .cli_debug(
              "Reading {label} directly from {source$remote} at {source$version}: {source$dirs[[label]]}"
            )
          }
        }
        if (output_run && clear_output == "post") {
          clear_key <- .build_clear_post_key()
          on.exit(
            .build_clear_post_forget(clear_key),
            add = TRUE,
            after = FALSE
          )
        }
        .build_pre(
          bump_component,
          msg,
          clear_output,
          archive_github,
          archive_local,
          always_archive,
          engines,
          documents,
          version_run_on_list,
          sources = sources,
          stages = stages,
          quarto_profiles = quarto_profiles,
          clear_staging = clear_staging
        )
        render_dirs <- if (any(!names(engines) %in% c("r", "python"))) {
          unique(c(.path_get(), dirname(documents)))
        } else {
          character()
        }
        intermediates_before <- .ignore_auto_document_intermediates(render_dirs)
        on.exit(
          {
            if (!build_success) {
              .ignore_auto_new_document_outputs(
                render_dirs,
                intermediates_before,
                documents
              )
            }
          },
          add = TRUE,
          after = FALSE
        )
        if (length(engines)) {
          .cli_stage_header("Execution", build_type)
        } else {
          .cli_info("No scripts or documents selected")
        }
        stage_state <- if (length(stages)) .stage_state(mode)
        rendered <- .build_run_plan(
          engines,
          stages,
          stage_state,
          forced,
          restore_project,
          version_run_on_list,
          args_by_engine,
          clear_output
        )
        .ignore_auto_new_document_outputs(
          render_dirs,
          intermediates_before,
          documents
        )
        .ignore_auto_document_products(
          unlist(
            rendered[names(rendered) == "document_output"],
            use.names = FALSE
          ),
          documents
        )

        .cli_stage_header("Post-execution", build_type)
        total_time <- Sys.time() - time_start
        Sys.setenv(PROJR_BUILD_FINISHED = .pub_time_utc())
        hook_error <- .build_post(
          version_run_on_list,
          bump_component,
          msg,
          archive_github,
          archive_local,
          always_archive,
          clear_output,
          total_time,
          rendered,
          restore_project,
          .buildlog_get_pipeline(stage_state$decisions, pipeline_plan),
          stage_files = stage_state$files,
          quarto_profiles = quarto_profiles
        )

        .stage_save(stage_state)
        build_success <- TRUE
      },
      warning = function(w) {
        .log_build_append(conditionMessage(w), "warning")
      }
    ),
    error = record_failure,
    interrupt = record_failure
  )

  if (!is.null(hook_error)) {
    # Keep the hook's condition class for callers; add what happened.
    hook_error$message <- paste0(
      "The build completed, but a post-build hook failed: ",
      conditionMessage(hook_error)
    )
    hook_error$call <- NULL
    .log_build_append(conditionMessage(hook_error), "error")
  }
  finish_log(TRUE)
  if (!is.null(hook_error)) {
    stop(hook_error)
  }
  # The detailed log already ends with the build status.
  if (.cli_should_show("std")) {
    cli::cli_alert_success("Build completed successfully")
  }
  invisible(TRUE)
}

.build_get_output_run <- function(bump_component) {
  !(is.null(bump_component) || bump_component == "dev")
}

.build_ensure_version <- function() {
  if (!.version_exists()) {
    projr_version_set(.version_initial())
  }
}

# The `clear_output` argument, then `PROJR_CLEAR_OUTPUT`, then
# `build.clear-output`, then "never".
.build_get_clear_output <- function(clear_output, output_run = TRUE) {
  if (!output_run) {
    return("never")
  }
  env <- Sys.getenv("PROJR_CLEAR_OUTPUT")
  clear_output <- clear_output %||%
    (if (nzchar(env)) env) %||%
    .yml_build_get(NULL)[["clear-output"]] %||%
    "never"
  .assert_in_single(clear_output, c("pre", "post", "never"), TRUE)
  clear_output
}

# Check only destinations the development build can identify from its plan.
.build_check_direct_write_paths <- function(
  inputs,
  clear_output,
  stages,
  engines
) {
  root <- .path_get()
  if (file.access(root, 3L) != 0L) {
    stop(
      "Cannot write build files in ",
      root,
      ": it is not a writable directory.",
      call. = FALSE
    )
  }
  output <- .yml_dir_get_label_output(NULL)
  docs <- unlist(.build_docs_labels(engines), use.names = FALSE)
  stage_outputs <- unlist(lapply(stages, `[[`, "outputs"), use.names = FALSE)
  build_labels <- unique(c(output, docs, stage_outputs))
  paths <- function(labels, staged) {
    vapply(
      labels,
      projr_path_get_dir,
      character(1L),
      staged = staged,
      create = FALSE,
      format = "absolute"
    )
  }
  licences <- setdiff(.yml_dir_get_label_in(NULL), names(inputs))
  licences <- Filter(
    function(label) !is.null(.yml_dir_get_license(label, NULL)),
    licences
  )
  build_dir <- .dir_get_staging(profile = NULL)
  working <- c(
    .path_get(".projr"),
    file.path(.log_dir_get_base(), "dev", "history"),
    if (.yml_dev_get_clear_old_builds(NULL)) dirname(build_dir),
    build_dir
  )
  destinations <- c(
    stats::setNames(working, rep("write build files in", length(working))),
    stats::setNames(
      paths(build_labels, TRUE),
      rep("write output in", length(build_labels))
    ),
    if (clear_output != "never") {
      clear_labels <- .yml_dir_get_label_clear(NULL)
      stats::setNames(
        paths(clear_labels, FALSE),
        rep("clear output in", length(clear_labels))
      )
    },
    stats::setNames(
      paths(licences, FALSE),
      rep("write a licence in", length(licences))
    )
  )
  for (i in seq_along(destinations)) {
    path <- .path_resolve_root(destinations[[i]])
    action <- names(destinations)[[i]]
    resolved <- .path_resolve_links(path, allow_broken = TRUE)
    if (any(.path_within(inputs, resolved) | .path_within(resolved, inputs))) {
      stop(
        "Cannot ",
        action,
        " ",
        path,
        ": overlaps a direct input.",
        call. = FALSE
      )
    }
    parent <- path
    while (
      !file.exists(parent) &&
        !fs::link_exists(parent) &&
        !identical(parent, dirname(parent))
    ) {
      parent <- dirname(parent)
    }
    if (!dir.exists(parent) || file.access(parent, 3L) != 0L) {
      stop(
        "Cannot ",
        action,
        " ",
        path,
        ": ",
        parent,
        " is not a writable directory.",
        call. = FALSE
      )
    }
  }
}

# pre
# ------------------------
.build_pre <- function(
  bump_component,
  msg,
  clear_output,
  archive_github,
  archive_local,
  always_archive,
  engines,
  documents,
  version_run_on_list,
  sources,
  stages,
  quarto_profiles,
  clear_staging = TRUE
) {
  .cli_step("Checking project configuration")

  .build_docs_check(engines, documents)
  .yml_hooks_check_exist(NULL, .pipeline_mode(bump_component))
  # whether it's an output run  or not
  output_run <- .build_get_output_run(bump_component)
  .build_git_preflight(output_run)
  .build_readme_hook_check(output_run)
  if (output_run) {
    .build_git_check_build_record_ignored(
      output_run,
      version_run_on_list$desc[["run"]]
    )
    .build_check_restrictions(output_run)
    Sys.setenv(
      PROJR_BUILD_GIT_TAG = if (.yml_git_get_tag(NULL)) {
        .git_tag_resolve()
      } else {
        .version_v_add(version_run_on_list$desc[["run"]])
      }
    )
  }
  .build_include_check_config()
  .source_check_paths(Filter(function(source) source$cue != "never", sources))
  .dest_check_overlap(
    bump_component,
    archive_github,
    archive_local,
    always_archive
  )
  if (output_run) {
    .build_exit_if_behind_upstream(output_run)
  }
  .build_files_preflight_raw(sources, output_run)
  .source_check_download_tokens(sources)
  .build_pre_remotes_prepare(
    bump_component = bump_component,
    archive_github = archive_github,
    archive_local = archive_local,
    always_archive = always_archive
  )
  .packages_prepare(output_run)
  .build_pre_check_prerequisites(
    output_run,
    engines,
    quarto_profiles,
    sources = sources,
    bump_component = bump_component,
    always_archive = always_archive
  )
  run <- .build_user_state$current
  if (isTRUE(run$check_uv)) {
    .python_environment_check(run$python_environment, run$python)
  }
  if (output_run) {
    .build_preflight_destinations(
      version_run_on_list$desc[["run"]],
      bump_component,
      archive_github,
      archive_local,
      always_archive
    )
    .build_recovery_start(version = version_run_on_list$desc[["run"]])
  }

  .build_github_check(output_run)
  .build_pre_clear_approval(output_run, clear_output)

  # Plan raw-input fetches (downloads into staging only) before any changes.
  source_workspace <- .dir_create_tmp_random()
  on.exit(unlink(source_workspace, recursive = TRUE), add = TRUE)
  reuse <- .source_reuse(sources)
  for (decision in reuse) {
    for (message in decision$mismatch) {
      warning(message, call. = FALSE)
    }
  }
  source_plan <- .source_plan(source_workspace, sources)
  on.exit(.source_stages_clear(source_plan), add = TRUE)

  # Source conflicts are the last decision for an interactive caller. The
  # same boundary covers snapshots, hooks, publication and failure cleanup.
  run$executing <- TRUE

  if (output_run) {
    .build_ensure_version()
  } else if (!.version_exists()) {
    initial_dev <- .version_initial_dev()
    .cli_step(
      "No project version found; creating VERSION with initial version {initial_dev}"
    )
    projr_version_set(initial_dev)
  }

  # Dependency snapshots and Git remote setup
  .build_pre_check(output_run)

  .build_pre_register_archives(output_run, archive_github, archive_local)

  # update reng, ignore files, doc directory and version
  .build_pre_document(output_run, archive_local, documents)

  .source_install(source_plan)
  if (output_run) {
    run <- .build_user_state$current
    run$raw_sources <- .buildlog_get_sources(reuse, source_plan)
  }
  .build_files_check_missing("raw", output_run)

  # run any pre-build hooks
  # For dev builds, use dev.hooks; for production builds, use build.hooks
  .build_pre_hooks_run(.is_dev_build(bump_component))
  .build_files_refresh_ignores()

  if (output_run && clear_output != "never") {
    .files_check_before_clear(stages)
    .quarto_check_before_clear(engines, quarto_profiles[["quarto_project"]])
  }

  # Commit the checkout as it stands, before this build sets its version or
  # clears outputs: a failed build then leaves no commit claiming the version.
  .build_pre_commit_git(
    bump_component,
    version_run_on_list,
    msg
  )

  # clear output and docs directories, and set
  # run version to output run version if need be
  .build_pre_setup_for_output_run(
    version_run_on_list,
    output_run,
    clear_output,
    clear_staging
  )

  # Output Git information for debug (after pre-build commit)
  .build_debug_git_info()

  # create licenses for input directories (raw-data, cache)
  .license_dir_create_all_pre(output_run)

  # hash cache and raw directories
  if (output_run) {
    .build_files_stage("raw")
  }
  .build_manifest_pre(output_run)

  if (output_run) {
    .recovery_checkpoint("running scripts")
  }
  # return version_run_on_list
  invisible(version_run_on_list)
}

# post
# ------------------------
.build_post <- function(
  version_run_on_list,
  bump_component,
  msg,
  archive_github,
  archive_local,
  always_archive,
  clear_output,
  total_time,
  engines,
  restore_project,
  pipeline_log = .buildlog_get_pipeline(),
  quarto_profiles = NULL,
  stage_files = NULL
) {
  output_run <- .build_get_output_run(bump_component)

  # move artefacts to final directories (runs post-output hooks)
  .build_post_finalise_artefacts(
    bump_component,
    version_run_on_list,
    clear_output,
    engines
  )
  if (output_run) {
    .recovery_checkpoint("outputs collected")
  }
  # Outputs are collected: put back the renderer configuration projr edited
  # to select documents, so README, the build commit and archives hold the
  # authored file.
  restore_project()

  # update documentation
  .build_post_document(
    bump_component,
    version_run_on_list,
    msg,
    total_time,
    .buildlog_get_destinations(archive_github, archive_local),
    pipeline_log,
    quarto_profiles
  )

  .build_readme_rmd_render(output_run, stage_files)
  pushing <- output_run && .yml_git_get_push(NULL)

  check_labels <- function(plan) {
    # Check every label before opening a release or claiming any destination.
    # Pushed builds verify all frozen copies together before pushing.
    for (label in .dest_manifest_labels(plan)) {
      path <- .pub_payload_dir(label, staged = FALSE, create = FALSE)
      rows <- .pub_manifest_files(path, label)
      if (!pushing) {
        .pub_check_transfer(path, label, rows, plan)
      }
    }
  }
  if (output_run) {
    .recovery_checkpoint("metadata written", metadata_only = TRUE)
    plan <- .dest_send_plan(
      bump_component,
      archive_github,
      archive_local,
      always_archive
    )
    check_labels(plan)
  }
  # record (version, rmd, git)
  # The commit records the new state; failures from here on keep it.
  committed <- .build_post_commit_git(bump_component, version_run_on_list, msg)
  if (output_run) {
    .recovery_complete()
  }
  if (!isFALSE(committed)) {
    .cli_info("Created Git commit for the post stage")
    # A local Git hook can change inputs after the pre-commit check.
    if (output_run && !pushing) {
      check_labels(plan)
    }
  }

  pending <- NULL
  if (pushing) {
    target <- .git_publication_target()
    git_tag <- .template_git_tag()
    version_release <- any(vapply(
      plan,
      function(entry) {
        length(entry$release_items) > 0L &&
          identical(entry$target$id, git_tag)
      },
      logical(1)
    ))
    if (.yml_git_get_tag(NULL) || version_release) {
      target$version_tag <- git_tag
    }
    pending <- .pub_pending_start(
      bump_component,
      archive_github,
      archive_local,
      always_archive,
      target = target,
      plan = plan
    )
    .build_git_push(output_run, target, pending)
  }

  if (!is.null(pending)) {
    .pub_pending_send(pending)
  } else {
    .build_post_send_dest(
      bump_component,
      archive_github,
      archive_local,
      always_archive,
      plan = if (output_run) plan
    )
  }
  .build_clear_old(
    output_run,
    output_run || .yml_dev_get_clear_old_builds(NULL)
  )

  # The build is complete: run post hooks on the completed build version.

  # A hook can make its own Git commit. Preserve the historical push of that
  # commit without issuing a second push for an ordinary build.
  hook_head <- if (pushing && length(.build_hooks_paths("post", FALSE))) {
    .git_publication_target()$commit
  }
  # A failing post hook does not undo a completed build; .build() reports it
  # after recording the build as successful.
  hook_error <- tryCatch(
    {
      .build_post_hooks_run(.is_dev_build(bump_component))
      NULL
    },
    error = identity
  )

  if (is.null(hook_error) && !is.null(hook_head)) {
    after <- .git_publication_target()
    if (
      identical(after$branch, target$branch) &&
        !identical(after$commit, hook_head)
    ) {
      .git_publication_push(target, after$commit)
    }
  }

  invisible(hook_error)
}

# update lock file and CHANGELOG
.build_post_document <- function(
  bump_component,
  version_run_on_list,
  msg,
  total_time,
  destinations = .buildlog_get_destinations(),
  pipeline_log = .buildlog_get_pipeline(),
  quarto_profiles = NULL
) {
  output_run <- .build_get_output_run(bump_component)
  if (!output_run) {
    .cli_debug("Development builds skip production metadata and publication")
    return(invisible(FALSE))
  }

  .cli_step("Recording build metadata")
  .build_renv_snapshot(output_run, phase = "post")
  .build_python_snapshot(output_run, "post")
  # Help, NAMESPACE and citation files were generated with the outputs, before
  # the output package was built (.build_copy()).
  # hash raw-data and outputs, then save manifest table
  .build_manifest_post(output_run)

  .project_archive_build_history()
  .cli_debug("Writing build record")
  .packages_snapshot_verify()
  .build_buildlog_add(
    msg = msg,
    bump_component = bump_component,
    version_run_on_list = version_run_on_list,
    total_time = total_time,
    destinations = destinations,
    pipeline_log = pipeline_log,
    quarto_profiles = quarto_profiles
  )

  .cli_debug("Updating CHANGELOG.md")
  .changelog_regenerate()
}


# organise files and folders (clear and copy)
.build_post_finalise_artefacts <- function(
  bump_component,
  version_run_on_list,
  clear_output,
  engines
) {
  output_run <- .build_get_output_run(bump_component)
  .build_copy(
    output_run,
    bump_component,
    version_run_on_list,
    engines,
    clear_output
  )
}

# record (version, rmd, git)
.build_pre_commit_git <- function(bump_component, version_run_on_list, msg) {
  output_run <- .build_get_output_run(bump_component)

  # commit any files generated by run
  .build_git_commit(
    output_run = output_run,
    bump_component = bump_component,
    version_run_on_list = version_run_on_list,
    stage = "pre",
    msg = msg
  )
}

# record (version, rmd, git)
.build_post_commit_git <- function(bump_component, version_run_on_list, msg) {
  output_run <- .build_get_output_run(bump_component)

  # commit any files generated by run
  .build_git_commit(
    output_run = output_run,
    bump_component = bump_component,
    version_run_on_list = version_run_on_list,
    stage = "post",
    msg = msg
  )
}

# send to remotes
.build_post_send_dest <- function(
  bump_component,
  archive_github,
  archive_local,
  always_archive,
  plan
) {
  # Lenient: prepare all required GitHub releases for this build (non-blocking)
  .dest_prepare_github_releases(
    bump_component,
    archive_github,
    archive_local,
    always_archive,
    strict = FALSE
  )

  .dest_send(
    bump_component,
    archive_github,
    archive_local,
    always_archive,
    plan = plan
  )
}

# bump to dev
# The development version that follows the current version, e.g. 0.0.2-1.
.version_dev_successor <- function() {
  .version_get(dev_force = TRUE)
}

# A development build that starts on a completed production build's version
# first moves to its development successor (e.g. 0.0.2 -> 0.0.2-1).
.build_pending_dev_version <- function() {
  released <- .version_completed_file()
  if (!is.null(released) && identical(.buildlog_last_version(), released)) {
    .version_dev_successor()
  }
}


.build_steps <- function(steps, pipeline) {
  if (!is.null(pipeline)) {
    if (!is.null(steps)) {
      stop("Use either steps or pipeline.", call. = FALSE)
    }
    .assert_chr(pipeline, TRUE, nm = "pipeline")
    steps <- list(list(pipeline = pipeline))
  }
  steps
}

# Pass this lazily. Only grouping a Quarto book with selected Markdown
# files needs project options before the other engines are known.
.build_quarto_override <- function(args_engine) {
  args <- .build_args_by_engine(list(quarto_project = NULL), args_engine)
  args[["quarto_project"]][["profile"]]
}

.build_versions <- function(bump_component) {
  .version_history_check()
  current_version <- .version_get_v(required = FALSE)
  output_run <- .build_get_output_run(bump_component)
  version_run_on_list <- if (output_run) {
    .version_run_onwards_get(bump_component, initial = .version_initial())
  }
  dev_successor <- if (!output_run) .build_pending_dev_version()
  initial_dev <- if (!output_run && is.null(current_version)) {
    .version_initial_dev()
  }
  version <- if (output_run) {
    version_run_on_list$desc[["run"]]
  } else {
    dev_successor %||% current_version %||% initial_dev
  }
  list(
    current = current_version,
    proposed = version,
    output_run = output_run,
    release = version_run_on_list,
    successor = dev_successor
  )
}

.build_fetch_check <- function(fetch) {
  if (is.logical(fetch)) {
    .assert_flag(fetch, TRUE)
  } else {
    .assert_in_single(fetch, c("if-empty", "if-change", "always"), TRUE)
  }
}
