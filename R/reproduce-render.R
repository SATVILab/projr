# Return the concrete directories the replay can read or clear inside its clone.
.reproduce_check_dirs <- function(
  sources = .reproduce_sources(),
  native_cache = character()
) {
  root <- as.character(fs::path_real(.path_get()))
  if (root != fs::path_real(".")) {
    stop("Run the replay from its checkout root.", call. = FALSE)
  }
  labels <- c(
    .yml_dir_get_label_in(NULL),
    .yml_dir_get_label_output(NULL),
    .yml_dir_get_label_docs(NULL)
  )
  .assert_directory_labels(labels)
  dirs <- vapply(
    labels,
    projr_path_get_dir,
    character(1),
    staged = FALSE,
    create = FALSE,
    format = "absolute"
  )
  outputs <- setdiff(labels, .yml_dir_get_label_raw(NULL))
  paths <- c(dirs, setdiff(native_cache, dirs[outputs]))
  .restore_build_check_paths(
    paths,
    cache_parents = .yml_dir_get_label_cache(NULL)
  )
  .reproduce_check_paths(paths, c(.path_get(c("R", "man", "tests")), sources))
  dirs
}

# Check real paths, including directory links above an as-yet missing file.
.reproduce_check_paths <- function(paths, protected = character()) {
  root <- fs::path_real(.path_get())
  # Build folders (`.projr/staging/v<version>/`) are replay outputs; the rest of
  # `.projr/` is project state.
  state <- file.path(
    ".projr",
    c(
      "config",
      "content",
      "manifests",
      "logs",
      "source",
      "stages",
      "builds",
      "legacy",
      "recovery",
      "pending-publications",
      "BUILDLOG.md"
    )
  )
  protected <- c(
    .path_get(c(".git", state, "_projr", "renv", "DESCRIPTION", "VERSION")),
    protected
  )
  protected <- vapply(protected, .path_resolve_links, character(1))
  stores <- .content_cache_roots()
  for (path in paths) {
    .content_cache_protect(path, allow_parent = TRUE, stores = stores)
    path <- .path_resolve_links(path)
    if (
      identical(as.character(root), path) ||
        !fs::path_has_parent(path, root) ||
        any(
          fs::path_has_parent(protected, path) |
            fs::path_has_parent(path, protected)
        )
    ) {
      stop(
        "Replay path outside the checkout or overlapping protected files: ",
        path,
        call. = FALSE
      )
    }
  }
  invisible(TRUE)
}

.reproduce_sources <- function(
  engines = .build_planned_engines(stages, NULL, "patch", NULL, quarto_profile),
  stages = .stage_plan(.pipeline_plan("build"), quarto_profile),
  quarto_profile = NULL
) {
  plan <- .pipeline_plan("build")
  hooks <- if (is.null(plan)) {
    unlist(lapply(.hook_phases, .yml_hooks_get_stage, NULL))
  } else {
    unlist(plan[.hook_phases])
  }
  hooks <- .scripts_expand_dir_ref(as.character(hooks))
  sources <- unique(c(
    unlist(engines, use.names = FALSE),
    .build_document_sources(engines, quarto_profile),
    hooks,
    unlist(
      lapply(stages, function(x) c(x$pre, x$post, x$files)),
      use.names = FALSE
    )
  ))
  sources <- as.character(fs::path_abs(
    as.character(sources),
    start = .path_get()
  ))
  .reproduce_check_paths(sources)
  sources
}

# Keep the checkout's byte-level formatting when temporarily changing its version.
.reproduce_at_version <- function(version, code) {
  if (is.null(version)) {
    return(force(code))
  }
  read_text <- function(path) rawToChar(readBin(path, "raw", file.size(path)))
  version <- .version_v_add(version)
  path <- .path_get("VERSION")
  desc <- .path_get("DESCRIPTION")
  if (any(fs::link_exists(c(path, desc)))) {
    stop("Cannot update a linked version file during replay.", call. = FALSE)
  }
  original <- if (file.exists(path)) read_text(path)
  metadata <- if (file.exists(desc)) read_text(desc) else ""
  version_line <- "(?m)^Version:[^\r\n]*"
  previous <- regmatches(metadata, regexpr(version_line, metadata, perl = TRUE))
  if (
    length(previous) &&
      trimws(sub("^Version:", "", previous)) != .version_v_rm(version)
  ) {
    on.exit(
      {
        .project_write_path(desc)
        current <- read_text(desc)
        writeBin(
          charToRaw(sub(version_line, previous, current, perl = TRUE)),
          desc
        )
      },
      add = TRUE
    )
    writeBin(
      charToRaw(sub(
        version_line,
        paste("Version:", .version_v_rm(version)),
        metadata,
        perl = TRUE
      )),
      desc
    )
  }
  if (
    (!is.null(original) && trimws(original) != version) ||
      (is.null(original) && !length(previous))
  ) {
    on.exit(
      if (is.null(original)) {
        unlink(path, expand = FALSE)
      } else {
        writeBin(charToRaw(original), .project_write_path(path))
      },
      add = TRUE
    )
    writeLines(version, path)
  }
  force(code)
}

.reproduce_render <- function(
  version,
  profile = NULL,
  cached = character(),
  interpreter_versions = NULL,
  python_environment = NULL,
  quarto = NULL,
  input_baseline = NULL,
  interpreter_root = getwd(),
  study = NULL
) {
  if (!is.null(profile)) {
    previous <- .set_envvar(c(PROJR_PROFILE = profile))
    on.exit(.set_envvar(previous), add = TRUE)
  }
  # A fresh replay uses the build's per-engine selection, including one-off
  # overrides. Leave old records without Quarto evidence on the usual path.
  if (length(quarto$profiles) || length(quarto$environment)) {
    variable <- quarto$environment$variable %||% ""
    caller_quarto <- .set_envvar(c(
      QUARTO_PROFILE = if (nzchar(variable)) variable else NA_character_
    ))
    on.exit(.set_envvar(caller_quarto), add = TRUE)
  }
  # Current replay already selected the environment before planning inputs.
  if (!is.null(version)) {
    restore_environment <- .build_env_start(
      quarto = quarto$environment$profiles
    )
    on.exit(restore_environment(), add = TRUE, after = FALSE)
    context <- .set_envvar(c(PROJR_BUILD_VERSION = .version_v_add(version)))
    on.exit(.set_envvar(context), add = TRUE, after = FALSE)
  }
  libraries <- .analysis_library_paths(study)
  if (.is_env_var_true("PROJR_REPRODUCE_ISOLATED")) {
    libs <- strsplit(Sys.getenv("R_LIBS"), .Platform$path.sep, fixed = TRUE)[[
      1L
    ]]
    libraries <- unique(c(libs, .Library))
  }
  projr_yml_check()
  .yml_hooks_check_exist(NULL)
  quarto_profile <- quarto$profiles[["quarto_project"]]
  stages <- .stage_plan(.pipeline_plan("build"), quarto_profile)
  engines <- .build_planned_engines(stages, NULL, "patch", NULL, quarto_profile)
  .build_cpu_check(engines, stages)
  # A recorded empty profile selection also overrides the clone's defaults.
  args <- lapply(quarto$profiles, function(profile) list(profile = profile))
  args <- .build_args_quarto_profile(args, setdiff(names(engines), names(args)))
  .build_docs_check(engines)
  # Resolve project-relative tools in the real checkout after _environment
  # and selection. The private copy deliberately excludes .venv.
  settings <- .interpreter_settings("r")
  if (is.null(version)) {
    .interpreter_check(as.character(getRversion()), settings, "Calling R")
  }
  child_r <- with_dir(interpreter_root, .r_interpreter(settings))
  if (is.null(version)) {
    child_r$library <- study
    .interpreter_check(child_r$version, settings, "Child R")
  }
  restore_session <- .build_user_start(libraries, r = child_r)
  on.exit(restore_session(), add = TRUE, after = FALSE)
  run <- .build_user_state$current
  run$replay <- TRUE
  run$executing <- TRUE
  run$native_inputs <- .build_files_preflight(
    engines,
    stages,
    FALSE,
    args
  )$native_inputs
  if (!is.null(version)) {
    .build_files_check_missing("raw", TRUE)
  }
  sources <- .reproduce_sources(engines, stages, quarto_profile)
  project_files <- Sys.glob(.path_get(c(
    "_quarto*.yml",
    "_quarto*.yaml",
    "_bookdown.yml"
  )))
  if (
    any(names(engines) %in% c("quarto_project", "bookdown")) &&
      any(fs::link_exists(project_files))
  ) {
    stop(
      "Cannot rewrite a linked project configuration during replay.",
      call. = FALSE
    )
  }
  # Clear native Quarto freeze results unless explicitly restored as cache.
  native_cache <- if ("quarto_project" %in% names(engines)) .path_get("_freeze")
  dirs <- .reproduce_check_dirs(sources, native_cache)
  labels <- names(cached)
  .reproduce_cache_check(labels, dirs, "replay configuration")
  cache_paths <- dirs[labels]
  if (!is.null(version)) {
    .python_environment_restore(python_environment)
  }
  python <- with_dir(
    interpreter_root,
    .build_python_check(
      engines,
      stages = stages,
      phases = c("pre", "post-output"),
      require_lock = !is.null(python_environment)
    )
  )
  if (length(python$path)) {
    python$path <- as.character(fs::path_abs(
      python$path,
      start = interpreter_root
    ))
  }
  run$python <- python$path
  run$python_environment <- python$environment
  .interpreter_report_differences(
    interpreter_versions,
    list(r_child = child_r$version, python = python$version)
  )
  for (label in labels) {
    target <- cache_paths[[label]]
    .path_assert_length(file.path(target, .hash_dir_files(cached[[label]])))
    reserved <- .content_cache_protect(target, allow_parent = TRUE)
    .content_cache_check_payload(cached[[label]], reserved)
    .reproduce_clear_dir(target)
    fs::dir_create(dirname(target))
    fs::dir_copy(cached[[label]], target, overwrite = TRUE)
  }
  restore_project <- .build_engines_backup_project(engines)
  on.exit(restore_project(), add = TRUE, after = FALSE)
  .build_pre_hooks_run()
  .reproduce_at_version(version, {
    # Hooks may change the configuration. Check every target before clearing any.
    .files_check_before_clear(stages)
    dirs <- .reproduce_check_dirs(sources, native_cache)
    if (length(labels) && !identical(dirs[labels], cache_paths)) {
      stop("A pre-build hook changed the restored cache paths.", call. = FALSE)
    }
    if (!is.null(input_baseline)) {
      inputs <- .reproduce_compare(input_baseline, raw = TRUE)
    }
    outputs <- setdiff(
      c(
        .yml_dir_get_label_output(NULL),
        .yml_dir_get_label_docs(NULL),
        .yml_dir_get_label_cache(NULL)
      ),
      labels
    )
    clean <- setdiff(c(unname(dirs[outputs]), native_cache), cache_paths)
    .cli_step("Clearing the replay's output and cache directories")
    for (path in clean) {
      .reproduce_clear_dir(path)
    }
    .build_files_clear(.build_files_outputs())
    fs::dir_create(unname(dirs[outputs]))
    .build_include_check_config()
    # Restored directories already include any licenses recorded for this build.
    for (cache in setdiff(.yml_dir_get_label_cache(NULL), labels)) {
      .license_dir_create(cache, staged = FALSE)
    }
    rendered <- .build_run_plan(
      engines,
      stages,
      if (length(stages)) .stage_state("reproduce"),
      .stage_forced(stages, TRUE),
      restore_project,
      version_run_on_list = NULL,
      args_by_engine = args
    )
    # Validate again before collecting files from native renderer output paths.
    dirs <- .reproduce_check_dirs(sources, native_cache)
    products <- .build_copy_docs_targets(rendered)$source
    .reproduce_check_paths(
      products,
      c(dirs[.yml_dir_get_label_raw(NULL)], sources)
    )
    if (dir.exists(projr_path_get_dir("data", create = FALSE))) {
      .reproduce_check_paths(
        .path_get("data"),
        dirs[.yml_dir_get_label_raw(NULL)]
      )
    }
    if (
      file.exists(.dir_get_staging(
        "R",
        "sysdata.rda",
        profile = NULL
      ))
    ) {
      .reproduce_check_paths(
        .path_get("R", "sysdata.rda"),
        dirs[.yml_dir_get_label_raw(NULL)]
      )
    }
    # Runs the post-output hooks. Post hooks follow publication, so a
    # reproduction, which publishes nothing, skips them.
    .build_post_finalise_artefacts("patch", NULL, "pre", rendered)
  })
  if (is.null(input_baseline)) {
    return(invisible(TRUE))
  }
  list(
    inputs = inputs,
    interpreter_versions = list(
      r = as.character(getRversion()),
      r_child = child_r$version,
      python = python$version
    ),
    r_analysis = .build_user_state$current$analysis
  )
}


.reproduce_clear_dir <- function(path) {
  reserved <- .content_cache_protect(path, allow_parent = TRUE)
  if (!dir.exists(path)) {
    return(invisible(NULL))
  }
  if (length(reserved)) {
    entries <- .content_cache_entries(path, reserved)
    if (
      unlink(file.path(path, entries), recursive = TRUE, expand = FALSE) != 0L
    ) {
      stop("Could not clear replay directory: ", path, call. = FALSE)
    }
  } else {
    fs::dir_delete(path)
  }
  invisible(NULL)
}
