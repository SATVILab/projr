# Hook phases in the order a build runs them. `post-output` runs after
# outputs are collected and before they are hashed, so its changes are part
# of the build; `post` runs once the build is complete and published.
# `both` adds a hook to `pre` and `post`.
.hook_phases <- c("pre", "post-output", "post")
.hook_keys <- c(.hook_phases, "both")

.hook_phase_hooks <- function(hooks, stage) {
  c(
    as.character(unlist(hooks[[stage]])),
    if (stage %in% c("pre", "post")) as.character(unlist(hooks[["both"]]))
  )
}

.build_hooks_run <- function(stage, is_dev_build = FALSE) {
  for (path in .build_hooks_paths(stage, is_dev_build)) {
    .hook_run(path, stage)
  }
  invisible(TRUE)
}

# The hooks a build runs in one stage, in order.
.build_hooks_paths <- function(stage, is_dev_build = FALSE) {
  plan <- .pipeline_plan(if (is_dev_build) "dev" else "build")
  paths <- if (!is.null(plan)) {
    plan[[stage]]
  } else {
    hooks <- if (is_dev_build) {
      .yml_dev_get_hooks(NULL)
    } else {
      .yml_hooks_get(NULL)
    }
    .hook_phase_hooks(hooks, stage)
  }
  unique(.scripts_expand_dir_ref(as.character(paths)))
}

.build_uses_python <- function(
  engines,
  is_dev_build,
  stages,
  phases = .hook_phases
) {
  paths <- c(
    as.character(unlist(engines[names(engines) == "python"])),
    unlist(
      lapply(stages, \(stage) c(stage$pre, stage$post)),
      use.names = FALSE
    ),
    unlist(lapply(phases, .build_hooks_paths, is_dev_build))
  )
  any(.script_is_python(paths))
}

# Check Python for selected scripts and hooks or an explicitly configured range.
.build_python_check <- function(
  engines,
  is_dev_build = FALSE,
  stages = NULL,
  phases = .hook_phases,
  require_lock = FALSE,
  prepare = FALSE
) {
  settings <- .interpreter_settings("python")
  environment <- .python_environment_settings()
  if (
    .build_uses_python(engines, is_dev_build, stages, phases) ||
      !is.null(settings$version) ||
      !is.null(environment)
  ) {
    python <- if (is.null(environment)) {
      .python_select(settings)
    } else {
      .python_environment_paths(environment)
      .python_environment_interpreter()
    }
    version <- .python_version(python)
    if (is.null(version)) {
      stop(
        "Could not determine the Python version at '",
        python,
        "'.",
        call. = FALSE
      )
    }
    .interpreter_check(version, settings, "Python")
    if (
      prepare && identical(environment$manager, "uv") && is.null(.uv_find())
    ) {
      .python_environment_lock(environment)
      return(list(
        path = python,
        version = version,
        environment = environment,
        check_uv = TRUE
      ))
    }
    if (!is.null(environment)) {
      .python_environment_check(
        environment,
        python,
        require_lock || (!is_dev_build && environment$snapshot == "never")
      )
    }
    list(path = python, version = version, environment = environment)
  }
}

.build_post_hooks_run <- function(is_dev_build = FALSE) {
  .build_hooks_run("post", is_dev_build)
}

.build_post_output_hooks_run <- function(is_dev_build = FALSE) {
  .build_hooks_run("post-output", is_dev_build)
}

.build_pre_hooks_run <- function(is_dev_build = FALSE) {
  .build_hooks_run("pre", is_dev_build)
}

.hook_run <- function(path, stage = NULL) {
  if (!file.exists(path)) {
    stop(paste0("Hook '", path, "' does not exist."))
  }
  label <- if (is.null(stage)) {
    "hook"
  } else if (stage == "post-output") {
    "post-output hook"
  } else {
    paste0(stage, "-build hook")
  }
  .cli_step("Running {label} {path}")
  if (.script_is_python(path)) {
    return(.python_run(path))
  }
  .build_source(path, label)
}
