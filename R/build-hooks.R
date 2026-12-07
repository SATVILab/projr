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
  if (!is.null(plan)) {
    return(unique(.scripts_expand_dir_ref(as.character(plan[[stage]]))))
  }
  # For dev builds, use dev.hooks and ignore build.hooks
  # For production builds, use build.hooks and ignore dev.hooks
  if (is_dev_build) {
    return(unique(.scripts_expand_dir_ref(
      .hook_phase_hooks(.yml_dev_get_hooks(NULL), stage)
    )))
  }

  # Production builds: use build.hooks
  # Try new hooks configuration first (build.hooks.pre, build.hooks.post, build.hooks.both)
  hooks_list <- .yml_hooks_get_stage(stage, NULL)
  if (length(hooks_list) > 0) {
    return(unique(.scripts_expand_dir_ref(as.character(hooks_list))))
  }

  # Fall back to old structure with stage attribute for backward compatibility
  yml_hooks <- .yml_hooks_get(NULL)
  if (!.is_len_0(yml_hooks)) {
    yml_hooks <- Filter(
      function(x) is.list(x) && !is.null(x[["stage"]]),
      yml_hooks
    )
    return(unique(.scripts_expand_dir_ref(
      .build_hooks_paths_title(yml_hooks, stage)
    )))
  }

  # Fall back to old script configuration for backward compatibility
  yml_script <- .yml_script_get(NULL)
  if (!.is_len_0(yml_script)) {
    return(unique(.scripts_expand_dir_ref(
      .build_hooks_paths_title(yml_script, stage)
    )))
  }
  character()
}

.build_hooks_paths_title <- function(x, stage) {
  paths <- lapply(x, function(hook) {
    if (.is_opt(hook[["stage"]], stage)) as.character(hook[["path"]])
  })
  as.character(unlist(paths, use.names = FALSE))
}

# Check Python for selected scripts and hooks or an explicitly configured range.
.build_python_check <- function(
  engines,
  is_dev_build = FALSE,
  stages = NULL,
  phases = .hook_phases,
  require_lock = FALSE
) {
  paths <- c(
    as.character(unlist(engines[names(engines) == "python"])),
    unlist(
      lapply(stages, \(stage) c(stage$pre, stage$post)),
      use.names = FALSE
    ),
    unlist(lapply(phases, .build_hooks_paths, is_dev_build))
  )
  settings <- .interpreter_settings("python")
  environment <- .python_environment_settings()
  if (
    any(.script_is_python(paths)) ||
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

.build_hooks_run_title <- function(x, stage) {
  if (!.is_opt(x[["stage"]], stage)) {
    return(invisible(FALSE))
  }
  for (i in seq_along(x[["path"]])) {
    .hook_run(x[["path"]][i], stage)
  }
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
  .build_source(path)
}
