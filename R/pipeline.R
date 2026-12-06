# Named pipelines: ordered scripts and hooks under top-level `pipelines`,
# selected by `build.pipeline`, `dev.pipeline` or the `pipeline` argument of
# the build functions (passed to the run as PROJR_PIPELINE).
#
# Inline `scripts` and `hooks` under `build`/`dev` combine with the pipeline.
# Whether they run before or after its entries follows their key position
# relative to `pipeline` in the highest-precedence file that sets `pipeline`.
# A pipeline selected only by argument runs after the inline entries.
# `pipeline: false` or `[]` (or `pipeline = FALSE`) selects no pipeline.

.pipeline_mode <- function(bump_component) {
  if (.is_dev_build(bump_component)) "dev" else "build"
}

# PROJR_PIPELINE value for `pipeline = FALSE`. The argument passes several
# entries comma-separated, so pipeline names cannot hold ":" or ",".
.pipeline_none <- ":none"

# The selected pipeline entries (names or globs), or NULL when none.
.pipeline_selection <- function(mode, yml = .yml_get(NULL)) {
  argument <- Sys.getenv("PROJR_PIPELINE")
  if (identical(argument, .pipeline_none)) {
    return(NULL)
  }
  if (nzchar(argument)) {
    return(strsplit(argument, ",", fixed = TRUE)[[1L]])
  }
  selection <- yml[[mode]][["pipeline"]]
  if (is.null(selection) && mode == "dev") {
    selection <- yml[["build"]][["pipeline"]]
  }
  if (isFALSE(selection) || !length(selection)) NULL else unlist(selection)
}

# Pipeline names for the selected entries: entries in the order given, a glob's
# matches in their order under `pipelines`, each pipeline once.
.pipeline_resolve <- function(
  selection,
  yml = .yml_get(NULL),
  key = "pipeline",
  exact = FALSE
) {
  defined <- names(yml[["pipelines"]])
  names <- unlist(lapply(selection, function(entry) {
    matched <- if (exact) {
      intersect(entry, defined)
    } else {
      defined[grepl(utils::glob2rx(entry), defined)]
    }
    if (!length(matched)) {
      stop(
        key,
        ": ",
        entry,
        " matches no pipeline defined under pipelines.",
        call. = FALSE
      )
    }
    matched
  }))
  unique(names)
}

# The resolved scripts and hooks for a build mode, or NULL without a pipeline.
# `scripts`, the build functions' argument, takes the place of the inline
# scripts and combines with the pipelines in their position.
.pipeline_plan <- function(mode, scripts = NULL) {
  yml <- .yml_get(NULL)
  selection <- .pipeline_selection(mode, yml)
  if (is.null(selection)) {
    return(NULL)
  }
  # New code may add pipelines that match a glob in the original invocation.
  # Replay the recorded names literally, including metacharacters in names.
  recorded <- Sys.getenv("PROJR_REPRODUCE_PIPELINE")
  exact <- nzchar(recorded) && identical(recorded, Sys.getenv("PROJR_PIPELINE"))
  names <- .pipeline_resolve(selection, yml, exact = exact)
  pipelines <- yml[["pipelines"]][names]
  inherit_scripts <- mode == "dev" &&
    !nzchar(Sys.getenv("PROJR_PIPELINE")) &&
    is.null(yml[["dev"]][["pipeline"]])
  inline_scripts <- .scripts_argument(scripts) %||%
    if (mode == "dev") {
      .yml_dev_get_scripts(NULL) %||% .yml_scripts_get(NULL)
    } else {
      .yml_scripts_get(NULL)
    }
  inline_hooks <- if (mode == "dev") {
    .yml_dev_get_hooks(NULL)
  } else {
    .yml_build_get_hooks(NULL)
  }
  nodes <- do.call(c, unname(Map(.pipeline_nodes, names, pipelines)))
  if (inherit_scripts) {
    nodes <- lapply(nodes, function(node) {
      node[c("pre", "post")] <- NULL
      node
    })
  }
  if (length(inline_scripts)) {
    inline <- list(.stage_barrier(":inline", inline_scripts))
    nodes <- if (.pipeline_inline_first("scripts", mode)) {
      c(inline, nodes)
    } else {
      c(nodes, inline)
    }
  }
  scripts <- unlist(lapply(nodes, `[[`, "scripts"), use.names = TRUE)
  hooks_first <- .pipeline_inline_first("hooks", mode)
  hooks <- lapply(stats::setNames(.hook_phases, .hook_phases), function(stage) {
    own <- if (!inherit_scripts) {
      unlist(lapply(pipelines, function(pipeline) {
        .pipeline_hooks_stage(pipeline[["hooks"]], stage)
      }))
    }
    inline <- .pipeline_hooks_stage(inline_hooks, stage)
    # A hook named more than once runs once, at its first position.
    unique(as.character(if (hooks_first) c(inline, own) else c(own, inline)))
  })
  list(
    name = names,
    scripts = scripts %||% character(),
    pre = hooks[["pre"]],
    `post-output` = hooks[["post-output"]],
    post = hooks[["post"]],
    stages = if (any(!vapply(nodes, `[[`, logical(1), "barrier"))) nodes
  )
}

.pipeline_hooks_stage <- function(hooks, stage) {
  .hook_phase_hooks(hooks, stage)
}

# Inline entries run first unless the highest-precedence file that sets
# `pipeline` places `key` after it.
.pipeline_inline_first <- function(key, mode) {
  config <- .config_current()
  layers <- config$layers[c("local", config$profiles, "default")]
  for (block in unique(c(mode, "build"))) {
    for (layer in layers) {
      keys <- names(layer[[block]])
      if ("pipeline" %in% keys) {
        return(!key %in% keys || match(key, keys) < match("pipeline", keys))
      }
    }
  }
  TRUE
}

.pipeline_check_name <- function(selection, yml = .yml_get(NULL)) {
  .assert_chr(selection, TRUE, nm = "pipeline")
  .pipeline_resolve(selection, yml)
  invisible(TRUE)
}

# Validate `pipelines` and the `build.pipeline`/`dev.pipeline` selections.
.yml_pipelines_check <- function(profile) {
  yml <- .yml_get(profile)
  pipelines <- yml[["pipelines"]]
  .yml_check_remote_mapping(pipelines, "pipelines")
  for (name in names(pipelines)) {
    key <- paste0("pipelines.", name)
    if (grepl("[:,]", name)) {
      stop(key, ": pipeline names cannot contain ':' or ','.", call. = FALSE)
    }
    pipeline <- pipelines[[name]]
    .yml_check_remote_mapping(pipeline, key, c("scripts", "hooks", "stages"))
    .pipeline_nodes(name, pipeline)
    hooks <- pipeline[["hooks"]]
    .yml_check_remote_mapping(
      hooks,
      paste0(key, ".hooks"),
      .hook_keys
    )
    for (stage in names(hooks)) {
      .assert_chr(
        unlist(hooks[[stage]]),
        nm = paste0(key, ".hooks.", stage)
      )
    }
  }
  for (mode in c("build", "dev")) {
    selection <- yml[[mode]][["pipeline"]]
    if (isFALSE(selection) || !length(selection)) {
      next
    }
    key <- paste0(mode, ".pipeline")
    selection <- unlist(selection)
    .assert_chr(selection, TRUE, nm = key)
    .pipeline_resolve(selection, yml, key)
  }
  invisible(TRUE)
}

# Report the resolved plan in the console and detailed log.
.pipeline_report <- function(plan) {
  if (is.null(plan)) {
    return(invisible(FALSE))
  }
  scripts <- paste(plan[["scripts"]], collapse = ", ")
  names <- paste(plan[["name"]], collapse = ", ")
  .cli_info(
    "Pipeline {names}: {if (nzchar(scripts)) scripts else 'no scripts'}"
  )
  detail <- paste0(
    "Pipeline hooks: pre [",
    paste(plan[["pre"]], collapse = ", "),
    "], post-output [",
    paste(plan[["post-output"]], collapse = ", "),
    "], post [",
    paste(plan[["post"]], collapse = ", "),
    "]"
  )
  .cli_debug("{detail}")
  invisible(TRUE)
}

# The resolved plan for production build history.
.buildlog_get_pipeline <- function(
  decisions = NULL,
  plan = tryCatch(.pipeline_plan("build"), error = function(e) NULL)
) {
  if (is.null(plan)) {
    return(list(name = character()))
  }
  entry <- list(
    name = plan[["name"]],
    scripts = unname(plan[["scripts"]]),
    hooks = list(
      pre = plan[["pre"]],
      `post-output` = plan[["post-output"]],
      post = plan[["post"]]
    )
  )
  if (length(decisions)) {
    entry$stages <- decisions
  }
  entry
}
