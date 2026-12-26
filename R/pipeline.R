# A step list is one selection. Lifecycle hooks are independent of its position
# in the YAML mapping. Only the outer list may refer to named pipelines.
.pipeline_mode <- function(bump_component) {
  if (missing(bump_component) || .build_get_output_run(bump_component)) {
    "build"
  } else {
    "dev"
  }
}

.steps_pipeline <- function(entry) {
  if (!is.list(entry)) {
    return(FALSE)
  }
  branches <- entry[["parallel"]]
  if (
    identical(names(entry), "parallel") && is.list(branches) && length(branches)
  ) {
    refs <- vapply(
      branches,
      function(branch) {
        is.list(branch) && identical(names(branch), "pipeline")
      },
      logical(1)
    )
    if (any(refs) && (!all(refs) || !is.null(names(branches)))) {
      stop(
        "Use a sequence of pipeline entries in a parallel pipeline group.",
        call. = FALSE
      )
    }
    return(all(refs))
  }
  identical(names(entry), "pipeline")
}

.steps_pipeline_names <- function(entry, yml, key, exact = FALSE) {
  branches <- entry[["parallel"]] %||% list(entry)
  unique(unlist(
    lapply(branches, function(branch) {
      .pipeline_resolve(branch[["pipeline"]], yml, key, exact)
    }),
    use.names = FALSE
  ))
}

.steps_inline <- function(steps, key) {
  if (is.list(steps) && is.null(names(steps))) {
    steps <- Filter(Negate(.steps_pipeline), steps)
  }
  .yml_scripts_normalize(steps, key)
}

.steps_selection <- function(mode, steps = NULL, yml = .yml_get(NULL)) {
  steps <- steps %||% .config_current(required = FALSE)$steps[[mode]]
  if (!is.null(steps)) {
    return(steps)
  }
  replay <- Sys.getenv("PROJR_REPRODUCE_PIPELINE")
  if (mode == "build" && nzchar(replay)) {
    return(jsonlite::fromJSON(
      replay,
      simplifyDataFrame = FALSE,
      simplifyMatrix = FALSE
    ))
  }
  yml[[mode]][["steps"]] %||% yml[["build"]][["steps"]]
}

.pipeline_resolve <- function(
  selection,
  yml = .yml_get(NULL),
  key = "pipeline",
  exact = FALSE
) {
  if (is.list(selection) && is.null(names(selection))) {
    selection <- unlist(selection, use.names = FALSE)
  }
  .assert_chr(selection, TRUE, nm = key)
  defined <- names(yml[["pipelines"]])
  matches <- lapply(selection, function(entry) {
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
  })
  unique(unlist(matches, use.names = FALSE))
}

.pipeline_plan <- function(mode, steps = NULL) {
  yml <- .yml_get(NULL)
  override <- steps %||% .config_current(required = FALSE)$steps[[mode]]
  steps <- .steps_selection(mode, override, yml)
  if (!is.list(steps)) {
    return(NULL)
  }
  refs <- which(vapply(steps, .steps_pipeline, logical(1)))
  if (!length(refs)) {
    return(NULL)
  }
  key <- paste0(mode, ".steps")
  inline <- trimws(.steps_inline(steps, key))
  exclusions <- inline[startsWith(inline, "!")]
  inherited <- mode == "dev" && is.null(override) && is.null(yml$dev[["steps"]])
  replay <- mode == "build" && nzchar(Sys.getenv("PROJR_REPRODUCE_PIPELINE"))
  selected <- character()
  nodes <- list()
  recorded <- list()
  start <- 1L
  segment <- 0L
  for (i in c(refs, length(steps) + 1L)) {
    if (i > start) {
      chunk <- steps[start:(i - 1L)]
      recorded <- c(recorded, chunk)
      entries <- trimws(.yml_scripts_normalize(chunk, paste0(key, ":", start)))
      included <- entries[!startsWith(entries, "!")]
      # An exclusion beside a pipeline never triggers automatic discovery.
      if (length(included)) {
        segment <- segment + 1L
        id <- if (segment == 1L) ":inline" else paste0(":inline", segment)
        nodes[[length(nodes) + 1L]] <- .stage_barrier(
          id,
          c(included, exclusions)
        )
      }
    }
    if (i > length(steps)) {
      break
    }
    entry <- steps[[i]]
    matches <- setdiff(.steps_pipeline_names(entry, yml, key, replay), selected)
    selected <- c(selected, matches)
    resolved <- lapply(matches, function(name) list(pipeline = name))
    parallel <- !is.null(entry[["parallel"]])
    if (parallel && length(matches)) {
      resolved <- list(list(parallel = resolved))
    }
    recorded <- c(recorded, resolved)
    for (name in matches) {
      branch <- .pipeline_nodes(name, yml$pipelines[[name]])
      if (parallel) {
        branch <- lapply(branch, function(node) {
          node$parallel_group <- paste(key, i, sep = ":")
          node$parallel_branch <- name
          if (node$barrier) {
            # Nested script groups can declare writes even in an unstaged pipeline.
            node$writes <- .pipeline_writes(yml$pipelines[[name]]$steps)
          }
          node
        })
      }
      nodes <- c(nodes, branch)
    }
    start <- i + 1L
  }
  if (inherited) {
    nodes <- lapply(nodes, function(node) {
      node[c("pre", "post")] <- NULL
      node
    })
  }
  pipelines <- if (!inherited) yml[["pipelines"]][selected]
  hooks <- lapply(stats::setNames(.hook_phases, .hook_phases), function(phase) {
    outer <- .hook_phase_hooks(yml[[mode]][["hooks"]], phase)
    own <- unlist(
      lapply(pipelines, function(pipeline) {
        .hook_phase_hooks(pipeline[["hooks"]], phase)
      }),
      use.names = FALSE
    )
    unique(as.character(c(outer, own)))
  })
  list(
    name = selected,
    scripts = unlist(lapply(nodes, `[[`, "scripts"), use.names = TRUE) %||%
      character(),
    steps = recorded,
    pre = hooks[["pre"]],
    `post-output` = hooks[["post-output"]],
    post = hooks[["post"]],
    stages = nodes
  )
}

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
    .yml_check_remote_mapping(pipeline, key, c("steps", "hooks", "stages"))
    .pipeline_nodes(name, pipeline)
    .hooks_check_phases(pipeline[["hooks"]], paste0(key, ".hooks"))
  }
  for (mode in c("build", "dev")) {
    entries <- yml[[mode]][["steps"]]
    for (entry in Filter(.steps_pipeline, entries)) {
      .steps_pipeline_names(entry, yml, paste0(mode, ".steps"))
    }
  }
  invisible(TRUE)
}

.pipeline_writes <- function(steps) {
  groups <- lapply(Filter(is.list, steps), `[[`, "parallel")
  branches <- Filter(is.list, unlist(groups, recursive = FALSE))
  unique(unlist(lapply(branches, `[[`, "writes"), use.names = FALSE))
}

.pipeline_groups <- function(nodes) {
  vapply(nodes, function(node) node$parallel_group %||% "", character(1))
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
    return(list(name = character(), steps = .steps_selection("build")))
  }
  entry <- list(
    name = plan[["name"]],
    steps = plan[["steps"]],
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
