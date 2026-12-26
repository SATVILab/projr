# Bind renderer options to the same engine list for flat and staged builds.
.build_planned_engines <- function(
  stages,
  scripts,
  bump_component,
  profile,
  quarto_profile = NULL,
  inspect_quarto = TRUE
) {
  if (!length(stages)) {
    return(.engines_get(
      .scripts_get(scripts, bump_component, profile),
      quarto_profile,
      inspect_quarto
    ))
  }
  engines <- lapply(stages, `[[`, "engines")
  combined <- do.call(c, engines) %||% list()
  attr(combined, "excluded_documents") <- .stage_excluded_documents(engines)
  combined
}

.stage_excluded_documents <- function(selections) {
  unlist(
    lapply(selections, attr, "excluded_documents", exact = TRUE),
    use.names = FALSE
  )
}

.stage_forced <- function(stages, force_stages) {
  ids <- vapply(
    Filter(function(x) !x$barrier, stages),
    `[[`,
    character(1),
    "id"
  )
  if (is.logical(force_stages)) {
    .assert_flag(force_stages, TRUE)
    return(if (force_stages) ids else character())
  }
  .assert_chr(force_stages, TRUE, nm = "force_stages")
  unknown <- setdiff(force_stages, ids)
  if (length(unknown)) {
    stop(
      "Unknown selected stage in force_stages: ",
      paste(unknown, collapse = ", "),
      call. = FALSE
    )
  }
  force_stages
}

.build_run_plan <- function(
  engines,
  stages,
  state,
  forced,
  restore_project,
  version_run_on_list,
  args_by_engine = list(),
  clear_output = "never"
) {
  override <- function(engines) {
    .build_engines_override_project(
      engines,
      restore_project,
      args_by_engine[["quarto_project"]][["profile"]]
    )
  }
  if (!length(stages)) {
    return(.build_engines(
      engines,
      version_run_on_list,
      args_by_engine,
      override = override
    ))
  }

  # One collector for repeated standalone renders across stages. Project
  # configuration stays in effect through post-build hooks, as on a flat build.
  collected <- new.env(parent = emptyenv())
  rendered <- list()
  outputs <- unlist(lapply(stages, `[[`, "output_files"), use.names = FALSE)
  directories <- unlist(lapply(stages, `[[`, "outputs"), use.names = FALSE)
  run_stage <- function(stage, run = NULL) {
    context <- list(
      profile = .profile_get(),
      options = args_by_engine[intersect(
        names(stage$engines),
        names(args_by_engine)
      )],
      directories = .yml_dir_get(NULL)[union(stage$inputs, stage$outputs)]
    )
    context$parallel_branch <- stage$parallel_branch
    if (
      !is.null(stage$parallel_group) ||
        any(nzchar(.parallel_groups(stage$engines)))
    ) {
      context$parallel_workers <- .parallel_settings()
    }
    .stage_run(
      stage,
      state,
      run,
      context = context,
      force = stage$id %in% forced,
      clear_output = clear_output
    )
  }
  groups <- .pipeline_groups(stages)
  writes <- unique(groups[
    lengths(lapply(stages, `[[`, "writes")) > 0L & nzchar(groups)
  ])
  check_owners <- function() {
    for (group in writes) {
      .parallel_pipeline_writes(stages[groups == group])
    }
    # Different patterns can begin matching the same file after a producer runs.
    if (length(outputs) && length(outputs) + length(directories) > 1L) {
      .stage_check_owners(
        paste0("files-", outputs),
        .yml_files_get(),
        .stage_directory_paths(directories)
      )
    }
  }
  for (index in seq_along(stages)) {
    group <- groups[[index]]
    if (nzchar(group)) {
      members <- which(groups == group)
      if (index == members[[1L]]) {
        check_owners()
        result <- .parallel_run(
          engines = NULL,
          workers = .parallel_settings(),
          args_by_engine = args_by_engine,
          collected = collected,
          stages = stages[members],
          run_stage = run_stage,
          check_owners = check_owners
        )
        check_owners()
        rendered <- c(rendered, result)
      }
      next
    }
    stage <- stages[[index]]
    run <- function() {
      for (path in stage$pre) {
        .hook_run(path, "pre-stage")
      }
      result <- .build_engines(
        stage$engines,
        version_run_on_list,
        args_by_engine,
        collected,
        override
      )
      for (path in stage$post) {
        .hook_run(path, "post-stage")
      }
      result
    }
    result <- run_stage(stage, run)
    check_owners()
    rendered <- c(rendered, result)
  }
  # Workers finish in varying order. Keep the build record in plan order.
  ids <- vapply(stages, `[[`, character(1), "id")
  state$decisions <- state$decisions[intersect(ids, names(state$decisions))]
  rendered
}
