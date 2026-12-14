.parallel_groups <- function(engines) {
  vapply(
    engines,
    function(step) attr(step, "parallel_group", exact = TRUE) %||% "",
    character(1)
  )
}

.parallel_settings <- function(profile = NULL) {
  config <- .yml_get(profile)[["settings"]][["parallel"]]
  .yml_check_remote_mapping(
    config,
    "settings.parallel",
    c("enabled", "workers")
  )
  enabled <- config[["enabled"]] %||% FALSE
  workers <- config[["workers"]] %||% 2L
  .assert_flag(enabled, nm = "settings.parallel.enabled")
  .assert_count(
    workers,
    minimum = 1L,
    required = TRUE,
    nm = "settings.parallel.workers"
  )
  if (enabled && !.is_env_var_true("PROJR_PARALLEL_WORKER")) {
    as.integer(workers)
  } else {
    1L
  }
}

# Use one name per branch so ordinary path selection, globs and exclusions
# retain their existing ordering and duplicate rules.
.parallel_entries <- function(branches, group, stage_outputs = NULL) {
  if (!length(branches) || !is.null(names(branches))) {
    stop(
      group,
      ": parallel requires a non-empty sequence of branches.",
      call. = FALSE
    )
  }
  writes <- character()
  scripts <- vector("list", length(branches))
  for (i in seq_along(branches)) {
    branch <- branches[[i]]
    id <- paste(group, i, sep = ":")
    if (!is.null(names(branch))) {
      .yml_check_remote_mapping(branch, id, c("steps", "writes"))
      labels <- branch[["writes"]]
      paths <- .parallel_write_paths(labels, id)
      extra <- setdiff(labels, stage_outputs)
      if (!is.null(stage_outputs) && length(extra)) {
        stop(
          id,
          " declares writes outside its stage outputs: ",
          paste(extra, collapse = ", "),
          ".",
          call. = FALSE
        )
      }
      for (path in paths) {
        if (
          any(
            fs::path_has_parent(path, writes) |
              fs::path_has_parent(writes, path)
          )
        ) {
          stop(
            "Overlapping exclusive writes in parallel group ",
            group,
            ": ",
            path,
            ".",
            call. = FALSE
          )
        }
      }
      writes <- union(writes, paths)
      branch <- branch[["steps"]]
    }
    if (
      !is.character(branch) ||
        !length(branch) ||
        anyNA(branch) ||
        any(!nzchar(trimws(branch)) | startsWith(trimws(branch), "!"))
    ) {
      stop(
        id,
        ": each parallel branch must contain script paths or globs.",
        call. = FALSE
      )
    }
    scripts[[i]] <- stats::setNames(branch, rep(id, length(branch)))
  }
  unlist(scripts, use.names = TRUE)
}

.parallel_write_paths <- function(labels, id) {
  if (!length(labels)) {
    return(character())
  }
  declared <- names(.yml_dir_get(NULL))
  eligible <- declared[
    .yml_dir_label_class_detect_output(declared) |
      .yml_dir_label_class_detect_cache(declared)
  ]
  if (
    !is.character(labels) ||
      !is.null(names(labels)) ||
      anyNA(labels) ||
      !all(labels %in% eligible)
  ) {
    stop(
      id,
      ".writes must list declared output or cache directory labels.",
      call. = FALSE
    )
  }
  paths <- character()
  for (label in unique(labels)) {
    for (staged in c(FALSE, TRUE)) {
      path <- projr_path_get_dir(
        label,
        staged = staged,
        format = "absolute",
        create = FALSE
      )
      paths <- c(paths, .path_resolve_links(path))
    }
  }
  unique(paths)
}

# Put stage boundaries in the queue so the parent checks inputs only once
# earlier work in that pipeline has completed. Hooks use the branch session.
.parallel_stage_steps <- function(stage) {
  if (stage$barrier) {
    return(stage$engines)
  }
  hooks <- function(phase) {
    paths <- stage[[phase]]
    if (!length(paths)) {
      return(list())
    }
    types <- ifelse(.script_is_python(paths), "python", "r")
    stats::setNames(
      lapply(paths, function(path) {
        structure(path, hook = paste0(phase, "-stage-build hook"))
      }),
      types
    )
  }
  c(
    list(begin = .path_get()),
    hooks("pre"),
    stage$engines,
    hooks("post"),
    list(finish = .path_get())
  )
}

# Start one waiting step per branch, and only at the first unfinished
# position in each pipeline. A nested script group shares one position.
.parallel_ready <- function(pending, active, pipelines, groups, branches) {
  remaining <- sort(c(active, pending))
  first <- remaining[match(pipelines[pending], pipelines[remaining])]
  ready <- pending[
    pending == first |
      (nzchar(groups[pending]) & groups[pending] == groups[first])
  ]
  ready <- ready[
    !branches[ready] %in% branches[active] & !duplicated(branches[ready])
  ]
  # Give sibling pipelines a turn before filling every slot with a nested group.
  free <- ready[!pipelines[ready] %in% pipelines[active]]
  if (length(free)) free else ready
}

.parallel_context <- function(previous, context) {
  if (is.null(previous)) {
    return(context)
  }
  .analysis_submit(
    function() list(env = Sys.getenv(), libraries = .libPaths()),
    list(),
    NULL,
    NULL,
    previous,
    TRUE,
    context
  )
  while (!.analysis_ready(previous)) {
    previous$process$wait(25L)
  }
  result <- .analysis_collect(previous)
  result$changes <- .analysis_changes(Sys.getenv(), result$env)
  result
}

# Branches have the same boundaries whether scheduled serially or concurrently.
.parallel_run <- function(
  engines,
  workers,
  args_by_engine = list(),
  collected,
  stages = NULL,
  run_stage = NULL,
  check_owners = NULL
) {
  if (length(stages)) {
    steps <- lapply(stages, .parallel_stage_steps)
    engines <- do.call(c, steps)
    stage_index <- rep(seq_along(stages), lengths(steps))
    pipelines <- vapply(stages, `[[`, character(1), "parallel_branch")[
      stage_index
    ]
  } else {
    pipelines <- rep("", length(engines))
  }
  if (!length(engines)) {
    return(list())
  }
  groups <- .parallel_groups(engines)
  branches <- pipelines
  nested <- nzchar(groups)
  branches[nested] <- vapply(
    engines[nested],
    attr,
    character(1),
    "parallel_branch"
  )
  if (length(stages) && any(nested)) {
    # A pipeline or stage name may itself contain dots from another YAML path.
    groups[nested] <- paste(pipelines[nested], groups[nested], sep = ":")
    branches[nested] <- paste(pipelines[nested], branches[nested], sep = ":")
  }
  hooks <- vapply(engines, function(x) attr(x, "hook") %||% "", character(1))
  keep <- !nzchar(hooks) & !names(engines) %in% c("begin", "finish")
  finishing <- list()
  contexts <- list()
  scripts <- as.character(unlist(engines, use.names = FALSE))
  engine_names <- names(engines)
  root <- as.character(.path_get())
  labels <- as.character(fs::path_rel(scripts, start = root))
  python <- if ("python" %in% engine_names) .python_get()
  if ("rmd" %in% engine_names && !.analysis_separate()) {
    .dep_install("rmarkdown")
  }
  if ("quarto_document" %in% engine_names) {
    .build_quarto_require()
  }

  outer <- .build_user_context()
  outer$env["PROJR_PARALLEL_WORKER"] <- "true"
  shared <- identical(.r_child()$session, "shared")
  folder <- tempfile("projr-workers-")
  dir.create(folder, mode = "0700")
  logs <- file.path(folder, seq_along(scripts))
  results <- vector("list", length(scripts))
  active <- list()
  idle <- list()
  on.exit(suspendInterrupts({
    errors <- lapply(c(active, idle), function(session) {
      tryCatch(.analysis_close(session), error = identity)
    })
    unlink(folder, recursive = TRUE)
    for (id in names(finishing)) {
      .log_build_append(paste("Stage", id, "did not complete."), "error")
    }
    for (error in errors) {
      if (inherits(error, "error")) stop(error)
    }
  }))

  pending <- seq_along(scripts)
  while (length(pending) || length(active)) {
    # Python and nested workers inherit the shared R process's cleanup
    # marker. Keep that process alive until all inheriting steps finish.
    unfinished <- c(pending, as.integer(names(active)))
    for (branch in setdiff(
      names(idle),
      c(branches[unfinished], pipelines[unfinished])
    )) {
      .analysis_close(idle[[branch]])
      idle[[branch]] <- NULL
    }
    done <- names(active)[vapply(active, .analysis_ready, logical(1))]
    if (length(done)) {
      for (key in done) {
        i <- as.integer(key)
        session <- active[[key]]
        engine <- engine_names[[i]]
        branch <- branches[[i]]
        if (engine == "python") {
          .parallel_print(paste0(logs[[i]], ".out"), labels[[i]], stdout())
          detail <- .parallel_print(
            paste0(logs[[i]], ".err"),
            labels[[i]],
            stderr()
          )
          status <- session$process$get_exit_status()
          if (!identical(status, 0L)) {
            stop(
              "Parallel script '",
              labels[[i]],
              "' failed with exit status ",
              status,
              if (length(detail)) paste0(":\n", paste(detail, collapse = "\n")),
              .python_missing_help(detail),
              call. = FALSE
            )
          }
        } else {
          output <- tryCatch(
            .analysis_collect(session, labels[[i]]),
            error = function(e) {
              kind <- if (engine == "r") "script" else "document"
              stop(
                "Parallel ",
                kind,
                " '",
                labels[[i]],
                "' failed: ",
                conditionMessage(e),
                call. = FALSE
              )
            }
          )
          if (engine == "rmd") {
            results[[i]] <- unique(output)
          } else if (engine == "quarto_document") {
            results[[i]] <- .build_copy_docs_quarto_paths_get(
              .build_frontmatter_get(scripts[[i]]),
              scripts[[i]],
              args_by_engine[["quarto_document"]] %||% list()
            )
          }
        }
        if (session$shared) {
          idle[[branch]] <- session
        } else {
          .analysis_close(session)
        }
        active[[key]] <- NULL
      }
      next
    }
    ready <- .parallel_ready(
      pending,
      as.integer(names(active)),
      pipelines,
      groups,
      branches
    )
    if (length(ready) && length(active) < workers) {
      i <- ready[[1L]]
      pending <- pending[pending != i]
      branch <- branches[[i]]
      engine <- engine_names[[i]]
      if (engine %in% c("begin", "finish")) {
        stage <- stages[[stage_index[[i]]]]
        if (engine == "begin") {
          finish <- run_stage(stage)
          if (is.null(finish)) {
            keep[stage_index == stage_index[[i]]] <- FALSE
            pending <- pending[stage_index[pending] != stage_index[[i]]]
          } else {
            finishing[[stage$id]] <- finish
          }
        } else {
          finishing[[stage$id]]()
          finishing[[stage$id]] <- NULL
          check_owners()
        }
        next
      }
      context <- outer
      if (nested[[i]] && length(stages)) {
        group <- groups[[i]]
        if (is.null(contexts[[group]])) {
          contexts[[group]] <- .parallel_context(idle[[pipelines[[i]]]], outer)
        }
        context <- contexts[[group]]
      }
      path <- scripts[[i]]
      launch <- function(fun, args, step = NULL, cleanup = NULL) {
        if (!is.null(step)) {
          step$branch <- branch
        }
        session <- .analysis_submit(
          fun,
          args,
          step,
          cleanup,
          idle[[branch]],
          shared,
          context
        )
        idle[[branch]] <<- NULL
        session
      }
      args <- args_by_engine[[engine]] %||% list()
      .cli_step("Starting {labels[[i]]}")
      active[[as.character(i)]] <- switch(
        engine,
        r = .build_source(
          path,
          if (nzchar(hooks[[i]])) hooks[[i]] else "script",
          launch
        ),
        rmd = .build_rmd_render(path, args, TRUE, launch),
        quarto_document = .build_quarto_render(
          .build_qmd_args(path, args),
          launch
        ),
        python = {
          env <- .parallel_context(idle[[branch]], context)$env
          child <- processx::process$new(
            python,
            path,
            wd = root,
            env = env,
            stdout = paste0(logs[[i]], ".out"),
            stderr = paste0(logs[[i]], ".err"),
            cleanup_tree = TRUE,
            supervise = TRUE
          )
          list(process = child, shared = FALSE)
        }
      )
    } else {
      active[[1L]]$process$wait(timeout = 25L)
    }
  }
  docs <- .build_docs_labels(engines)
  for (i in which(engine_names %in% .standalone_document_engines())) {
    script <- engines[[i]]
    engines[[i]] <- setdiff(results[[i]], collected[[script]])
    attr(engines[[i]], "docs") <- docs[[i]]
    collected[[script]] <- union(collected[[script]], results[[i]])
    names(engines)[[i]] <- "document_output"
  }
  engines[keep]
}

# Some ordinary subprocesses replace their inherited environment. Freeze the
# live tree from the parent down before killing, so those children cannot fork
# or be reparented while we collect them. Processx also finds orphaned
# descendants that still carry its ownership marker.
.parallel_stop <- function(child) {
  handles <- list()
  on.exit({
    tryCatch(
      if (length(handles)) ps::ps_kill(handles, grace = 0L),
      finally = tryCatch(
        child$kill_tree(),
        error = function(e) child$kill(),
        finally = {
          child$wait()
          # The Windows batch wait can pass an invalid handle to the OS
          # when some processes have already exited. Join each one separately.
          for (handle in handles) {
            ps::ps_wait(handle)
          }
        }
      )
    )
  })
  if (!child$is_alive()) {
    return(invisible(NULL))
  }
  pending <- list(child$as_ps_handle())
  while (length(pending)) {
    handle <- pending[[1L]]
    pending <- pending[-1L]
    handles <- c(handles, list(handle))
    children <- tryCatch(
      {
        ps::ps_suspend(handle)
        ps::ps_children(handle)
      },
      no_such_process = function(e) list(),
      zombie_process = function(e) list()
    )
    pending <- c(pending, children)
  }
  invisible(NULL)
}

# File-backed output keeps busy workers from blocking each other on full pipes.
.parallel_print <- function(path, label, stream, offset = 0) {
  con <- file(path, "rb")
  on.exit(close(con))
  if (offset) {
    seek(con, offset)
  }
  tail <- character()
  repeat {
    lines <- readLines(con, n = 256L, warn = FALSE)
    if (!length(lines)) {
      break
    }
    if (!is.null(label)) {
      lines <- paste0("[", label, "] ", lines)
    }
    cat(lines, sep = "\n", file = stream)
    tail <- utils::tail(c(tail, lines), 12L)
  }
  tail
}
