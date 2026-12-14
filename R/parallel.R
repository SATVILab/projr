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

# Branches have the same boundaries whether scheduled serially or concurrently.
.parallel_run <- function(engines, workers, args_by_engine = list()) {
  scripts <- as.character(unlist(engines, use.names = FALSE))
  engine_names <- names(engines)
  root <- as.character(.path_get())
  labels <- as.character(fs::path_rel(scripts, start = root))
  python <- if ("python" %in% engine_names) .python_get()
  if ("rmd" %in% engine_names) {
    .dep_install("rmarkdown")
  }
  if ("quarto_document" %in% engine_names) {
    .build_quarto_require()
  }

  context <- .build_user_context()
  context$env["PROJR_PARALLEL_WORKER"] <- "true"
  shared <- identical(.r_child()$session, "shared")
  branches <- vapply(engines, attr, character(1), "parallel_branch")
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
    for (error in errors) {
      if (inherits(error, "error")) stop(error)
    }
  }))

  pending <- seq_along(scripts)
  while (length(pending) || length(active)) {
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
        if (session$shared && branch %in% branches[pending]) {
          idle[[branch]] <- session
        } else {
          .analysis_close(session)
        }
        active[[key]] <- NULL
      }
      next
    }
    # The first waiting script of each unoccupied branch is ready to start.
    busy <- branches[as.integer(names(active))]
    ready <- pending[
      !branches[pending] %in% busy & !duplicated(branches[pending])
    ]
    if (length(ready) && length(active) < workers) {
      i <- ready[[1L]]
      branch <- branches[[i]]
      engine <- engine_names[[i]]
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
        r = .build_source(path, launch = launch),
        rmd = .build_rmd_render(path, args, TRUE, launch),
        quarto_document = .build_quarto_render(
          .build_qmd_args(path, args),
          launch
        ),
        python = {
          env <- context$env
          if (!is.null(idle[[branch]])) {
            previous <- idle[[branch]]
            .analysis_submit(
              function() Sys.getenv(),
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
            env <- .analysis_collect(previous)
          }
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
      pending <- pending[pending != i]
    } else {
      active[[1L]]$process$wait(timeout = 25L)
    }
  }
  results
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
