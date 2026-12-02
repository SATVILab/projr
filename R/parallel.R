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
      .yml_check_remote_mapping(branch, id, c("scripts", "writes"))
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
      branch <- branch[["scripts"]]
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
    for (safe in c(FALSE, TRUE)) {
      path <- projr_path_get_dir(
        label,
        safe = safe,
        format = "absolute",
        create = FALSE
      )
      paths <- c(paths, .path_resolve_links(path))
    }
  }
  unique(paths)
}

# R and Python both run from the checkout in the parent's build environment.
# Replay can use a different R library from the orchestration process.
.parallel_run <- function(engines, workers) {
  scripts <- as.character(unlist(engines, use.names = FALSE))
  root <- as.character(.path_get())
  labels <- as.character(fs::path_rel(scripts, start = root))
  python <- if ("python" %in% names(engines)) .python_get()
  session <- getOption("projr.reproduce.session")
  libraries <- if (is.null(session)) {
    .libPaths()
  } else {
    session$run(function() .libPaths())
  }
  rscript <- file.path(
    R.home("bin"),
    if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript"
  )
  source_script <- paste(
    "args <- commandArgs(TRUE)",
    ".libPaths(args[-1L], include.site = FALSE)",
    "source(args[[1L]], local = new.env(parent = .GlobalEnv))",
    sep = "; "
  )
  folder <- tempfile("projr-workers-")
  dir.create(folder)
  logs <- file.path(folder, seq_along(scripts))
  active <- list()
  on.exit(suspendInterrupts({
    errors <- lapply(active, function(child) {
      tryCatch(.parallel_stop(child), error = identity)
    })
    unlink(folder, recursive = TRUE)
    for (error in errors) {
      if (inherits(error, "error")) stop(error)
    }
  }))
  branches <- vapply(engines, attr, character(1), "parallel_branch")
  pending <- seq_along(scripts)
  while (length(pending) || length(active)) {
    done <- names(active)[
      !vapply(active, function(child) child$is_alive(), logical(1))
    ]
    if (length(done)) {
      # Check all observed failures before lengthy successful output, then
      # poll again before launching anything after that output has printed.
      failed <- vapply(
        active[done],
        function(child) !identical(child$get_exit_status(), 0L),
        logical(1)
      )
      done <- c(done[failed], done[!failed])
      for (key in done) {
        i <- as.integer(key)
        .parallel_print(paste0(logs[[i]], ".out"), labels[[i]], stdout())
        detail <- .parallel_print(
          paste0(logs[[i]], ".err"),
          labels[[i]],
          stderr()
        )
        status <- active[[key]]$get_exit_status()
        if (!identical(status, 0L)) {
          stop(
            "Parallel script '",
            labels[[i]],
            "' failed with exit status ",
            status,
            if (length(detail)) paste0(":\n", paste(detail, collapse = "\n")),
            call. = FALSE
          )
        }
        # A script can exit after spawning a child. Reap the whole process
        # tree before freeing its slot or allowing its successor to start.
        active[[key]]$kill_tree()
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
      is_r <- names(engines)[[i]] == "r"
      args <- if (is_r) {
        c("--vanilla", "-e", source_script, scripts[[i]], libraries)
      } else {
        scripts[[i]]
      }
      .cli_step("Starting {labels[[i]]}")
      active[[as.character(i)]] <- processx::process$new(
        if (is_r) rscript else python,
        args,
        wd = root,
        # Share the frozen configuration but keep the exclusive build claim
        # in the parent. A build in a different checkout stays serial here.
        env = c(
          "current",
          PROJR_BUILD_LOCK = "",
          PROJR_PARALLEL_WORKER = "true"
        ),
        stdout = paste0(logs[[i]], ".out"),
        stderr = paste0(logs[[i]], ".err"),
        cleanup_tree = TRUE,
        supervise = TRUE
      )
      pending <- pending[pending != i]
    } else {
      active[[1L]]$wait(timeout = 50L)
    }
  }
  invisible(NULL)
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
.parallel_print <- function(path, label, stream) {
  con <- file(path, "r")
  on.exit(close(con))
  tail <- character()
  repeat {
    lines <- readLines(con, n = 256L, warn = FALSE)
    if (!length(lines)) {
      break
    }
    cat(paste0("[", label, "] ", lines), sep = "\n", file = stream)
    tail <- utils::tail(c(tail, lines), 12L)
  }
  tail
}
