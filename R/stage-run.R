# Successful, checkout-local stage records. A build accumulates its changes in
# memory and installs them together only after all build work succeeds.
.stage_digest <- function(x) {
  digest::digest(x, algo = "sha256", serializeVersion = 2)
}

.stage_state <- function(mode, profile = .profile_get(), root = .path_get()) {
  state <- new.env(parent = emptyenv())
  state$root <- root
  state$file <- file.path(
    root,
    ".projr",
    "stages",
    paste0(.stage_digest(list(mode, profile)), ".json")
  )
  previous <- if (file.exists(state$file)) {
    tryCatch(jsonlite::read_json(state$file), error = function(e) NULL)
  }
  state$records <- if (
    is.list(previous) &&
      identical(previous$format, 1L) &&
      is.list(previous$stages)
  ) {
    previous$stages
  } else {
    list()
  }
  state$decisions <- list()
  state$changed <- FALSE
  state
}

.stage_save <- function(state) {
  if (is.null(state) || !state$changed) {
    return(invisible(FALSE))
  }
  .project_write_path(state$file, state$root)
  dir <- dirname(state$file)
  fs::dir_create(dir)
  tmp <- tempfile(tmpdir = dir)
  on.exit(unlink(tmp), add = TRUE)
  jsonlite::write_json(
    list(format = 1L, stages = state$records),
    tmp,
    auto_unbox = TRUE
  )
  fs::file_move(tmp, state$file)
  invisible(TRUE)
}

.stage_directory_entries <- function(path, exclude = NULL, recovery = FALSE) {
  tree <- function(roots) {
    if (!recovery || .is_windows()) {
      return(fs::dir_ls(roots, recurse = TRUE, all = TRUE))
    }
    # Inspect original names before dir_ls() converts backslashes to slashes.
    entries <- fs::dir_map(roots, identity, recurse = TRUE, all = TRUE)
    fs::path_tidy(.build_recovery_names(as.character(entries)))
  }
  if (is.null(exclude) || (recovery && !length(exclude))) {
    return(tree(path))
  }
  top <- file.path(path, .content_cache_entries(path, exclude))
  if (recovery) {
    .build_recovery_names(top)
  }
  dirs <- top[fs::is_dir(top, follow = FALSE)]
  c(top, if (length(dirs)) tree(dirs))
}

# Include empty directories, hidden files and the distinction between an empty
# and a missing root. Links and special files have no portable byte snapshot.
.stage_directory <- function(
  path,
  algorithm = .yml_settings_hash_algorithm(),
  engine = .yml_settings_hash_engine(),
  cores = .yml_settings_hash_cores(),
  exclude = NULL,
  recovery = FALSE
) {
  if (!dir.exists(path)) {
    if (file.exists(path) || fs::is_link(path)) {
      return(NA_character_)
    }
    return(NULL)
  }
  if (fs::is_link(path)) {
    return(NA_character_)
  }
  entries <- .stage_directory_entries(path, exclude, recovery)
  entries <- sort(as.character(entries), method = "radix")
  info <- fs::file_info(entries, follow = FALSE)
  types <- as.character(info$type)
  if (!all(types %in% c("file", "directory", if (recovery) "symlink"))) {
    return(NA_character_)
  }
  # Recovery scans the whole output tree several times. Avoid splitting each
  # path when the listing already has the exact parent prefix.
  relative <- if (recovery && all(startsWith(entries, paste0(path, "/")))) {
    fs::path_tidy(substring(entries, nchar(path) + 2L))
  } else {
    fs::path_rel(entries, start = path)
  }
  signature <- list(
    names = as.character(relative),
    types = types,
    hashes = unname(.hash_file(
      entries[types == "file"],
      algorithm = algorithm,
      engine = engine,
      cores = cores
    ))
  )
  # Keep ordinary stage digests independent of checkout permissions and links.
  if (recovery && !.is_windows()) {
    signature$modes <- c(
      as.integer(file.mode(path)),
      as.integer(info$permissions[types != "symlink"])
    )
  }
  if (any(types == "symlink")) {
    signature$links <- .build_recovery_link_targets(entries[types == "symlink"])
  }
  .stage_digest(signature)
}

.stage_directories <- function(
  labels,
  staged_only = character(),
  fingerprint = TRUE
) {
  snapshots <- lapply(labels, function(label) {
    path <- function(staged) {
      as.character(projr_path_get_dir(
        label,
        staged = staged,
        format = "absolute",
        create = FALSE
      ))
    }
    configured <- path(FALSE)
    staged <- path(TRUE)
    # The staged location can change with the version. Keep its role in the
    # fingerprint and compare the actual files available to this build.
    paths <- if (label %in% staged_only) {
      staged
    } else {
      unique(c(configured, staged))
    }
    values <- if (fingerprint) {
      lapply(paths, function(path) {
        exclude <- .content_cache_protect(
          path,
          .yml_dir_label_class_detect_cache(label)
        )
        .stage_directory(path, exclude = exclude)
      })
    }
    list(path = configured, present = any(dir.exists(paths)), values = values)
  })
  absent <- vapply(
    snapshots,
    function(x) !x$present,
    logical(1)
  )
  list(
    signature = .stage_digest(stats::setNames(snapshots, labels)),
    missing = labels[absent],
    complete = !anyNA(unlist(
      lapply(snapshots, `[[`, "values"),
      use.names = FALSE
    ))
  )
}

.stage_file_hashes <- function(paths) {
  paths <- as.character(paths)
  if (!length(paths)) {
    return(character())
  }
  missing <- paths[!fs::is_file(paths)]
  if (length(missing)) {
    stop(
      "Missing stage file: ",
      missing[[1L]],
      call. = FALSE
    )
  }
  .hash_file(paths)
}

.stage_software <- function(stage, root) {
  scripts <- c(stage$scripts, stage$pre, stage$post)
  python <- any(.script_is_python(scripts))
  r <- any(!.script_is_python(scripts))
  locks <- c(
    if (r) .renv_lockfile_rel(root),
    if (python) {
      .build_user_state$current$python_environment$lockfile %||% "uv.lock"
    }
  )
  env_files <- file.path(
    root,
    c(
      "_environment",
      "_environment.local",
      "_environment.required",
      paste0("_environment-", .env_profile_get(), recycle0 = TRUE)
    )
  )
  env_files <- env_files[file.exists(env_files)]
  entries <- unlist(
    lapply(env_files, readLines, warn = FALSE),
    use.names = FALSE
  )
  variables <- .env_var_nm_get(entries)
  variables <- unique(grep("^[A-Za-z_][A-Za-z0-9_]*$", variables, value = TRUE))
  files <- c(env_files, file.path(root, c(locks, ".Renviron", ".Rprofile")))
  pinned <- all(file.exists(file.path(root, locks)))
  session <- list(
    libraries = .build_user_state$current$libraries %||% .libPaths(),
    env = Sys.getenv()
  )
  packages <- if (r && pinned) {
    utils::installed.packages(
      lib.loc = session$libraries,
      fields = "RemoteSha"
    )[,
      c("Package", "Version", "Built", "LibPath", "RemoteSha"),
      drop = FALSE
    ]
  }
  interpreter <- if (python && pinned) {
    # A lockfile alone cannot tell which interpreter and installed packages a
    # plain Python script will actually see.
    command <- paste(
      "import importlib.metadata as md, json, sys",
      "packages = sorted((d.metadata.get('Name') or '', d.version or '') for d in md.distributions())",
      "print(json.dumps([sys.executable, sys.version, sys.path, packages]))",
      sep = "\n"
    )
    info <- processx::run(
      .python_get(),
      c("-c", command),
      env = session$env,
      error_on_status = FALSE
    )
    if (info$status == 0L) info$stdout
  }
  list(
    pinned = pinned && (!python || !is.null(interpreter)),
    files = .stage_file_hashes(files[file.exists(files)]),
    runtime = c(
      R.version.string,
      .r_child()$version,
      R.version$platform,
      Sys.getlocale(),
      session$libraries
    ),
    environment = if (length(variables)) {
      env <- session$env %||% Sys.getenv()
      stats::setNames(unname(env[variables]), variables)
    },
    packages = packages,
    python = interpreter
  )
}

# Group labels have no files- prefix inside a stage. Resolve each group at
# the point of use so a producer or pre-hook can supply new wildcard matches.
.stage_group_paths <- function(labels, id, required = TRUE) {
  if (!length(labels)) {
    return(character())
  }
  groups <- .yml_files_get()
  paths <- lapply(labels, function(label) {
    selected <- groups[[paste0("files-", label)]]$paths
    files <- .files_targets(unname(selected))
    present <- length(files) > 0L && all(fs::is_file(files))
    if (!present && required) {
      stop(
        id,
        ": missing declared file group ",
        label,
        ": ",
        paste(selected[!file.exists(files)], collapse = ", "),
        call. = FALSE
      )
    }
    if (present) files else NA_character_
  })
  unique(as.character(unlist(paths, use.names = FALSE)))
}

.stage_outputs <- function(stage, staged_only = character()) {
  result <- .stage_directories(
    stage$outputs,
    staged_only,
    fingerprint = isTRUE(stage$reuse)
  )
  if (length(stage$output_files)) {
    files <- .stage_group_paths(stage$output_files, stage$id, required = FALSE)
    if (anyNA(files)) {
      result$missing <- c(result$missing, stage$output_files)
    } else if (isTRUE(stage$reuse)) {
      result$signature <- .stage_digest(list(
        result$signature,
        .stage_file_hashes(files)
      ))
    }
  }
  result
}

.stage_run <- function(
  stage,
  state,
  run,
  context = list(),
  force = FALSE,
  clear_output = "never"
) {
  if (stage$barrier) {
    return(run())
  }
  id <- stage$id
  completed <- FALSE
  on.exit(
    {
      if (!completed) {
        .log_build_append(paste("Stage", id, "did not complete."), "error")
      }
    },
    add = TRUE
  )
  policy <- .build_user_state$current$r[c("session", "startup")]
  shared <- identical(policy$session, "shared")
  reuse <- isTRUE(stage$reuse) && !shared
  stage$reuse <- reuse
  inputs <- .stage_directories(stage$inputs, fingerprint = reuse)
  if (length(inputs$missing)) {
    stop(
      "Stage ",
      id,
      " is missing input directories: ",
      paste(inputs$missing, collapse = ", "),
      ".",
      call. = FALSE
    )
  }
  # A pre-hook or predecessor may have added or removed glob matches.
  files <- .stage_files(stage$file_patterns %||% stage$files, id, glob = TRUE)
  .files_check_stage_outputs(files)
  state$files <- c(state$files, files)
  files <- unique(c(files, .stage_group_paths(stage$input_files, id)))
  software <- if (reuse) .stage_software(stage, state$root)
  signature <- if (reuse) {
    .stage_digest(list(
      inputs = inputs$signature,
      scripts = .stage_file_hashes(stage$scripts),
      pre = .stage_file_hashes(stage$pre),
      post = .stage_file_hashes(stage$post),
      files = .stage_file_hashes(files),
      engines = stage$engines,
      outputs = stage$outputs,
      groups = .yml_get(NULL)[["files"]][c(
        stage$input_files,
        stage$output_files
      )],
      context = context,
      r = policy,
      software = software
    ))
  }
  prior <- state$records[[id]]
  render <- any(!names(stage$engines) %in% c("r", "python"))
  # Reused bytes must survive final clearing. A fresh execution can also
  # write directly to the configured path, which the collector preserves.
  post <- identical(clear_output, "post")
  staged_only <- if (post) .yml_dir_get_label_clear(NULL)
  outputs <- NULL
  reason <- .stage_run_reason(stage, force, shared, post)
  reason <- if (!is.null(reason)) {
    reason
  } else if (!software$pinned) {
    "software environment is unpinned"
  } else if (!inputs$complete) {
    "input contains a link or special file"
  } else if (render) {
    "document outputs are collected after rendering"
  } else if (!is.list(prior)) {
    "no successful record"
  } else if (!identical(signature, prior$signature)) {
    "stage signature changed"
  } else {
    outputs <- .stage_outputs(stage, staged_only)
    if (
      length(outputs$missing) ||
        !outputs$complete ||
        !identical(outputs$signature, prior$outputs)
    ) {
      "outputs missing or changed"
    }
  }
  skip <- is.null(reason)
  action <- if (skip) "skip" else "run"
  if (skip) {
    reason <- "signature and outputs match"
  }
  .cli_info("Stage {id}: {action} ({reason})")
  # A parallel pipeline yields control while its scripts run. Keep all
  # signature and output checks here in the parent, as for a serial stage.
  finish <- function() {
    if (!skip) {
      outputs <- .stage_outputs(stage)
      # The ordinary build collector installs rendered documents after the stage.
      missing <- if (render) {
        setdiff(outputs$missing, stage$docs %||% "docs")
      } else {
        outputs$missing
      }
      if (length(missing)) {
        stop(
          "Stage ",
          id,
          " did not produce: ",
          paste(missing, collapse = ", "),
          ".",
          call. = FALSE
        )
      }
      record <- if (
        reuse &&
          outputs$complete &&
          inputs$complete &&
          software$pinned &&
          !render
      ) {
        list(signature = signature, outputs = outputs$signature)
      }
      state$records[[id]] <- record
      state$changed <- state$changed || !identical(prior, record)
    }
    state$decisions[[id]] <- list(
      action = action,
      reason = reason,
      signature = signature,
      inputs = inputs$signature,
      outputs = outputs$signature
    )
    .cli_debug(
      "Stage {id}: signature {signature}, inputs {inputs$signature}, outputs {outputs$signature}"
    )
  }
  if (!skip && is.null(run)) {
    completed <- TRUE
    return(finish)
  }
  result <- if (!skip) run()
  finish()
  completed <- TRUE
  invisible(result)
}

.stage_run_reason <- function(stage, force, shared, post) {
  if (force) {
    "forced"
  } else if (shared) {
    "shared R session"
  } else if (!isTRUE(stage$reuse)) {
    "reuse not requested"
  } else if (post && length(stage$output_files)) {
    "output files are cleared after the build"
  }
}
