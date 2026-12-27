# A path in a recovery journal is a claim, not permission to replace it.
# Re-resolve configured outputs and protect any raw inputs still inside them.
.recovery_check_target <- function(progress, name, entry) {
  root <- progress$root
  path <- .path_join_remote(root, name)
  .project_write_path(path, root)
  reserved <- if (entry$kind == "directory") {
    .path_join_remote(path, unlist(entry$reserved, use.names = FALSE))
  }
  # Pre-clear can leave a saved output absent from the checkout.
  missing <- if (entry$kind == "output" && !file.exists(path)) name
  files <- .yml_files_get(missing = missing)
  raw <- .build_clear_raw_conflict(
    path,
    reserved,
    files,
    follow_missing = !is.null(missing)
  )
  if (length(raw)) {
    stop("overlaps raw input ", names(raw), " at ", raw)
  }
  if (entry$kind == "metadata") {
    known <- c(
      "VERSION",
      "DESCRIPTION",
      "R/sysdata.rda",
      "CHANGELOG.md",
      .build_recovery_generated,
      .project_old_buildlogs,
      .project_legacy_history,
      "uv.lock",
      "requirements.lock",
      paste0(".projr/builds/v", progress$version, ".json")
    )
    if (!name %in% known && !grepl("^renv/profiles/[^/]+/renv[.]lock$", name)) {
      stop("unknown metadata")
    }
  } else if (entry$kind == "parent") {
    if (
      !name %in% c("inst", ".projr/legacy", ".projr/builds") &&
        !grepl("^renv/profiles/[^/]+$", name)
    ) {
      stop("unknown metadata directory")
    }
  } else if (entry$kind == "output") {
    if (!name %in% .build_files_outputs(files)) {
      stop("no longer a declared output file")
    }
    .files_targets(name, root)
    if (!is.null(missing)) {
      parents <- file.path(root, .files_parent_patterns(name))
      if (any(file.exists(parents) & !dir.exists(parents))) {
        stop("A file blocks a destination directory.")
      }
      if (
        tolower(name) == "data" && file.exists(file.path(root, "DESCRIPTION"))
      ) {
        stop("conflicts with the package data directory")
      }
      .recovery_check_output(path, files)
    }
  } else if (entry$kind == "directory") {
    if (
      !name %in% .build_recovery_generated_dirs &&
        !path %in% .build_recovery_dirs(root)
    ) {
      stop("no longer a managed directory")
    }
    store <- .path_find_cas_overlap(path)
    if (length(store)) stop("CAS store at ", store)
  } else {
    stop("unknown path type")
  }
  if (entry$before == "absent") {
    return(invisible(NULL))
  }
  if (
    entry$kind %in%
      c("metadata", "output") &&
      !.is_windows() &&
      (!is.integer(entry$mode) ||
        length(entry$mode) != 1L ||
        !entry$mode %in% 0:4095)
  ) {
    stop("invalid file mode")
  }
  if (entry$kind == "metadata") {
    hash <- digest::digest(
      jsonlite::base64_dec(entry$bytes),
      algo = "sha256",
      serialize = FALSE
    )
    if (!identical(entry$before, paste(entry$mode %||% "", hash))) {
      stop("changed file backup")
    }
  } else {
    if (
      !.is_string(entry$copy) ||
        !grepl("^(file-)?[0-9]+$", entry$copy) ||
        !identical(
          entry$before,
          .recovery_stamp(progress$dir, entry$copy, entry)
        )
    ) {
      stop("missing or changed backup")
    }
  }
}

# Check the proposed membership without running scripts or preparing transfers.
.recovery_check_output <- function(path, files) {
  inputs <- character()
  for (mode in c("build", "dev")) {
    # Stage ownership is exclusive within a plan, not across build modes.
    nodes <- .pipeline_plan(mode)$stages
    if (!length(nodes)) {
      next
    }
    outputs <- unique(unlist(lapply(nodes, `[[`, "outputs"), use.names = FALSE))
    directories <- vapply(
      outputs,
      .dir_resolve_check_path,
      "",
      follow_missing = TRUE
    )
    nodes <- .stage_order(nodes, directories, groups = files)
    for (node in nodes) {
      patterns <- setdiff(node$files, node$input_files)
      live <- .stage_files(
        patterns,
        node$id,
        glob = TRUE,
        required = FALSE,
        include_links = TRUE
      )
      inputs <- c(inputs, live)
      for (entry in .scripts_expand_dir_ref(patterns)) {
        pattern <- .path_get(path.expand(entry))
        if (file.exists(pattern)) {
          next
        }
        if (!grepl("[*?[]", pattern)) {
          inputs <- c(inputs, pattern)
        } else if (.recovery_stage_match(pattern, path)) {
          inputs <- c(inputs, path)
        }
      }
    }
  }
  .files_check(
    stage_files = unique(inputs),
    groups = files,
    missing = path
  )
  for (title in .dest_send_publish_titles("local", "patch", FALSE, FALSE)) {
    target <- .yml_dest_get_title_complete(title, "local", NULL, FALSE, FALSE)
    labels <- .dest_send_title_get_content(title, "local", FALSE)
    entry <- list(title = title, target = target, labels = labels)
    writable <- .dest_local_writable_paths(
      entry,
      .path_resolve_links(target$id)
    )
    .dest_check_local_files(entry, writable, path, files)
  }
}

# Expand existing parent directories before resolving aliases. A cleared
# directory may still be missing below an existing link.
.recovery_stage_match <- function(pattern, path) {
  .recovery_literal_match(pattern, path) ||
    length(.recovery_glob_paths(pattern, path)) > 0L
}

.recovery_literal_match <- function(pattern, path) {
  .path_resolve_links(pattern, allow_broken = TRUE, follow_missing = TRUE) ==
    path
}

# Return the spellings Sys.glob would list. A script link can have a different
# extension from its target, and exclusions are applied before conflict checks.
.recovery_glob_paths <- function(pattern, path) {
  expand <- function(dir, suffix) {
    resolved <- .path_resolve_links(
      dir,
      allow_broken = TRUE,
      follow_missing = TRUE
    )
    if (.recovery_glob_match(resolved, suffix, path)) {
      file.path(dir, fs::path_rel(path, resolved))
    }
  }
  paths <- character()
  parent <- dirname(pattern)
  suffix <- basename(pattern)
  while (grepl("[*?[]", parent)) {
    matches <- Sys.glob(parent)
    for (dir in matches[
      dir.exists(matches) | (!file.exists(matches) & fs::link_exists(matches))
    ]) {
      paths <- c(paths, expand(dir, suffix))
    }
    suffix <- file.path(basename(parent), suffix)
    parent <- dirname(parent)
  }
  unique(c(paths, expand(parent, suffix)))
}

# Sys.glob() matches one path component at a time and cannot see a cleared file.
.recovery_glob_match <- function(directory, pattern, path) {
  if (!.path_within_resolved(path, directory)) {
    return(FALSE)
  }
  parts <- fs::path_split(pattern)[[1L]]
  target <- fs::path_split(fs::path_rel(path, directory))[[1L]]
  if (length(parts) != length(target)) {
    return(FALSE)
  }
  for (i in seq_along(parts)) {
    part <- parts[[i]]
    if (startsWith(target[[i]], ".") && !startsWith(part, ".")) {
      return(FALSE)
    }
    if (grepl("[", part, fixed = TRUE)) {
      if (!.recovery_bracket_match(part, target[[i]])) {
        return(FALSE)
      }
      next
    }
    tokens <- strsplit(part, "", fixed = TRUE)[[1L]]
    regex <- .regex_escape(tokens)
    regex[tokens == "*"] <- ".*"
    regex[tokens == "?"] <- "."
    if (
      !grepl(
        paste0("^", paste0(regex, collapse = ""), "$"),
        target[[i]],
        ignore.case = .is_windows()
      )
    ) {
      return(FALSE)
    }
  }
  TRUE
}

# Bracket ranges and collating elements follow the platform's glob rules.
# Match one basename in isolation, without writing to the checkout.
.recovery_bracket_match <- function(pattern, name) {
  if (
    !.path_rel_is_safe(name) ||
      any(grepl("/", c(pattern, name), fixed = TRUE)) ||
      !.path_rel_is_safe(pattern, windows = FALSE)
  ) {
    stop("Expected a single filename component.", call. = FALSE)
  }
  if (
    .path_within_resolved(fs::path_real(tempdir()), fs::path_real(.path_get()))
  ) {
    stop(
      "Recovery needs a temporary directory outside the project.",
      call. = FALSE
    )
  }
  dir <- .dir_create_tmp_random()
  on.exit(unlink(dir, recursive = TRUE, expand = FALSE))
  old <- setwd(dir)
  on.exit(setwd(old), add = TRUE, after = FALSE)
  if (!file.create(file.path(".", name))) {
    stop("Cannot create temporary filename for recovery.", call. = FALSE)
  }
  name %in% basename(Sys.glob(file.path(".", pattern)))
}

.recovery_index <- function(progress) {
  index <- progress$index
  if (is.null(index)) {
    return(NULL)
  }
  if (is.null(index$staged)) {
    stop("interrupted before staging was recorded")
  }
  if (
    any(nzchar(Sys.getenv(c("GIT_DIR", "GIT_INDEX_FILE", "GIT_WORK_TREE"))))
  ) {
    stop("Git is using a custom checkout or index")
  }
  if (isTRUE(index$raw)) {
    if (!dir.exists(.path_join_remote(progress$root, ".git"))) {
      stop("inspect the linked Git index manually")
    }
    path <- file.path(.git_directory(progress$root), "index")
    before <- if (!is.null(index$before)) jsonlite::base64_dec(index$before)
    staged <- jsonlite::base64_dec(index$staged)
    current <- .git_index_read(path)
    return(list(
      snapshot = list(path = path, before = before, staged = staged),
      current = .stage_digest(current),
      restored = if (identical(current, before)) "index",
      paths = if (!identical(current, before) && identical(current, staged)) {
        "index"
      },
      edited = if (!identical(current, before) && !identical(current, staged)) {
        "index"
      }
    ))
  }
  records <- function(x) {
    entries <- vapply(x, identity, character(1L), USE.NAMES = FALSE)
    if (
      any(
        !grepl(
          "^(100644|100755|120000|160000) ([0-9a-f]{40}|[0-9a-f]{64}) 0\\t[^\\r\\n]+$",
          entries,
          perl = TRUE
        )
      )
    ) {
      stop("invalid staging records")
    }
    entries
  }
  snapshot <- list(
    before = records(index$before),
    staged = records(index$staged),
    done = unlist(index$done, use.names = FALSE)
  )
  plan <- .git_index_plan(snapshot)
  plan$snapshot <- snapshot
  plan
}

.recovery_outcome <- function(progress, head, history) {
  phase <- progress$phase
  if (phase == "complete") {
    return("complete")
  }
  if (phase == "snapshot") {
    return("incomplete snapshot")
  }
  if (
    phase == "post commit" &&
      !identical(head, progress$head) &&
      !isTRUE(progress$index$raw) &&
      .git_system_check_git()
  ) {
    # A kill can land after Git writes HEAD and before commit() returns.
    record <- paste0(".projr/builds/v", progress$version, ".json")
    staged <- unlist(progress$index$staged, use.names = FALSE)
    object <- processx::run(
      "git",
      c("rev-parse", "--verify", paste0("HEAD:", record)),
      error_on_status = FALSE
    )
    if (
      object$status == 0L &&
        paste0("100644 ", trimws(object$stdout), " 0\t", record) %in% staged
    ) {
      return("committed")
    }
  }
  if (
    is.null(head) ||
      !identical(head, progress$head) ||
      !identical(history, progress$history)
  ) {
    return("unknown")
  }
  "interrupted"
}

.recovery_read <- function(root, dir) {
  file <- .path_join_remote(dir, "progress.json")
  if (!isTRUE(fs::is_file(file, follow = FALSE))) {
    stop("no recovery journal")
  }
  if (
    .git_repo_check_exists() &&
      any(startsWith(.git_tracked_paths(".projr/recovery"), ".projr/recovery/"))
  ) {
    stop("recovery data must be untracked")
  }
  saved <- jsonlite::read_json(file)
  if (
    !.is_string(saved$payload) ||
      !identical(saved$checksum, .stage_digest(saved$payload))
  ) {
    stop("incomplete or changed recovery journal")
  }
  progress <- jsonlite::parse_json(saved$payload)
  if (
    !identical(progress$root, root) ||
      !identical(progress$dir, dir) ||
      !.is_string_min(progress$profile) ||
      !.is_string_min(progress$run) ||
      !.is_flag(progress$commit) ||
      !.is_string(progress$attempt) ||
      !.is_string(progress$version) ||
      !grepl(.buildlog_version_pattern, paste0("v", progress$version)) ||
      !.is_string(progress$phase) ||
      !progress$phase %in%
        c(
          "snapshot",
          "preparation",
          "pre staging",
          "pre commit",
          "running scripts",
          "outputs collected",
          "metadata written",
          "post staging",
          "post commit",
          "incomplete rollback",
          "complete"
        )
  ) {
    stop("invalid checkout or recovery journal")
  }
  if (
    progress$phase != "snapshot" &&
      (!identical(
        .recovery_hash(.path_join_remote(dir, "state.rds")),
        progress$state
      ) ||
        !is.list(progress$paths) ||
        !"VERSION" %in% names(progress$paths) ||
        anyDuplicated(names(progress$paths)))
  ) {
    stop("incomplete or changed snapshot")
  }
  progress
}

.recovery_inspect_attempt <- function(root, dir) {
  result <- list(
    root = root,
    dir = dir,
    attempt = basename(dir),
    outcome = "unknown",
    restore = character(),
    restored = character(),
    phase = "unknown",
    version = "unknown"
  )
  tryCatch(
    {
      result$inode <- fs::file_info(dir, follow = FALSE)$inode
      files <- basename(fs::dir_ls(dir, all = TRUE))
      if (!any(files %in% c("progress.json", "state.rds", "state.tmp"))) {
        return(NULL)
      }
      result$proof <- .recovery_resolution(root, dir)
      if (
        "resolved" %in%
          files &&
          identical(.build_lock_read(file.path(dir, "resolved")), result$proof)
      ) {
        return(NULL)
      }
      progress <- .recovery_read(root, dir)
      result$attempt <- progress$attempt
      result$phase <- progress$phase
      result$version <- progress$version
      result$head <- .recovery_head(root)
      result$previous_head <- progress$head
      result$commit <- progress$commit
      result$history <- .recovery_history(root, progress$version)
      result$journal <- .stage_digest(progress)
      result$outcome <- .recovery_outcome(progress, result$head, result$history)
      if (
        result$outcome %in% c("complete", "committed", "incomplete snapshot")
      ) {
        return(result)
      }
      old <- .set_envvar(c(
        PROJR_PROFILE = progress$profile,
        PROJR_BUILD_VERSION = .version_v_add(progress$version),
        PROJR_BUILD_UUID = progress$run,
        PROJR_RUN_CONFIG = ""
      ))
      on.exit(.set_envvar(old), add = TRUE)
      reset <- .config_scope(.config_live(root))
      on.exit(reset(), add = TRUE)
      for (name in names(progress$paths)) {
        entry <- progress$paths[[name]]
        tryCatch(
          {
            stamp <- .recovery_stamp(root, name, entry)
            result$current[[name]] <- stamp
            if (identical(stamp, entry$before)) {
              result$restored <- c(result$restored, name)
            } else if (isTRUE(entry$done)) {
              result$kept <- c(result$kept, name)
            } else {
              .recovery_check_target(progress, name, entry)
              if (
                entry$kind != "parent" &&
                  !identical(stamp, entry$observed) &&
                  !(is.null(entry$observed) && stamp == "absent")
              ) {
                stop("edited or not recorded at the last checkpoint")
              }
              result$restore <- c(result$restore, name)
            }
          },
          error = function(e) {
            if (isTRUE(entry$done)) {
              result$kept <<- c(result$kept, name)
            } else {
              result$blocked[[name]] <<- conditionMessage(e)
            }
          }
        )
      }
      # A directory is restored as a unit, including any blocked descendants.
      protected <- c(names(result$blocked), result$kept)
      for (name in result$restore) {
        if (!length(protected) || progress$paths[[name]]$kind != "directory") {
          next
        }
        inside <- protected[startsWith(
          tolower(protected),
          paste0(tolower(name), "/")
        )]
        if (length(inside)) {
          result$blocked[[name]] <- paste(
            "contains protected path",
            inside[[1L]]
          )
          result$restore <- setdiff(result$restore, name)
        }
      }
      # Restoring siblings would invalidate the directory checkpoint for retry.
      for (name in names(result$blocked)) {
        if (!identical(progress$paths[[name]]$kind, "directory")) {
          next
        }
        pending <- startsWith(
          tolower(result$restore),
          paste0(tolower(name), "/")
        )
        for (child in result$restore[pending]) {
          result$blocked[[child]] <- paste("waiting for directory", name)
        }
        result$restore <- result$restore[!pending]
      }
      tryCatch(
        {
          index <- .recovery_index(progress)
          result$index <- index[c("paths", "restored", "edited")]
          if (!is.null(index)) result$index_hash <- .stage_digest(index$current)
        },
        error = function(e) {
          result$blocked[["Git staging"]] <<- conditionMessage(e)
        }
      )
      result
    },
    error = function(e) {
      result$outcome <- "unknown"
      result$reason <- conditionMessage(e)
      result
    }
  )
}

.recovery_resolution <- function(root, dir) {
  path <- file.path(dir, c("progress.json", "state.rds"))
  .stage_digest(list(
    root,
    dir,
    vapply(
      path,
      function(file) {
        if (isTRUE(fs::is_file(file, follow = FALSE))) {
          .recovery_hash(file)
        } else {
          "missing"
        }
      },
      character(1L)
    )
  ))
}

.build_recovery_inspect <- function(root) {
  recovery <- .path_join_remote(root, ".projr/recovery")
  if (!dir.exists(recovery)) {
    return(list())
  }
  old <- setwd(root)
  on.exit(setwd(old))
  env <- .git_inspection_env()
  on.exit(.set_envvar(env), add = TRUE)
  dirs <- fs::dir_ls(recovery, all = TRUE, type = "directory")
  attempts <- list()
  for (dir in as.character(dirs)) {
    if (basename(dir) == "cas-github") {
      next
    }
    result <- .recovery_inspect_attempt(root, dir)
    if (is.null(result)) {
      next
    }
    result$confirm <- .stage_digest(result)
    attempts[[basename(dir)]] <- result
  }
  attempts
}
