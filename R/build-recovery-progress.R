# Keep enough data for a fresh session to compare the original, last observed
# and current states. Never deserialize an R object from an inspected checkout.
.recovery_hash <- function(path) {
  if (!isTRUE(fs::is_file(path, follow = FALSE))) {
    stop("missing or unsafe file ", path)
  }
  digest::digest(file = path, algo = "sha256")
}

.recovery_write <- function(progress) {
  path <- file.path(progress$dir, "progress.json")
  .path_check_no_links(progress$root, fs::path_rel(path, progress$root))
  .project_write_path(path, progress$root)
  tmp <- tempfile(tmpdir = progress$dir)
  on.exit(unlink(tmp, expand = FALSE))
  # Verify both halves of the checkpoint before trusting observations on retry.
  payload <- as.character(jsonlite::toJSON(
    progress,
    auto_unbox = TRUE,
    null = "null"
  ))
  jsonlite::write_json(
    list(payload = payload, checksum = .stage_digest(payload)),
    tmp,
    auto_unbox = TRUE
  )
  fs::file_move(tmp, path)
}

.recovery_head <- function(root) {
  if (!file.exists(file.path(root, ".git"))) {
    return("no Git")
  }
  tryCatch(
    {
      ref <- .template_checkout_head()
      commit <- if (.git_system_check_git()) {
        tip <- processx::run(
          "git",
          c("-C", root, "rev-parse", "--verify", "-q", "HEAD"),
          error_on_status = FALSE
        )
        if (tip$status == 0L) {
          trimws(tip$stdout)
        } else if (tip$status == 1L) {
          "unborn"
        }
      } else {
        tip <- gert::git_info(repo = root)$commit
        if (is.na(tip) && startsWith(ref, "ref: refs/heads/")) "unborn" else tip
      }
      if (.is_string(ref) && .is_string(commit)) paste(ref, commit)
    },
    error = function(e) NULL
  )
}

.recovery_history <- function(root, version) {
  path <- .path_join_remote(root, ".projr/builds")
  if (!dir.exists(path)) {
    return(list())
  }
  records <- basename(fs::dir_ls(path, glob = "*.json"))
  target <- paste0("v", version, ".json")
  list(
    records = as.list(records),
    hash = if (target %in% records) .recovery_hash(file.path(path, target))
  )
}

.recovery_paths <- function(state) {
  paths <- list()
  root <- state$root
  for (entry in state$dirs) {
    name <- as.character(fs::path_rel(entry$path, root))
    paths[[name]] <- list(
      kind = "directory",
      copy = basename(entry$copy),
      reserved = as.list(as.character(entry$reserved)),
      before = entry$signature %||% "absent"
    )
  }
  for (name in names(state$output_files)) {
    path <- file.path(root, name)
    copy <- state$output_files[[name]]
    mode <- state$modes[[path]]
    paths[[name]] <- if (is.na(copy)) {
      list(kind = "output", before = "absent")
    } else {
      list(
        kind = "output",
        copy = basename(copy),
        mode = mode,
        before = paste(mode %||% "", state$output_hashes[[path]])
      )
    }
  }
  for (path in names(state$files)) {
    name <- as.character(fs::path_rel(path, root))
    bytes <- state$files[[path]]
    mode <- state$modes[[path]]
    paths[[name]] <- if (is.null(bytes)) {
      list(kind = "metadata", before = "absent")
    } else {
      list(
        kind = "metadata",
        bytes = jsonlite::base64_enc(bytes),
        mode = mode,
        before = paste(
          mode %||% "",
          digest::digest(bytes, algo = "sha256", serialize = FALSE)
        )
      )
    }
  }
  for (path in state$new_dirs) {
    paths[[as.character(fs::path_rel(path, root))]] <- list(
      kind = "parent",
      before = "absent"
    )
  }
  paths
}

.recovery_stamp <- function(root, name, entry) {
  path <- .path_join_remote(root, name)
  if (!file.exists(path)) {
    return("absent")
  }
  if (entry$kind == "directory") {
    reserved <- unlist(entry$reserved, use.names = FALSE)
    if (length(reserved)) {
      .path_join_remote(path, reserved)
      if (
        entry$before == "absent" &&
          !length(.content_cache_entries(path, reserved))
      ) {
        return("absent")
      }
    }
    return(.build_recovery_signature(path, reserved))
  }
  if (entry$kind == "parent") {
    if (!dir.exists(path)) {
      stop("expected a directory")
    }
    return(.stage_digest(basename(fs::dir_ls(path, all = TRUE))))
  }
  if (!isTRUE(fs::is_file(path, follow = FALSE))) {
    stop("expected a regular file")
  }
  .path_check_write_type(path)
  hash <- if (entry$kind == "output") {
    .hash_file(path, "cpp", 1L, "blake3")[[1L]]
  } else {
    .recovery_hash(path)
  }
  paste(if (.is_windows()) "" else as.integer(file.mode(path)), hash)
}

.recovery_checkpoint <- function(
  phase,
  observe = TRUE,
  metadata_only = FALSE,
  failed = NULL
) {
  key <- paste0("run-", Sys.getenv("PROJR_BUILD_UUID"))
  state <- .recovery_state[[key]]
  if (is.null(state)) {
    return(invisible(NULL))
  }
  progress <- state$progress
  progress$phase <- phase
  progress$head <- .recovery_head(state$root)
  progress$history <- .recovery_history(state$root, state$version)
  progress$index <- NULL
  index <- state$staging
  if (!is.null(index) && (is.null(failed) || "Git staging" %in% failed)) {
    raw <- !is.null(index$path)
    encode <- function(x) {
      if (raw) {
        if (!is.null(x)) jsonlite::base64_enc(x)
      } else {
        as.list(x)
      }
    }
    done <- if (!raw && !is.null(failed) && !is.null(index$staged)) {
      tryCatch(.git_index_plan(index)$restored, error = function(e) NULL)
    }
    progress$index <- list(
      raw = raw,
      before = encode(index$before),
      done = as.list(done),
      staged = if (!is.null(index$staged)) encode(index$staged)
    )
  }
  if (observe) {
    for (name in names(progress$paths)) {
      entry <- progress$paths[[name]]
      if (
        metadata_only &&
          entry$kind != "metadata" &&
          !name %in% .build_recovery_generated_dirs
      ) {
        next
      }
      if (!is.null(failed)) {
        entry$done <- !any(c(name, file.path(state$root, name)) %in% failed)
      }
      if (!isTRUE(entry$done)) {
        entry$observed <- tryCatch(
          .recovery_stamp(state$root, name, entry),
          error = function(e) NULL
        )
      }
      progress$paths[[name]] <- entry
    }
  }
  .recovery_write(progress)
  .recovery_state[[key]]$progress <- progress
  invisible(NULL)
}

# Once the final commit returns, even failure to record that fact must not
# dispatch the ordinary in-process rollback.
.recovery_complete <- function() {
  key <- paste0("run-", Sys.getenv("PROJR_BUILD_UUID"))
  state <- .recovery_state[[key]]
  if (is.null(state)) {
    return(invisible(NULL))
  }
  rm(list = key, envir = .recovery_state)
  progress <- state$progress
  progress$phase <- "complete"
  .recovery_write(progress)
  .build_recovery_remove_snapshot(state)
}
