# The journal owns one immutable approved plan. A held publication claim
# fences readers and writers. A process lock additionally serialises resumptions
# of that same claim and is released by the OS when a process exits.
.prune_apply <- function(root, keep_last, keep, profile, confirm) {
  .pub_check_read_claim("local", root)
  if (dir.exists(.pub_journal_path("local", root))) {
    stop("Publication recovery is pending for this archive.", call. = FALSE)
  }
  release <- .pub_claim("local", root)
  journal <- file.path(root, .prune_journal_key)
  on.exit(release(keep = .prune_exists(journal)), add = TRUE)
  claim <- .build_lock_read(.build_lock_path(root))
  approved <- .prune_plan(root, keep_last, keep, profile, claim)
  if (!identical(confirm, approved$plan$token)) {
    stop(
      "Retention preview changed. Run a new preview and confirm its token.",
      call. = FALSE
    )
  }
  if (!nrow(approved$plan$retiring) && !length(approved$remove)) {
    return(approved$plan)
  }

  guard <- .prune_guard(root)
  on.exit(filelock::unlock(guard), add = TRUE)
  id <- uuid::UUIDgenerate(use.time = FALSE)
  retiring <- approved$plan$retiring
  retiring$retired_at <- rep(.pub_time_utc(), nrow(retiring))
  retiring$operation_id <- rep(id, nrow(retiring))
  ledger <- rbind(approved$retired, retiring[names(approved$retired)])
  rownames(ledger) <- NULL
  state <- list(
    format = 1L,
    id = id,
    claim = claim,
    approved = approved,
    digest = digest::digest(list(id, claim, approved, ledger), algo = "sha256"),
    ledger = ledger,
    done = FALSE
  )
  .prune_check_claim(root, claim)
  .prune_atomic(journal, function(path) saveRDS(state, path))
  .prune_execute(root, state, profile)
  .prune_check_claim(root, claim)
  release()
  if (.prune_exists(.build_lock_path(root))) {
    stop("Could not release the archive retention claim.", call. = FALSE)
  }
  .prune_remove_journal(journal)
  invisible(approved$plan)
}

.prune_resume <- function(root, profile) {
  journal <- file.path(root, .prune_journal_key)
  .path_check_no_links(root, .prune_journal_key)
  if (!file.exists(journal)) {
    stop("No interrupted retention operation at ", root, ".", call. = FALSE)
  }
  guard <- .prune_guard(root)
  on.exit(filelock::unlock(guard), add = TRUE)
  .path_check_no_links(root, .prune_journal_key)
  state <- readRDS(journal)
  approved <- state$approved
  if (
    !identical(state$format, 1L) ||
      !isTRUE(grepl("^[a-f0-9-]{36}$", state$id)) ||
      !.is_string(state$claim) ||
      !identical(
        .build_lock_parse(state$claim)$host,
        Sys.info()[["nodename"]]
      ) ||
      !identical(root, approved$plan$archive) ||
      !identical(approved$root_identity, .prune_identity(root)) ||
      !identical(names(approved$remove), approved$plan$removals$path) ||
      !identical(
        state$digest,
        digest::digest(
          list(state$id, state$claim, approved, state$ledger),
          algo = "sha256"
        )
      )
  ) {
    stop("Invalid or mismatched archive retention journal.", call. = FALSE)
  }
  lock <- .build_lock_path(root)
  .path_check_no_links(root, ".projr/build.lock")
  if (isTRUE(state$done)) {
    .prune_checkpoint(root, state, committed = TRUE)
    .prune_verify_protected(root, approved, .yml_settings_hashing(profile))
    completed_paths <- c(names(approved$remove), .prune_trash_paths(state))
    if (any(.prune_exists(file.path(root, completed_paths)))) {
      stop("A completed retention payload reappeared.", call. = FALSE)
    }
  } else {
    .prune_check_claim(root, state$claim)
    .prune_execute(root, state, profile)
  }
  if (.prune_exists(lock)) {
    .prune_check_claim(root, state$claim)
    if (unlink(lock, expand = FALSE) != 0L) {
      stop("Could not release the archive retention claim.", call. = FALSE)
    }
  }
  .prune_remove_journal(journal)
  invisible(approved$plan)
}

.prune_guard <- function(root) {
  key <- ".projr/prune-recovery.lock"
  .path_check_no_links(root, key)
  guard <- filelock::lock(file.path(root, key), timeout = 0)
  if (is.null(guard)) {
    stop(
      "A retention operation is already working at ",
      root,
      ".",
      call. = FALSE
    )
  }
  guard
}

.prune_atomic <- function(target, write, mode = "0600") {
  source <- tempfile()
  on.exit(unlink(source, expand = FALSE))
  write(source)
  Sys.chmod(source, mode)
  .pub_write_atomic(source, target)
}

.prune_identity <- function(path) {
  info <- fs::file_info(path, follow = FALSE)
  list(device = info$device_id, inode = info$inode)
}

.prune_checkpoint <- function(root, state, committed = FALSE) {
  keys <- unname(.pub_files())
  approved <- state$approved
  before <- approved$observation
  after <- .prune_history(before$version, state$ledger)
  observed <- .pub_local_generation(root)
  generation <- identical(observed$generation, state$id)
  ledger <- identical(observed$retired, state$ledger)
  version <- identical(observed$version, after)
  if (
    !identical(.prune_identity(root), approved$root_identity) ||
      !identical(.pub_seen("local", root, keys), approved$baseline[keys]) ||
      !identical(
        .prune_manifest_digests(
          file.path(root, "manifests"),
          names(approved$manifest)
        ),
        approved$manifest
      ) ||
      (!generation && !identical(observed$generation, before$generation)) ||
      (!ledger && !identical(observed$retired, before$retired)) ||
      (!version && !identical(observed$version, before$version)) ||
      (ledger && !generation && !identical(before$retired, state$ledger)) ||
      (version && !ledger) ||
      (committed && !(generation && ledger && version))
  ) {
    stop(
      "Archive state changed during retention. Keep the claim and journal.",
      call. = FALSE
    )
  }
  list(
    generation = generation,
    ledger = ledger,
    version = version,
    lines = after
  )
}

.prune_execute <- function(root, state, profile) {
  claim <- state$claim
  approved <- state$approved
  .prune_check_claim(root, claim)
  progress <- .prune_checkpoint(root, state)
  hashing <- .yml_settings_hashing(profile)
  .prune_verify_protected(root, approved, hashing)
  if (!progress$generation) {
    .pub_advance_generation("local", root, state$id)
  }
  mode <- file.info(file.path(root, "VERSION"))$mode
  if (!progress$ledger) {
    .prune_atomic(
      file.path(root, .prune_ledger_key),
      function(path) {
        jsonlite::write_json(
          list(format = 1L, retired = state$ledger),
          path,
          auto_unbox = TRUE
        )
      },
      mode = mode
    )
  }
  if (!progress$version) {
    .prune_atomic(
      file.path(root, "VERSION"),
      function(path) {
        writeLines(progress$lines, path)
      },
      mode = mode
    )
  }
  .prune_checkpoint(root, state, committed = TRUE)
  trash <- .prune_trash_paths(state)
  for (i in seq_along(approved$remove)) {
    .prune_check_claim(root, claim)
    asset <- names(approved$remove)[[i]]
    .prune_remove_unit(
      root,
      asset,
      approved$remove[[i]],
      approved$identities[[asset]],
      trash[[i]],
      hashing
    )
  }
  .prune_check_claim(root, claim)
  .prune_checkpoint(root, state, committed = TRUE)
  .prune_verify_protected(root, approved, hashing)
  state$done <- TRUE
  .prune_atomic(file.path(root, .prune_journal_key), function(path) {
    saveRDS(state, path)
  })
  invisible(NULL)
}

.prune_verify_protected <- function(root, approved, hashing) {
  for (asset in names(approved$protect)) {
    if (is.na(.prune_verify(root, asset, approved$protect[[asset]], hashing))) {
      stop(
        "Retained payload failed verification at ",
        asset,
        ".",
        call. = FALSE
      )
    }
  }
  .prune_check_empty(root, approved$empty, names(approved$protect), hashing)
}

.prune_trash_paths <- function(state) {
  units <- seq_along(state$approved$remove)
  if (!length(units)) {
    return(character())
  }
  paste0(".projr/prune-trash-", state$id, "-", units)
}

.prune_remove_unit <- function(
  root,
  asset,
  expected,
  identity,
  staged,
  hashing
) {
  path <- .path_join_remote(root, asset)
  trash <- .path_join_remote(root, staged)
  present <- .prune_exists(path)
  moved <- .prune_exists(trash)
  if (present) {
    if (
      moved ||
        !identical(.prune_identity(path), identity) ||
        is.na(.prune_verify(root, asset, expected, hashing))
    ) {
      stop("Approved payload changed at ", asset, ".", call. = FALSE)
    }
    # Move a verified directory atomically. A kill during recursive removal
    # leaves only a subset of the approved tree under this dedicated name.
    if (!file.rename(path, trash)) {
      stop(
        "Could not stage approved payload ",
        asset,
        " for removal.",
        call. = FALSE
      )
    }
    moved <- TRUE
  }
  if (moved) {
    if (
      !identical(.prune_identity(trash), identity) ||
        is.na(.prune_verify(root, staged, expected, hashing, partial = TRUE))
    ) {
      stop("Staged retention payload changed at ", staged, ".", call. = FALSE)
    }
    if (
      unlink(trash, recursive = TRUE, expand = FALSE) != 0L ||
        .prune_exists(trash)
    ) {
      stop("Could not remove approved payload ", asset, ".", call. = FALSE)
    }
  }
}

.prune_remove_journal <- function(path) {
  if (unlink(path, expand = FALSE) != 0L || .prune_exists(path)) {
    stop("Retention completed. Resume to clear its journal.", call. = FALSE)
  }
}
