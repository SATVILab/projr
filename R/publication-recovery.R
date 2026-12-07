# A latest publication can replace bytes before it commits its metadata. Keep
# its undo information outside the R session's temporary directory, and use
# the abandoned claim to fence rollback until the old bytes are back.
.pub_journal_path <- function(type, remote) {
  rel <- file.path(
    ".projr",
    "publication-recovery",
    .stage_digest(list(type, .pub_place(type, remote)))
  )
  root <- .path_get()
  .path_check_no_links(root, rel)
  file.path(root, rel)
}

.pub_journal_update <- function(path, fields) {
  file <- .path_join_remote(path, "state.rds")
  tmp <- tempfile(tmpdir = path)
  on.exit(unlink(tmp, expand = FALSE), add = TRUE)
  state <- if (file.exists(file)) readRDS(file) else list()
  saveRDS(utils::modifyList(state, fields, keep.null = TRUE), tmp)
  if (!file.rename(tmp, file)) {
    stop("Could not save publication recovery state.", call. = FALSE)
  }
  invisible(NULL)
}

.pub_journal_start <- function(
  type,
  remote,
  prepared,
  local_state,
  s3_claim = NULL
) {
  path <- .pub_journal_path(type, remote)
  if (dir.exists(path)) {
    stop(
      "Publication recovery state already exists at ",
      path,
      ".",
      call. = FALSE
    )
  }
  fs::dir_create(dirname(path))
  stage <- tempfile(tmpdir = dirname(path))
  fs::dir_create(stage, mode = "0700")
  on.exit(unlink(stage, recursive = TRUE, expand = FALSE), add = TRUE)
  scope <- .pub_state$github
  .pub_journal_update(
    stage,
    list(
      owner = .pub_owner(),
      claim = switch(
        type,
        github = scope$claim_id,
        s3 = s3_claim,
        .build_lock_read(.build_lock_path(remote))
      ),
      release = if (type == "github") scope$release$id,
      local_state = local_state,
      run = Sys.getenv("PROJR_BUILD_UUID"),
      expected = .pub_pending_token(prepared)
    )
  )
  if (!file.rename(stage, path)) {
    stop("Could not install publication recovery state.", call. = FALSE)
  }
  if (type == "github") {
    scope$journal <- path
  }
  path
}

.pub_github_physical <- function(assets) {
  physical <- c(
    unlist(
      lapply(assets, function(asset) {
        if (!is.null(asset$member)) {
          return(NULL)
        }
        asset$parts %||% list(asset)
      }),
      recursive = FALSE,
      use.names = FALSE
    ),
    unname(attr(assets, "superseded"))
  )
  names(physical) <- vapply(physical, `[[`, "", "name")
  physical
}

.pub_owner <- function() {
  list(
    host = unname(Sys.info()[["nodename"]]),
    pid = Sys.getpid(),
    started = ps::ps_create_time(ps::ps_handle(Sys.getpid()))
  )
}

.pub_owner_exited <- function(owner) {
  if (!identical(owner$host, unname(Sys.info()[["nodename"]]))) {
    return(FALSE)
  }
  tryCatch(
    {
      process <- ps::ps_handle(owner$pid, owner$started)
      !ps::ps_is_running(process) || ps::ps_status(process) == "zombie"
    },
    no_such_process = function(e) TRUE,
    error = function(e) FALSE
  )
}

.pub_recover <- function(type, remote) {
  if (!type %in% c("local", "github", "s3")) {
    return(invisible(FALSE))
  }
  if (type == "local") {
    .prune_check_pending(remote)
  }
  path <- .pub_journal_path(type, remote)
  if (!dir.exists(path)) {
    return(invisible(FALSE))
  }
  state <- readRDS(.path_join_remote(path, "state.rds"))
  if (!isTRUE(state$quiescent) && !.pub_owner_exited(state$owner)) {
    stop("Publication recovery is pending at ", path, ".", call. = FALSE)
  }
  if (type == "github") {
    location <- .pub_github_location(remote)
    api <- .github_api_base()
    token <- .auth_get_github_pat_find(api)
    release <- .gh_read_release_all(location$repo, location$tag, token, api)
    release$assets <- .gh_asset_view(release$assets)
    claim <- release$assets[["projr-manifest.lock"]]$id
    if (!identical(release$id, state$release)) {
      stop(
        "The release changed since the interrupted publication.",
        call. = FALSE
      )
    }
  } else if (type == "s3") {
    claim <- .s3_read_claim(remote)
  } else {
    lock <- .build_lock_path(remote)
    claim <- .build_lock_read(lock)
  }
  if (!is.null(claim) && !identical(claim, state$claim)) {
    stop(
      "The archive claim changed since the interrupted publication.",
      call. = FALSE
    )
  }
  if (is.null(claim) && !isTRUE(state$finished)) {
    stop(
      "The interrupted publication's claim is missing. See ",
      path,
      ".",
      call. = FALSE
    )
  }
  .pub_journal_update(path, list(owner = .pub_owner(), quiescent = FALSE))
  on.exit(
    {
      if (dir.exists(path)) .pub_journal_update(path, list(quiescent = TRUE))
    },
    add = TRUE
  )
  if (!isTRUE(state$finished)) {
    if (!isTRUE(state$rolled_back)) {
      if (type == "github") {
        previous <- .pub_state$github
        on.exit(.pub_state$github <- previous, add = TRUE)
        .pub_state$github <- list2env(
          list(
            repo = location$repo,
            tag = location$tag,
            api = api,
            token = token,
            claim_id = claim,
            release = release,
            journal = path,
            backups = state$assets
          ),
          parent = emptyenv()
        )
        .pub_github_rollback(recovering = TRUE)
        .pub_state$github <- previous
      } else if (type == "s3") {
        .pub_s3_restore(path, remote)
      } else if (!is.null(state$local)) {
        .pub_local_restore(as.character(fs::path_real(remote)), state$local)
      }
      .pub_journal_update(path, list(rolled_back = TRUE))
    }
    .pub_recover_receipt(type, remote, state)
    .pub_journal_update(path, list(finished = TRUE))
  }
  if (!is.null(claim)) {
    if (type == "github") {
      .gh_release_asset_delete_id(location$repo, claim, api, token)
    } else if (type == "s3") {
      .s3_release_claim(remote, claim)
    } else {
      if (!identical(.build_lock_read(lock), claim)) {
        stop(
          "The local publication claim changed during recovery.",
          call. = FALSE
        )
      }
      unlink(lock, expand = FALSE)
      if (file.exists(lock)) stop("Could not remove ", lock, ".", call. = FALSE)
    }
  }
  if (type == "local" && !is.null(state$local)) {
    unlink(
      file.path(remote, ".projr", state$local$path),
      recursive = TRUE,
      expand = FALSE
    )
  }
  unlink(path, recursive = TRUE, expand = FALSE)
  # A failed first publication may leave only the private archive directory.
  if (type == "local") {
    .build_lock_remove_empty_dir(dirname(lock), !isTRUE(state$local_state))
  }
  where <- .pub_where(type, remote)
  .cli_info("Recovered interrupted publication at {where}")
  invisible(TRUE)
}

# Restoring old bytes may assign new GitHub IDs or S3 ETags. Refresh only
# the interrupted receipt, and only where it still expects the saved baseline.
.pub_recover_receipt <- function(type, remote, state) {
  if (type == "local" || !grepl("^[0-9a-fA-F-]{36}$", state$run)) {
    return(invisible(NULL))
  }
  path <- .path_join_remote(.pub_pending_root(), state$run)
  if (!dir.exists(path)) {
    return(invisible(NULL))
  }
  receipt <- .pub_pending_read(path)
  place <- .stage_digest(.pub_place(type, remote))
  seen <- .pub_seen(type, remote)
  token <- .pub_pending_token(list(history = list(seen = seen)))
  for (i in seq_along(receipt$destinations)) {
    dest <- receipt$destinations[[i]]
    if (
      identical(dest$place, place) && identical(dest$expected, state$expected)
    ) {
      receipt$destinations[[i]]$expected <- token
    }
  }
  .pub_pending_save(path, receipt)
  if (identical(.pub_state$pending$path, path)) {
    .pub_state$pending$receipt <- receipt
  }
  invisible(NULL)
}

.pub_check_read_claim <- function(type, root = NULL, assets = NULL) {
  if (type == "local") {
    .prune_check_pending(root)
  }
  claimed <- switch(
    type,
    local = file.exists(.build_lock_path(root)),
    s3 = .s3_exists(.s3_key(root, ".projr", "build.lock")),
    github = "projr-manifest.lock" %in% names(assets),
    FALSE
  )
  if (claimed) {
    stop(errorCondition(
      paste(
        "The archive has a publication claim and may contain an incomplete upload.",
        "Retry after the writer finishes or recover the publication from its original checkout."
      ),
      class = c("projr_build_locked", "projr_error"),
      call = NULL
    ))
  }
  invisible(NULL)
}

# Capture the inventory once, under the claim, before any journalled writes.
# Each key is journalled only on its first mutation, so the baseline stays
# valid for subsequent PUTs or deletes in this publication.
.pub_s3_journal <- function(path, remote) {
  keys <- .s3_list(remote)
  inventory <- list2env(
    stats::setNames(rep(list(TRUE), length(keys)), keys),
    parent = emptyenv()
  )
  list(path = path, inventory = inventory)
}

# Finish and hash each batch of backups before recording any mutation.
.pub_s3_backup <- function(keys) {
  journal <- .pub_state$s3_journal
  if (is.null(journal) || !length(keys)) {
    return(invisible(NULL))
  }
  keys <- unique(keys)
  ids <- vapply(keys, .stage_digest, "", USE.NAMES = FALSE)
  paths <- file.path(journal$path, paste0("object-", ids))
  pending <- !file.exists(paste0(paths, ".rds"))
  if (!any(pending)) {
    return(invisible(NULL))
  }
  keys <- keys[pending]
  paths <- paths[pending]
  present <- unlist(
    mget(keys, journal$inventory, ifnotfound = list(FALSE)),
    use.names = FALSE
  )
  existing <- which(present)
  for (batch in split(existing, ceiling(seq_along(existing) / 256L))) {
    if (.s3_get_many_enabled() && length(batch) > 1L) {
      .s3_get_many(keys[batch], paths[batch])
    } else {
      for (i in batch) {
        .s3_get(keys[[i]], paths[[i]])
      }
    }
  }
  checksums <- vector("list", length(keys))
  checksums[existing] <- as.list(.hash_file(
    paths[existing],
    engine = "cpp",
    cores = 1L,
    algorithm = "sha256",
    prefix = FALSE
  ))
  for (i in seq_along(keys)) {
    tmp <- tempfile(tmpdir = journal$path)
    saveRDS(list(key = keys[[i]], checksum = checksums[[i]]), tmp)
    if (!file.rename(tmp, paste0(paths[[i]], ".rds"))) {
      stop("Could not journal S3 object ", keys[[i]], ".", call. = FALSE)
    }
  }
  invisible(NULL)
}

.pub_s3_restore <- function(journal, remote) {
  records <- list.files(journal, "^object-.*[.]rds$", full.names = TRUE)
  saved <- lapply(records, readRDS)
  paths <- sub("[.]rds$", "", records)
  for (i in seq_along(saved)) {
    key <- saved[[i]]$key
    root <- .s3_key(remote)
    if (
      !.is_string(key) ||
        (nzchar(root) && !startsWith(key, paste0(root, "/"))) ||
        basename(paths[[i]]) != paste0("object-", .stage_digest(key)) ||
        key %in%
          c(
            .s3_key(root, ".projr/build.lock"),
            .s3_key(root, .pub_generation_key)
          )
    ) {
      stop("Invalid S3 publication backup key.", call. = FALSE)
    }
    checksum <- saved[[i]]$checksum
    if (is.null(checksum)) {
      next
    }
    .path_check_no_links(journal, basename(paths[[i]]))
    if (
      !fs::is_file(paths[[i]], follow = FALSE) ||
        !identical(digest::digest(file = paths[[i]], algo = "sha256"), checksum)
    ) {
      stop(
        "Missing or changed S3 publication backup for ",
        saved[[i]]$key,
        ".",
        call. = FALSE
      )
    }
  }
  .s3_delete(vapply(
    Filter(function(item) is.null(item$checksum), saved),
    `[[`,
    "",
    "key"
  ))
  for (i in seq_along(saved)) {
    item <- saved[[i]]
    if (!is.null(item$checksum)) {
      .s3_put(paths[[i]], item$key, checksum = TRUE, sha256 = item$checksum)
    }
  }
  invisible(NULL)
}

# The generation changes with the claim held, before any mutable bytes change,
# and survives rollback. A reader may miss the whole claim lifetime.
.pub_generation_key <- file.path(".projr", "publication-generation")

.pub_advance_generation <- function(
  type,
  root,
  generation = uuid::UUIDgenerate(use.time = FALSE)
) {
  if (!type %in% c("local", "s3")) {
    return(invisible(NULL))
  }
  path <- tempfile()
  on.exit(unlink(path))
  writeLines(generation, path)
  if (type == "local") {
    .pub_write_atomic(path, .path_join_remote(root, .pub_generation_key))
  } else {
    .s3_put(path, .s3_key(root, ".projr", "publication-generation"))
  }
}

.pub_read_generation <- function(type, root) {
  .pub_check_read_claim(type, root)
  generation <- if (type == "local") {
    .pub_local_generation(root)
  } else {
    .pub_seen(type, root, c(".projr/publication-generation", "VERSION"))
  }
  .pub_check_read_claim(type, root)
  generation
}

.pub_local_generation <- function(root) {
  path <- .path_join_remote(root, .pub_generation_key)
  list(
    generation = .remote_get_version_file_read(path),
    version = .remote_get_version_file_read(file.path(root, "VERSION")),
    retired = .prune_retired(root)
  )
}

.pub_check_source_generations <- function(sources) {
  for (source in sources) {
    if (is.null(source$pub_generation)) {
      next
    }
    current <- if (source$type == "local") {
      .pub_read_generation("local", source$root)
    } else {
      .with_s3_target(source$target, .pub_read_generation("s3", source$root))
    }
    if (!identical(source$pub_generation, current)) {
      stop(errorCondition(
        "The archive changed while it was being read. Retry the read.",
        class = c("projr_publication_conflict", "projr_error")
      ))
    }
  }
  invisible(NULL)
}
