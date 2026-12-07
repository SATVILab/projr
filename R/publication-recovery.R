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
  file <- file.path(path, "state.rds")
  tmp <- tempfile(tmpdir = path)
  on.exit(unlink(tmp, expand = FALSE), add = TRUE)
  state <- if (file.exists(file)) readRDS(file) else list()
  saveRDS(utils::modifyList(state, fields, keep.null = TRUE), tmp)
  if (!file.rename(tmp, file)) {
    stop("Could not save publication recovery state.", call. = FALSE)
  }
  invisible(NULL)
}

.pub_journal_start <- function(type, remote, prepared, local_state) {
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
      owner = list(
        host = unname(Sys.info()[["nodename"]]),
        pid = Sys.getpid(),
        started = ps::ps_create_time(ps::ps_handle(Sys.getpid()))
      ),
      claim = if (type == "github") {
        scope$claim_id
      } else {
        .build_lock_read(.build_lock_path(remote))
      },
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

.pub_owner_exited <- function(owner) {
  if (!identical(owner$host, unname(Sys.info()[["nodename"]]))) {
    return(FALSE)
  }
  tryCatch(
    !ps::ps_is_running(ps::ps_handle(owner$pid, owner$started)),
    no_such_process = function(e) TRUE,
    error = function(e) FALSE
  )
}

.pub_recover <- function(type, remote) {
  if (!type %in% c("local", "github")) {
    return(invisible(FALSE))
  }
  path <- .pub_journal_path(type, remote)
  if (!dir.exists(path)) {
    return(invisible(FALSE))
  }
  state <- readRDS(file.path(path, "state.rds"))
  if (!.pub_owner_exited(state$owner)) {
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
  if (!isTRUE(state$finished)) {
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
    } else if (!is.null(state$local)) {
      .pub_local_restore(as.character(fs::path_real(remote)), state$local)
    }
    .pub_recover_receipt(type, remote, state)
    .pub_journal_update(path, list(finished = TRUE))
  }
  if (!is.null(claim)) {
    if (type == "github") {
      .gh_release_asset_delete_id(location$repo, claim, api, token)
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

# GitHub assigns new IDs when the original ZIPs are restored. Refresh only
# the interrupted receipt, and only where it still expects the saved baseline.
.pub_recover_receipt <- function(type, remote, state) {
  if (!grepl("^[0-9a-fA-F-]{36}$", state$run)) {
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
