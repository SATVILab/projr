# Publication records at a destination
# =====================================
#
# After every selected label reaches a destination, projr records the
# publication in two CSV files at that destination and regenerates the
# readable `VERSION` from them:
#
# - `VERSION-history.csv`: one row per directory label in a published build.
# - `BUILD-history.csv`: one row per completed publication.
#
# `VERSION-history.csv` is written before `BUILD-history.csv`, so a build is
# only published here once its build row exists. Directory rows whose run has
# no build row belong to an interrupted publication and are dropped on the
# next write. `VERSION` keeps the `Project: <version>` and
# `<label>: <version>[*]` lines that existing clients read.

.pub_files <- function() {
  c(dirs = "VERSION-history.csv", builds = "BUILD-history.csv")
}

.pub_dir_cols <- function() {
  c(
    "build_version",
    "run_id",
    "directory",
    "directory_version",
    "availability",
    "status",
    "basis",
    "verified_at",
    "asset"
  )
}

.pub_build_cols <- function() {
  c(
    "build_version",
    "run_id",
    "started_at",
    "finished_at",
    "published_at",
    "source_commit",
    "source_branch",
    "source_upstream",
    "source_git_remotes"
  )
}

.pub_time_utc <- function(time = Sys.time()) {
  format(time, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
}

.pub_empty_df <- function(cols) {
  as.data.frame(
    stats::setNames(rep(list(character()), length(cols)), cols),
    stringsAsFactors = FALSE
  )
}

# Per-label facts
# ---------------

# Summarise one label's send for the publication record. A label whose
# VERSION line keeps an earlier version reused that copy; its check is copied
# from the history when the record is written.
.pub_label_record <- function(
  label,
  type,
  yml_title,
  remote_list,
  implemented,
  path_dir_local
) {
  line <- .pub_version_line(implemented[["version_file"]], label)
  current <- .version_get()
  version <- line[["version"]] %||% current
  reused <- !identical(version, current)
  handle <- implemented[["remote_dest_full"]] %||%
    implemented[["remote_dest_empty"]] %||%
    remote_list[["remote_comp"]] %||%
    remote_list[["remote_dest_full"]] %||%
    remote_list[["remote_dest_empty"]]
  asset <- .pub_asset(type, handle, implemented[["remote_pre"]])
  empty <- if (reused) {
    grepl("-empty([.]zip)?$", asset)
  } else {
    # An empty directory may leave nothing at the destination.
    is.null(implemented[["remote_dest_full"]]) &&
      (!is.null(implemented[["remote_dest_empty"]]) ||
        !length(.pub_local_files(path_dir_local)))
  }
  trusted <- !isTRUE(line[["untrusted"]])
  exists_before <- !is.null(remote_list[["remote_dest_full"]]) ||
    !is.null(remote_list[["remote_dest_empty"]])
  list(
    directory = label,
    directory_version = version,
    availability = if (empty) "empty" else "available",
    status = if (trusted) "trusted" else "needs_checking",
    basis = .pub_basis(
      yml_title[["send"]][["strategy"]],
      yml_title[["send"]][["inspect"]],
      exists_before,
      remote_list[["version_comp"]],
      empty,
      trusted
    ),
    asset = asset,
    reused = reused,
    structure = yml_title[["structure"]],
    version_file = implemented[["version_file"]],
    remote_pre = implemented[["remote_pre"]]
  )
}

.pub_local_files <- function(path) {
  if (!dir.exists(path)) {
    return(character())
  }
  list.files(path, recursive = TRUE, all.files = TRUE)
}

.pub_version_line <- function(version_file, label) {
  pattern <- paste0("^", .regex_escape(label), ": ")
  line <- grep(pattern, version_file, value = TRUE)
  if (!length(line)) {
    return(list())
  }
  value <- trimws(sub(pattern, "", line[[1L]]))
  list(
    version = sub("^v", "", sub("[*]$", "", value)),
    untrusted = grepl("[*]$", value)
  )
}

.pub_asset <- function(type, handle, remote_pre) {
  if (is.null(handle)) {
    return("")
  }
  if (type == "github") {
    return(as.character(handle[["fn"]] %||% ""))
  }
  path <- as.character(handle)
  root <- as.character(remote_pre)
  if (!length(path) || !nzchar(path)) {
    return("")
  }
  if (type %in% c("s3", "hf")) {
    root <- .s3_key(root)
    path <- .s3_key(path)
    return(if (nzchar(root)) sub(paste0("^", root, "/"), "", path) else path)
  }
  rel <- as.character(fs::path_rel(path, root))
  if (startsWith(rel, "..")) path else rel
}

# How projr established (or could not establish) a match at upload.
.pub_basis <- function(
  strategy,
  inspect,
  exists_before,
  version_comp,
  empty,
  trusted
) {
  if (!exists_before) {
    return(
      if (empty) {
        "Projr recorded an empty directory at a new destination."
      } else {
        "Projr sent all files to a new destination."
      }
    )
  }
  basis <- switch(
    strategy %||% "",
    "sync-purge" = "Projr removed the earlier files and sent all files.",
    "sync-diff" = switch(
      inspect %||% "",
      "manifest" = if (!is.null(version_comp)) {
        "Projr used a trusted manifest to sync changes."
      } else {
        "Projr hashed the files at the destination to sync changes."
      },
      "file" = "Projr hashed the files at the destination to sync changes.",
      "Projr could not inspect the files already at the destination."
    ),
    "upload-all" = "The upload may have left older files in place.",
    "upload-missing" = paste(
      "Projr added only missing files; changed or extra files may remain."
    ),
    "Projr sent the files."
  )
  synced <- strategy %in% c("sync-purge", "sync-diff") && inspect != "none"
  if (!trusted && synced) {
    basis <- paste(
      "An earlier upload here could not be checked, and this send did not",
      "recheck every file."
    )
  }
  basis
}

# Run context
# -----------

.pub_run_context <- function() {
  id <- Sys.getenv("PROJR_BUILD_UUID")
  if (!nzchar(id)) {
    id <- uuid::UUIDgenerate(use.time = FALSE)
  }
  c(
    list(
      id = id,
      version = .version_get(),
      started = Sys.getenv("PROJR_BUILD_STARTED"),
      finished = Sys.getenv("PROJR_BUILD_FINISHED")
    ),
    .pub_state$git_context %||% .pub_git_context()
  )
}

# Commit, branch, upstream and credential-free fetch URLs of the checkout.
.pub_git_context <- function(root = .path_get()) {
  empty <- list(
    commit = "",
    branch = "",
    upstream = "",
    remotes = stats::setNames(character(), character())
  )
  if (
    !dir.exists(file.path(root, ".git")) &&
      !file.exists(file.path(root, ".git"))
  ) {
    return(empty)
  }
  if (.git_system_get() == "gert") {
    if (!requireNamespace("gert", quietly = TRUE)) {
      return(empty)
    }
    info <- tryCatch(gert::git_info(repo = root), error = function(e) NULL)
    if (is.null(info)) {
      return(empty)
    }
    remotes <- gert::git_remote_list(repo = root)
    return(list(
      commit = info$commit %||% "",
      branch = info$shorthand %||% "",
      upstream = info$upstream %||% "",
      remotes = stats::setNames(
        .pub_strip_credentials(remotes$url),
        remotes$name
      )
    ))
  }
  git <- function(...) {
    result <- processx::run("git", c("-C", root, ...), error_on_status = FALSE)
    if (result$status == 0L) {
      strsplit(trimws(result$stdout), "\n", fixed = TRUE)[[1L]]
    }
  }
  commit <- git("rev-parse", "HEAD")
  branch <- git("symbolic-ref", "--quiet", "--short", "HEAD")
  upstream <- if (length(branch)) {
    git("rev-parse", "--abbrev-ref", "--symbolic-full-name", "@{u}")
  }
  names <- git("remote")
  urls <- vapply(
    names,
    function(name) {
      url <- git("remote", "get-url", name)
      if (length(url)) .pub_strip_credentials(url[[1L]]) else ""
    },
    character(1L)
  )
  list(
    commit = commit[1L] %||% "",
    branch = branch[1L] %||% "",
    upstream = upstream[1L] %||% "",
    remotes = stats::setNames(urls, names)
  )
}

.pub_strip_credentials <- function(url) {
  scheme <- "[A-Za-z][A-Za-z0-9+.-]*://"
  url <- gsub(paste0("(", scheme, ")[^/?#[:space:]]*@"), "\\1", url)
  gsub(paste0("(", scheme, "[^?#[:space:]]*)[?#][^[:space:]]*"), "\\1", url)
}

.pub_remotes_json <- function(remotes) {
  if (!length(remotes)) {
    return("{}")
  }
  as.character(jsonlite::toJSON(as.list(remotes), auto_unbox = TRUE))
}

.pub_remotes_parse <- function(json) {
  if (is.na(json) || !nzchar(json)) {
    return(stats::setNames(character(), character()))
  }
  value <- tryCatch(jsonlite::fromJSON(json), error = function(e) list())
  if (!length(value)) {
    return(stats::setNames(character(), character()))
  }
  unlist(value)
}

# Reading and writing the records
# -------------------------------

.pub_github_location <- function(remote_pre) {
  list(
    repo = .gh_repo_get(),
    tag = .remote_misc_github_tag_format(remote_pre[["tag"]])
  )
}

# Download the existing records into `workspace` and read them. Damaged or
# inconsistent history stops the publication rather than being replaced: a
# fresh history would silently discard the record of earlier builds.
# `seen` records what was read, so `.pub_upload()` can refuse to replace a file
# another writer changed in the meantime.
.pub_read <- function(
  type,
  remote_pre,
  workspace,
  check_claim = FALSE,
  resuming = FALSE
) {
  if (type == "hf") {
    # Stop before the build if another publication is under way there.
    .hf_helper_check()
    if (!resuming) .hf_check_not_publishing(remote_pre)
  }
  files <- .pub_files()
  if (type == "github") {
    location <- .pub_github_location(remote_pre)
    scope <- .pub_github_scope(location$repo, location$tag)
    token <- scope$token %||% .auth_get_github_pat_find()
    release <- scope$release %||%
      .gh_read_release(
        location$repo,
        location$tag,
        token,
        check_claim = check_claim && is.null(scope)
      )
    seen <- .pub_github_ids(release$assets)
  } else {
    seen <- .pub_seen(type, remote_pre)
  }
  present <- intersect(files, names(seen))
  if (type == "github") {
    for (fn in present) {
      .remote_file_get_all_github_httr(
        location$repo,
        location$tag,
        fn,
        workspace,
        token = token,
        asset = release$assets[[fn]]
      )
    }
  } else if (type == "s3") {
    for (fn in present) {
      .s3_get(.s3_key(remote_pre, fn), file.path(workspace, fn))
    }
  } else if (type == "hf") {
    .hf_get_many(
      .hf_key_vec(file.path(remote_pre, present)),
      file.path(workspace, present)
    )
  } else {
    for (fn in present) {
      fs::file_copy(file.path(remote_pre, fn), file.path(workspace, fn))
    }
  }
  where <- .pub_where(type, remote_pre)
  read <- function(fn, cols) {
    path <- file.path(workspace, fn)
    if (!file.exists(path)) {
      return(.pub_empty_df(cols))
    }
    out <- tryCatch(
      utils::read.csv(
        path,
        colClasses = "character",
        na.strings = character(),
        check.names = FALSE
      ),
      error = function(e) NULL
    )
    if (is.null(out) || !all(cols %in% names(out))) {
      .pub_damaged(fn, " is unreadable", where)
    }
    out[cols]
  }
  history <- list(
    dirs = read(files[["dirs"]], .pub_dir_cols()),
    builds = read(files[["builds"]], .pub_build_cols()),
    seen = seen
  )
  # Only VERSION-history.csv means the first publication here was interrupted
  # before its build row; its rows are dropped when this build is recorded.
  if (files[["builds"]] %in% present && !files[["dirs"]] %in% present) {
    .pub_damaged(
      files[["builds"]],
      " exists without VERSION-history.csv",
      where
    )
  }
  orphans <- setdiff(history$builds$run_id, history$dirs$run_id)
  if (length(orphans)) {
    .pub_damaged(
      files[["builds"]],
      paste0(
        " lists ",
        length(orphans),
        " run(s) with no rows in VERSION-history.csv"
      ),
      where
    )
  }
  history
}

.pub_where <- function(type, remote_pre) {
  if (type == "github") {
    location <- .pub_github_location(remote_pre)
    if (.zen_active()) {
      return(paste0("Zenodo deposition ", sub("-", " ", location$tag)))
    }
    return(paste0("GitHub release ", location$tag, " in ", location$repo))
  }
  if (type == "s3") {
    root <- .s3_key(remote_pre)
    return(paste0("s3://", .s3_bucket(), if (nzchar(root)) paste0("/", root)))
  }
  if (type == "hf") {
    return(.hf_where(remote_pre))
  }
  as.character(remote_pre)
}

# Stable across titles that resolve to the same physical archive.
.pub_place <- function(type, remote) {
  switch(
    type,
    local = .path_resolve_links(remote),
    s3 = .dest_overlap_place(
      type,
      utils::modifyList(.s3_target(), list(id = remote))
    ),
    github = {
      location <- .pub_github_location(remote)
      paste0(
        .dest_github_target_key(location$repo, location$tag),
        "/",
        .gh_prefix() %||% ""
      )
    },
    .pub_where(type, remote)
  )
}

.pub_damaged <- function(fn, problem, where) {
  stop(errorCondition(
    paste0(
      fn,
      problem,
      " at ",
      where,
      ". projr does not replace a damaged publication history. Repair or ",
      "remove the file, then publish again. Nothing has been sent."
    ),
    class = c("projr_publication_history", "projr_error"),
    call = NULL
  ))
}

# Compare the completed version and history, including older VERSION-only archives.
.pub_seen <- function(type, remote_pre, files = NULL) {
  if (is.null(files)) {
    files <- c(.pub_files(), "VERSION", if (type == "local") .prune_ledger_key)
  }
  if (type == "github") {
    location <- .pub_github_location(remote_pre)
    assets <- .remote_get_info_github_httr(location$repo, location$tag)
    return(.pub_github_ids(assets))
  }
  if (type == "s3") {
    etags <- lapply(files, function(fn) .s3_etag(.s3_key(remote_pre, fn)))
    names(etags) <- files
    return(Filter(Negate(is.null), etags))
  }
  if (type == "hf") {
    blobs <- lapply(files, function(fn) .hf_blob(.hf_key(remote_pre, fn)))
    names(blobs) <- files
    return(Filter(Negate(is.null), blobs))
  }
  if (.prune_ledger_key %in% files) {
    .path_check_no_links(remote_pre, .prune_ledger_key)
  }
  paths <- file.path(remote_pre, files)
  present <- files[file.exists(paths)]
  stats::setNames(
    lapply(file.path(remote_pre, present), .pub_file_bytes),
    present
  )
}

# Called while holding the destination claim, before sending the first label.
.pub_check_observation <- function(type, prepared) {
  if (is.null(prepared)) {
    return(NULL)
  }
  remote <- prepared$remote_pre
  seen <- prepared$history$seen
  observed <- .pub_seen(type, remote)
  for (name in union(names(observed), names(seen))) {
    if (!identical(seen[[name]], observed[[name]])) {
      lines <- tryCatch(
        .remote_get_version_file(type, remote),
        error = function(e) character()
      )
      version <- .pub_version_line(lines, "Project")$version
      if (
        is.null(version) &&
          length(lines) == 1L &&
          grepl("^v?[0-9]+([.-][0-9]+)*$", lines)
      ) {
        version <- .version_v_rm(lines)
      }
      branch <- .git_branch_get()
      stop(errorCondition(
        paste0(
          name,
          " changed at ",
          .pub_where(type, remote),
          " after preflight for ",
          .version_get_v(),
          if (.is_string(branch)) paste0(" on branch ", branch),
          if (!is.null(version)) paste0(". The archive now records v", version),
          ". No payload was sent to this destination. Keep your source edits, ",
          "integrate the winning build, then build the next version."
        ),
        class = c("projr_publication_conflict", "projr_error"),
        call = NULL
      ))
    }
  }
  observed
}

.pub_github_ids <- function(assets) {
  files <- c(.pub_files(), "VERSION.zip", "manifest.zip", "CHANGELOG.zip")
  assets <- Filter(function(x) x$name %in% files, assets)
  stats::setNames(
    # Zenodo files compare by checksum: a new version copies them under new IDs.
    lapply(assets, function(x) {
      as.character(x$checksum %||% x$bundle$checksum %||% x$id)
    }),
    vapply(assets, function(x) x$name, character(1L))
  )
}

.pub_file_bytes <- function(path) {
  readBin(path, "raw", n = file.size(path))
}

# Labels a build could have published here, for "not published" rows.
.pub_eligible_labels <- function() {
  setdiff(
    .opt_dir_get_label(NULL),
    c("project", .yml_dir_get_label_scripts(NULL))
  )
}

.pub_dirs_update <- function(dirs, builds, records, run) {
  completed <- builds$run_id
  # Directory rows of runs that never completed here are dropped.
  dirs <- dirs[dirs$run_id %in% c(completed, run$id), , drop = FALSE]
  rows <- lapply(records, function(record) {
    row <- list(
      build_version = run$version,
      run_id = run$id,
      directory = record$directory,
      directory_version = record$directory_version,
      availability = record$availability,
      status = record$status,
      basis = record$basis,
      verified_at = "",
      asset = record$asset
    )
    # An empty directory leaves no VERSION line, so reuse the previous empty
    # copy when the last completed build here also recorded it as empty.
    if (identical(record$availability, "empty") && !isTRUE(record$reused)) {
      earlier <- dirs[
        dirs$directory == record$directory & dirs$run_id %in% completed,
        ,
        drop = FALSE
      ]
      if (nrow(earlier)) {
        last <- earlier[which.max(match(earlier$run_id, completed)), ]
        if (identical(last$availability, "empty")) {
          row$directory_version <- last$directory_version
          row$status <- last$status
          row$basis <- last$basis
          row$verified_at <- last$verified_at
        }
      }
    }
    if (isTRUE(record$reused)) {
      prior <- dirs[
        dirs$directory == record$directory &
          dirs$directory_version == record$directory_version &
          dirs$availability != "not_published" &
          dirs$run_id %in% completed,
        ,
        drop = FALSE
      ]
      if (nrow(prior)) {
        prior <- prior[nrow(prior), , drop = FALSE]
        row$status <- prior$status
        row$basis <- prior$basis
        row$verified_at <- prior$verified_at
        if (!nzchar(row$asset)) row$asset <- prior$asset
      } else {
        row$basis <- "Recorded before projr kept publication history."
      }
    }
    as.data.frame(row, stringsAsFactors = FALSE)
  })
  new <- do.call(rbind, rows)
  # A destination shared by several remotes fills one build row.
  this_run <- dirs[dirs$run_id == run$id, , drop = FALSE]
  published <- this_run$directory[this_run$availability != "not_published"]
  missing <- setdiff(
    .pub_eligible_labels(),
    c(new$directory, published)
  )
  if (length(missing)) {
    new <- rbind(
      new,
      data.frame(
        build_version = run$version,
        run_id = run$id,
        directory = missing,
        directory_version = "",
        availability = "not_published",
        status = "",
        basis = "",
        verified_at = "",
        asset = "",
        stringsAsFactors = FALSE
      )
    )
  }
  dirs <- dirs[
    !(dirs$run_id == run$id & dirs$directory %in% new$directory),
    ,
    drop = FALSE
  ]
  # At a latest destination, a new copy replaces older copies of a directory.
  if (identical(records[[1L]]$structure, "latest")) {
    for (i in which(new$availability %in% c("available", "empty"))) {
      old <- dirs$directory == new$directory[[i]] &
        dirs$availability %in% c("available", "empty") &
        dirs$directory_version != new$directory_version[[i]]
      dirs$availability[old] <- "replaced"
    }
  }
  rownames(new) <- NULL
  out <- rbind(dirs, new[.pub_dir_cols()])
  rownames(out) <- NULL
  out
}

.pub_builds_update <- function(builds, run) {
  previous <- builds[builds$run_id == run$id, , drop = FALSE]
  row <- data.frame(
    build_version = run$version,
    run_id = run$id,
    started_at = run$started,
    finished_at = run$finished,
    published_at = .pub_time_utc(),
    source_commit = run$commit,
    source_branch = run$branch,
    source_upstream = run$upstream,
    source_git_remotes = .pub_remotes_json(run$remotes),
    stringsAsFactors = FALSE
  )
  # A retried or shared publication keeps the analysis times of its run.
  if (nrow(previous)) {
    row$started_at <- previous$started_at[[1L]]
    row$finished_at <- previous$finished_at[[1L]]
  }
  out <- rbind(builds[builds$run_id != run$id, , drop = FALSE], row)
  rownames(out) <- NULL
  out
}

# Claim a destination, as projcli does: GitHub's `projr-manifest.lock` asset,
# or `<destination>/.projr/build.lock` locally. Returns the release function.
# With `shared = TRUE` (a whole publication), this session's later metadata
# writes to the same release use the claim instead of taking their own.
# For a Hugging Face repository, the claim is the publication's opening commit
# (`.hf_publish_open()`), and `.pub_finish()` makes its closing commit.
.pub_claim <- function(type, remote_pre, shared = FALSE, labels = NULL) {
  if (type == "github") {
    location <- .pub_github_location(remote_pre)
    stage <- .dir_create_tmp_random()
    on.exit(unlink(stage, recursive = TRUE), add = TRUE)
    lock_file <- file.path(stage, "projr-manifest.lock")
    writeLines(uuid::UUIDgenerate(), lock_file)
    api <- .github_api_base()
    token <- .auth_get_github_pat_find(api)
    claim <- tryCatch(
      .gh_release_asset_upload_httr(
        location$repo,
        location$tag,
        lock_file,
        overwrite = FALSE,
        api_url = api,
        token = token
      ),
      error = function(e) {
        stop(
          "Could not claim projr-manifest.lock on ",
          location$repo,
          " at ",
          location$tag,
          ". Retry after the active writer finishes. ",
          conditionMessage(e),
          call. = FALSE
        )
      }
    )
    key <- paste(location$repo, location$tag)
    previous <- .pub_state$github
    if (shared) {
      scope <- list2env(
        list(
          repo = location$repo,
          tag = location$tag,
          api = api,
          claim_id = claim$id,
          token = token
        ),
        parent = emptyenv()
      )
      # Observe the release after acquiring the claim. Delete by ID thereafter.
      scope$release <- tryCatch(
        .gh_release_for_upload(scope$repo, scope$tag, scope$api, token),
        error = function(e) {
          .gh_release_asset_delete_id(scope$repo, claim$id, api, token)
          stop(e)
        }
      )
      if (
        !identical(scope$release$assets[["projr-manifest.lock"]]$id, claim$id)
      ) {
        stop(
          "GitHub publication claim changed during acquisition.",
          call. = FALSE
        )
      }
      .pub_state$github <- scope
      .pub_state$claimed <- c(.pub_state$claimed, key)
    }
    return(function(keep = FALSE) {
      if (shared) {
        on.exit(.pub_state$github <- previous, add = TRUE)
        .pub_state$claimed <- setdiff(.pub_state$claimed, key)
      }
      if (!keep) {
        .gh_release_asset_delete_id(location$repo, claim$id, api, token)
      }
      invisible(NULL)
    })
  }
  if (type == "s3") {
    return(.s3_claim(remote_pre))
  }
  if (type == "hf") {
    return(.hf_publish_open(remote_pre, labels))
  }
  root <- as.character(remote_pre)
  fs::dir_create(root)
  .build_lock_acquire(root, what = paste0("local destination ", root))
}

# Complete a publication whose files and records are all written. Only a
# Hugging Face repository has anything left to do: its closing commit and tag.
.pub_finish <- function(type, remote_pre) {
  if (type == "hf") {
    .hf_publish_close()
  }
  invisible(TRUE)
}

# Publications this session currently holds a GitHub claim for.
.pub_state <- new.env(parent = emptyenv())

.pub_claimed <- function(repo, tag) {
  paste(repo, tag) %in% .pub_state$claimed
}

# Read and check the destination's history before any label is sent.
.pub_prepare <- function(
  type,
  remote_pre,
  claim_root = NULL,
  resuming = FALSE
) {
  if (type == "local") {
    .prune_check_pending(claim_root %||% remote_pre)
  }
  if (!is.null(claim_root) && type == "local") {
    marker <- .build_lock_path(claim_root)
    if (
      (file.exists(marker) || fs::link_exists(marker)) &&
        !.build_lock_is_own(marker)
    ) {
      .pub_preflight_locked(type, claim_root, marker)
    }
  }
  if (!is.null(claim_root) && type == "s3") {
    marker <- .s3_key(claim_root, ".projr", "build.lock")
    if (.s3_exists(marker)) {
      .pub_preflight_locked(type, claim_root, marker)
    }
  }
  workspace <- .dir_create_tmp_random()
  history <- tryCatch(
    .pub_read(
      type,
      remote_pre,
      workspace,
      check_claim = !is.null(claim_root),
      resuming = resuming
    ),
    error = function(e) {
      unlink(workspace, recursive = TRUE)
      stop(e)
    }
  )
  list(
    type = type,
    remote_pre = remote_pre,
    place = .pub_place(type, remote_pre),
    workspace = workspace,
    history = history
  )
}

# Read and check every publishing destination's history before the build
# changes anything, so damaged history stops it before any analysis runs. The
# reads are kept for `.dest_send_title()`, which compares them with the
# destination again before replacing anything.
.pub_check_destinations <- function(
  bump_component,
  archive_github,
  archive_local,
  always_archive,
  version
) {
  if (!.dest_send_check(bump_component)) {
    return(invisible(FALSE))
  }
  .pub_clear_prepared()
  for (type in .dest_send_get_type(archive_github, archive_local)) {
    archive_type <- .dest_send_get_archive_type(
      type,
      archive_github,
      archive_local
    )
    titles <- .dest_send_publish_titles(
      type,
      bump_component,
      archive_type,
      always_archive
    )
    for (title in titles) {
      target <- .yml_dest_get_title_complete(
        title,
        type,
        NULL,
        archive_type,
        always_archive
      )
      content <- .dest_send_title_get_content(title, type, archive_type)
      .pub_prepare_target(type, title, target, content, version)
    }
  }
  invisible(TRUE)
}

.pub_preflight_locked <- function(type, remote_pre, marker) {
  stop(
    "Publication is claimed at ",
    .pub_where(type, remote_pre),
    ". Marker: ",
    marker,
    ". ",
    .build_archive_claim_advice(),
    class = "projr_build_locked",
    call. = FALSE
  )
}

.pub_prepare_target <- function(type, title, target, content, version) {
  .with_remote_target(type, target, {
    if (type == "s3") {
      .s3_check_conditional_put(.s3_client()$put_object)
    }
    remote_pre <- .pub_remote_pre(type, target, content[[1L]])
    claim_root <- remote_pre
    if (identical(target$structure, "cas")) {
      remote_pre <- .cas_accounting(type, remote_pre)
    }
    recovered <- !identical(target$structure, "cas") &&
      .pub_recover(type, remote_pre)
    resuming <- type == "hf" && .hf_is_bucket() && .hf_bucket_resume(remote_pre)
    # Check the physical root, even when CAS metadata lives below it.
    prepared <- .pub_prepare(
      type,
      remote_pre,
      claim_root = claim_root,
      resuming = resuming
    )
    if (type == "local") {
      prepared$retired <- .prune_retired(remote_pre, prepared$history$builds)
      .prune_assert_active(version, prepared$retired, remote_pre)
    }
    prepared$recovered <- recovered
    .pub_state$prepared[[paste0(type, ":", title)]] <- prepared
    if (identical(target$structure, "cas")) {
      opened <- .cas_open(
        type,
        target,
        title,
        prepared$workspace,
        .path_get()
      )
      prepared$cas_keys <- as.character(.cas_store_access(
        opened$store
      )$list())
      # All earlier projr publication rows must still be reachable from the
      # trusted base, even if the selected checkout is behind another writer.
      history <- prepared$history$dirs
      published <- history$asset[
        history$run_id %in% prepared$history$builds$run_id
      ]
      required <- unique(published[startsWith(
        published,
        "tree-snapshots/v1/"
      )])
      if (length(setdiff(required, prepared$cas_keys))) {
        stop(
          "CAS publication history names a snapshot missing from the selected store or checkout locator. Restore the latest verified store and locator before publishing.",
          call. = FALSE
        )
      }
      .pub_state$prepared[[paste0(type, ":", title)]] <- prepared
    }
  })
}

# The destination root shared by every label's records.
.pub_remote_pre <- function(type, target, label) {
  .remote_final_get(
    type,
    target[["id"]],
    label,
    target[["structure"]],
    target[["path"]],
    target[["path-append-label"]],
    NULL,
    TRUE,
    FALSE
  )
}

# Hand over (and forget) the pre-build read for one destination.
.pub_take_prepared <- function(type, title) {
  key <- paste0(type, ":", title)
  prepared <- .pub_state$prepared[[key]]
  .pub_state$prepared[[key]] <- NULL
  prepared
}

# A nested command can publish to its own destinations without replacing the
# preflight observations that its caller must still compare under the claim.
.pub_prepared_scope <- function() {
  outer <- .pub_state$prepared
  .pub_state$prepared <- list()
  function() {
    .pub_clear_prepared()
    .pub_state$prepared <- outer
  }
}

.pub_clear_prepared <- function() {
  for (prepared in .pub_state$prepared) {
    unlink(prepared$workspace, recursive = TRUE, expand = FALSE)
  }
  .pub_state$prepared <- list()
  invisible(NULL)
}

# Record this publication: directory rows, then the build row, then VERSION.
.pub_write <- function(
  type,
  target,
  records,
  prepared,
  publish_snapshot = NULL
) {
  records <- Filter(
    function(x) is.list(x) && !is.null(x[["remote_pre"]]),
    records
  )
  if (!length(records) || is.null(prepared)) {
    return(invisible(FALSE))
  }
  remote_pre <- prepared$remote_pre
  workspace <- prepared$workspace
  history <- prepared$history
  transfer <- .pub_state$transfer
  if (identical(transfer$type, type) && length(transfer$manifests)) {
    .remote_write_manifest(type, remote_pre, do.call(rbind, transfer$manifests))
    .remote_write_changelog(type, remote_pre)
  }
  run <- .pub_run_context()
  dirs <- .pub_dirs_update(history$dirs, history$builds, records, run)
  builds <- .pub_builds_update(history$builds, run)
  files <- .pub_files()
  .pub_upload(type, remote_pre, workspace, files[["dirs"]], dirs, history$seen)
  if (!is.null(publish_snapshot)) {
    publish_snapshot()
  }
  .pub_upload(
    type,
    remote_pre,
    workspace,
    files[["builds"]],
    builds,
    history$seen
  )
  lines <- records[[length(records)]]$version_file
  if (identical(transfer$type, type)) {
    lines <- .version_file_update_project_version(lines)
  }
  legacy <- .pub_legacy_lines(lines)
  version_file <- .pub_render(
    dirs,
    builds,
    .pub_links(type, remote_pre),
    legacy
  )
  scope <- .pub_state$github
  if (type == "github" && !is.null(scope$workspace)) {
    # A failed latest publication may have already replaced the payload
    # while VERSION and its manifest still describe the previous bytes.
    markers <- grep("^# GitHub asset ", scope$version, value = TRUE)
    for (record in records) {
      if (record$structure != "latest") {
        next
      }
      prefix <- paste0(
        "# GitHub asset ",
        curl::curl_escape(record$directory),
        " "
      )
      markers <- markers[!startsWith(markers, prefix)]
      asset <- if (nzchar(record$asset)) scope$release$assets[[record$asset]]
      if (!is.null(asset$id)) markers <- c(markers, paste0(prefix, asset$id))
    }
    version_file <- c(version_file, markers)
  }
  if (type == "local") {
    version_file <- .prune_history(
      version_file,
      .prune_retired(remote_pre, builds)
    )
  }
  .remote_write_version_file(type, remote_pre, version_file)
  if (type == "github") {
    location <- .pub_github_location(remote_pre)
    .gh_bundle_flush(location$repo, location$tag)
  }
  invisible(TRUE)
}

# Replace a history file only if it is still the version that was read.
.pub_upload <- function(type, remote_pre, workspace, fn, df, seen) {
  dir_new <- file.path(workspace, "new")
  fs::dir_create(dir_new)
  utils::write.csv(df, file.path(dir_new, fn), row.names = FALSE, na = "")
  if (!identical(.pub_seen(type, remote_pre, fn)[[fn]], seen[[fn]])) {
    stop(errorCondition(
      paste0(
        fn,
        " at ",
        .pub_where(type, remote_pre),
        " changed while this build was publishing. Another writer may be ",
        "active. Check the destination, then publish again."
      ),
      class = c("projr_publication_conflict", "projr_error"),
      call = NULL
    ))
  }
  if (type == "github") {
    location <- .pub_github_location(remote_pre)
    .remote_replace_metadata_zip(
      location$repo,
      location$tag,
      file.path(dir_new, fn),
      file.path(workspace, fn)
    )
  } else if (type == "s3") {
    # A single PUT replaces an object atomically.
    .s3_put(file.path(dir_new, fn), .s3_key(remote_pre, fn))
  } else if (type == "hf") {
    # Staged for the publication's closing commit.
    .hf_put(file.path(dir_new, fn), .hf_key(remote_pre, fn))
  } else {
    .pub_write_atomic(file.path(dir_new, fn), file.path(remote_pre, fn))
  }
  invisible(TRUE)
}

# Copy beside the target, then rename over it, so readers never see a partial
# file.
.pub_write_atomic <- function(source, target) {
  temporary <- file.path(
    dirname(target),
    paste0(".", basename(target), ".", uuid::UUIDgenerate(), ".tmp")
  )
  on.exit(unlink(temporary), add = TRUE)
  if (!file.copy(source, temporary, overwrite = FALSE)) {
    stop("Cannot write ", target, ".", call. = FALSE)
  }
  if (!file.rename(temporary, target)) {
    stop("Cannot replace ", target, ".", call. = FALSE)
  }
  invisible(TRUE)
}

.pub_links <- function(type, remote_pre) {
  files <- .pub_files()
  if (type == "github") {
    location <- .pub_github_location(remote_pre)
    return(stats::setNames(
      paste0(
        "https://github.com/",
        location$repo,
        "/releases/download/",
        utils::URLencode(location$tag, reserved = TRUE),
        "/",
        vapply(files, .gh_asset_name, character(1L))
      ),
      names(files)
    ))
  }
  if (type == "s3") {
    keys <- .s3_key_vec(paste0(remote_pre, "/", files))
    return(stats::setNames(
      paste0("s3://", .s3_bucket(), "/", keys),
      names(files)
    ))
  }
  if (type == "hf") {
    return(stats::setNames(
      vapply(
        paste0(remote_pre, "/", files),
        .hf_where,
        character(1L),
        USE.NAMES = FALSE
      ),
      names(files)
    ))
  }
  stats::setNames(paste0("./", files), names(files))
}

# The `Project:` and `<label>: <version>[*]` lines existing clients read.
.pub_legacy_lines <- function(version_file) {
  lines <- grep(
    "^[^[:space:]:]+: v?[0-9][^[:space:]]*$",
    version_file,
    value = TRUE
  )
  project <- grep("^Project: ", lines, value = TRUE)
  c(project[1L][!is.na(project[1L])], setdiff(lines, project))
}

# The observed release is only reusable during this destination's publication.
.pub_github_scope <- function(repo, tag, api_url = NULL, token = NULL) {
  scope <- .pub_state$github
  if (
    !is.null(scope) &&
      identical(scope$repo, repo) &&
      identical(scope$tag, tag) &&
      identical(scope$api, .github_api_base(api_url)) &&
      (is.null(token) || identical(scope$token, token))
  ) {
    scope
  }
}

.gh_release_for_upload <- function(repo, tag, api_url, token) {
  release <- .gh_read_release(repo, tag, token, api_url)
  if (is.null(release)) {
    stop("Release not found: ", tag, " in ", repo, call. = FALSE)
  }
  if (!.is_string(release$upload_url)) {
    stop(
      "Invalid GitHub release upload URL for ",
      repo,
      " at ",
      tag,
      ".",
      call. = FALSE
    )
  }
  release
}

# Load the original archives once, keeping their bytes for metadata rollback.
.pub_github_stage <- function(remote_pre, prepared, observed) {
  scope <- .pub_state$github
  if (is.null(scope)) {
    return(invisible(NULL))
  }
  scope$workspace <- prepared$workspace
  scope$store <- file.path(scope$workspace, "manifests")
  .remote_manifest_download(scope$repo, scope$tag, scope$store)
  scope$version <- character()
  if ("VERSION.zip" %in% names(observed)) {
    source <- list(
      release = scope$release,
      repo = scope$repo,
      tag = scope$tag,
      credential = scope$token
    )
    archive <- .get_github_metadata(source, "VERSION.zip", scope$workspace)
    previous <- file.path(scope$workspace, "VERSION.zip")
    if (!identical(archive, previous)) {
      fs::file_copy(archive, previous)
    }
    if ("VERSION" %in% utils::unzip(archive, list = TRUE)$Name) {
      .size_check_zip(archive, "VERSION")
      utils::unzip(archive, files = "VERSION", exdir = scope$workspace)
      scope$version <- readLines(
        file.path(scope$workspace, "VERSION"),
        warn = FALSE
      )
    }
  }
  invisible(NULL)
}

# Save each asset before its first mutation in an ordinary latest publication.
.pub_github_backup <- function(scope, name, asset = NULL) {
  if (
    is.null(scope$backups) ||
      name %in% names(scope$backups) ||
      (identical(scope$structure, "archive") &&
        !name %in% c(.gh_bundle_name, .gh_bundle_member_names))
  ) {
    return(invisible(NULL))
  }
  asset <- asset %||% scope$release$assets[[name]]
  if (!is.null(asset$parts)) {
    for (part in asset$parts) {
      .pub_github_backup(scope, part$name, part)
    }
    return(invisible(NULL))
  }
  workspace <- scope$journal %||% scope$workspace
  checksum <- NULL
  previous <- if (!is.null(asset)) {
    size <- asset$size
    if (
      !.is_number(size) || !is.finite(size) || size < 0 || size != trunc(size)
    ) {
      stop("Invalid GitHub backup asset size.", call. = FALSE)
    }
    backup <- if (.zen_active()) {
      # Zenodo asset IDs are not numeric. The journal records the allocated
      # path, so avoid stacking a second full digest under its directory.
      assets <- fs::dir_create(.path_join_remote(workspace, "assets"))
      .dir_create_private("", assets)
    } else {
      .path_join_remote(workspace, paste0("assets/", .gh_resource_id(asset$id)))
    }
    path <- .remote_file_get_all_github_httr(
      scope$repo,
      scope$tag,
      name,
      backup,
      api_url = scope$api,
      token = scope$token,
      overwrite = FALSE,
      asset = asset,
      max_bytes = size
    )
    checksum <- digest::digest(file = path, algo = "sha256")
    if (
      file.size(path) != size ||
        (!is.null(asset$digest) &&
          !identical(asset$digest, paste0("sha256:", checksum)))
    ) {
      stop(
        "GitHub backup bytes do not match the listed asset: ",
        name,
        call. = FALSE
      )
    }
    path
  }
  scope$backups[[name]] <- list(
    id = asset$id,
    path = previous,
    checksum = checksum
  )
  if (!is.null(scope$journal)) {
    .pub_journal_update(scope$journal, list(assets = scope$backups))
  }
  invisible(NULL)
}

.pub_github_rollback <- function(recovering = FALSE) {
  scope <- .pub_state$github
  backups <- scope$backups
  if (!length(backups)) {
    return(invisible(NULL))
  }

  # Don't journal the rollback itself. Keep mutations scoped to observed IDs.
  scope$backups <- NULL
  current <- if (recovering) {
    scope$release
  } else {
    .gh_release_for_upload(scope$repo, scope$tag, scope$api, scope$token)
  }
  if (
    !identical(current$id, scope$release$id) ||
      !identical(current$assets[["projr-manifest.lock"]]$id, scope$claim_id)
  ) {
    stop(
      "GitHub release or publication claim changed during rollback.",
      call. = FALSE
    )
  }
  workspace <- scope$journal %||% scope$workspace
  for (previous in backups) {
    if (is.null(previous$path)) {
      next
    }
    .path_join_remote(workspace, fs::path_rel(previous$path, workspace))
    if (
      !fs::is_file(previous$path, follow = FALSE) ||
        !identical(
          digest::digest(file = previous$path, algo = "sha256"),
          previous$checksum
        )
    ) {
      stop("GitHub asset backup changed before rollback.", call. = FALSE)
    }
  }
  current$assets <- .pub_github_physical(current$assets)
  observed_assets <- .pub_github_physical(scope$release$assets)
  for (name in rev(names(backups))) {
    previous <- backups[[name]]
    asset <- current$assets[[name]]
    if (identical(asset$id, previous$id)) {
      next
    }
    observed <- observed_assets[[name]]
    if (!recovering && !identical(asset$id, observed$id)) {
      stop("GitHub asset changed during publication: ", name, call. = FALSE)
    }
    scope$release$assets[[name]] <- asset
    if (!is.null(previous$path)) {
      .gh_release_asset_upload_httr(
        scope$repo,
        scope$tag,
        previous$path,
        name,
        api_url = scope$api,
        token = scope$token
      )
    } else if (!is.null(asset)) {
      .gh_release_asset_delete_id(scope$repo, asset$id, scope$api, scope$token)
    }
  }
  invisible(NULL)
}

# Preserve just the selected latest labels and the metadata they share. Keep
# the copy beside the destination so rollback can move files back into place.
.pub_local_backup <- function(root, target, labels) {
  .path_check_no_links(root, ".projr")
  root <- as.character(fs::path_real(root))
  latest <- identical(target$structure %||% "latest", "latest")
  flat <- latest && !target[["path-append-label"]]
  entries <- function() {
    setdiff(list.files(root, all.files = TRUE, no.. = TRUE), ".projr")
  }
  selected <- if (flat) {
    entries()
  } else {
    unique(c(
      if (latest) c(labels, paste0(labels, "-empty")),
      "manifests",
      "manifest.csv",
      "VERSION",
      "CHANGELOG.md",
      unname(.pub_files())
    ))
  }
  backup <- new.env(parent = emptyenv())
  backup$path <- tempfile("publication-", tmpdir = file.path(root, ".projr"))
  backup$restored <- FALSE
  check_backup_path <- function() {
    .path_check_no_links(root, file.path(".projr", basename(backup$path)))
  }
  check_backup_path()
  if (!dir.create(backup$path, mode = "0700", showWarnings = FALSE)) {
    stop("Cannot create a private local publication backup.", call. = FALSE)
  }
  ready <- FALSE
  on.exit(
    if (!ready) unlink(backup$path, recursive = TRUE, expand = FALSE),
    add = TRUE
  )
  saved <- intersect(selected, entries())
  for (name in saved) {
    source <- file.path(root, name)
    .path_check_no_links(root, name)
    if (dir.exists(source)) {
      .hash_dir_files(source, allow_links = FALSE)
      fs::dir_copy(source, file.path(backup$path, name))
    } else {
      if (!fs::is_file(source, follow = FALSE)) {
        stop("Cannot back up a special file: ", source, call. = FALSE)
      }
      fs::file_copy(source, file.path(backup$path, name))
    }
  }
  signature <- .stage_directory(backup$path, algorithm = "sha256")
  if (!.is_string(signature)) {
    stop("Incomplete local publication backup.", call. = FALSE)
  }
  backup$state <- list(
    path = basename(backup$path),
    selected = selected,
    flat = flat,
    signature = signature
  )
  backup$restore <- function() {
    .pub_local_restore(root, backup$state)
    backup$restored <- TRUE
  }
  ready <- TRUE
  backup
}

.pub_local_restore <- function(root, state) {
  rel <- file.path(".projr", state$path)
  .path_check_no_links(root, rel)
  path <- .path_join_remote(root, rel)
  if (
    !.is_string(state$signature) ||
      !identical(.stage_directory(path, algorithm = "sha256"), state$signature)
  ) {
    stop(
      "Missing or changed local publication backup; current files retained.",
      call. = FALSE
    )
  }
  entries <- setdiff(list.files(root, all.files = TRUE, no.. = TRUE), ".projr")
  changes <- if (state$flat) entries else intersect(state$selected, entries)
  if (
    unlink(file.path(root, changes), recursive = TRUE, expand = FALSE) != 0L
  ) {
    stop("Original files retained in ", path, ".", call. = FALSE)
  }
  # Keep the backup intact until the claim is released, so another interruption
  # during recovery can repeat this operation.
  for (name in list.files(path, all.files = TRUE, no.. = TRUE)) {
    from <- .path_join_remote(path, name)
    to <- .path_join_remote(root, name)
    if (dir.exists(from)) fs::dir_copy(from, to) else fs::file_copy(from, to)
  }
  invisible(path)
}
