# Hugging Face Hub repositories and Storage Buckets
# =================================================
#
# An `hf` remote keeps the local and S3 remotes' hierarchical layout (see
# `R/remote-local.R`) as paths in a Hugging Face dataset or model repository,
# under an optional `prefix`: `<prefix>/<label>/v<version>/<file>` for an
# archive, `<prefix>/<label>/...` for latest, with VERSION, manifests and the
# publication history at the prefix root. Buckets use the same object paths.
# As in S3, a "directory" exists when
# a file exists under it, and an empty version is a `.projr-empty` file.
#
# Transport is the official Python `huggingface_hub` (with `hf_xet`), run
# through the helper script `inst/python/projr_hf.py`. Every call goes through
# `.hf_helper_run()`, which runs `.hf_helper_command()`; tests mock these.
#
# Reads are pinned to one commit: within a `.with_hf_target()` scope, the
# first read resolves the revision's head and lists the files under the
# prefix, and later reads use that snapshot. Buckets list object sizes and
# Xet hashes instead of a commit and transfer by those hashes.
#
# Writes are staged in a session and committed with `parent_commit`, so a
# commit that lands in between stops projr (HTTP 412). A publication
# (`.hf_publish_open()`, `.hf_publish_close()`) uses bookend commits: an
# opening commit adds `<prefix>/.projr/publish.json`; payload goes up in
# batches of data commits; one closing commit holds every deletion, the
# manifests, VERSION, the publication records and the removal of
# `publish.json`; the closing commit is then tagged. Outside a publication,
# each backend operation commits once when it finishes. Buckets use native
# batches and finish publication under the marker (see R/remote-hf-bucket.R).

.hf_state <- new.env(parent = emptyenv())

# Evaluate `code` with `target` (a completed `remotes.hf.<title>` entry) as the
# repository that the backend functions address.
.with_hf_target <- function(target, code, snapshot = NULL) {
  previous <- .hf_state$target
  previous_snapshot <- .hf_state$snapshot
  .hf_state$target <- target
  .hf_state$snapshot <- snapshot
  on.exit(
    {
      .hf_state$target <- previous
      .hf_state$snapshot <- previous_snapshot
    },
    add = TRUE
  )
  force(code)
}

.hf_target <- function() {
  target <- .hf_state$target
  if (is.null(target)) {
    stop("No Hugging Face remote is selected.", call. = FALSE)
  }
  target
}

.hf_repo_type <- function(target = .hf_target()) {
  target[["repo-type"]] %||% "dataset"
}

.hf_is_bucket <- function(target = .hf_state$target) {
  identical(target[["repo-type"]], "bucket")
}

.hf_revision <- function(target = .hf_target()) {
  target[["revision"]] %||% "main"
}

.hf_prefix <- function(target = .hf_target()) {
  .hf_key(target[["prefix"]] %||% "")
}

.hf_target_key <- function(target = .hf_target()) {
  paste(
    target[["repo"]],
    .hf_repo_type(target),
    .hf_revision(target),
    .hf_prefix(target),
    sep = "\r"
  )
}

# Repository paths use `/` and have no leading `/` or `./`, like S3 keys.
.hf_key <- function(...) {
  .s3_key(...)
}

.hf_key_vec <- function(keys) {
  vapply(keys, .hf_key, character(1L), USE.NAMES = FALSE)
}

# Arguments that address the repository in every helper call. A remote's
# `token` names its token, which the helper resolves (HF_TOKEN_<NAME>, then
# the stored token of that name, then HF_TOKEN and the active login).
.hf_args <- function(target = .hf_target()) {
  list(
    repo = target[["repo"]],
    repo_type = .hf_repo_type(target),
    revision = if (!.hf_is_bucket(target)) .hf_revision(target),
    token_name = target[["token"]]
  )
}

# `hf://` address of a path, for messages and publication links.
.hf_where <- function(path = "", target = .hf_target()) {
  base <- paste0(
    "hf://",
    switch(
      .hf_repo_type(target),
      bucket = "buckets/",
      dataset = "datasets/",
      ""
    ),
    target[["repo"]]
  )
  if (!identical(.hf_revision(target), "main")) {
    base <- paste0(base, "@", .hf_revision(target))
  }
  path <- .hf_key(path)
  if (nzchar(path)) paste0(base, "/", path) else base
}

# ========================
# The helper
# ========================

# The bundled helper script.
.hf_script <- function() {
  script <- system.file("python", "projr_hf.py", package = "projr")
  if (!nzchar(script)) {
    stop("projr's Hugging Face helper script is missing.", call. = FALSE)
  }
  script
}

.hf_python_runner <- function(bucket) {
  script <- .hf_script()
  configured <- Sys.getenv("PROJR_PYTHON")
  python <- .python_find(
    if (nzchar(configured)) configured else c("python3", "python")
  )
  runner <- NULL
  if (nzchar(python)) {
    # -I: ignore PYTHON* variables, user site-packages and the working directory.
    candidate <- list(command = python, args = c("-I", script))
    minimum <- if (bucket) "2.6.0" else "1.0"
    if (is.null(.hf_runner_problem(candidate, minimum))) {
      runner <- candidate
    }
  }
  runner
}

# The command that runs the helper, chosen once per session: a Python that
# already has huggingface_hub (>= 1.0) and hf_xet (`PROJR_PYTHON`, else
# `python3`, else `python`), else uv, which provides a Python and the packages
# named in the script's PEP 723 header from its cache under projr's cache
# directory (see `.uv_env()`). Finding no uv, projr offers to install one (see
# `.uv_ensure()`).
.hf_helper_command <- function(bucket = .hf_is_bucket()) {
  cache <- if (bucket) "runner_bucket" else "runner"
  if (!is.null(.hf_state[[cache]])) {
    return(.hf_state[[cache]])
  }
  runner <- .hf_python_runner(bucket)
  if (is.null(runner)) {
    reason <- if (bucket) {
      "use Hugging Face buckets"
    } else {
      "use Hugging Face repositories"
    }
    uv <- .uv_ensure(reason)
    .uv_env_consent(reason, uv)
    runner <- list(
      command = uv,
      env = .uv_env(),
      # --no-config: ignore uv.toml and pyproject.toml settings (for example
      # another package index) in the working directory and its parents.
      args = c(.uv_script_args(uv), .hf_script())
    )
  }
  .hf_state[[cache]] <- runner
  runner
}

# The helper's environment: the session's, without credentials for other
# services, which the helper (and the packages it loads) never needs.
.hf_helper_env <- function() {
  env <- Sys.getenv()
  other <- "^(GITHUB_PAT|GITHUB_TOKEN|GH_TOKEN|GH_ENTERPRISE_TOKEN|AWS_|ZENODO_|OSF_|ACTIONS_RUNTIME_TOKEN|ACTIONS_ID_TOKEN_REQUEST_TOKEN|SSH_AUTH_SOCK)"
  env <- env[
    !grepl(other, names(env), ignore.case = .Platform$OS.type == "windows")
  ]
  endpoint <- Sys.getenv("HF_ENDPOINT")
  if (nzchar(endpoint)) {
    .https_origin(endpoint, "Hugging Face")
  }
  c(
    as.list(env),
    HF_HUB_DISABLE_PROGRESS_BARS = "1",
    HF_HUB_DISABLE_TELEMETRY = "1"
  ) |>
    unlist()
}

# Run one helper subcommand with `args` as JSON on stdin; return its parsed
# JSON result, or signal a classed error.
.hf_helper_run <- function(subcommand, args = list(), runner = NULL) {
  if (is.null(runner)) {
    runner <- if (identical(args$repo_type, "bucket")) {
      .hf_helper_command(bucket = TRUE)
    } else {
      .hf_helper_command()
    }
  }
  input <- tempfile(fileext = ".json")
  on.exit(unlink(input), add = TRUE)
  args <- Filter(Negate(is.null), args)
  json <- if (length(args)) {
    jsonlite::toJSON(args, auto_unbox = TRUE, null = "null", digits = NA)
  } else {
    "{}"
  }
  fs::file_create(input, mode = "0600")
  writeLines(json, input, useBytes = TRUE)
  result <- processx::run(
    runner$command,
    c(runner$args, subcommand),
    stdin = input,
    error_on_status = FALSE,
    wd = tempdir(),
    env = c(.hf_helper_env(), runner$env)
  )
  out <- tryCatch(
    jsonlite::fromJSON(result$stdout, simplifyVector = FALSE),
    error = function(e) NULL
  )
  if (!identical(as.integer(result$status), 0L) || !is.list(out)) {
    error <- if (is.list(out)) out$error else NULL
    message <- error$message %||%
      paste0(
        "The helper exited with status ",
        result$status,
        ". ",
        trimws(result$stderr)
      )
    # SDK and transfer errors may include signed URLs. Keep the status and
    # diagnostic text without embedding the request URL or a supplied token.
    message <- .http_error_text(message)
    message <- gsub("hf_[A-Za-z0-9]+", "<token>", message)
    if (.is_string(args$token)) {
      message <- gsub(args$token, "<token>", message, fixed = TRUE)
    }
    .hf_error(
      subcommand,
      error$type %||% "HelperError",
      error$status,
      message
    )
  }
  out
}

.hf_error <- function(subcommand, type, status, message) {
  status <- if (is.numeric(status)) as.integer(status) else NA_integer_
  class <- c(
    if (identical(status, 412L)) "projr_hf_conflict",
    if (identical(status, 404L) || grepl("NotFound", type)) {
      "projr_hf_not_found"
    },
    if (status %in% c(401L, 403L)) "projr_hf_auth",
    "projr_hf_error",
    "projr_error"
  )
  stop(errorCondition(
    paste0(
      "Hugging Face request '",
      subcommand,
      "' failed",
      if (!is.na(status)) paste0(" (HTTP ", status, ")"),
      ": ",
      type,
      ": ",
      message
    ),
    class = class,
    status = status,
    call = NULL
  ))
}

# Why `runner` cannot run the helper, or NULL when it can: it must import
# huggingface_hub (>= 1.0) and hf_xet.
.hf_runner_problem <- function(runner, minimum = "1.0") {
  out <- tryCatch(
    .hf_helper_run("check", runner = runner),
    error = function(e) e
  )
  if (inherits(out, "error")) {
    return(conditionMessage(out))
  }
  if (!.hf_version_at_least(out$huggingface_hub, minimum)) {
    return(paste0(
      "huggingface_hub ",
      out$huggingface_hub %||% "?",
      " is too old; version ",
      minimum,
      " or later is needed."
    ))
  }
  if (is.null(out$hf_xet)) {
    return("hf_xet is not installed.")
  }
  NULL
}

# Check once per runner that the helper runs, so a build stops before it runs
# rather than when it publishes.
.hf_helper_check <- function() {
  minimum <- if (.hf_is_bucket()) "2.6.0" else "1.0"
  runner <- tryCatch(.hf_helper_command(), error = function(e) e)
  key <- if (inherits(runner, "error")) {
    ""
  } else {
    paste(c(minimum, unlist(runner)), collapse = " ")
  }
  if (nzchar(key) && key %in% .hf_state$checked) {
    return(invisible(TRUE))
  }
  problem <- if (inherits(runner, "error")) {
    conditionMessage(runner)
  } else {
    .hf_runner_problem(runner, minimum)
  }
  if (!is.null(problem)) {
    stop(errorCondition(
      paste0(
        "Hugging Face remotes need either uv (which provides Python and the ",
        "packages itself; run projr_init_hf() or projr_uv_install()) or a ",
        "Python with huggingface_hub (>= ",
        minimum,
        ") and hf_xet ",
        "(`pip install \"huggingface_hub[hf_xet]\"` for PROJR_PYTHON, else ",
        "python3, else python). ",
        problem
      ),
      class = c("projr_hf_python", "projr_error"),
      call = NULL
    ))
  }
  .hf_state$checked <- c(.hf_state$checked, key)
  invisible(TRUE)
}

.hf_version_at_least <- function(version, minimum) {
  version <- sub("[^0-9.].*$", "", version %||% "")
  nzchar(version) &&
    utils::compareVersion(version, minimum) >= 0L
}

# ========================
# Reading: snapshots
# ========================

# The head of the revision and the files under the prefix at it.
.hf_snapshot_fetch <- function(
  target = .hf_target(),
  revision = .hf_revision(target)
) {
  args <- .hf_args(target)
  args$revision <- if (!.hf_is_bucket(target)) revision
  args$path <- .hf_prefix(target)
  out <- .hf_helper_run("snapshot", args)
  files <- out$files
  get <- function(field, default) {
    vapply(
      files,
      function(x) {
        value <- x[[field]]
        if (is.null(value)) default else as.character(value)
      },
      character(1L)
    )
  }
  list(
    key = .hf_target_key(target),
    oid = out$oid,
    bucket_state = out$bucket_state,
    files = data.frame(
      path = get("path", NA_character_),
      blob_id = get("blob_id", NA_character_),
      sha256 = get("sha256", NA_character_),
      size = as.numeric(get("size", NA_character_)),
      stringsAsFactors = FALSE
    )
  )
}

# This scope's snapshot, read on first use.
.hf_snapshot <- function() {
  target <- .hf_target()
  snapshot <- .hf_state$snapshot
  if (is.null(snapshot) || !identical(snapshot$key, .hf_target_key(target))) {
    snapshot <- .hf_snapshot_fetch(target)
    .hf_state$snapshot <- snapshot
  }
  snapshot
}

# The session writing to the selected repository, if any.
.hf_session <- function() {
  session <- .hf_state$session
  if (
    is.null(session) ||
      !identical(session$key, .hf_target_key(.hf_target()))
  ) {
    return(NULL)
  }
  session
}

# Every file path under the prefix, including staged changes.
.hf_paths <- function() {
  session <- .hf_session()
  if (!is.null(session)) {
    return(union(
      setdiff(session$remote$path, session$deletes),
      names(session$meta)
    ))
  }
  .hf_snapshot()$files$path
}

# All paths under `prefix` (a "directory").
.hf_list <- function(prefix) {
  prefix <- .hf_key(prefix)
  paths <- .hf_paths()
  if (nzchar(prefix)) {
    paths <- paths[startsWith(paths, paste0(prefix, "/"))]
  }
  paths
}

.hf_list_rel <- function(prefix) {
  keys <- .hf_list(prefix)
  prefix <- .hf_key(prefix)
  if (nzchar(prefix)) {
    keys <- substring(keys, nchar(prefix) + 2L)
  }
  keys
}

.hf_dir_exists <- function(prefix) {
  length(.hf_list(prefix)) > 0L
}

# An identifier of a file's current content (its Git blob ID, or a digest of
# a staged copy), or NULL if it does not exist.
.hf_blob <- function(key) {
  key <- .hf_key(key)
  session <- .hf_session()
  if (!is.null(session)) {
    if (key %in% names(session$meta)) {
      return(paste0("staged:", unname(tools::md5sum(session$meta[[key]]))))
    }
    if (key %in% session$deletes) {
      return(NULL)
    }
    files <- session$remote
  } else {
    files <- .hf_snapshot()$files
  }
  index <- match(key, files$path)
  if (is.na(index)) {
    return(NULL)
  }
  files$blob_id[[index]] %||% ""
}

.hf_exists <- function(key) {
  .hf_key(key) %in% .hf_paths()
}

# Download `keys` to `paths` as regular files, at the snapshot's commit.
# Staged files are copied from the stage.
.hf_get_many <- function(keys, paths) {
  keys <- .hf_key_vec(keys)
  if (!length(keys)) {
    return(invisible(paths))
  }
  missing <- setdiff(keys, .hf_paths())
  if (length(missing)) {
    stop(errorCondition(
      paste0("Not found in ", .hf_where(missing[[1L]])),
      class = c("projr_hf_not_found", "projr_hf_error", "projr_error"),
      call = NULL
    ))
  }
  session <- .hf_session()
  staged <- if (is.null(session)) {
    rep(FALSE, length(keys))
  } else {
    keys %in% names(session$meta)
  }
  for (i in which(staged)) {
    fs::dir_create(dirname(paths[[i]]))
    fs::file_copy(session$meta[[keys[[i]]]], paths[[i]], overwrite = TRUE)
  }
  if (any(!staged)) {
    snapshot <- if (is.null(session)) {
      .hf_snapshot()
    } else {
      list(oid = session$oid, files = session$remote)
    }
    sizes <- snapshot$files$size[match(keys[!staged], snapshot$files$path)]
    limit <- .size_limit()
    if (any(sizes > limit, na.rm = TRUE)) {
      stop(.size_limit_message("A Hugging Face file"), call. = FALSE)
    }
    args <- .hf_args()
    args$revision <- snapshot$oid
    args$path <- if (.hf_is_bucket()) .hf_prefix()
    args$bucket_state <- snapshot$bucket_state
    if (is.finite(limit)) {
      args$max_bytes <- limit
    }
    args$files <- lapply(which(!staged), function(i) {
      item <- list(
        path_in_repo = keys[[i]],
        dest = normalizePath(paths[[i]], winslash = "/", mustWork = FALSE)
      )
      if (.hf_is_bucket()) {
        index <- match(keys[[i]], snapshot$files$path)
        item$xet_hash <- snapshot$files$blob_id[[index]]
        item$size <- snapshot$files$size[[index]]
      }
      item
    })
    .hf_helper_run("download", args)
  }
  invisible(paths)
}

.hf_get <- function(key, path) {
  .hf_get_many(key, path)
}

# ========================
# Writing: sessions
# ========================

.hf_session_new <- function(target, snapshot) {
  session <- new.env(parent = emptyenv())
  session$target <- target
  session$key <- .hf_target_key(target)
  session$oid <- snapshot$oid
  session$remote <- snapshot$files
  session$meta <- list()
  session$deletes <- character()
  session$stage <- .dir_create_tmp_random()
  session$data_commits <- 0L
  session$publish <- FALSE
  session$closed <- FALSE
  session
}

# Run a write. Within a session (a publication), changes accumulate there;
# otherwise this write gets its own session, committed when it finishes.
.hf_writing <- function(code) {
  if (!is.null(.hf_session())) {
    return(force(code))
  }
  session <- .hf_session_new(.hf_target(), .hf_snapshot())
  previous <- .hf_state$session
  .hf_state$session <- session
  on.exit(
    {
      .hf_state$session <- previous
      unlink(session$stage, recursive = TRUE)
      # Later reads see the new head.
      .hf_state$snapshot <- NULL
    },
    add = TRUE
  )
  out <- force(code)
  .hf_commit_staged(session, "projr: update")
  out
}

# Limits on one data commit, so very many or very large files go up in
# several commits.
.hf_commit_caps <- function() {
  c(
    files = as.numeric(Sys.getenv("PROJR_HF_COMMIT_FILES", "500")),
    bytes = as.numeric(Sys.getenv("PROJR_HF_COMMIT_BYTES", 2 * 1024^3))
  )
}

# One commit on top of the session's last commit. A 412 means another commit
# landed in between.
.hf_session_commit <- function(session, operations, message) {
  if (.hf_is_bucket(session$target)) {
    .hf_helper_run(
      "commit",
      c(.hf_args(session$target), list(operations = operations))
    )
    return(invisible(NULL))
  }
  args <- c(
    .hf_args(session$target),
    list(parent = session$oid, message = message, operations = operations)
  )
  out <- tryCatch(
    .hf_helper_run("commit", args),
    projr_hf_conflict = function(e) {
      stop(errorCondition(
        paste0(
          .hf_where("", session$target),
          " changed while projr was writing to it: another commit landed on ",
          .hf_revision(session$target),
          ". Another writer may be active. Check the repository, then ",
          "publish again."
        ),
        class = c("projr_publication_conflict", "projr_error"),
        parent = e,
        call = NULL
      ))
    }
  )
  session$oid <- out$oid
  invisible(out$oid)
}

.hf_op_add <- function(key, path) {
  list(
    op = "add",
    path_in_repo = key,
    path = normalizePath(path, winslash = "/", mustWork = TRUE)
  )
}

.hf_op_delete <- function(key) {
  list(op = "delete", path_in_repo = key)
}

.hf_remote_add <- function(session, keys, sizes = NA_real_) {
  keep <- !session$remote$path %in% keys
  session$remote <- rbind(
    session$remote[keep, , drop = FALSE],
    data.frame(
      path = keys,
      blob_id = rep(NA_character_, length(keys)),
      sha256 = rep(NA_character_, length(keys)),
      size = rep_len(as.numeric(sizes), length(keys)),
      stringsAsFactors = FALSE
    )
  )
  invisible(session)
}

# Stage a small metadata file for the session's final commit.
.hf_put <- function(path, key) {
  key <- .hf_key(key)
  .hf_writing({
    session <- .hf_session()
    copy <- file.path(session$stage, uuid::UUIDgenerate())
    fs::file_copy(path, copy)
    session$meta[[key]] <- copy
    session$deletes <- setdiff(session$deletes, key)
  })
  invisible(TRUE)
}

# Upload payload files now, in data commits capped in files and bytes.
.hf_put_data <- function(paths, keys) {
  keys <- .hf_key_vec(keys)
  if (!length(keys)) {
    return(invisible(FALSE))
  }
  .hf_writing({
    session <- .hf_session()
    sizes <- file.size(paths)
    if (.hf_is_bucket(session$target)) {
      # The SDK chunks the transfer and uploads each chunk in a Xet group.
      .hf_session_commit(session, unname(Map(.hf_op_add, keys, paths)), NULL)
      .hf_remote_add(session, keys, sizes)
      session$deletes <- setdiff(session$deletes, keys)
      session$meta[intersect(keys, names(session$meta))] <- NULL
      return(invisible(TRUE))
    }
    caps <- .hf_commit_caps()
    start <- 1L
    while (start <= length(keys)) {
      end <- start
      total <- sizes[[start]]
      while (
        end < length(keys) &&
          end - start + 1L < caps[["files"]] &&
          total + sizes[[end + 1L]] <= caps[["bytes"]]
      ) {
        end <- end + 1L
        total <- total + sizes[[end]]
      }
      batch <- start:end
      operations <- Map(.hf_op_add, keys[batch], paths[batch])
      .hf_session_commit(
        session,
        unname(operations),
        paste0("projr: upload ", length(batch), " file(s)")
      )
      session$data_commits <- session$data_commits + 1L
      .hf_remote_add(session, keys[batch], sizes[batch])
      session$deletes <- setdiff(session$deletes, keys[batch])
      session$meta[intersect(keys[batch], names(session$meta))] <- NULL
      start <- end + 1L
    }
  })
  invisible(TRUE)
}

# Stage deletions for the session's final commit.
.hf_delete <- function(keys) {
  keys <- .hf_key_vec(keys)
  if (!length(keys)) {
    return(invisible(FALSE))
  }
  .hf_writing({
    session <- .hf_session()
    session$meta[intersect(keys, names(session$meta))] <- NULL
    session$deletes <- union(
      session$deletes,
      intersect(keys, session$remote$path)
    )
  })
  invisible(TRUE)
}

.hf_delete_prefix <- function(prefix) {
  .hf_delete(.hf_list(prefix))
}

# Commit the staged deletions and metadata (and `extra` operations) at once.
.hf_commit_staged <- function(session, message, extra = list()) {
  deletes <- intersect(session$deletes, session$remote$path)
  operations <- c(
    lapply(deletes, .hf_op_delete),
    unname(Map(.hf_op_add, names(session$meta), unlist(session$meta))),
    extra
  )
  if (!length(operations)) {
    return(invisible(FALSE))
  }
  .hf_session_commit(session, operations, message)
  session$remote <- session$remote[
    !session$remote$path %in% deletes,
    ,
    drop = FALSE
  ]
  .hf_remote_add(session, names(session$meta))
  session$meta <- list()
  session$deletes <- character()
  invisible(TRUE)
}

# ========================
# Tags
# ========================

.hf_tags <- function(target = .hf_target()) {
  args <- .hf_args(target)
  args$revision <- NULL
  tags <- .hf_helper_run("tags", args)$tags
  vapply(tags, function(x) x$name, character(1L))
}

# `v<version>` at the repository root, else `<prefix>/v<version>`, so
# projects sharing a repository under different prefixes do not collide.
.hf_tag_name <- function(remote_pre, version) {
  root <- .hf_key(remote_pre)
  paste0(if (nzchar(root)) paste0(root, "/"), "v", version)
}

# ========================
# Publication
# ========================

.hf_publish_lock <- function(remote_pre) {
  .hf_key(remote_pre, ".projr", "publish.json")
}

.hf_publish_locked <- function(lock) {
  stop(errorCondition(
    paste0(
      "Another publication may be running at ",
      .hf_where(),
      ": ",
      lock,
      " exists. ",
      "Wait for an active publisher to finish. ",
      if (.hf_is_bucket()) {
        paste0(
          "If publication was interrupted, use projr_publish_retry() in ",
          "the original publishing checkout. Without a saved receipt, ",
          "inspect the partial publication before removing the marker."
        )
      } else {
        paste0(
          "If publication was interrupted, see the Hugging Face recovery ",
          'instructions in vignette("send-to-remotes").'
        )
      }
    ),
    class = c("projr_build_locked", "projr_error"),
    call = NULL
  ))
}

# Refuse to read or publish while another publication is under way: the
# repository may be partly updated.
.hf_check_not_publishing <- function(remote_pre) {
  session <- .hf_session()
  if (!is.null(session) && isTRUE(session$publish)) {
    return(invisible(TRUE))
  }
  lock <- .hf_publish_lock(remote_pre)
  if (.hf_exists(lock)) {
    .hf_publish_locked(lock)
  }
  if (.hf_is_bucket()) {
    .hf_helper_run(
      "bucket_check",
      c(
        .hf_args(),
        list(path = .hf_prefix(), bucket_state = .hf_snapshot()$bucket_state)
      )
    )
  }
  invisible(TRUE)
}

# An archive tag can be extended by another title of the same build, including
# a later retry in a new R session. Check the recorded run at the tag itself.
.hf_tag_matches_run <- function(target, tag, root, version) {
  id <- Sys.getenv("PROJR_BUILD_UUID")
  if (!nzchar(id)) {
    return(FALSE)
  }
  target$revision <- tag
  stage <- .dir_create_tmp_random()
  on.exit(unlink(stage, recursive = TRUE))
  builds <- .with_hf_target(target, .pub_read("hf", root, stage)$builds)
  last <- nrow(builds)
  last > 0L &&
    identical(builds$run_id[[last]], id) &&
    identical(builds$build_version[[last]], version)
}

# Open a publication: the opening commit adds `publish.json`, on top of the
# head read now. Returns the function that ends the session.
.hf_publish_open <- function(remote_pre, labels = NULL) {
  target <- .hf_target()
  .hf_state$snapshot <- NULL
  snapshot <- .hf_snapshot()
  lock <- .hf_publish_lock(remote_pre)
  if (
    lock %in%
      snapshot$files$path &&
      !(.hf_is_bucket(target) && !is.null(.hf_bucket_retry_marker(lock)))
  ) {
    .hf_publish_locked(lock)
  }
  version <- .version_get()
  tag <- .hf_tag_name(remote_pre, version)
  if (
    !.hf_is_bucket(target) &&
      identical(target[["structure"]] %||% "archive", "archive") &&
      tag %in% .hf_tags(target) &&
      !.hf_tag_matches_run(target, tag, remote_pre, version)
  ) {
    stop(errorCondition(
      paste0(
        "Tag ",
        tag,
        " already exists in ",
        .hf_where(),
        ", so version ",
        version,
        " was already published to this archive. Keep your source edits, ",
        "integrate the winning build and publish the next version."
      ),
      class = c("projr_hf_tag_exists", "projr_error"),
      call = NULL
    ))
  }
  session <- .hf_session_new(target, snapshot)
  session$publish <- TRUE
  session$root <- .hf_key(remote_pre)
  session$lock <- lock
  session$tag <- tag
  attempt <- paste0(
    "attempt-",
    gsub("-", "", uuid::UUIDgenerate(use.time = FALSE))
  )
  session$attempt <- attempt
  path <- file.path(session$stage, "publish.json")
  marker <- list(
    attempt_id = attempt,
    version = version,
    labels = as.list(labels),
    started_at = .pub_time_utc()
  )
  if (.hf_is_bucket(target)) {
    marker$run_id <- Sys.getenv("PROJR_BUILD_UUID")
    marker$title <- target$title
  }
  jsonlite::write_json(marker, path, auto_unbox = TRUE, pretty = TRUE)

  tryCatch(
    .hf_session_commit(
      session,
      list(.hf_op_add(lock, path)),
      paste0("projr: start publishing ", tag)
    ),
    error = function(e) {
      unlink(session$stage, recursive = TRUE)
      stop(e)
    }
  )
  .hf_remote_add(session, lock)
  .hf_state$session <- session
  function() {
    if (!session$closed) {
      .with_hf_target(target, .hf_publish_abort(session))
    }
    if (identical(.hf_state$session, session)) {
      .hf_state$session <- NULL
    }
    unlink(session$stage, recursive = TRUE)
    invisible(NULL)
  }
}

# Close the publication: one commit with every deletion, the metadata and the
# removal of `publish.json`, then tag it.
.hf_publish_close <- function() {
  session <- .hf_session()
  if (is.null(session) || !isTRUE(session$publish) || session$closed) {
    return(invisible(FALSE))
  }
  if (.hf_is_bucket(session$target)) {
    .hf_bucket_close(session)
    session$closed <- TRUE
    .hf_state$snapshot <- NULL
    return(invisible(TRUE))
  }
  session$deletes <- union(session$deletes, session$lock)
  .hf_commit_staged(session, paste0("projr: publish ", session$tag))
  session$closed <- TRUE
  .hf_state$snapshot <- NULL
  tryCatch(
    {
      if (session$tag %in% .hf_tags(session$target)) {
        if (
          identical(session$target$structure %||% "archive", "archive") &&
            !.hf_tag_matches_run(
              session$target,
              session$tag,
              session$root,
              .version_get()
            )
        ) {
          stop("Another build owns this archive tag.", call. = FALSE)
        }
        args <- .hf_args(session$target)
        args$tag <- session$tag
        .hf_helper_run("untag", args)
      }
      args <- .hf_args(session$target)
      args$tag <- session$tag
      args$revision <- session$oid
      .hf_helper_run("tag", args)
      TRUE
    },
    error = function(e) {
      msg <- paste0(
        "Published to ",
        .hf_where(),
        " but could not tag commit ",
        session$oid,
        " as ",
        session$tag,
        ": ",
        conditionMessage(e)
      )
      .cli_info("{msg}")
      FALSE
    }
  )
  invisible(TRUE)
}

# A failed publication. If only the opening commit landed, remove
# `publish.json` again. Otherwise the repository is partly updated, so leave
# it to warn readers and later publications.
.hf_publish_abort <- function(session) {
  if (.hf_is_bucket(session$target)) {
    where <- .hf_where()
    lock <- session$lock
    .cli_info(
      "Publication to {where} did not finish. {lock} marks the incomplete publication."
    )
    return(invisible(FALSE))
  }
  if (session$data_commits == 0L) {
    removed <- tryCatch(
      {
        .hf_session_commit(
          session,
          list(.hf_op_delete(session$lock)),
          paste0("projr: abandon publishing ", session$tag)
        )
        TRUE
      },
      error = function(e) FALSE
    )
    if (removed) {
      return(invisible(TRUE))
    }
  }
  msg <- paste0(
    "The publication to ",
    .hf_where(),
    " did not finish, so ",
    session$lock,
    " stays in the repository to mark it as partly updated. Earlier tags ",
    "still point at complete publications. See the Hugging Face recovery ",
    'instructions in vignette("send-to-remotes").'
  )
  .cli_info("{msg}")
  invisible(FALSE)
}
