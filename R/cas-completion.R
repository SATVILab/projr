# A projcli store has no projr publication ledger. Preserve standalone CLI
# references and fence only snapshots a projr writer is about to expose.
# Normally all these markers are removed immediately after the build row.
.cas_pending_markers <- function(type, target) {
  if (type == "github") {
    repo <- target$repo %||% .gh_repo_get()
    tag <- target$id
    api <- .github_api_base()
    token <- .with_remote_target(type, target, .auth_get_github_pat_find(api))
    prefix <- "projr-cas-pending-"
    assets <- function() {
      scope <- .pub_github_scope(repo, tag, api, token)
      release <- scope$release %||% .gh_read_release(repo, tag, token, api)
      release$assets
    }
    return(list(
      list = function() {
        names <- names(assets()) %||% character()
        substring(names[startsWith(names, prefix)], nchar(prefix) + 1L)
      },
      add = function(id, path) {
        name <- paste0(prefix, id)
        if (is.null(assets()[[name]])) {
          .gh_release_asset_upload_httr(
            repo,
            tag,
            path,
            name,
            overwrite = FALSE,
            api_url = api,
            token = token
          )
        }
      },
      remove = function(id) {
        asset <- assets()[[paste0(prefix, id)]]
        if (!is.null(asset)) {
          .gh_release_asset_delete_id(repo, asset$id, api, token)
        }
      },
      history = function(stage) {
        .with_remote_target(
          type,
          target,
          .pub_read(type, list(tag = tag), stage)
        )
      }
    ))
  }
  accounting <- .cas_accounting(type, target$id)
  if (type == "local") {
    dir <- .cas_local_path(accounting, "pending")
    return(list(
      list = function() {
        if (dir.exists(dir)) {
          as.character(fs::path_file(fs::dir_ls(dir)))
        } else {
          character()
        }
      },
      add = function(id, path) {
        file <- .cas_local_path(dir, id)
        fs::dir_create(dir)
        if (!file.exists(file) && !file.create(file)) {
          stop("Cannot claim pending CAS snapshot.", call. = FALSE)
        }
      },
      remove = function(id) {
        file <- .cas_local_path(dir, id)
        if (file.exists(file) && !file.remove(file)) {
          stop("Cannot remove CAS pending marker.", call. = FALSE)
        }
      },
      history = function(stage) .pub_read(type, accounting, stage)
    ))
  }
  prefix <- .s3_key(accounting, "pending")
  list(
    list = function() .with_s3_target(target, .s3_list_rel(prefix)),
    add = function(id, path) {
      .with_s3_target(
        target,
        .s3_put(path, .s3_key(prefix, id), if_none_match = TRUE)
      )
    },
    remove = function(id) {
      .with_s3_target(target, .s3_delete(.s3_key(prefix, id)))
    },
    history = function(stage) {
      .with_s3_target(target, .pub_read("s3", accounting, stage))
    }
  )
}

.cas_completion_store <- function(store, type, target, workspace) {
  access <- .cas_store_access(store)
  if (type == "hf") {
    return(access)
  }
  markers <- NULL
  list_snapshots <- access$list
  access$list <- function() {
    keys <- list_snapshots()
    if (!length(keys)) {
      return(keys)
    }
    if (is.null(markers)) {
      markers <<- .cas_pending_markers(type, target)
    }
    pending <- markers$list()
    if (!length(pending)) {
      return(keys)
    }
    .cas_digests(pending)
    marked <- intersect(keys, .cas_key("snapshot", pending))
    if (!length(marked)) {
      return(keys)
    }
    stage <- tempfile("cas-completion-", tmpdir = workspace)
    fs::dir_create(stage)
    on.exit(unlink(stage, recursive = TRUE, expand = FALSE))
    history <- markers$history(stage)
    published <- history$dirs$asset[
      history$dirs$run_id %in% history$builds$run_id
    ]
    setdiff(keys, setdiff(marked, published))
  }
  access
}

.cas_completion_begin <- function(
  type,
  target,
  id,
  workspace,
  already_complete = FALSE
) {
  if (type == "hf" || already_complete) {
    return(function() invisible(NULL))
  }
  .cas_digests(id)
  markers <- .cas_pending_markers(type, target)
  source <- tempfile("cas-marker-", tmpdir = workspace)
  on.exit(unlink(source, expand = FALSE))
  writeLines(id, source)
  markers$add(id, source)
  function() {
    tryCatch(markers$remove(id), error = function(error) {
      # The verified build row already makes this snapshot available. A later
      # reader can resolve a retained marker against that row.
      warning(
        "Published CAS snapshot ",
        id,
        " retained its pending marker: ",
        conditionMessage(error),
        call. = FALSE
      )
    })
  }
}
