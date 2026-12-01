# S3-compatible object storage
# ============================
#
# An `s3` remote keeps the local remote's hierarchical layout (see
# `R/remote-local.R`) as object keys under an optional `prefix` in one bucket:
# `<prefix>/<label>/v<version>/<file>` for an archive, `<prefix>/<label>/...`
# for latest, with VERSION, manifests and the publication history at the
# prefix root. Object stores have no directories, so a "directory" exists when
# a key exists under it, and an empty version is marked by a zero-byte
# `<path>/.projr-empty` object.
#
# This works with AWS S3 and S3-compatible services, including Hugging Face
# Storage Buckets (path-style addressing on a namespace endpoint), Cloudflare
# R2, Backblaze B2 and MinIO. Credentials come from the standard AWS
# mechanisms (environment variables, `~/.aws/credentials` profiles), never
# from `_projr.yml`. `paws.storage` is an optional dependency.

# The remote that S3 calls address: bucket, endpoint, region and profile.
.s3_state <- new.env(parent = emptyenv())

# Evaluate `code` with `target` (a completed `remotes.s3.<title>` entry) as the
# S3 remote that the backend functions address.
.with_s3_target <- function(target, code) {
  previous <- .s3_state$target
  .s3_state$target <- target
  on.exit(.s3_state$target <- previous, add = TRUE)
  force(code)
}

# Run `code` in the context a remote of `type` needs: the GitHub repository or
# the S3 bucket.
.with_remote_target <- function(type, target, code) {
  switch(
    type,
    "github" = .with_github_repo(
      target[["repo"]],
      branch = target[["branch"]],
      code
    ),
    "s3" = .with_s3_target(target, code),
    force(code)
  )
}

.s3_target <- function() {
  target <- .s3_state$target
  if (is.null(target)) {
    stop("No S3 remote is selected.", call. = FALSE)
  }
  target
}

.s3_client <- function(target = .s3_target()) {
  .dep_install_only("paws.storage")
  config <- list(
    region = target[["region"]] %||% "us-east-1",
    # Hugging Face and most S3-compatible services need path-style requests.
    s3_force_path_style = !isFALSE(target[["path-style"]]) &&
      !is.null(target[["endpoint"]])
  )
  if (!is.null(target[["endpoint"]])) {
    config$endpoint <- target[["endpoint"]]
  }
  if (!is.null(target[["profile"]])) {
    config$credentials <- list(profile = target[["profile"]])
  }
  key <- paste(
    target[["endpoint"]] %||% "",
    config$region,
    target[["profile"]] %||% "",
    sep = "\r"
  )
  .s3_state$clients <- .s3_state$clients %||% list()
  .s3_state$clients[[key]] <- .s3_state$clients[[key]] %||%
    paws.storage::s3(config = config)
  .s3_state$clients[[key]]
}

.s3_bucket <- function(target = .s3_target()) {
  target[["bucket"]]
}

# Object keys use `/` and have no leading `/` or `./`.
.s3_key <- function(...) {
  key <- paste(c(...)[nzchar(c(...))], collapse = "/")
  key <- gsub("/+", "/", key)
  key <- sub("^(\\./)+", "", key)
  key <- sub("^/+", "", key)
  key <- sub("/+$", "", key)
  if (identical(key, ".")) "" else key
}

.s3_is_not_found <- function(e) {
  grepl("(HTTP 404)|NoSuchKey|NotFound|Not Found", conditionMessage(e))
}

# All object keys under `prefix` (a "directory"), following pagination.
.s3_list <- function(prefix) {
  prefix <- .s3_key(prefix)
  search <- if (nzchar(prefix)) paste0(prefix, "/") else ""
  client <- .s3_client()
  keys <- character()
  token <- NULL
  repeat {
    args <- list(Bucket = .s3_bucket(), Prefix = search)
    if (!is.null(token)) {
      args$ContinuationToken <- token
    }
    page <- do.call(client$list_objects_v2, args)
    keys <- c(keys, vapply(page$Contents, `[[`, character(1L), "Key"))
    if (!isTRUE(page$IsTruncated)) {
      break
    }
    token <- page$NextContinuationToken
  }
  keys
}

# Keys under `prefix`, relative to it.
.s3_list_rel <- function(prefix) {
  keys <- .s3_list(prefix)
  prefix <- .s3_key(prefix)
  if (nzchar(prefix)) {
    keys <- substring(keys, nchar(prefix) + 2L)
  }
  keys
}

# Whether a "directory" exists: some object is stored under it.
.s3_dir_exists <- function(prefix) {
  prefix <- .s3_key(prefix)
  search <- if (nzchar(prefix)) paste0(prefix, "/") else ""
  page <- .s3_client()$list_objects_v2(
    Bucket = .s3_bucket(),
    Prefix = search,
    MaxKeys = 1L
  )
  length(page$Contents) > 0L
}

# ETag of an object, or NULL if it does not exist.
.s3_etag <- function(key) {
  tryCatch(
    .s3_client()$head_object(Bucket = .s3_bucket(), Key = .s3_key(key))$ETag,
    error = function(e) {
      if (.s3_is_not_found(e)) NULL else stop(e)
    }
  )
}

.s3_exists <- function(key) {
  !is.null(.s3_etag(key))
}

.s3_get <- function(key, path) {
  fs::dir_create(dirname(path))
  object <- .s3_client()$get_object(Bucket = .s3_bucket(), Key = .s3_key(key))
  writeBin(object$Body, path)
  invisible(path)
}

# Upload a local file. With `if_none_match`, the upload fails if the key
# already exists (an exclusive create), and returns FALSE in that case.
.s3_put <- function(path, key, if_none_match = FALSE) {
  args <- list(
    Bucket = .s3_bucket(),
    Key = .s3_key(key),
    Body = readBin(path, "raw", n = file.size(path))
  )
  if (if_none_match) {
    args$IfNoneMatch <- "*"
  }
  tryCatch(
    {
      do.call(.s3_client()$put_object, args)
      invisible(TRUE)
    },
    error = function(e) {
      if (
        if_none_match &&
          grepl("HTTP 412|PreconditionFailed", conditionMessage(e))
      ) {
        return(invisible(FALSE))
      }
      stop(e)
    }
  )
}

.s3_delete <- function(keys) {
  keys <- .s3_key_vec(keys)
  if (!length(keys)) {
    return(invisible(FALSE))
  }
  for (start in seq.int(1L, length(keys), by = 1000L)) {
    batch <- keys[start:min(start + 999L, length(keys))]
    .s3_client()$delete_objects(
      Bucket = .s3_bucket(),
      Delete = list(Objects = lapply(batch, function(key) list(Key = key)))
    )
  }
  invisible(length(keys) > 0L)
}

.s3_key_vec <- function(keys) {
  vapply(keys, .s3_key, character(1L), USE.NAMES = FALSE)
}

.s3_delete_prefix <- function(prefix) {
  .s3_delete(.s3_list(prefix))
}
