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
# the S3 bucket or the Hugging Face repository.
.with_remote_target <- function(type, target, code) {
  switch(
    type,
    "github" = .with_github_repo(
      target[["repo"]],
      branch = target[["branch"]],
      token = target[["token"]],
      prefix = target[["prefix"]],
      split = target[["send"]][["split"]],
      transport = target[["transport"]],
      code
    ),
    "s3" = .with_s3_target(target, code),
    "hf" = .with_hf_target(target, code),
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

# Nested operations get fresh clients and return the caller's cache on exit.
.s3_client_scope <- function() {
  outer <- .s3_state$clients
  .s3_state$clients <- list()
  function() .s3_state$clients <- outer
}

.s3_new_client <- function(config) {
  .dep_install_only("paws.storage")
  # Older clients always use path style for custom endpoints. Keep plain
  # HTTP on the loopback host allowed by the endpoint check.
  if (
    !is.null(config$endpoint) &&
      startsWith(config$endpoint, "https://") &&
      !config$s3_force_path_style &&
      "s3_virtual_address" %in% names(formals(paws.storage::config))
  ) {
    config$s3_virtual_address <- TRUE
  }
  paws.storage::s3(config = config)
}

.s3_client <- function(target = .s3_target()) {
  # Completed destinations represent the bucket root with an empty prefix.
  if (identical(target[["prefix"]], "")) {
    target[["prefix"]] <- NULL
  }
  # Historical build records also reach this client during retrieval.
  .yml_check_remote_s3(target, "S3 remote")
  config <- list(
    region = target[["region"]] %||% "us-east-1",
    # Older paws clients default to legacy signing for presigned URLs.
    signature_version = "s3v4",
    # Hugging Face and most S3-compatible services need path-style requests.
    s3_force_path_style = target[["path-style"]] %||%
      !is.null(target[["endpoint"]])
  )
  if (!is.null(target[["endpoint"]])) {
    config$endpoint <- target[["endpoint"]]
  }
  profile <- target[["aws-profile"]]
  # Key only the effective settings, before adding credentials.
  key <- digest::digest(list(config, profile), algo = "sha256")
  client <- .s3_state$clients[[key]]
  if (!is.null(client)) {
    return(client)
  }
  if (!is.null(profile)) {
    # paws lets AWS_ACCESS_KEY_ID override a named profile; read the profile's
    # keys so that a remote naming one always uses it, and several remotes
    # can use different services' credentials in one project.
    config$credentials <- list(
      creds = .s3_profile_credentials(profile)
    )
  }
  client <- .s3_new_client(config)
  if (!is.null(.s3_state$clients)) {
    .s3_state$clients[[key]] <- client
  }
  client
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
  seen <- character()
  repeat {
    args <- list(Bucket = .s3_bucket(), Prefix = search)
    if (!is.null(token)) {
      args$ContinuationToken <- token
    }
    page <- do.call(client$list_objects_v2, args)
    batch <- vapply(page$Contents, `[[`, character(1L), "Key")
    if (any(!startsWith(batch, search))) {
      stop("S3 listed an object outside the requested prefix.", call. = FALSE)
    }
    keys <- c(keys, batch)
    if (!isTRUE(page$IsTruncated)) {
      break
    }
    token <- page$NextContinuationToken
    if (!.is_string(token) || token %in% seen) {
      stop(
        "S3 returned invalid pagination for the object listing.",
        call. = FALSE
      )
    }
    seen <- c(seen, token)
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

# Prefer a service-verified full-object SHA-256 for immutable payload reuse.
# An endpoint without checksum support falls back to checking the object bytes.
.s3_cas_head <- function(key) {
  client <- .s3_client()
  args <- list(Bucket = .s3_bucket(), Key = key)
  if ("ChecksumMode" %in% names(formals(client$head_object))) {
    args$ChecksumMode <- "ENABLED"
  }
  tryCatch(
    do.call(client$head_object, args),
    error = function(e) {
      if (.s3_is_not_found(e)) {
        return(NULL)
      }
      if (
        !is.null(args$ChecksumMode) &&
          grepl(
            "NotImplemented|InvalidRequest|HTTP (400|403|501)",
            conditionMessage(e)
          )
      ) {
        return(tryCatch(
          client$head_object(Bucket = .s3_bucket(), Key = key),
          error = function(e) if (.s3_is_not_found(e)) NULL else stop(e)
        ))
      }
      stop(e)
    }
  )
}

.s3_cas_checksum_matches <- function(head, path) {
  checksum <- head$ChecksumSHA256
  length(checksum) == 1L &&
    !identical(head$ChecksumType, "COMPOSITE") &&
    identical(checksum, .hex_base64(.hash_file_batch(path, "cpp", "sha256")))
}

# Download through a short-lived presigned URL, streamed to disk. Some
# services (Hugging Face) redirect downloads to a CDN; a presigned URL carries
# no credentials, so following the redirect is safe, and large objects are
# never held in memory.
.s3_get <- function(key, path) {
  url <- .s3_presign("get_object", key)
  fs::dir_create(dirname(path))
  .download_file(url, path)
  invisible(path)
}

.s3_presign <- function(
  method,
  key,
  client = .s3_client(),
  content_md5 = NULL
) {
  bucket <- .s3_bucket()
  if (is.null(client$generate_presigned_url)) {
    stop(
      "Update paws.storage to 0.7.0 or later to sign S3 transfers.",
      call. = FALSE
    )
  }
  params <- list(Bucket = bucket, Key = .s3_key(key))
  params$ContentMD5 <- content_md5
  url <- client$generate_presigned_url(
    client_method = method,
    params = params,
    expires_in = 900L
  )
  # The SDK can also resolve an endpoint from its own configuration.
  .yml_check_remote_s3(
    list(bucket = bucket, endpoint = sub("[?#].*$", "", url)),
    "S3 transfer"
  )
  url
}

# Concurrent S3 transfers (`PROJR_S3_CONCURRENCY`, default 8; 1 = sequential).
.s3_concurrency <- function() {
  value <- suppressWarnings(as.numeric(Sys.getenv("PROJR_S3_CONCURRENCY", "8")))
  if (!is.finite(value) || value < 1 || value != floor(value)) {
    return(8L)
  }
  as.integer(min(value, 64L))
}

.s3_get_many_enabled <- function() {
  .s3_concurrency() > 1L && .download_many_supported()
}

# Download objects concurrently to `paths`, owned and removed by the caller.
.s3_get_many <- function(keys, paths) {
  client <- .s3_client()
  sign <- function(i) .s3_presign("get_object", keys[[i]], client)
  .download_many(sign, paths, keys, .s3_concurrency())
  invisible(paths)
}

# Only install completed downloads, in bounded batches.
.s3_get_files <- function(prefix, files, dest) {
  if (!length(files)) {
    return(invisible(dest))
  }
  paths <- .path_join_remote(dest, files)
  keys <- .s3_key_vec(paste0(prefix, "/", files))
  if (!.download_many_supported()) {
    for (i in seq_along(keys)) {
      .s3_get(keys[[i]], paths[[i]])
    }
    return(invisible(dest))
  }
  fs::dir_create(unique(dirname(paths)))
  partials <- character()
  on.exit(unlink(partials, expand = FALSE), add = TRUE)
  for (start in seq.int(1L, length(keys), by = 256L)) {
    batch <- start:min(length(keys), start + 255L)
    partials <- vapply(
      dirname(paths[batch]),
      function(dir) tempfile(tmpdir = dir),
      "",
      USE.NAMES = FALSE
    )
    .s3_get_many(keys[batch], partials)
    fs::file_move(partials, paths[batch])
  }
  invisible(dest)
}

# Batch ordinary payload PUTs. Keep large files on the SDK's multipart path,
# and keep conditional writes and publication metadata on their ordered paths.
.s3_put_many <- function(paths, keys) {
  if (!length(paths)) {
    return(invisible(NULL))
  }
  sizes <- file.size(paths)
  if (anyNA(sizes)) {
    stop(
      "Cannot read S3 upload file: ",
      paths[which(is.na(sizes))[1L]],
      call. = FALSE
    )
  }
  multipart <- sizes > .s3_part_size()
  for (i in which(multipart)) {
    .s3_put(paths[[i]], keys[[i]])
  }
  small <- which(!multipart)
  if (!length(small)) {
    return(invisible(NULL))
  }
  client <- .s3_client()
  for (start in seq.int(1L, length(small), by = 256L)) {
    batch <- small[start:min(length(small), start + 255L)]
    batch_paths <- paths[batch]
    batch_keys <- keys[batch]
    # paws signs Content-MD5 for PUTs. Hash the actual file so the signer
    # and streaming uploader both use the same header without buffering it.
    md5 <- tools::md5sum(batch_paths)
    if (anyNA(md5)) {
      stop(
        "Cannot hash S3 upload file: ",
        batch_paths[which(is.na(md5))[1L]],
        call. = FALSE
      )
    }
    md5 <- vapply(md5, .hex_base64, character(1L), USE.NAMES = FALSE)
    sign <- function(i) {
      .s3_presign("put_object", batch_keys[[i]], client, md5[[i]])
    }
    .http_transfer_many(
      sign,
      batch_paths,
      batch_keys,
      .s3_concurrency(),
      upload = TRUE,
      content_md5 = md5
    )
  }
  invisible(NULL)
}

# Files larger than this are uploaded in parts of this size, which Hugging
# Face recommends and which bounds memory use.
.s3_part_size <- function() {
  size <- suppressWarnings(as.numeric(Sys.getenv(
    "PROJR_S3_PART_SIZE",
    256 * 1024^2
  )))
  if (is.na(size) || size <= 0) {
    stop("PROJR_S3_PART_SIZE must be positive.", call. = FALSE)
  }
  size
}

# Upload a local file. With `if_none_match`, the upload fails if the key
# already exists (an exclusive create), and returns FALSE in that case.
# `sha256` may supply the hex SHA-256 of the file's bytes for the checksum.
.s3_put <- function(
  path,
  key,
  if_none_match = FALSE,
  checksum = FALSE,
  sha256 = NULL
) {
  .pub_s3_backup(.s3_key(key))
  if (file.size(path) > .s3_part_size()) {
    return(.s3_put_multipart(path, key, if_none_match))
  }
  client <- .s3_client()
  put <- client$put_object
  if (if_none_match) {
    .s3_check_conditional_put(put)
  }
  args <- list(
    Bucket = .s3_bucket(),
    Key = .s3_key(key),
    Body = readBin(path, "raw", n = file.size(path))
  )
  if (if_none_match) {
    args$IfNoneMatch <- "*"
  }
  checksum <- checksum && "ChecksumSHA256" %in% names(formals(put))
  if (checksum) {
    args$ChecksumSHA256 <- if (.is_string(sha256)) {
      .hex_base64(sha256)
    } else {
      jsonlite::base64_enc(digest::digest(
        args$Body,
        algo = "sha256",
        serialize = FALSE,
        raw = TRUE
      ))
    }
  }
  tryCatch(
    {
      # paws obtains the endpoint and credentials from the call's client.
      do.call(client$put_object, args)
      invisible(TRUE)
    },
    error = function(e) {
      if (
        checksum &&
          grepl(
            "NotImplemented|unsupported.{0,30}checksum|checksum.{0,30}not supported",
            conditionMessage(e),
            ignore.case = TRUE
          )
      ) {
        return(.s3_put(path, key, if_none_match = if_none_match))
      }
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

# S3 checksum headers carry the base64 of the raw digest.
.hex_base64 <- function(hex) {
  starts <- seq.int(1L, nchar(hex), by = 2L)
  as.character(jsonlite::base64_enc(as.raw(strtoi(
    substring(hex, starts, starts + 1L),
    16L
  ))))
}

.s3_check_conditional_put <- function(operation) {
  if (!"IfNoneMatch" %in% names(formals(operation))) {
    stop(
      "S3 publication requires conditional uploads. Update paws.storage to 0.7.0 or later.",
      call. = FALSE
    )
  }
}

.s3_delete <- function(keys) {
  keys <- .s3_key_vec(keys)
  if (!length(keys)) {
    return(invisible(FALSE))
  }
  for (start in seq.int(1L, length(keys), by = 1000L)) {
    batch <- keys[start:min(start + 999L, length(keys))]
    .pub_s3_backup(batch)
    result <- .s3_client()$delete_objects(
      Bucket = .s3_bucket(),
      Delete = list(Objects = lapply(batch, function(key) list(Key = key)))
    )
    # S3 can report per-object failures in a successful HTTP response.
    if (length(result$Errors)) {
      stop(
        "S3 failed to delete ",
        length(result$Errors),
        " object(s).",
        call. = FALSE
      )
    }
  }
  invisible(length(keys) > 0L)
}

.s3_key_vec <- function(keys) {
  vapply(keys, .s3_key, character(1L), USE.NAMES = FALSE)
}

.s3_delete_prefix <- function(prefix) {
  .s3_delete(.s3_list(prefix))
}

# Multipart upload, one part in memory at a time; an incomplete upload is
# aborted so it leaves nothing behind.
.s3_put_multipart <- function(path, key, if_none_match = FALSE) {
  client <- .s3_client()
  if (if_none_match) {
    .s3_check_conditional_put(client$complete_multipart_upload)
  }
  key <- .s3_key(key)
  upload <- client$create_multipart_upload(Bucket = .s3_bucket(), Key = key)
  id <- upload$UploadId
  done <- FALSE
  on.exit(
    if (!done) {
      try(
        client$abort_multipart_upload(
          Bucket = .s3_bucket(),
          Key = key,
          UploadId = id
        ),
        silent = TRUE
      )
    },
    add = TRUE
  )
  con <- file(path, "rb")
  on.exit(close(con), add = TRUE)
  parts <- list()
  number <- 0L
  repeat {
    chunk <- readBin(con, "raw", n = .s3_part_size())
    if (!length(chunk) && number > 0L) {
      break
    }
    number <- number + 1L
    part <- client$upload_part(
      Bucket = .s3_bucket(),
      Key = key,
      UploadId = id,
      PartNumber = number,
      Body = chunk
    )
    parts[[number]] <- list(ETag = part$ETag, PartNumber = number)
    if (length(chunk) < .s3_part_size()) {
      break
    }
  }
  args <- list(
    Bucket = .s3_bucket(),
    Key = key,
    UploadId = id,
    MultipartUpload = list(Parts = parts)
  )
  if (if_none_match) {
    args$IfNoneMatch <- "*"
  }
  done <- tryCatch(
    {
      do.call(client$complete_multipart_upload, args)
      TRUE
    },
    error = function(e) {
      if (
        if_none_match &&
          grepl("HTTP 412|PreconditionFailed", conditionMessage(e))
      ) {
        return(FALSE)
      }
      stop(e)
    }
  )
  invisible(done)
}

# Keys for `profile` from the shared credentials file
# (`AWS_SHARED_CREDENTIALS_FILE`, else `~/.aws/credentials`).
.s3_profile_credentials <- function(profile) {
  path <- Sys.getenv(
    "AWS_SHARED_CREDENTIALS_FILE",
    file.path(path.expand("~"), ".aws", "credentials")
  )
  if (!file.exists(path)) {
    stop(
      "AWS credentials profile '",
      profile,
      "' was requested, but ",
      path,
      " does not exist.",
      call. = FALSE
    )
  }
  lines <- trimws(readLines(path, warn = FALSE))
  lines <- lines[
    nzchar(lines) & !startsWith(lines, "#") & !startsWith(lines, ";")
  ]
  section <- NA_character_
  values <- list()
  for (line in lines) {
    if (grepl("^\\[.*\\]$", line)) {
      section <- trimws(substr(line, 2L, nchar(line) - 1L))
      next
    }
    if (identical(section, profile) && grepl("=", line, fixed = TRUE)) {
      key <- trimws(sub("=.*$", "", line))
      values[[key]] <- trimws(sub("^[^=]*=", "", line))
    }
  }
  if (
    !.is_string(values[["aws_access_key_id"]]) ||
      !.is_string(values[["aws_secret_access_key"]])
  ) {
    stop(
      "AWS credentials profile '",
      profile,
      "' in ",
      path,
      " needs aws_access_key_id and aws_secret_access_key.",
      call. = FALSE
    )
  }
  creds <- list(
    access_key_id = values[["aws_access_key_id"]],
    secret_access_key = values[["aws_secret_access_key"]]
  )
  if (.is_string(values[["aws_session_token"]])) {
    creds$session_token <- values[["aws_session_token"]]
  }
  creds
}
