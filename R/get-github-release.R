# Revalidate the last release listing with GitHub before reusing it. Only the
# current session's ETag and listing are kept. ZIPs can be reused across runs.
.gh_read_state <- new.env(parent = emptyenv())

.gh_read_token <- function(reads) {
  key <- paste0("token:", getOption("projr.github.token_name", ""))
  if (is.null(reads[[key]])) {
    reads[[key]] <- .auth_get_github_pat_find()
  }
  reads[[key]]
}

# The release as this project sees it (see `.gh_asset_view()`).
.gh_read_release <- function(
  repo,
  tag,
  token,
  api_url = NULL,
  reads = NULL,
  check_claim = FALSE
) {
  release <- .gh_read_release_all(repo, tag, token, api_url, reads)
  if (!is.null(release)) {
    if (check_claim && "projr-manifest.lock" %in% names(release$assets)) {
      .pub_preflight_locked("github", c(tag = tag), "projr-manifest.lock")
    }
    release$assets <- .gh_bundle_expand(
      .gh_parts_group(.gh_asset_view(release$assets)),
      repo,
      tag,
      api_url,
      token
    )
  }
  release
}

# Read a release through a remote's `prefix`. Without one, a release with no
# unprefixed projr metadata and exactly one prefixed project's is read
# through that project's prefix.
.gh_read_release_prefixed <- function(
  repo,
  tag,
  token,
  prefix = NULL,
  reads = NULL
) {
  if (is.null(prefix)) {
    release <- .with_gh_prefix(
      NULL,
      .gh_read_release(repo, tag, token, reads = reads)
    )
    prefix <- .gh_prefix_detect(names(release$assets), tag)
    if (is.null(prefix)) {
      return(release)
    }
  }
  .with_gh_prefix(prefix, .gh_read_release(repo, tag, token, reads = reads))
}

.gh_prefix_detect <- function(assets, tag) {
  own <- c("projr.zip", "manifest.zip", "manifest.csv", "VERSION.zip")
  if (any(own %in% assets)) {
    return(NULL)
  }
  pattern <- "-(projr|manifest)\\.zip$"
  prefixes <- unique(sub(
    pattern,
    "",
    grep(paste0(".", pattern), assets, value = TRUE)
  ))
  if (length(prefixes) > 1L) {
    stop(
      "GitHub release ",
      tag,
      " holds several projects (prefixes ",
      paste(prefixes, collapse = ", "),
      "). Set the remote's prefix.",
      call. = FALSE
    )
  }
  if (length(prefixes)) prefixes
}

.with_gh_prefix <- function(prefix, code) {
  previous <- options(projr.github.prefix = prefix)
  on.exit(options(previous))
  force(code)
}

.gh_read_release_all <- function(
  repo,
  tag,
  token,
  api_url = NULL,
  reads = NULL
) {
  if (.zen_active()) {
    return(.zen_release(tag))
  }
  url <- sprintf(
    "%s/repos/%s/releases/tags/%s",
    .github_api_base(api_url),
    repo,
    utils::URLencode(tag, reserved = TRUE)
  )
  key <- digest::digest(list(url, token), algo = "sha256")
  if (!is.null(reads) && exists(key, reads, inherits = FALSE)) {
    return(reads[[key]])
  }
  headers <- c(Accept = "application/vnd.github+json")
  if (.is_string(token)) {
    headers["Authorization"] <- paste("token", token)
  }
  previous <- .gh_read_state[[key]]
  if (!is.null(previous$etag)) {
    headers["If-None-Match"] <- previous$etag
  }
  response <- .gh_get(url, headers)
  if (response$status == 304L && !is.null(previous)) {
    if (!is.null(reads)) {
      reads[[key]] <- previous$release
    }
    return(previous$release)
  }
  .gh_read_state[[key]] <- NULL
  if (response$status == 404L) {
    if (!is.null(reads)) {
      assign(key, NULL, reads)
    }
    return(NULL)
  }
  .gh_response_check(response, paste("read release", tag, "in", repo))
  release <- .gh_response_json(response)
  if (!is.list(release$assets)) {
    stop(
      "Invalid GitHub release asset listing for ",
      repo,
      " at ",
      tag,
      ".",
      call. = FALSE
    )
  }
  names(release$assets) <- vapply(release$assets, `[[`, character(1), "name")
  release$cache_key <- key
  if (!is.null(response$headers$etag)) {
    .gh_read_state[[key]] <- list(
      etag = response$headers$etag,
      release = release
    )
  }
  if (!is.null(reads)) {
    reads[[key]] <- release
  }
  release
}

# Cache only completed metadata downloads. The id comes from a freshly
# authorized release response. Use GitHub's digest when supplied and a local
# checksum otherwise, so damaged cache entries are fetched again.
.get_github_metadata <- function(source, name, workspace) {
  asset <- source$release$assets[[name]] %||% source$version_asset
  download <- function(directory) {
    .remote_file_get_all_github_httr(
      source$repo,
      source$tag,
      name,
      directory,
      token = source$credential,
      asset = asset
    )
  }
  cache_key <- source$release$cache_key
  if (is.null(cache_key) || !length(asset$id) || !grepl("^[0-9]+$", asset$id)) {
    return(download(workspace))
  }
  # A build confines its metadata writes to its disposable run directory.
  cache_root <- if (nzchar(Sys.getenv("PROJR_RUN_CONFIG"))) {
    run <- .config_run()
    if (is.null(run)) tempdir() else dirname(run$path)
  } else {
    tools::R_user_dir("projr", "cache")
  }
  cache <- file.path(cache_root, "github", cache_key)
  if (!dir.exists(cache)) {
    dir.create(cache, recursive = TRUE, showWarnings = FALSE, mode = "0700")
  }
  if (file.access(cache, 2L) != 0L) {
    return(download(workspace))
  }
  key <- paste0(asset$id, "-", name)
  cached <- file.path(cache, key)
  checksum <- paste0(cached, ".sha256")
  digest <- if (length(asset$digest) && startsWith(asset$digest, "sha256:")) {
    substring(asset$digest, 8L)
  }
  known <- digest
  if (is.null(known) && file.exists(checksum)) {
    known <- readLines(checksum, n = 1L, warn = FALSE)
  }
  if (
    file.exists(cached) &&
      length(known) == 1L &&
      identical(known, digest::digest(file = cached, algo = "sha256"))
  ) {
    # Mark the entry as recently used, so pruning keeps it.
    suppressWarnings(Sys.setFileTime(cached, Sys.time()))
    return(cached)
  }
  stage <- tempfile("download-", tmpdir = cache)
  if (!dir.create(stage, mode = "0700")) {
    return(download(workspace))
  }
  on.exit(unlink(stage, recursive = TRUE, expand = FALSE))
  file <- download(stage)
  hash <- digest::digest(file = file, algo = "sha256")
  # A truncated or malformed transfer must never poison future downloads.
  entries <- utils::unzip(file, list = TRUE)$Name
  markers <- if (name == "VERSION.zip") {
    "VERSION"
  } else {
    c("FORMAT", "manifest.csv")
  }
  if (!any(markers %in% entries)) {
    stop("Invalid ", name, " in release ", source$tag, ".", call. = FALSE)
  }
  if (!is.null(digest) && !identical(digest, hash)) {
    stop("GitHub asset hash mismatch for ", name, ".", call. = FALSE)
  }
  # Store the downloaded bytes in the caller's workspace if the cache cannot
  # be replaced (e.g. Windows with another reader holding the old file open).
  if (!suppressWarnings(file.rename(file, cached))) {
    return(as.character(fs::file_copy(
      file,
      file.path(workspace, name),
      overwrite = TRUE
    )))
  }
  if (is.null(digest)) {
    staged_checksum <- file.path(stage, "sha256")
    writeLines(hash, staged_checksum)
    suppressWarnings(file.rename(staged_checksum, checksum))
  }
  .get_github_cache_prune(file.path(cache_root, "github"), keep = cached)
  cached
}

# Keep the GitHub metadata cache small: after each new entry, remove entries
# unused for `max_days` days and then the least recently used beyond
# `max_entries`, with their checksums and any emptied release directories.
# `projr_cache_clear()` removes the whole cache.
.get_github_cache_prune <- function(
  root,
  keep = character(),
  max_days = 30,
  max_entries = 50L
) {
  tryCatch(
    {
      files <- list.files(root, recursive = TRUE, full.names = TRUE)
      # Skip checksums (removed with their entry) and other downloads in
      # progress.
      files <- files[
        !grepl("[.]sha256$", files) &
          !grepl("(^|/)download-[^/]*/", files)
      ]
      if (!length(files)) {
        return(invisible(NULL))
      }
      used <- file.mtime(files)
      old <- !is.na(used) &
        difftime(Sys.time(), used, units = "days") > max_days
      order_used <- order(used, decreasing = TRUE, na.last = TRUE)
      surplus <- seq_along(files) %in% order_used[-seq_len(max_entries)]
      drop <- setdiff(files[old | surplus], keep)
      if (length(drop)) {
        unlink(c(drop, paste0(drop, ".sha256")), expand = FALSE)
      }
      for (dir in list.dirs(root, recursive = FALSE)) {
        if (!length(list.files(dir, all.files = TRUE, no.. = TRUE))) {
          unlink(dir, recursive = TRUE, expand = FALSE)
        }
      }
      invisible(NULL)
    },
    error = function(e) invisible(NULL)
  )
}
