# Read-only `url` and `zenodo` remotes for build.source. Neither has a projr
# manifest: files are downloaded into staging, checked against any published
# checksum, optionally unzipped, then hashed and planned like a dev build.

# The files to fetch: one row per file with its URL, name and checksum, and
# an `id` when the source has a pin, record or deposition identifier.
.download_target <- function(type, def) {
  .yml_check_remote_download(type, list(source = def))
  if (type == "url") {
    return(list(
      id = def[["sha256"]],
      token = NULL,
      files = data.frame(
        url = def[["url"]],
        path = def[["path"]] %||% basename(sub("[?#].*$", "", def[["url"]])),
        algo = if (is.null(def[["sha256"]])) NA else "sha256",
        hash = def[["sha256"]] %||% NA
      )
    ))
  }
  api <- sub(
    "/+$",
    "",
    Sys.getenv("PROJR_ZENODO_API", "https://zenodo.org/api")
  )
  origin <- .https_origin(api, "Zenodo")
  if (grepl("[?#]", api)) {
    stop("The Zenodo API URL must omit queries and fragments.", call. = FALSE)
  }
  token <- .zenodo_download_token(def)
  draft <- def[["draft"]]
  path <- if (!is.null(draft)) {
    paste0("deposit/depositions/", draft)
  } else if (!is.null(def[["record"]])) {
    paste0("records/", def[["record"]])
  } else {
    paste0("records/", def[["concept"]], "/versions/latest")
  }
  required_origin <- if (!is.null(draft)) origin
  record <- .zenodo_record_get(api, path, token, required_origin)
  if (
    !is.null(draft) &&
      (!identical(as.character(record[["id"]]), as.character(draft)) ||
        !identical(record[["submitted"]], FALSE))
  ) {
    stop(
      "Zenodo deposition ",
      draft,
      " is not the requested unpublished draft.",
      call. = FALSE
    )
  }
  kind <- if (is.null(draft)) "record" else "draft"
  files <- record[["files"]]
  if (!length(files)) {
    stop(
      "Zenodo ",
      kind,
      " ",
      record[["id"]],
      " lists no files.",
      call. = FALSE
    )
  }
  keys <- vapply(
    files,
    `[[`,
    character(1L),
    if (is.null(draft)) "key" else "filename"
  )
  wanted <- unlist(def[["files"]])
  if (is.null(wanted)) {
    wanted <- keys
  } else {
    wanted <- .glob_select(
      wanted,
      keys,
      paste("Zenodo", kind, record[["id"]], "files")
    )
  }
  files <- files[match(wanted, keys)]
  checksum <- vapply(files, function(x) x[["checksum"]] %||% "", character(1L))
  urls <- vapply(
    files,
    function(x) {
      x[["links"]][[if (is.null(draft)) "self" else "download"]] %||% ""
    },
    character(1L)
  )
  send_token <- vapply(
    urls,
    .https_origin,
    character(1L),
    service = "Zenodo"
  ) ==
    origin
  if (!is.null(draft)) {
    # Depositions return MD5 with or without the algorithm prefix.
    checksum <- sub("^([0-9a-fA-F]{32})$", "md5:\\1", checksum)
    if (any(!grepl("^md5:[0-9a-fA-F]{32}$", checksum))) {
      stop(
        "Missing or invalid file checksum for Zenodo draft ",
        draft,
        ".",
        call. = FALSE
      )
    }
    # Compare the parsed paths, including the API directory boundary.
    url_path <- function(url) {
      curl::curl_parse_url(url, decode = FALSE, params = FALSE)$path
    }
    prefix <- paste0(sub("/+$", "", url_path(api)), "/")
    paths <- vapply(urls, url_path, character(1L))
    relative <- utils::URLdecode(substring(paths, nchar(prefix) + 1L))
    if (
      any(
        !send_token |
          !startsWith(paths, prefix) |
          !.path_rel_is_safe(relative, windows = FALSE)
      )
    ) {
      stop(
        "Invalid file download URL for Zenodo draft ",
        draft,
        ".",
        call. = FALSE
      )
    }
  }
  list(
    id = if (is.null(draft)) {
      as.character(record$id)
    } else {
      paste0("draft:", draft)
    },
    mutable = !is.null(draft),
    token = token,
    required_origin = required_origin,
    files = data.frame(
      url = urls,
      send_token = send_token,
      path = wanted,
      algo = ifelse(nzchar(checksum), sub(":.*$", "", checksum), NA),
      hash = ifelse(nzchar(checksum), sub("^[^:]*:", "", checksum), NA)
    )
  )
}

# Download, verify and optionally unzip the target into `dir`.
.download_fetch <- function(target, dir, extract) {
  fs::dir_create(dir)
  for (i in seq_len(nrow(target$files))) {
    file <- target$files[i, ]
    dest <- .path_join_remote(dir, file$path)
    fs::dir_create(dirname(dest))
    token <- if (isTRUE(file$send_token)) target$token
    .download_file(file$url, dest, token, target$required_origin)
    if (!is.na(file$algo)) {
      actual <- .transfer_log_step(
        paste("Verified the", file$algo, "checksum of"),
        file$path,
        switch(
          file$algo,
          md5 = unname(tools::md5sum(dest)),
          sha256 = digest::digest(file = dest, algo = "sha256"),
          stop(
            "Unsupported checksum ",
            file$algo,
            " for ",
            file$path,
            call. = FALSE
          )
        )
      )
      if (!identical(tolower(actual), tolower(file$hash))) {
        stop("Checksum mismatch for ", file$path, ".", call. = FALSE)
      }
    } else {
      warning(
        "Downloaded ",
        file$path,
        " without a checksum. Set sha256 on the remote to verify it.",
        call. = FALSE
      )
    }
    if (isTRUE(extract) && grepl("[.]zip$", dest, ignore.case = TRUE)) {
      .transfer_log_step(
        "Extracted",
        file$path,
        .unzip_remote(dest, dirname(dest))
      )
      unlink(dest, expand = FALSE)
    }
  }
  invisible(dir)
}

.download_file <- function(url, dest, token = NULL, required_origin = NULL) {
  handle <- .http_handle()
  curl::handle_setopt(handle, failonerror = TRUE)
  if (is.null(token)) {
    stage <- tempfile(tmpdir = dirname(dest))
    on.exit(unlink(stage, expand = FALSE))
    .http_fetch(url, handle, stage, filename = basename(dest))
    fs::file_move(stage, dest)
  } else {
    .http_fetch_redirects(
      url,
      handle,
      c(Authorization = paste("Bearer", token)),
      "Zenodo",
      dest_file = dest,
      required_origin = required_origin
    )
  }
  invisible(dest)
}

# libcurl enforces the size limit while streaming from 8.4.0. Older versions
# (or a zero limit) need the byte-counting path in .http_fetch().
.download_many_supported <- function() {
  limit <- .size_limit()
  !is.finite(limit) || (limit > 0 && .curl_version_at_least("8.4.0"))
}

# The caller owns the transfer files. Report the first failure in input order
# after all requests have settled, so a publication can safely release its claim.
.http_transfer_many <- function(
  urls,
  paths,
  labels,
  concurrency,
  upload = FALSE,
  content_md5 = NULL
) {
  # One request per connection keeps the limit independent of HTTP/2 streams.
  pool <- curl::new_pool(
    total_con = concurrency,
    host_con = concurrency,
    multiplex = FALSE
  )
  host <- NULL
  resources <- vector("list", length(paths))
  errors <- character(length(paths))
  status <- integer(length(paths))
  pending <- seq_along(paths)
  queued <- list()
  on.exit({
    # A signer can fail while an earlier PUT is already at the server.
    # Let that request settle before the caller rolls back the publication.
    for (handle in queued) {
      curl::multi_cancel(handle)
    }
    if (upload && length(curl::multi_list(pool))) {
      try(curl::multi_run(pool = pool), silent = TRUE)
    }
    for (handle in curl::multi_list(pool)) {
      curl::multi_cancel(handle)
    }
    for (close_resource in resources) {
      if (!is.null(close_resource)) try(close_resource(), silent = TRUE)
    }
  })

  for (attempt in seq_len(4L)) {
    for (i in pending) {
      # Sign only when a connection is available, including on retries.
      if (length(curl::multi_list(pool)) >= concurrency) {
        queued <- list()
        curl::multi_run(pool = pool, poll = TRUE)
      }
      url <- if (is.function(urls)) urls(i) else urls[[i]]
      if (!upload && is.null(host)) {
        host <- .transfer_host(url)
      }
      local({
        index <- i
        path <- paths[[index]]
        handle <- .http_handle()
        curl::handle_setopt(handle, url = url, pipewait = FALSE)
        errors[[index]] <<- ""
        status[[index]] <<- 0L
        writer <- function(...) invisible(NULL)
        if (upload) {
          if (!is.null(content_md5)) {
            curl::handle_setheaders(
              handle,
              "Content-MD5" = content_md5[[index]]
            )
          }
          con <- NULL
          resources[[index]] <<- function() {
            if (!is.null(con)) close(con)
          }
          curl::handle_setopt(
            handle,
            followlocation = FALSE,
            upload = TRUE,
            infilesize_large = file.size(path),
            readfunction = function(n) {
              if (is.null(con)) {
                con <<- file(path, "rb")
              }
              readBin(con, "raw", n = n)
            }
          )
        } else {
          unlink(path, expand = FALSE)
          writer <- curl::file_writer(path)
          resources[[index]] <<- function() writer(close = TRUE)
        }
        finish <- function() {
          resources[[index]]()
          resources[index] <<- list(NULL)
        }
        curl::multi_add(
          handle,
          data = writer,
          done = function(response) {
            finish()
            status[[index]] <<- response$status_code
            if (response$status_code >= 300L) {
              errors[[index]] <<- paste("HTTP", response$status_code)
            }
          },
          fail = function(message) {
            finish()
            errors[[index]] <<- message
          },
          pool = pool
        )
        if (upload) queued[[length(queued) + 1L]] <<- handle
      })
    }
    queued <- list()
    curl::multi_run(pool = pool)
    pending <- pending[
      status[pending] == 429L |
        (status[pending] >= 500L & status[pending] < 600L)
    ]
    if (!length(pending) || attempt == 4L) {
      break
    }
    Sys.sleep(0.25 * 2^(attempt - 1L))
  }

  failed <- which(nzchar(errors))
  if (length(failed)) {
    index <- failed[[1L]]
    if (!upload && grepl("file size", errors[[index]], ignore.case = TRUE)) {
      stop(
        .size_limit_message(paste0("The download of ", labels[[index]])),
        call. = FALSE
      )
    }
    stop(
      "Could not ",
      if (upload) "upload " else "download ",
      labels[[index]],
      ": ",
      .http_error_text(errors[[index]]),
      call. = FALSE
    )
  }
  invisible(host)
}

# Download concurrently, retaining the usual transfer log and empty files.
.download_many <- function(urls, paths, labels, concurrency) {
  started <- Sys.time()
  host <- .http_transfer_many(urls, paths, labels, concurrency)
  # An empty response leaves the lazily opened writer's file uncreated.
  missing <- !file.exists(paths)
  if (any(missing) && !all(file.create(paths[missing]))) {
    stop("Could not create empty download files.", call. = FALSE)
  }
  if (.transfer_log_active() && length(paths)) {
    seconds <- as.numeric(difftime(Sys.time(), started, units = "secs"))
    size <- .transfer_size_format(sum(file.size(paths)))
    duration <- .transfer_duration_format(seconds)
    count <- length(paths)
    .cli_debug("Downloaded {count} file(s) from {host}: {size} in {duration}")
  }
  invisible(paths)
}

.zenodo_record_get <- function(api, path, token, required_origin = NULL) {
  url <- paste0(api, "/", path)
  handle <- .http_handle()
  headers <- c(Accept = "application/json")
  response <- if (is.null(token)) {
    curl::handle_setheaders(handle, .list = as.list(headers))
    .http_fetch(url, handle)
  } else {
    .http_fetch_redirects(
      url,
      handle,
      c(headers, Authorization = paste("Bearer", token)),
      "Zenodo",
      required_origin = required_origin
    )
  }
  if (response$status_code >= 300L) {
    stop(
      "Zenodo returned HTTP ",
      response$status_code,
      " for ",
      path,
      ".",
      call. = FALSE
    )
  }
  jsonlite::parse_json(rawToChar(response$content))
}

# `token: <name>` reads ZENODO_TOKEN_<NAME> (or stored token); otherwise ZENODO_TOKEN.
.zenodo_token <- function(name = NULL) {
  value <- .auth_get_zenodo_token(name)
  if (nzchar(value)) {
    return(value)
  }
  if (!is.null(name)) {
    var <- .auth_zenodo_token_env_name(name)
    stop(
      "Set ",
      var,
      " or run projr_auth_zenodo(suffix = \"",
      name,
      "\") for the Zenodo token named ",
      name,
      ".",
      call. = FALSE
    )
  }
  NULL
}

.zenodo_download_token <- function(def) {
  token <- .zenodo_token(def[["token"]])
  draft <- def[["draft"]]
  if (!is.null(draft) && is.null(token)) {
    stop(
      "Set ZENODO_TOKEN to download Zenodo draft ",
      draft,
      ".",
      call. = FALSE
    )
  }
  token
}
