# Read-only `url` and `zenodo` remotes for build.source. Neither has a projr
# manifest: files are downloaded into staging, checked against any published
# checksum, optionally unzipped, then hashed and planned like a dev build.

# The files to fetch: one row per file with its URL, name and checksum, and
# an `id` for an immutable selection (a pinned URL or a Zenodo record).
.download_target <- function(type, def) {
  if (type == "url") {
    .yml_check_remote_download("url", list(source = def))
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
  api <- Sys.getenv("PROJR_ZENODO_API", "https://zenodo.org/api")
  origin <- .https_origin(api, "Zenodo")
  token <- .zenodo_token(def[["token"]])
  path <- if (!is.null(def[["record"]])) {
    paste0("records/", def[["record"]])
  } else {
    paste0("records/", def[["concept"]], "/versions/latest")
  }
  record <- .zenodo_record_get(api, path, token)
  files <- record[["files"]]
  if (!length(files)) {
    stop("Zenodo record ", record[["id"]], " lists no files.", call. = FALSE)
  }
  keys <- vapply(files, `[[`, character(1L), "key")
  wanted <- unlist(def[["files"]]) %||% keys
  missing <- setdiff(wanted, keys)
  if (length(missing)) {
    stop(
      "Zenodo record ",
      record[["id"]],
      " has no ",
      paste(missing, collapse = ", "),
      ".",
      call. = FALSE
    )
  }
  files <- files[match(wanted, keys)]
  urls <- vapply(files, function(x) x[["links"]][["self"]], character(1L))
  checksum <- vapply(files, function(x) x[["checksum"]] %||% "", character(1L))
  list(
    id = as.character(record[["id"]]),
    token = token,
    files = data.frame(
      url = urls,
      send_token = vapply(
        urls,
        .https_origin,
        character(1L),
        service = "Zenodo"
      ) ==
        origin,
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
    .download_file(file$url, dest, token)
    if (!is.na(file$algo)) {
      actual <- switch(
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
      .unzip_remote(dest, dirname(dest))
      unlink(dest, expand = FALSE)
    }
  }
  invisible(dir)
}

.download_file <- function(url, dest, token = NULL) {
  handle <- .http_handle()
  if (!is.null(token)) {
    curl::handle_setheaders(handle, Authorization = paste("Bearer", token))
  }
  curl::handle_setopt(handle, failonerror = TRUE)
  stage <- tempfile(tmpdir = dirname(dest))
  on.exit(unlink(stage, expand = FALSE))
  .http_fetch(url, handle, stage, filename = basename(dest))
  fs::file_move(stage, dest)
  invisible(dest)
}

.zenodo_record_get <- function(api, path, token) {
  response <- .http_fetch(
    paste0(api, "/", path),
    handle = curl::handle_setheaders(
      .http_handle(),
      Accept = "application/json",
      .list = if (!is.null(token)) {
        list(Authorization = paste("Bearer", token))
      }
    )
  )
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

# `token: <name>` reads ZENODO_TOKEN_<NAME>; otherwise ZENODO_TOKEN, if set.
.zenodo_token <- function(name = NULL) {
  var <- if (is.null(name)) {
    "ZENODO_TOKEN"
  } else {
    paste0("ZENODO_TOKEN_", toupper(gsub("[^A-Za-z0-9]", "_", name)))
  }
  value <- Sys.getenv(var)
  if (nzchar(value)) {
    .http_check_auth_redirects("Zenodo")
    return(value)
  }
  if (!is.null(name)) {
    stop("Set ", var, " for the Zenodo token named ", name, ".", call. = FALSE)
  }
  NULL
}
