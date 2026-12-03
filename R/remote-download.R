# Read-only `url` and `zenodo` remotes for build.source. Neither has a projr
# manifest: files are downloaded into staging, checked against any published
# checksum, optionally unzipped, then hashed and planned like a dev build.

# The files to fetch: one row per file with its URL, name and checksum, and
# an `id` for an immutable selection (a pinned URL or a Zenodo record).
.download_target <- function(type, def) {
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
  token <- .zenodo_token(def[["token"]])
  record <- if (!is.null(def[["record"]])) {
    .zenodo_record_get(paste0("records/", def[["record"]]), token)
  } else {
    .zenodo_record_get(
      paste0("records/", def[["concept"]], "/versions/latest"),
      token
    )
  }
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
  checksum <- vapply(files, function(x) x[["checksum"]] %||% "", character(1L))
  list(
    id = as.character(record[["id"]]),
    token = token,
    files = data.frame(
      url = vapply(files, function(x) x[["links"]][["self"]], character(1L)),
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
    .download_file(file$url, dest, target$token)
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
        stop(
          "Checksum mismatch for ",
          file$path,
          " from ",
          file$url,
          ".",
          call. = FALSE
        )
      }
    } else {
      warning(
        "Downloaded ",
        file$url,
        " without a checksum. Set sha256 on the remote to verify it.",
        call. = FALSE
      )
    }
    if (isTRUE(extract) && grepl("[.]zip$", dest, ignore.case = TRUE)) {
      .size_check_zip(dest)
      utils::unzip(dest, exdir = dirname(dest))
      unlink(dest)
    }
  }
  invisible(dir)
}

.download_file <- function(url, dest, token = NULL) {
  handle <- .http_handle()
  if (!is.null(token)) {
    curl::handle_setheaders(handle, Authorization = paste("Bearer", token))
  }
  .size_download(
    curl::curl_download(url, dest, handle = handle, quiet = TRUE),
    url
  )
}

.zenodo_record_get <- function(path, token = NULL) {
  response <- curl::curl_fetch_memory(
    paste0(
      Sys.getenv("PROJR_ZENODO_API", "https://zenodo.org/api"),
      "/",
      path
    ),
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
    return(value)
  }
  if (!is.null(name)) {
    stop("Set ", var, " for the Zenodo token named ", name, ".", call. = FALSE)
  }
  NULL
}
