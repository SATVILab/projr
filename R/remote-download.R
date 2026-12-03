# Read-only `url` and `zenodo` remotes for build.source. Neither has a projr
# manifest: files are downloaded into staging, checked against any published
# checksum, optionally unzipped, then hashed and planned like a dev build.

# The files to fetch: one row per file with its URL, name and checksum, and
# an `id` when the source has a pin, record or deposition identifier.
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
  draft <- def[["draft"]]
  record <- if (!is.null(draft)) {
    if (is.null(token)) {
      stop(
        "Set ZENODO_TOKEN to download Zenodo draft ",
        draft,
        ".",
        call. = FALSE
      )
    }
    prefix <- paste0(.zenodo_api_base(), "/")
    if (!startsWith(prefix, "https://")) {
      stop("Zenodo drafts require an HTTPS API URL.", call. = FALSE)
    }
    deposition <- .zenodo_record_get(
      paste0("deposit/depositions/", draft),
      token
    )
    if (
      !identical(as.character(deposition$id), as.character(draft)) ||
        !identical(deposition$submitted, FALSE)
    ) {
      stop(
        "Zenodo deposition ",
        draft,
        " is not the requested unpublished draft.",
        call. = FALSE
      )
    }
    deposition
  } else if (!is.null(def[["record"]])) {
    .zenodo_record_get(paste0("records/", def[["record"]]), token)
  } else {
    .zenodo_record_get(
      paste0("records/", def[["concept"]], "/versions/latest"),
      token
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
  wanted <- unlist(def[["files"]]) %||% keys
  missing <- setdiff(wanted, keys)
  if (length(missing)) {
    stop(
      "Zenodo ",
      kind,
      " ",
      record[["id"]],
      " has no ",
      paste(missing, collapse = ", "),
      ".",
      call. = FALSE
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
    if (any(!startsWith(urls, prefix))) {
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
    files = data.frame(
      url = urls,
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

.zenodo_api_base <- function() {
  sub("/+$", "", Sys.getenv("PROJR_ZENODO_API", "https://zenodo.org/api"))
}

.zenodo_record_get <- function(path, token = NULL) {
  response <- curl::curl_fetch_memory(
    paste0(.zenodo_api_base(), "/", path),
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
