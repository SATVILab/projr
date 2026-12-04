# Zenodo archives through the GitHub release layer
# ================================================
#
# A `remotes.zenodo.<title>` with `concept` or `draft` can be selected in
# `build.dest`. projr then treats it as a flat archive like a GitHub release:
# `.yml_zenodo_as_github()` turns it into a GitHub remote with
# `transport: zenodo`, and the GitHub layer's release functions call the
# `.zen_*()` functions here instead of the GitHub API. Prefixes, the
# `projr.zip` metadata bundle, splitting and the publication history then
# work unchanged.
#
# A "release" is a Zenodo deposition and its "assets" are the files in the
# deposition's bucket. Builds only upload to a draft: `draft: <id>` names an
# unpublished deposition, and `concept: <id>` uses the concept's open
# new-version draft, creating one when needed. projr never publishes; publish
# on Zenodo's website. Readers outside a build read the latest published
# record of a concept.
#
# Zenodo has no conditional writes: uploading a file replaces one of the same
# name. Two builds can therefore both write the publication lock, so each
# write first checks that the lock is still this build's
# (`.zen_claim_check()`). Builds then race only within a single request.

# "zenodo" while sending (the draft); "zenodo-read" for readers.
.zen_mode <- function() {
  getOption("projr.github.transport")
}

.zen_active <- function() {
  !is.null(.zen_mode())
}

.zen_api <- function() {
  sub("/+$", "", Sys.getenv("PROJR_ZENODO_API", "https://zenodo.org/api"))
}

.zen_token <- function() {
  .zenodo_token(getOption("projr.github.token_name"))
}

.zen_headers <- function(json = TRUE) {
  token <- .zen_token()
  headers <- c(Accept = "application/json")
  if (json) {
    headers["Content-Type"] <- "application/json"
  }
  if (.is_string(token)) {
    headers["Authorization"] <- paste("Bearer", token)
  }
  headers
}

.zen_call <- function(method, url, what, body_json = NULL, body_file = NULL) {
  if (!startsWith(url, "http")) {
    url <- paste0(.zen_api(), "/", url)
  }
  headers <- .zen_headers(json = is.null(body_file))
  if (!is.null(body_file)) {
    headers["Content-Type"] <- "application/octet-stream"
  }
  response <- .gh_request(
    method,
    url,
    headers,
    body_json = body_json,
    body_file = body_file
  )
  if (response$status >= 300L && response$status != 404L) {
    stop(
      "Zenodo returned HTTP ",
      response$status,
      " for ",
      what,
      ".",
      call. = FALSE
    )
  }
  response
}

.zen_json <- function(method, url, what, body_json = NULL) {
  response <- .zen_call(method, url, what, body_json = body_json)
  if (response$status == 404L) {
    return(NULL)
  }
  .gh_response_json(response)
}

# Depositions found this session, by API and tag.
.zen_state <- new.env(parent = emptyenv())

# The deposition behind `tag` ("draft-<id>" or "concept-<id>"), or NULL.
# Sending uses the draft, creating a concept's new version if `create`.
# Readers use a concept's latest published record.
.zen_deposition <- function(tag, create = FALSE) {
  parts <- regmatches(tag, regexec("^(draft|concept)-([0-9]+)$", tag))[[1L]]
  if (!length(parts)) {
    stop("Invalid Zenodo archive reference: ", tag, call. = FALSE)
  }
  kind <- parts[[2L]]
  id <- parts[[3L]]
  if (kind == "draft") {
    deposition <- .zen_json("GET", paste0("deposit/depositions/", id), tag)
    if (is.null(deposition)) {
      stop("Zenodo draft ", id, " was not found.", call. = FALSE)
    }
    if (!isFALSE(deposition$submitted)) {
      stop(
        "Zenodo deposition ",
        id,
        " is published. Use its concept to add a new version.",
        call. = FALSE
      )
    }
    return(deposition)
  }
  latest <- .zen_json("GET", paste0("records/", id, "/versions/latest"), tag)
  if (is.null(latest)) {
    return(NULL)
  }
  if (identical(.zen_mode(), "zenodo-read")) {
    return(.zen_json("GET", paste0("records/", latest$id), tag))
  }
  key <- paste(.zen_api(), tag)
  cached <- .zen_state[[key]]
  if (!is.null(cached)) {
    return(.zen_json("GET", paste0("deposit/depositions/", cached), tag))
  }
  record <- .zen_json("GET", paste0("deposit/depositions/", latest$id), tag)
  draft <- .zen_open_draft(record)
  if (is.null(draft) && create) {
    record <- .zen_json(
      "POST",
      paste0("deposit/depositions/", latest$id, "/actions/newversion"),
      tag
    )
    draft <- .zen_open_draft(record)
  }
  if (!is.null(draft)) {
    .zen_state[[key]] <- draft$id
  }
  draft
}

.zen_open_draft <- function(record) {
  url <- record$links$latest_draft
  if (!.is_string(url)) {
    return(NULL)
  }
  draft <- .zen_json("GET", url, "the latest Zenodo draft")
  if (is.null(draft) || !isFALSE(draft$submitted)) {
    return(NULL)
  }
  draft
}

# A deposition's files as GitHub-shaped assets. The ID changes with the
# content, as a GitHub asset ID does on replacement.
.zen_release <- function(tag, create = FALSE) {
  deposition <- .zen_deposition(tag, create)
  if (is.null(deposition)) {
    return(NULL)
  }
  bucket <- deposition$links$bucket
  listing <- if (.is_string(bucket)) .zen_json("GET", bucket, tag)
  files <- if (.is_string(bucket)) {
    listing$contents
  } else {
    # A published record lists its files itself.
    lapply(deposition$files, function(file) {
      list(
        key = file$key,
        version_id = file$id,
        size = file$size,
        links = list(self = file$links$self)
      )
    })
  }
  assets <- lapply(files, .zen_asset, bucket = bucket)
  names(assets) <- vapply(assets, `[[`, character(1L), "name")
  list(
    id = deposition$id,
    upload_url = "zenodo",
    bucket = bucket,
    assets = assets,
    quota = listing[c("quota_size", "max_file_size", "size")]
  )
}

# The largest file the draft accepts as `asset_name`, replacing any file of
# that name, from the bucket's file size limit and remaining quota.
.zen_upload_limit <- function(tag, asset_name) {
  release <- .zen_release(tag)
  quota <- release$quota
  replaced <- as.numeric(release$assets[[asset_name]]$size %||% 0)
  remaining <- if (!is.null(quota$quota_size)) {
    quota$quota_size - (quota$size %||% 0) + replaced
  } else {
    Inf
  }
  min(remaining, quota$max_file_size %||% Inf)
}

.zen_upload <- function(tag, file_path, asset_name, overwrite) {
  release <- .zen_release(tag)
  if (is.null(release$bucket)) {
    stop("Zenodo archive ", tag, " has no open draft.", call. = FALSE)
  }
  if (!overwrite && !is.null(release$assets[[asset_name]])) {
    stop(
      "Asset '",
      asset_name,
      "' already exists in release '",
      tag,
      "' and overwrite is FALSE.",
      call. = FALSE
    )
  }
  .zen_claim_check(tag, release)
  response <- .zen_call(
    "PUT",
    paste0(release$bucket, "/", curl::curl_escape(asset_name)),
    paste("upload of", asset_name),
    body_file = file_path
  )
  .zen_asset(.gh_response_json(response), release$bucket)
}

# A file as a GitHub-shaped asset, remembering where to delete it.
.zen_asset <- function(file, bucket) {
  asset <- list(
    name = file$key,
    id = as.character(file$version_id),
    size = file$size,
    state = "uploaded",
    zenodo_url = file$links$self
  )
  if (.is_string(bucket)) {
    .zen_state[[paste0("asset:", asset$id)]] <- list(
      bucket = bucket,
      key = asset$name
    )
  }
  asset
}

.zen_delete <- function(asset_id) {
  where <- .zen_state[[paste0("asset:", asset_id)]]
  if (is.null(where)) {
    stop("Zenodo file ", asset_id, " is not in an open draft.", call. = FALSE)
  }
  scope <- .pub_state$github
  if (!is.null(scope$claim_id)) {
    .zen_claim_check(scope$tag, .zen_release(scope$tag))
  }
  .zen_call(
    "DELETE",
    paste0(where$bucket, "/", curl::curl_escape(where$key)),
    paste("deletion of", where$key)
  )
  TRUE
}

.zen_download <- function(asset, dest_file) {
  headers <- .zen_headers(json = FALSE)
  # Zenodo answers 406 to an Accept of application/octet-stream.
  headers["Accept"] <- "*/*"
  # Send the token only to the API's own origin.
  if (
    !identical(
      .https_origin(asset$zenodo_url, "Zenodo"),
      .https_origin(.zen_api(), "Zenodo")
    )
  ) {
    headers <- headers[names(headers) != "Authorization"]
  }
  response <- .gh_get(asset$zenodo_url, headers, dest_file = dest_file)
  if (response$status >= 300L) {
    stop(
      "Failed to download Zenodo file '",
      asset$name,
      "': HTTP ",
      response$status,
      call. = FALSE
    )
  }
  invisible(dest_file)
}

# Turn a publishing `remotes.zenodo.<title>` into the GitHub-shaped remote the
# rest of the build sends to.
.yml_zenodo_as_github <- function(definition, title) {
  tag <- if (!is.null(definition[["draft"]])) {
    paste0("draft-", definition[["draft"]])
  } else {
    paste0("concept-", definition[["concept"]])
  }
  prefix <- definition[["prefix"]] %||%
    tryCatch(sub("/", "-", .gh_repo_get(), fixed = TRUE), error = function(e) {
      NULL
    })
  if (is.null(prefix)) {
    stop(
      "Set remotes.zenodo.",
      title,
      ".prefix: the project has no GitHub repository to name its files.",
      call. = FALSE
    )
  }
  out <- list(
    repo = "zenodo/archive",
    tag = tag,
    prefix = prefix,
    transport = "zenodo"
  )
  keep <- c("token", "send", "content", "structure", "path-append-label")
  c(out, definition[intersect(names(definition), keep)])
}

# Whether a `remotes.zenodo.<title>` can receive builds.
.yml_zenodo_publishes <- function(definition) {
  !is.null(definition[["draft"]]) || !is.null(definition[["concept"]])
}

# The project version a Zenodo destination holds: its open draft's, else the
# latest published record's, as a new version's draft may lack its files.
.zen_remote_version <- function(target, workspace) {
  .with_remote_target("github", target, {
    version <- .zen_version_read(target, workspace)
    if (is.null(version) && startsWith(target$id, "concept-")) {
      version <- .with_zen_read(.zen_version_read(target, workspace))
    }
    version
  })
}

.with_zen_read <- function(code) {
  previous <- options(projr.github.transport = "zenodo-read")
  on.exit(options(previous), add = TRUE)
  force(code)
}

.zen_version_read <- function(target, workspace) {
  source <- list(
    type = "github",
    repo = target$repo,
    tag = target$id,
    token = target$token,
    credential = .zen_token()
  )
  source$release <- .gh_read_release(source$repo, source$tag, NULL)
  source$assets <- names(source$release$assets)
  if (!length(source$assets)) {
    return(NULL)
  }
  version <- .get_archive_version(source, workspace)
  if (is.null(version)) {
    stop(
      "The Zenodo deposition contains files but has no valid project ",
      "VERSION. Inspect it for an incomplete upload before retrying.",
      call. = FALSE
    )
  }
  version
}

# How messages name a remote type: "zenodo" for a Zenodo destination.
.remote_type_shown <- function(type, title, yml = .yml_get(NULL)) {
  if (type == "github" && !is.null(yml$remotes$zenodo[[title]])) {
    return("zenodo")
  }
  type
}

# A destination as messages name it, such as "zenodo destination 'share'
# (concept 123)".
.remote_shown <- function(type, title, target) {
  if (identical(target$transport, "zenodo")) {
    return(paste0(
      "zenodo destination '",
      title,
      "' (",
      sub("-", " ", target$id %||% target$tag),
      ")"
    ))
  }
  paste0(type, " destination '", target$id, "'")
}

# Stop if another build has replaced this build's publication lock.
.zen_claim_check <- function(tag, release) {
  scope <- .pub_state$github
  if (is.null(scope$claim_id) || !identical(scope$tag, tag)) {
    return(invisible(TRUE))
  }
  if (!identical(release$assets[["projr-manifest.lock"]]$id, scope$claim_id)) {
    stop(
      "Another build has claimed Zenodo deposition ",
      sub("-", " ", tag),
      ". Retry after it finishes.",
      call. = FALSE
    )
  }
  invisible(TRUE)
}
