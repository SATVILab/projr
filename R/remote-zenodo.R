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
  for (attempt in 1:5) {
    response <- .gh_request(
      method,
      url,
      headers,
      body_json = body_json,
      body_file = body_file
    )
    if (response$status != 429L || attempt == 5L) {
      break
    }
    .zen_rate_wait(response$headers)
  }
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

# Wait as long as Zenodo asks after HTTP 429 (Too Many Requests).
.zen_rate_wait <- function(headers) {
  seconds <- suppressWarnings(as.numeric(headers[["retry-after"]]))
  if (is.na(seconds %||% NA)) {
    reset <- suppressWarnings(as.numeric(headers[["x-ratelimit-reset"]]))
    seconds <- (reset %||% NA) - as.numeric(Sys.time())
  }
  if (is.na(seconds)) {
    seconds <- 60
  }
  seconds <- min(max(ceiling(seconds), 0), 300)
  .cli_info("Zenodo rate limit reached; waiting {seconds}s")
  Sys.sleep(seconds)
}

.zen_json <- function(method, url, what, body_json = NULL) {
  response <- .zen_call(method, url, what, body_json = body_json)
  if (response$status == 404L) {
    return(NULL)
  }
  .gh_response_json(response)
}

# Depositions resolved in this build, and where each file can be deleted.
.zen_state <- new.env(parent = emptyenv())

# The deposition behind `tag` ("draft-<id>" or "concept-<id>"), or NULL.
# Sending uses the draft, creating a concept's new version if `create`.
# Readers use a concept's latest published record. Within a build, each
# resolves once, as Zenodo limits clients to about 100 requests a minute. A
# draft is still read afresh each time: a new version's draft changes its
# bucket once it has copied the previous version's files.
.zen_deposition <- function(tag, create = FALSE) {
  run <- Sys.getenv("PROJR_BUILD_UUID")
  key <- paste(.zen_api(), tag, .zen_mode(), run)
  cached <- if (nzchar(run)) .zen_state[[key]]
  if (!is.null(cached) && !(create && isFALSE(cached))) {
    if (isFALSE(cached)) {
      return(NULL)
    }
    if (identical(.zen_mode(), "zenodo-read")) {
      return(cached)
    }
    return(.zen_json("GET", paste0("deposit/depositions/", cached$id), tag))
  }
  deposition <- .zen_deposition_find(tag, create)
  if (nzchar(run)) {
    .zen_state[[key]] <- deposition %||% FALSE
  }
  deposition
}

.zen_deposition_find <- function(tag, create) {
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
  if (identical(.zen_mode(), "zenodo-read")) {
    latest <- .zen_json("GET", paste0("records/", id, "/versions/latest"), tag)
    if (is.null(latest)) {
      return(NULL)
    }
    return(.zen_json("GET", paste0("records/", latest$id), tag))
  }
  draft <- .zen_concept_draft(id, tag)
  if (!is.null(draft) || !create) {
    return(draft)
  }
  latest <- .zen_json("GET", paste0("records/", id, "/versions/latest"), tag)
  if (is.null(latest)) {
    stop(
      "Zenodo concept ",
      id,
      " has no published version. Use `draft:` for an unpublished deposition.",
      call. = FALSE
    )
  }
  # The response is the new draft, holding copies of the latest files.
  draft <- .zen_json(
    "POST",
    paste0("deposit/depositions/", latest$id, "/actions/newversion"),
    tag
  )
  if (!isFALSE(draft$submitted)) {
    stop("Zenodo did not open a new version of ", tag, ".", call. = FALSE)
  }
  draft
}

# The concept's open new-version draft, or NULL. A published record's
# `latest_draft` link names the record itself even while a draft is open, so
# search for the draft instead.
.zen_concept_draft <- function(id, tag) {
  found <- .zen_json(
    "GET",
    paste0(
      "deposit/depositions?q=conceptrecid:",
      id,
      "&status=draft&all_versions=true&size=10"
    ),
    tag
  )
  for (deposition in found) {
    if (
      isFALSE(deposition$submitted) &&
        identical(as.character(deposition$conceptrecid), id)
    ) {
      return(.zen_json(
        "GET",
        paste0("deposit/depositions/", deposition$id),
        tag
      ))
    }
  }
  NULL
}

# A deposition's files as GitHub-shaped assets. The ID changes with the
# content, as a GitHub asset ID does on replacement.
.zen_release <- function(tag, create = FALSE) {
  deposition <- .zen_deposition(tag, create)
  published <- is.null(deposition) &&
    identical(.zen_mode(), "zenodo") &&
    startsWith(tag, "concept-")
  if (published) {
    # No open draft yet. The next one starts as a copy of the latest published
    # record, so preflight checks compare with that; it cannot be written.
    deposition <- .with_zen_read(.zen_deposition(tag))
  }
  if (is.null(deposition)) {
    return(NULL)
  }
  bucket <- if (!published) deposition$links$bucket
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
        checksum = file$checksum,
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

# The record's quota. Zenodo does not report it, so projr assumes Zenodo's
# defaults (50 GB and 100 files per record) unless PROJR_ZENODO_QUOTA or
# PROJR_ZENODO_MAX_FILES sets it for a record whose quota Zenodo has raised.
.zen_quota <- function(reported = NULL) {
  size <- trimws(Sys.getenv("PROJR_ZENODO_QUOTA"))
  files <- trimws(Sys.getenv("PROJR_ZENODO_MAX_FILES"))
  if (nzchar(files) && !grepl("^[0-9]+$", files)) {
    stop("PROJR_ZENODO_MAX_FILES must be a whole number.", call. = FALSE)
  }
  list(
    size = if (nzchar(size)) {
      .size_parse(size, "PROJR_ZENODO_QUOTA")
    } else {
      reported$quota_size %||% 50e9
    },
    files = if (nzchar(files)) as.numeric(files) else 100,
    assumed = !nzchar(size) && is.null(reported$quota_size)
  )
}

# What sending `label` would upload, planned as `.dest_send_label()` plans
# it, without changing anything.
.zen_label_plan <- function(target, label) {
  send <- target[["send"]]
  remotes <- .dsl_get_remotes(
    "github",
    target[["id"]],
    target[["path"]],
    target[["path-append-label"]],
    label,
    target[["structure"]],
    send[["strategy"]],
    send[["inspect"]],
    send[["cue"]]
  )
  plan <- .dsl_get_plan(
    send[["strategy"]],
    send[["inspect"]],
    remotes[["version_comp"]],
    "github",
    label,
    remotes[["remote_pre"]],
    remotes[["remote_dest_full"]],
    remotes[["remote_dest_empty"]],
    remotes[["remote_comp"]],
    send[["cue"]],
    FALSE
  )
  plan$full <- remotes$remote_dest_full[["fn"]]
  plan$empty <- remotes$remote_dest_empty[["fn"]]
  plan
}

.zen_size <- function(bytes) {
  format(
    structure(bytes, class = "object_size"),
    units = "auto",
    standard = "SI"
  )
}

.zen_sizes <- function(assets) {
  vapply(assets, function(x) as.numeric(x$size %||% 0), numeric(1L))
}

# The largest file the draft accepts as `asset_name`, replacing any file of
# that name.
.zen_upload_limit <- function(tag, asset_name) {
  release <- .zen_release(tag)
  sizes <- .zen_sizes(release$assets)
  name <- .gh_asset_name(asset_name)
  existing <- release$assets[[name]]
  if (is.null(existing) && endsWith(name, ".zip")) {
    existing <- .gh_parts_group(release$assets)[[name]]
  }
  replaced <- existing$size %||% 0
  min(
    .zen_quota(release$quota)$size - sum(sizes) + replaced,
    release$quota$max_file_size %||% Inf
  )
}

# An additive upload keeps remote files even when they are absent locally.
# Read their sizes in the same filename order used when merging the ZIP.
.zen_merged_sizes <- function(remote, fn, bytes) {
  stage <- .dir_create_tmp_random()
  on.exit(unlink(stage, recursive = TRUE, expand = FALSE))
  .remote_file_get_all_github(remote, stage)
  retained <- setdiff(list.files(stage, recursive = TRUE, all.files = TRUE), fn)
  sizes <- c(bytes, file.size(file.path(stage, retained)))
  names(sizes) <- c(fn, retained)
  sizes[order(names(sizes))]
}

.zen_quota_payload <- function(target, label, output_run, grouped) {
  dir <- .pub_payload_dir(label, staged = !output_run, create = FALSE)
  plan <- .zen_label_plan(target, label)
  latest <- target$structure == "latest"
  changed <- length(plan$fn_add) || length(plan$fn_rm) || plan$purge
  if (!changed && (!is.null(plan$full) || !is.null(plan$empty))) {
    return(NULL)
  }

  # Latest sync replaces the complete selected payload, even on removal only.
  sync <- latest && target$send$strategy %in% c("sync-diff", "sync-purge")
  fn <- if (changed && sync) {
    .dsl_get_fn_source(label)
  } else {
    plan$fn_add
  }
  settings <- .gh_split_for(split = target$send$split, label = label)
  empty <- !length(fn)
  if (!empty) {
    paths <- if (is.null(settings)) {
      file.path(dir, fn)
    } else {
      .gh_split_source(dir, fn)
    }
    bytes <- file.size(paths)
    if (!sync && !is.null(plan$full)) {
      merged <- .zen_merged_sizes(
        c(tag = target$id, fn = plan$full),
        fn,
        bytes
      )
      fn <- names(merged)
      bytes <- unname(merged)
    }
  } else {
    # Match the marker sent by .dsl_ip_fr_ensure_exists() under the claim.
    if (
      !is.null(plan$empty) ||
        !(latest || length(plan$fn_rm) || target$send$cue == "always")
    ) {
      return(NULL)
    }
    fn <- "projr-empty"
    bytes <- 0
  }
  count <- if (is.null(settings)) {
    1
  } else {
    .gh_split_plan(fn, dir, settings, sizes = bytes)$count
  }
  # The draft already holds a sequential prefix on retry. The uploader
  # verifies each part's name and bytes before reusing its observed ID.
  saved <- if (count > 1L) {
    name <- .remote_get_path_rel_github(
      target[["path"]],
      target[["path-append-label"]],
      label,
      target$structure,
      projr_version_get(),
      empty
    )
    .gh_split_prefix(grouped, .gh_asset_name(name), count)
  }
  estimated <- sum(bytes) + sum(100 + 2 * nchar(fn, "bytes")) + 100
  list(
    before = plan$full,
    after = plan$empty,
    upload = c(
      files = count - length(saved),
      bytes = max(0, estimated - sum(.zen_sizes(saved)))
    )
  )
}

# Plan in upload order. A full archive is deleted before its replacement
# uploads, but an empty marker stays until the full payload has arrived.
.zen_quota_check <- function(entries, output_run) {
  id <- entries[[1L]]$target$id
  release <- .zen_release(id)
  if (is.null(release)) {
    return(invisible(TRUE))
  }
  quota <- .zen_quota(release$quota)
  sizes <- .zen_sizes(release$assets)
  grouped <- .gh_parts_group(release$assets)
  existing <- function(name) {
    archive <- if (!is.null(name)) grouped[[.gh_asset_name(name)]]
    if (is.null(archive)) {
      return(c(files = 0, bytes = 0))
    }
    c(files = max(1, length(archive$parts)), bytes = archive$size %||% 0)
  }

  # Reserve the claim and estimated metadata growth from the start.
  remaining <- c(files = length(sizes), bytes = sum(sizes))
  sent <- c(files = 1, bytes = 64 * 1024)
  peak <- remaining + sent
  for (entry in entries) {
    for (label in entry$labels) {
      payload <- .zen_quota_payload(entry$target, label, output_run, grouped)
      if (is.null(payload)) {
        next
      }
      remaining <- remaining - existing(payload$before)
      sent <- sent + payload$upload
      peak <- pmax(peak, remaining + sent)
      remaining <- remaining - existing(payload$after)
    }
  }
  # The metadata bundle replaces its old copy before releasing the claim.
  bundle <- existing(.gh_bundle_name)
  remaining <- remaining - bundle
  sent <- sent + c(1, bundle[["bytes"]])
  peak <- pmax(peak, remaining + sent)
  if (peak[["bytes"]] <= quota$size && peak[["files"]] <= quota$files) {
    return(invisible(TRUE))
  }
  need_bytes <- sent[["bytes"]]
  need_files <- sent[["files"]]
  left_bytes <- quota$size - (peak[["bytes"]] - need_bytes)
  left_files <- quota$files - (peak[["files"]] - need_files)
  stop(
    "Zenodo deposition ",
    sub("-", " ", id),
    " has room for ",
    .zen_size(max(left_bytes, 0)),
    " and ",
    max(left_files, 0),
    " files, but this build would add about ",
    .zen_size(need_bytes),
    " in ",
    need_files,
    " files. Peak usage including the publication lock is ",
    peak[["files"]],
    " files. The draft holds ",
    length(sizes),
    " files (",
    .zen_size(sum(sizes)),
    "). ",
    if (quota$assumed) {
      paste0(
        "Zenodo does not report a record's quota, so projr assumes its ",
        "defaults of ",
        .zen_size(quota$size),
        " and ",
        quota$files,
        " files. "
      )
    },
    "Free space in the draft, or, if Zenodo has raised the record's quota, ",
    "set PROJR_ZENODO_QUOTA and PROJR_ZENODO_MAX_FILES. Nothing was sent.",
    call. = FALSE
  )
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
    # A new version's draft copies files under new IDs; compare by content.
    checksum = file$checksum,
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
