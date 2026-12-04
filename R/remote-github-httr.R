# ========================
# check existence
# ========================

#' Check if a GitHub release exists
#'
#' @description
#' Uses the GitHub API directly to check if a release with the given tag exists.
#' This is faster and more explicit than relying on piggyback internals.
#'
#' @param repo Character string. Repository in format "owner/repo".
#' @param tag Character string. Release tag to check.
#' @param api_url Character string.
#' Optional GitHub API URL for enterprise instances.
#' @param token Character string.
#' Optional GitHub token. If not provided, uses
#'   `.auth_get_github_pat_find()`.
#'
#' @return Logical TRUE/FALSE if release exists/doesn't exist and stops on auth errors
#' @keywords internal
.remote_check_exists_github_httr <- function(
  repo,
  tag,
  api_url = NULL,
  token = NULL
) {
  if (!is.null(.pub_github_scope(repo, tag, api_url, token))) {
    return(TRUE)
  }
  if (.zen_active()) {
    return(!is.null(.zen_deposition(tag)))
  }
  base <- .github_api_base(api_url)

  # Encode tag safely (handles slashes, spaces, etc.)
  tag_enc <- utils::URLencode(tag, reserved = TRUE)

  url <- sprintf("%s/repos/%s/releases/tags/%s", base, repo, tag_enc)

  # Use explicit token if provided, otherwise reuse existing PAT finder
  tok <- token %||% .auth_get_github_pat_find(api_url = api_url)

  headers <- c("Accept" = "application/vnd.github+json")
  if (.is_string(tok)) {
    # GitHub accepts both "token" and "Bearer"; use conventional "token"
    headers["Authorization"] <- paste("token", tok)
  }

  resp <- .gh_request("GET", url, headers)
  status <- resp$status

  if (status == 200L) {
    TRUE
  } else if (status == 404L) {
    FALSE
  } else if (status == 401L || status == 403L) {
    stop(
      "GitHub API authentication error (status ",
      status,
      ") ",
      "when checking release existence for tag '",
      tag,
      "' in repo '",
      repo,
      "'. ",
      "Please check your GITHUB_PAT is set correctly.",
      call. = FALSE
    )
  } else {
    stop(
      "Unexpected HTTP status from GitHub API: ",
      status,
      " (url: ",
      url,
      ")",
      call. = FALSE
    )
  }
}

# ========================
# check existence of remote_final
# ========================

.remote_final_check_exists_github_httr <- function(
  repo,
  tag,
  asset,
  api_url = NULL,
  token = NULL
) {
  assets <- .remote_ls_final_github_httr(
    repo = repo,
    tag = tag,
    api_url = api_url,
    token = token
  )
  if (length(assets) == 0L) {
    return(FALSE)
  }
  asset %in% assets
}

# ========================
# Create release
# ========================

.gh_release_branch_sha <- function(
  repo,
  branch,
  tag,
  api_url = NULL,
  token = NULL
) {
  ref <- .gh_git_object(
    repo,
    paste0("/git/ref/heads/", utils::URLencode(branch, reserved = TRUE)),
    api_url,
    token
  )
  sha <- ref$object$sha
  if (
    !identical(ref$object$type, "commit") ||
      !.is_string(sha) ||
      !grepl("^[0-9a-f]{40}$", sha)
  ) {
    stop(
      "GitHub branch '",
      branch,
      "' does not identify a commit in ",
      repo,
      ".",
      call. = FALSE
    )
  }
  # GitHub ignores target_commitish when the Git tag already exists.
  existing <- .gh_tag_sha(repo, tag, api_url, token)
  if (!is.null(existing) && !identical(existing, sha)) {
    stop(
      "Existing Git tag '",
      tag,
      "' does not point to branch '",
      branch,
      "' at ",
      sha,
      ".",
      call. = FALSE
    )
  }
  sha
}

.gh_git_object <- function(repo, endpoint, api_url, token, missing = FALSE) {
  base <- paste0(.github_api_base(api_url), "/repos/", repo)
  token <- token %||% .auth_get_github_pat_find(api_url = api_url)
  headers <- c(Accept = "application/vnd.github+json")
  if (.is_string(token)) {
    headers["Authorization"] <- paste("token", token)
  }

  response <- .gh_request("GET", paste0(base, endpoint), headers)
  if (missing && response$status == 404L) {
    return(NULL)
  }
  .gh_response_check(response, task = paste("read", endpoint, "in", repo))
  .gh_response_json(response)
}

.gh_tag_sha <- function(repo, tag, api_url = NULL, token = NULL) {
  ref <- .gh_git_object(
    repo,
    paste0("/git/ref/tags/", utils::URLencode(tag, reserved = TRUE)),
    api_url,
    token,
    missing = TRUE
  )
  if (is.null(ref)) {
    return(NULL)
  }
  object <- ref$object
  while (identical(object$type, "tag")) {
    object <- .gh_git_object(
      repo,
      paste0("/git/tags/", object$sha),
      api_url,
      token
    )$object
  }
  if (identical(object$type, "commit") && .is_string(object$sha)) {
    return(object$sha)
  }
  NA_character_
}

#' Create a GitHub release
#'
#' @description
#' Creates a GitHub release for the given tag using the GitHub REST API.
#'
#' @param repo Character string. Repository in format "owner/repo".
#' @param tag Character string. Release tag.
#' @param description Character string. Release body text.
#' @param api_url Character string. Optional GitHub API URL (for Enterprise).
#' @param token Character string. Optional GitHub token. If not supplied,
#'   `.auth_get_github_pat_find()` is used.
#' @param draft Logical. Whether the release should be created as a draft.
#* @param prerelease Logical. Whether the release is a prerelease.
#' @param target_commitish Character string. Optional target commitish
#'   (branch or SHA). If NULL, GitHub uses the default branch.
#'
#' @return Parsed release object (list) from GitHub API on success.
#' @keywords internal
.gh_release_create_httr <- function(
  repo,
  tag,
  description,
  api_url = NULL,
  token = NULL,
  draft = FALSE,
  prerelease = FALSE,
  target_commitish = NULL
) {
  if (.zen_active()) {
    return(invisible(.zen_release(tag, create = TRUE)))
  }
  base <- .github_api_base(api_url)
  url <- sprintf("%s/repos/%s/releases", base, repo)

  tok <- token %||% .auth_get_github_pat_find(api_url = api_url)

  headers <- c(
    "Accept" = "application/vnd.github+json",
    "Content-Type" = "application/json"
  )
  if (.is_string(tok)) {
    headers["Authorization"] <- paste("token", tok)
  }

  body <- list(
    tag_name = tag,
    name = tag, # you can change this if you want a nicer title
    body = description,
    draft = isTRUE(draft),
    prerelease = isTRUE(prerelease)
  )
  if (!is.null(target_commitish)) {
    body$target_commitish <- target_commitish
  }

  resp <- .gh_request("POST", url, headers, body_json = body)

  status <- resp$status

  if (status == 201L) {
    .gh_response_json(resp)
  } else if (status == 422L) {
    # Typically "Validation Failed" – often because the release already exists
    detail <- tryCatch(
      .gh_response_json(resp)$message,
      error = function(e) NULL
    )
    stop(
      "Failed to create release (likely already exists): HTTP 422",
      if (!is.null(detail)) paste0(" - ", detail) else "",
      call. = FALSE
    )
  } else {
    stop(
      "Failed to create release: HTTP ",
      status,
      " (url: ",
      url,
      ")",
      call. = FALSE
    )
  }
}


# ========================
# List all final remotes in a particular pre-remote
# ========================

#' Get release information by tag
#'
#' @description
#' Fetches release information from GitHub API using the tag name.
#'
#' @param repo Character string. Repository in format "owner/repo".
#' @param tag Character string. Release tag.
#' @param api_url Character string. Optional GitHub API URL.
#' @param token Character string. Optional GitHub token.
#'
#' @return List containing release information from GitHub API.
#' @keywords internal
.remote_ls_final_github_httr <- function(
  repo,
  tag,
  api_url = NULL,
  token = NULL
) {
  asset_list <- .remote_get_info_github_httr(
    repo = repo,
    tag = tag,
    api_url = api_url,
    token = token
  )
  if (length(asset_list) == 0L) {
    character(0L)
  } else {
    vapply(
      asset_list,
      function(x) x$name,
      FUN.VALUE = character(1L)
    )
  }
}

.remote_get_info_github_httr <- function(
  repo,
  tag,
  api_url = NULL,
  token = NULL,
  missing_ok = FALSE
) {
  scope <- .pub_github_scope(repo, tag, api_url, token)
  if (!is.null(scope)) {
    return(unname(scope$release$assets))
  }
  if (.zen_active()) {
    release <- .zen_release(tag)
    if (is.null(release)) {
      if (missing_ok) {
        return(list())
      }
      stop("Release not found: ", tag, " in Zenodo.", call. = FALSE)
    }
    return(.gh_bundle_expand(
      .gh_parts_group(.gh_asset_view(unname(release$assets))),
      repo,
      tag,
      api_url,
      token
    ))
  }
  base <- .github_api_base(api_url)
  tag_enc <- utils::URLencode(tag, reserved = TRUE)
  url <- sprintf("%s/repos/%s/releases/tags/%s", base, repo, tag_enc)

  tok <- token %||% .auth_get_github_pat_find(api_url = api_url)
  headers <- c("Accept" = "application/vnd.github+json")
  if (.is_string(tok)) {
    headers["Authorization"] <- paste("token", tok)
  }

  resp <- .gh_request("GET", url, headers)
  status <- resp$status

  if (status == 200L) {
    assets <- .gh_response_json(resp)$assets
    if (missing_ok && !is.list(assets)) {
      stop(
        "GitHub returned an invalid asset list for '",
        tag,
        "' in ",
        repo,
        ".",
        call. = FALSE
      )
    }
    return(.gh_bundle_expand(
      .gh_parts_group(.gh_asset_view(assets)),
      repo,
      tag,
      api_url,
      tok
    ))
  } else if (status == 404L) {
    if (missing_ok) {
      # GitHub returns 404 for private repositories the caller cannot read.
      if (
        .gh_repo_check_exists_httr(dirname(repo), basename(repo), api_url, tok)
      ) {
        return(list())
      }
      stop(
        "Cannot read GitHub repository '",
        repo,
        "'. Check its name and access.",
        call. = FALSE
      )
    }
    stop("Release not found: ", tag, " in ", repo, call. = FALSE)
  } else {
    stop(
      "Failed to get release: HTTP ",
      status,
      " (url: ",
      url,
      ")",
      call. = FALSE
    )
  }
}

# =======================
# Get information about the final remote
# =======================

.remote_final_get_info_github_httr <- function(
  repo,
  tag,
  asset_name,
  api_url = NULL,
  token = NULL
) {
  asset_list <- .remote_get_info_github_httr(
    repo = repo,
    tag = tag,
    api_url = api_url,
    token = token
  )

  if (length(asset_list) == 0L) {
    stop(
      "No assets found in release '",
      tag,
      "' for repo '",
      repo,
      "'.",
      call. = FALSE
    )
  }

  for (asset in asset_list) {
    if (asset$name == asset_name) {
      return(asset)
    }
  }

  stop(
    "Asset '",
    asset_name,
    "' not found in release '",
    tag,
    "' for repo '",
    repo,
    "'.",
    call. = FALSE
  )
}


# ========================
# Delete a remote
# ========================

#' Delete a GitHub release
#'
#' @param repo Character string. Repository in format "owner/repo".
#' @param tag Character string. Release tag to delete.
#' @param api_url Optional GitHub API base URL.
#' @param token Optional GitHub token.
#' @return Logical TRUE on success, FALSE if not found.
#' @keywords internal
.remote_rm_github_httr <- function(repo, tag, api_url = NULL, token = NULL) {
  .assert_string(repo, TRUE)
  .assert_string(tag, TRUE)

  base <- .github_api_base(api_url)
  tag_enc <- utils::URLencode(tag, reserved = TRUE)

  # First get the release to obtain its ID (required for DELETE)
  url_release <- sprintf("%s/repos/%s/releases/tags/%s", base, repo, tag_enc)

  tok <- token %||% .auth_get_github_pat_find(api_url = api_url)
  headers <- c("Accept" = "application/vnd.github+json")
  if (.is_string(tok)) {
    headers["Authorization"] <- paste("token", tok)
  }

  resp_get <- .gh_request("GET", url_release, headers)
  status_get <- resp_get$status

  if (status_get == 404L) {
    return(FALSE)
  }
  if (status_get != 200L) {
    stop(
      "Failed to fetch release for deletion: HTTP ",
      status_get,
      " (url: ",
      url_release,
      ")",
      call. = FALSE
    )
  }

  release_obj <- .gh_response_json(resp_get)
  release_id <- release_obj$id %||% NA_integer_
  if (is.na(release_id)) {
    stop("Failed to obtain release id for tag '", tag, "'.", call. = FALSE)
  }

  url_delete <- sprintf(
    "%s/repos/%s/releases/%s",
    base,
    repo,
    .gh_resource_id(release_id)
  )
  resp_del <- .gh_request("DELETE", url_delete, headers)
  status_del <- resp_del$status

  if (status_del == 204L) {
    return(TRUE)
  }
  if (status_del == 404L) {
    return(FALSE)
  }
  stop(
    "Failed to delete release: HTTP ",
    status_del,
    " (url: ",
    url_delete,
    ")",
    call. = FALSE
  )
}

# ========================
# Empty final remote
# ========================

#' Delete a release asset
#'
#' @description
#' Deletes an asset from a GitHub release by filename.
#'
#' @param repo Character string. Repository in format "owner/repo".
#' @param tag Character string. Release tag.
#' @param fn Character string. Filename of the asset to delete.
#' @param api_url Character string. Optional GitHub API URL.
#' @param token Character string. Optional GitHub token.
#'
#' @return Logical. TRUE if successful.
#' @keywords internal
.remote_final_rm_github_httr <- function(
  repo,
  tag,
  fn,
  api_url = NULL,
  token = NULL
) {
  if (length(fn) != 1L) {
    stop("Expected exactly one fn to delete, got ", length(fn), call. = FALSE)
  }

  asset <- .remote_final_get_info_github_httr(
    repo = repo,
    tag = tag,
    asset_name = fn,
    api_url = api_url,
    token = token
  )
  for (part in asset$parts %||% list(asset)) {
    .gh_release_asset_delete_id(repo, part$id, api_url, token)
  }
  TRUE
}

.gh_release_asset_delete_id <- function(
  repo,
  assetid,
  api_url = NULL,
  token = NULL
) {
  if (.zen_active()) {
    .zen_delete(assetid)
    scope <- .pub_state$github
    if (!is.null(scope)) {
      scope$release$assets <- Filter(
        function(x) !identical(x$id, assetid),
        scope$release$assets
      )
    }
    return(TRUE)
  }
  base <- .github_api_base(api_url)
  url <- .gh_release_asset_api(repo, assetid, base)

  scope <- .pub_state$github
  if (
    !is.null(scope) &&
      (!identical(scope$repo, repo) ||
        !identical(scope$api, base))
  ) {
    scope <- NULL
  }
  tok <- token %||%
    scope$token %||%
    .auth_get_github_pat_find(api_url = api_url)
  headers <- c("Accept" = "application/vnd.github+json")
  if (.is_string(tok)) {
    headers["Authorization"] <- paste("token", tok)
  }

  resp <- .gh_request("DELETE", url, headers)
  status <- resp$status

  if (status == 204L) {
    if (!is.null(scope)) {
      scope$release$assets <- Filter(
        function(x) !identical(x$id, assetid),
        scope$release$assets
      )
    }
    TRUE
  } else if (status == 404L && !is.null(scope)) {
    stop(errorCondition(
      paste0(
        "GitHub asset ",
        assetid,
        " changed during publication (HTTP 404)."
      ),
      class = c("projr_publication_conflict", "projr_error")
    ))
  } else {
    stop(
      "Failed to delete asset: HTTP ",
      status,
      " (url: ",
      url,
      ")",
      call. = FALSE
    )
  }
}

# ========================
# Download all files
# ========================

#' Download all assets from a GitHub release
#'
#' @description
#' Downloads every asset attached to a GitHub release (identified by tag)
#' into a local directory. Uses the GitHub API via `.gh_request()` and supports
#' GitHub Enterprise via `api_url`.
#'
#' @param repo Character string. Repository in format "owner/repo".
#' @param tag Character string. Release tag.
#' @param fn Character string. Asset filename to download.
#' @param asset Optional asset metadata from an existing release listing.
#' @param dest_dir Character string. Local directory to save assets into.
#'   Created if it does not exist.
#' @param api_url Character string. Optional GitHub API URL.
#' @param token Character string. Optional GitHub token. If not supplied,
#'   `.auth_get_github_pat_find()` is used.
#' @param overwrite Logical. If FALSE, existing files are left untouched.
#'
#' @param asset An already captured release asset, if available.
#' @param ... Optional transfer arguments for `.gh_request()`, such as `max_bytes`.
#' @return Character vector of downloaded file paths (invisibly).
#' @keywords internal
.remote_file_get_all_github_httr <- function(
  repo,
  tag,
  fn,
  dest_dir,
  api_url = NULL,
  token = NULL,
  overwrite = TRUE,
  asset = NULL,
  ...
) {
  .assert_string(fn, TRUE)
  if (!.path_rel_is_safe(fn) || basename(fn) != fn) {
    stop("Invalid GitHub release asset filename.", call. = FALSE)
  }
  # Get release info (includes assets) using existing helper
  asset <- asset %||%
    .remote_final_get_info_github_httr(
      repo = repo,
      tag = tag,
      asset_name = fn,
      api_url = api_url,
      token = token
    )

  if (!identical(asset$name, fn)) {
    stop("GitHub asset metadata names a different file.", call. = FALSE)
  }
  if (!is.null(asset$member)) {
    return(.gh_bundle_extract(repo, tag, asset, dest_dir, api_url, token))
  }
  if (!is.null(asset$parts)) {
    return(.gh_parts_download(repo, tag, asset, fn, dest_dir, api_url, token))
  }
  dest_file <- .path_join_remote(dest_dir, fn)
  if (!is.null(asset$zenodo_url)) {
    fs::dir_create(dest_dir)
    return(.zen_download(asset, dest_file))
  }
  download_url <- .gh_release_asset_api(
    repo,
    asset$id,
    .github_api_base(api_url)
  )
  # Ensure destination directory exists
  if (!dir.exists(dest_dir)) {
    dir.create(dest_dir, recursive = TRUE, showWarnings = FALSE)
  }

  # Prepare headers for authenticated download if needed
  tok <- token %||%
    .pub_github_scope(repo, tag, api_url)$token %||%
    .auth_get_github_pat_find(api_url = api_url)
  headers <- c("Accept" = "application/octet-stream")
  if (.is_string(tok)) {
    headers["Authorization"] <- paste("token", tok)
  }

  asset_name <- fn
  if (!overwrite && file.exists(dest_file)) {
    .cli_debug(
      "GitHub release: Skipping existing asset '{asset_name}' in '{dest_file}'"
    )
    return(invisible(dest_file))
  }

  .cli_debug(
    "GitHub release: Downloading asset '{asset_name}' from tag '{tag}' to '{dest_file}'"
  )

  resp <- .gh_get(download_url, headers, dest_file = dest_file, ...)

  status <- resp$status

  if (status < 200L || status >= 300L) {
    stop(
      "Failed to download asset '",
      asset_name,
      "': HTTP ",
      status,
      " (url: ",
      download_url,
      ")",
      call. = FALSE
    )
  }

  invisible(dest_file)
}

.gh_httr_get_assetid <- function(
  repo,
  tag,
  asset_name,
  api_url = NULL,
  token = NULL
) {
  # about all assets in the release
  .remote_final_get_info_github_httr(
    repo = repo,
    tag = tag,
    asset_name = asset_name,
    api_url = api_url,
    token = token
  )$id
}

#' Upload an asset to a GitHub release
#'
#' @description
#' Uploads a file as an asset to an existing GitHub release using the GitHub API directly.
#'
#' @param repo Character string. Repository in format "owner/repo".
#' @param tag Character string. Release tag.
#' @param file_path Character string. Path to file to upload.
#' @param asset_name Character string. Optional name for the asset.
#'   If NULL, uses basename of file_path.
#' @param overwrite Logical. If TRUE and asset exists, deletes it first.
#' @param api_url Character string. Optional GitHub API URL.
#' @param token Character string. Optional GitHub token.
#'
#' @return List containing asset information from GitHub API.
#' @keywords internal
.gh_release_asset_upload_httr <- function(
  repo,
  tag,
  file_path,
  asset_name = NULL,
  overwrite = TRUE,
  api_url = NULL,
  token = NULL
) {
  .assert_string(tag, TRUE)
  .assert_string(repo, TRUE)
  if (!file.exists(file_path)) {
    stop("File to upload does not exist: ", file_path, call. = FALSE)
  }

  # Determine asset name
  if (is.null(asset_name)) {
    asset_name <- basename(file_path)
  }
  .assert_string(asset_name, TRUE)
  .gh_upload_size_check(file_path, asset_name, tag)

  scope <- .pub_github_scope(repo, tag, api_url, token)
  tok <- token %||%
    scope$token %||%
    .auth_get_github_pat_find(api_url = api_url)
  release <- scope$release %||% .gh_release_for_upload(repo, tag, api_url, tok)

  existing <- Find(
    function(asset) identical(asset$name, asset_name),
    release$assets
  )
  if (!is.null(existing$member)) {
    stop("Write ", asset_name, " through .gh_bundle_put().", call. = FALSE)
  }
  if (!is.null(existing) && !overwrite) {
    stop(
      "Asset '",
      asset_name,
      "' already exists in release '",
      tag,
      "' and overwrite is FALSE.",
      call. = FALSE
    )
  }
  # Check the upload address before deleting anything it would replace.
  if (!.zen_active()) {
    upload_url <- sub("\\{\\?name,label\\}$", "", release$upload_url)
    upload_url <- .gh_upload_url(upload_url, api_url, repo, release$id)
    upload_url <- paste0(
      upload_url,
      "?name=",
      curl::curl_escape(.gh_asset_name(asset_name))
    )
  }
  .pub_github_backup(scope, asset_name)
  if (!is.null(existing$parts)) {
    for (part in existing$parts) {
      .gh_release_asset_delete_id(repo, part$id, api_url, tok)
    }
    existing <- NULL
  }
  if (!is.null(existing)) {
    # Delete exactly the observed ID. A concurrent replacement has another ID.
    .gh_release_asset_delete_id(repo, existing$id, api_url, tok)
  }
  if (.zen_active()) {
    asset <- .gh_asset_view(list(
      .zen_upload(tag, file_path, .gh_asset_name(asset_name), overwrite = TRUE)
    ))[[1L]]
    if (!is.null(scope)) {
      scope$release$assets[[asset$name]] <- asset
    }
    return(asset)
  }

  # Prepare headers for upload
  headers_upload <- c(
    "Accept" = "application/vnd.github+json",
    "Content-Type" = "application/octet-stream"
  )
  if (.is_string(tok)) {
    headers_upload["Authorization"] <- paste("token", tok)
  }

  .cli_debug(
    "GitHub release: Uploading asset '{asset_name}' to tag '{tag}' in repo '{repo}'",
    asset_name = asset_name,
    tag = tag,
    repo = repo
  )

  # GitHub can store an asset yet answer with a 5xx or drop the connection.
  # Confirm from the release listing before failing, and retry once otherwise.
  for (attempt in 1:2) {
    resp <- tryCatch(
      .gh_request("POST", upload_url, headers_upload, body_file = file_path),
      error = identity
    )
    status <- if (inherits(resp, "error")) {
      NA_integer_
    } else {
      resp$status
    }
    if (identical(status, 201L)) {
      asset <- .gh_asset_view(list(.gh_response_json(resp)))[[1L]]
      if (!is.null(scope)) {
        scope$release$assets[[asset$name]] <- asset
      }
      return(asset)
    }
    # A 422 on the retry may be our earlier attempt, visible only now.
    if (!is.na(status) && status < 500L && !(status == 422L && attempt == 2L)) {
      break
    }
    asset <- .gh_release_asset_uploaded(
      repo,
      tag,
      asset_name,
      file_path,
      overwrite,
      api_url,
      token
    )
    if (isTRUE(asset)) {
      break
    }
    if (is.list(asset)) {
      .cli_debug(
        "GitHub release: Asset '{asset_name}' was stored despite {status_text}",
        asset_name = asset_name,
        status_text = if (is.na(status)) {
          "a connection error"
        } else {
          paste("HTTP", status)
        }
      )
      if (!is.null(scope)) {
        scope$release$assets[[asset$name]] <- asset
      }
      return(asset)
    }
  }

  if (inherits(resp, "error")) {
    stop("Failed to upload asset: ", conditionMessage(resp), call. = FALSE)
  } else if (status == 422L) {
    # Validation failed - possibly asset already present (race condition)
    detail <- tryCatch(
      .gh_response_json(resp)$message,
      error = function(e) NULL
    )
    stop(
      "Failed to upload asset (HTTP 422)",
      if (!is.null(detail)) paste0(": ", detail) else "",
      call. = FALSE
    )
  } else {
    stop(
      "Failed to upload asset: HTTP ",
      status,
      " (url: ",
      upload_url,
      ")",
      call. = FALSE
    )
  }
}

# Returns the stored asset when it matches `file_path`, TRUE when a
# same-named asset belongs to someone else, and NULL after removing a
# partial upload or finding none.
.gh_release_asset_uploaded <- function(
  repo,
  tag,
  asset_name,
  file_path,
  overwrite,
  api_url = NULL,
  token = NULL
) {
  scope <- .pub_github_scope(repo, tag, api_url, token)
  if (is.null(scope)) {
    assets <- .remote_get_info_github_httr(repo, tag, api_url, token)
  } else {
    # Keep all other observed IDs pinned; another writer's unrelated change
    # during recovery must still conflict on its subsequent replacement.
    assets <- .gh_release_for_upload(repo, tag, api_url, scope$token)$assets
  }
  asset <- Find(function(x) identical(x$name, asset_name), assets)
  if (is.null(asset)) {
    return(NULL)
  }
  if (!identical(asset$state %||% "uploaded", "uploaded")) {
    if (!overwrite) {
      return(TRUE)
    }
    .gh_release_asset_delete_id(repo, asset$id, api_url, token)
    return(NULL)
  }
  if (!identical(as.numeric(asset$size), as.numeric(file.size(file_path)))) {
    return(TRUE)
  }
  if (.is_string(asset$digest) && startsWith(asset$digest, "sha256:")) {
    expected <- paste0(
      "sha256:",
      digest::digest(file = file_path, algo = "sha256")
    )
    return(if (identical(asset$digest, expected)) asset else TRUE)
  }
  # Size alone cannot distinguish a concurrent upload, including for locks.
  stage <- .dir_create_tmp_random()
  on.exit(unlink(stage, recursive = TRUE), add = TRUE)
  stored <- .remote_file_get_all_github_httr(
    repo,
    tag,
    asset_name,
    stage,
    api_url,
    token,
    asset = asset
  )
  if (
    identical(unname(tools::md5sum(stored)), unname(tools::md5sum(file_path)))
  ) {
    asset
  } else {
    TRUE
  }
}

# ========================
# Miscellaneous
# =======================

#' Get GitHub API base URL
#'
#' @description
#' Resolves the GitHub API base URL from explicit argument, environment variable,
#' or defaults to public GitHub API.
#'
#' @param api_url Character string. Explicit API URL to use.
#'   Takes precedence over environment variable.
#' @return Character string with trailing slashes removed.
#' @keywords internal
.github_api_base <- function(api_url = NULL) {
  # Argument wins, then env var, then hard-coded default
  base <- api_url %||% Sys.getenv("GITHUB_API_URL", "https://api.github.com")
  .https_origin(base, "GitHub")
  if (grepl("[?#]", base)) {
    stop("GitHub API base URLs must omit queries and fragments.", call. = FALSE)
  }
  sub("/+$", "", base)
}

# Build API routes from the selected repository and immutable numeric IDs.
.gh_resource_id <- function(id) {
  if (is.numeric(id)) {
    id <- format(id, scientific = FALSE, trim = TRUE)
  }
  .assert_detect_single(id, "^[0-9]+$", TRUE, nm = "GitHub resource ID")
  id
}

.gh_release_asset_api <- function(repo, id, base) {
  paste0(base, "/repos/", repo, "/releases/assets/", .gh_resource_id(id))
}

# GitHub Enterprise may put uploads on the API host or its uploads subdomain.
.gh_upload_url <- function(url, api_url, repo, release_id) {
  api <- .https_origin(.github_api_base(api_url), "GitHub")
  allowed <- c(api, paste0("uploads.", sub("^api[.]", "", api)))
  if (!.https_origin(url, "GitHub") %in% allowed || grepl("[?#]", url)) {
    stop("Unexpected origin in GitHub release asset URL.", call. = FALSE)
  }
  path <- curl::curl_parse_url(url, decode = FALSE, params = FALSE)$path
  suffix <- paste0(
    "/repos/",
    repo,
    "/releases/",
    .gh_resource_id(release_id),
    "/assets"
  )
  if (!endsWith(tolower(path), tolower(suffix))) {
    stop(
      "GitHub upload URL does not match the requested repository and release.",
      call. = FALSE
    )
  }
  url
}
