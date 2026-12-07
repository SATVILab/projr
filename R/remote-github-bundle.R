# projr metadata in one GitHub release asset
# ==========================================
#
# A release keeps projr's metadata files in one asset, `projr.zip` (with a
# prefix, `<prefix>-projr.zip`), so a publication replaces one asset rather
# than five. Code above the GitHub layer still names the members
# (`manifest.zip`, `VERSION.zip`, ...): a release listing shows each member as
# a virtual asset (`.gh_bundle_expand()`), whose download extracts it from the
# bundle. Writes stage members (`.gh_bundle_put()`); a publication uploads the
# bundle once, at the end of `.pub_write()`. Older releases keep separate
# assets until their first bundle write, and are read as before.

.gh_bundle_name <- "projr.zip"

.gh_bundle_member_names <- c(
  "manifest.zip",
  "VERSION.zip",
  "CHANGELOG.zip",
  "VERSION-history.csv",
  "BUILD-history.csv"
)

# Downloaded bundles, by repository and asset ID (asset bytes are immutable).
.gh_bundle_state <- new.env(parent = emptyenv())

.gh_bundle_file <- function(repo, tag, bundle, api_url = NULL, token = NULL) {
  key <- paste(repo, bundle$id)
  path <- .gh_bundle_state[[key]]
  if (!is.null(path) && file.exists(path)) {
    return(path)
  }
  dir <- tempfile("projr-bundle-")
  fs::dir_create(dir)
  path <- .remote_file_get_all_github_httr(
    repo,
    tag,
    .gh_bundle_name,
    dir,
    api_url = api_url,
    token = token,
    asset = bundle
  )
  .gh_bundle_check(path, tag)
  .gh_bundle_state[[key]] <- path
  path
}

.gh_bundle_check <- function(path, tag) {
  entries <- tryCatch(utils::unzip(path, list = TRUE), error = function(e) NULL)
  if (is.null(entries) || !all(entries$Name %in% .gh_bundle_member_names)) {
    stop("Invalid ", .gh_bundle_name, " in release ", tag, ".", call. = FALSE)
  }
  entries
}

# Replace a listing's bundle with virtual member assets, hiding the separate
# metadata assets a bundle supersedes.
.gh_bundle_expand <- function(assets, repo, tag, api_url = NULL, token = NULL) {
  names_all <- vapply(assets, `[[`, character(1L), "name")
  bundle <- assets[names_all == .gh_bundle_name]
  if (!length(bundle)) {
    return(assets)
  }
  bundle <- bundle[[1L]]
  path <- .gh_bundle_file(repo, tag, bundle, api_url, token)
  .gh_bundle_members(assets, bundle, path)
}

.gh_bundle_members <- function(assets, bundle, path) {
  entries <- utils::unzip(path, list = TRUE)
  names_all <- vapply(assets, `[[`, character(1L), "name")
  keep <- assets[!names_all %in% .gh_bundle_member_names]
  members <- lapply(seq_len(nrow(entries)), function(i) {
    list(
      name = entries$Name[[i]],
      id = bundle$id,
      size = entries$Length[[i]],
      state = "uploaded",
      member = entries$Name[[i]],
      bundle = bundle
    )
  })
  out <- c(keep, members)
  if (!is.null(names(assets))) {
    names(out) <- vapply(out, `[[`, character(1L), "name")
  }
  # Separate metadata assets the bundle hides, removed by its next upload.
  # ponytail: lost if the listing is filtered; they then linger, hidden.
  attr(out, "superseded") <- c(
    attr(assets, "superseded"),
    assets[
      names_all %in%
        .gh_bundle_member_names &
        !vapply(
          assets,
          function(x) !is.null(x$member),
          logical(1L)
        )
    ]
  )
  out
}

# Extract a virtual member asset into `dest_dir`.
.gh_bundle_extract <- function(repo, tag, asset, dest_dir, api_url, token) {
  path <- .gh_bundle_file(repo, tag, asset$bundle, api_url, token)
  fs::dir_create(dest_dir)
  .size_check_zip(path, asset$member)
  utils::unzip(path, files = asset$member, exdir = dest_dir)
  invisible(file.path(dest_dir, asset$member))
}

# Write metadata member `name` from `file`. In a publication, stage it for
# `.gh_bundle_flush()`; otherwise replace the bundle now.
.gh_bundle_put <- function(repo, tag, name, file) {
  scope <- .pub_github_scope(repo, tag)
  if (!is.null(scope)) {
    if (is.null(scope$bundle)) {
      scope$bundle <- .gh_bundle_seed(
        repo,
        tag,
        scope$workspace %||% tempfile("projr-bundle-"),
        scope$token,
        scope$release
      )
    }
    fs::file_copy(file, file.path(scope$bundle, name), overwrite = TRUE)
    return(invisible(TRUE))
  }
  dir <- .gh_bundle_seed(repo, tag, tempfile("projr-bundle-"))
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  fs::file_copy(file, file.path(dir, name), overwrite = TRUE)
  .gh_bundle_upload(repo, tag, dir)
}

# A directory holding the release's current metadata members.
.gh_bundle_seed <- function(repo, tag, parent, token = NULL, release = NULL) {
  dir <- file.path(parent, "projr-bundle")
  fs::dir_create(dir)
  token <- token %||% .auth_get_github_pat_find()
  release <- release %||% .gh_read_release(repo, tag, token)
  for (name in intersect(.gh_bundle_member_names, names(release$assets))) {
    .remote_file_get_all_github_httr(
      repo,
      tag,
      name,
      dir,
      token = token,
      asset = release$assets[[name]]
    )
  }
  dir
}

# Upload the members staged in a publication, once.
.gh_bundle_flush <- function(repo, tag) {
  scope <- .pub_github_scope(repo, tag)
  if (is.null(scope$bundle)) {
    return(invisible(FALSE))
  }
  dir <- scope$bundle
  scope$bundle <- NULL
  .gh_bundle_upload(repo, tag, dir)
}

.gh_bundle_upload <- function(repo, tag, dir) {
  scope <- .pub_github_scope(repo, tag)
  token <- scope$token %||% .auth_get_github_pat_find()
  stage <- tempfile("projr-bundle-zip-")
  fs::dir_create(stage)
  archive <- file.path(stage, .gh_bundle_name)
  members <- intersect(.gh_bundle_member_names, list.files(dir))
  status <- with_dir(dir, utils::zip(archive, members, flags = "-q"))
  if (status != 0L) {
    stop("Could not create ", .gh_bundle_name, ".", call. = FALSE)
  }
  assets <- scope$release$assets %||% .gh_read_release(repo, tag, token)$assets
  previous <- assets[[.gh_bundle_name]]
  previous_path <- if (!is.null(previous)) {
    .gh_bundle_file(repo, tag, previous, token = token)
  }
  asset <- tryCatch(
    .gh_release_asset_upload_httr(
      repo,
      tag,
      archive,
      asset_name = .gh_bundle_name,
      overwrite = !is.null(previous),
      token = token
    ),
    error = function(e) {
      # GitHub deletes the old asset before accepting its replacement. Only
      # restore it into a vacant slot; a concurrent upload may have succeeded.
      if (!is.null(previous)) {
        current <- .gh_read_release(repo, tag, token)
        if (!is.null(current) && is.null(current$assets[[.gh_bundle_name]])) {
          .gh_release_asset_upload_httr(
            repo,
            tag,
            previous_path,
            asset_name = .gh_bundle_name,
            overwrite = FALSE,
            token = token
          )
        }
      }
      stop(e)
    }
  )
  .gh_bundle_state[[paste(repo, asset$id)]] <- archive
  if (!is.null(scope)) {
    scope$release$assets <- .gh_bundle_members(
      scope$release$assets,
      asset,
      archive
    )
  }
  # Separate metadata assets are superseded once a bundle has been published
  # before; removing them only then keeps them for a rolled-back first bundle.
  if (!is.null(previous)) {
    for (asset in attr(assets, "superseded")) {
      .pub_github_backup(scope, asset$name, asset)
      .gh_release_asset_delete_id(repo, asset$id, token = token)
    }
  }
  invisible(asset)
}
