.build_release_check <- function(target, items) {
  if (!identical(target$id, .template_version())) {
    stop(
      'Use tag: "@version" to publish code or package to GitHub.',
      call. = FALSE
    )
  }
  if (!.yml_git_get_push(NULL) || !.git_system_check_git()) {
    stop(
      "Publishing code or package requires Git commits, pushes and the Git executable.",
      call. = FALSE
    )
  }
  if (identical(target$structure, "cas")) {
    stop(
      "GitHub CAS requires a stable release tag. Use an ordinary versioned release for code or package.",
      call. = FALSE
    )
  }
  if ("package" %in% items && !file.exists(.path_get("DESCRIPTION"))) {
    stop(
      "Publishing package requires an R package DESCRIPTION at the project root.",
      call. = FALSE
    )
  }
}

# GitHub supplies source downloads from the version tag. Verify that tag
# even when the selected release already exists.
.build_release_ensure <- function(tag) {
  repo <- .gh_repo_get()
  token <- .auth_get_github_pat_find()
  commit <- .pub_state$git_context$commit
  if (is.null(commit) || !identical(.gh_tag_sha(repo, tag, token = token), commit)) {
    stop(
      "GitHub tag ", tag, " in ", repo, " must point to the pushed build commit ",
      commit, ". Check that the release is in the repository receiving the Git push.",
      call. = FALSE
    )
  }
  if (!.remote_check_exists_github_httr(repo, tag, token = token)) {
    .cli_info("Creating GitHub release '{tag}' in {repo}")
    .gh_release_create_httr(
      repo,
      tag,
      description = "Release created automatically by `projr`",
      target_commitish = commit,
      token = token
    )
  }
  invisible(TRUE)
}

# Freeze the R source package with the rest of the publication payload so a
# retry can send the exact same tarball, even if the checkout later changes.
.build_release_package <- function(commit, destination) {
  workspace <- .dir_create_tmp_random()
  on.exit(unlink(workspace, recursive = TRUE), add = TRUE)
  source <- file.path(workspace, "source")
  archive <- file.path(workspace, "source.tar")
  fs::dir_create(c(source, destination))
  .git_run_write(
    c("archive", "--format=tar", "--output", archive, commit),
    stdout = TRUE,
    stderr = TRUE
  )
  utils::untar(archive, exdir = source)
  .cli_step("Building the R source package for the GitHub release")
  result <- processx::run(
    file.path(R.home("bin"), "R"),
    c(
      "CMD", "build", "--no-build-vignettes", "--no-manual", "--no-resave-data",
      source
    ),
    wd = destination,
    error_on_status = FALSE
  )
  if (result$status != 0L || length(dir(destination, "[.]tar[.]gz$")) != 1L) {
    stop(
      "Could not build the R source package.\n", result$stdout, result$stderr,
      call. = FALSE
    )
  }
  invisible(TRUE)
}

.build_release_package_send <- function() {
  scope <- .pub_state$github
  path <- list.files(
    file.path(.pub_state$frozen, "package"),
    pattern = "[.]tar[.]gz$",
    full.names = TRUE
  )
  if (length(path) != 1L) {
    stop(
      "The saved GitHub publication must contain one R package tarball.",
      call. = FALSE
    )
  }
  asset <- basename(path)
  if (!is.null(scope$release$assets[[asset]])) {
    existing <- .gh_release_asset_uploaded(
      scope$repo, scope$tag, asset, path, overwrite = FALSE
    )
    if (is.list(existing)) {
      return(invisible(TRUE))
    }
    stop("GitHub release ", scope$tag, " already has a different ", asset, ".", call. = FALSE)
  }
  .cli_info("Uploading {asset} to GitHub release '{scope$tag}'")
  .gh_release_asset_upload_httr(scope$repo, scope$tag, path, overwrite = FALSE)
  invisible(TRUE)
}
