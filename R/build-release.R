.build_release_check <- function(type, target, items) {
  if (
    "code" %in%
      items &&
      (!.yml_git_get_commit(NULL) || !.git_repo_check_exists())
  ) {
    stop(
      "Publishing code requires a Git checkout and build commits.",
      call. = FALSE
    )
  }
  if (
    ("code" %in% items || .yml_git_get_push(NULL)) && !.git_system_check_git()
  ) {
    stop(
      "Publishing these build artifacts requires the Git executable.",
      call. = FALSE
    )
  }
  if (
    type == "github" &&
      !identical(target$structure, "cas") &&
      !identical(target$transport, "zenodo")
  ) {
    expected_tag <- .template_git_tag()
    if ("code" %in% items && !identical(target$id, expected_tag)) {
      spec <- .yml_git_get_tag_spec(NULL)
      msg <- if (is.null(spec) || isFALSE(spec)) {
        'Use tag: "@version" or tag: "@git-tag" to publish the current build code to GitHub.'
      } else {
        paste0(
          'GitHub release tag "',
          target$id,
          '" does not match the build Git tag "',
          expected_tag,
          '". Use tag: "@git-tag" to publish the current build code to GitHub.'
        )
      }
      stop(msg, call. = FALSE)
    }
    if (!.yml_git_get_push(NULL)) {
      stop(
        "Publishing code or package to GitHub requires Git pushes.",
        call. = FALSE
      )
    }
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
  if (
    is.null(commit) || !identical(.gh_tag_sha(repo, tag, token = token), commit)
  ) {
    stop(
      "GitHub tag ",
      tag,
      " in ",
      repo,
      " must point to the pushed build commit ",
      commit,
      ". Check that the release is in the repository receiving the Git push.",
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

# Stage both the artifacts and their checksums with the other publication files.
.build_publication_artifacts <- function(workspace, labels, commit = NULL) {
  for (label in labels) {
    destination <- fs::dir_create(file.path(workspace, label))
    archive <- if (label == "package") {
      .build_release_package(commit, destination)
    } else {
      if (!.is_string(commit)) {
        stop(
          "Cannot archive source code without a completed Git commit.",
          call. = FALSE
        )
      }
      archive <- file.path(
        destination,
        paste0("source-", .version_get_v(), ".tar.gz")
      )
      .build_git_archive(commit, archive, "tar.gz")
      archive
    }
    rows <- data.frame(
      label = label,
      fn = basename(archive),
      version = .version_get_v(),
      hash = unname(.hash_file(archive))
    )
    .manifest_store_write(
      rows,
      file.path(workspace, "manifests"),
      legacy_path = NULL
    )
  }
  invisible(TRUE)
}

.build_git_archive <- function(commit, archive, format) {
  .git_run_write(
    c("archive", paste0("--format=", format), "--output", archive, commit),
    stdout = TRUE,
    stderr = TRUE
  )
}

# Build from the published commit when there is one. A local checkout without
# Git can supply a source package directly.
.build_release_package <- function(commit, destination) {
  source <- .path_get()
  if (.is_string(commit)) {
    workspace <- .dir_create_tmp_random()
    on.exit(unlink(workspace, recursive = TRUE), add = TRUE)
    source <- fs::dir_create(file.path(workspace, "source"))
    archive <- file.path(workspace, "source.tar")
    .build_git_archive(commit, archive, "tar")
    utils::untar(archive, exdir = source)
  }
  .cli_step("Building the R source package for publication")
  result <- processx::run(
    file.path(R.home("bin"), "R"),
    c(
      "CMD",
      "build",
      "--no-build-vignettes",
      "--no-manual",
      "--no-resave-data",
      source
    ),
    wd = destination,
    error_on_status = FALSE
  )
  files <- dir(destination, "[.]tar[.]gz$", full.names = TRUE)
  if (result$status != 0L || length(files) != 1L) {
    stop(
      "Could not build the R source package.\n",
      result$stdout,
      result$stderr,
      call. = FALSE
    )
  }
  files[[1L]]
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
      scope$repo,
      scope$tag,
      asset,
      path,
      overwrite = FALSE
    )
    if (is.list(existing)) {
      return(invisible(TRUE))
    }
    stop(
      "GitHub release ",
      scope$tag,
      " already has a different ",
      asset,
      ".",
      call. = FALSE
    )
  }
  .cli_info("Uploading {asset} to GitHub release '{scope$tag}'")
  .gh_release_asset_upload_httr(scope$repo, scope$tag, path, overwrite = FALSE)
  invisible(TRUE)
}
