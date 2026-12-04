.remote_ls <- function() {
  remote_vec <- unique(c(.remote_ls_source(), .remote_ls_dest()))
  remote_vec[nzchar(remote_vec)]
}

.remote_ls_source <- function() {
  yml_projr_dir <- .yml_dir_get(NULL)
  lapply(yml_projr_dir, function(x) {
    remote_vec <- c("github")
    remote_vec[remote_vec %in% names(x)]
  }) |>
    unlist() |>
    unique()
}

.remote_ls_dest <- function() {
  intersect("github", .dest_send_get_type_yml())
}

.with_github_repo <- function(
  repo,
  code,
  branch = NULL,
  token = NULL,
  prefix = NULL,
  split = NULL,
  transport = NULL
) {
  previous <- options(
    projr.github.transport = transport,
    projr.github.repo = repo,
    projr.github.branch = branch,
    projr.github.token_name = token,
    projr.github.prefix = prefix,
    projr.github.split = split
  )
  on.exit(options(previous))
  force(code)
}

# Release assets shared by every project publishing to one release: the
# publication lock and a package release's source tarball.
.gh_asset_shared <- function(name) {
  name == "projr-manifest.lock" | grepl("\\.tar\\.gz$", name)
}

# A GitHub remote's `prefix`: its asset names start with "<prefix>-", so
# several projects can share one release.
.gh_prefix <- function() {
  prefix <- getOption("projr.github.prefix")
  if (.is_string(prefix) && nzchar(prefix)) prefix
}

# The release asset that holds this project's file `name`.
.gh_asset_name <- function(name) {
  prefix <- .gh_prefix()
  if (is.null(prefix) || .gh_asset_shared(name)) {
    return(name)
  }
  paste0(prefix, "-", name)
}

# This project's view of a release's assets. With a prefix, only its own
# assets, named without the prefix, and the shared ones.
# ponytail: prefix `a` also sees prefix `a-b`'s assets as `b-...`; the
# pre-build overlap check reports clashing names.
.gh_asset_view <- function(assets) {
  prefix <- .gh_prefix()
  if (is.null(prefix) || !length(assets)) {
    return(assets)
  }
  start <- paste0(prefix, "-")
  view <- list()
  for (asset in assets) {
    if (startsWith(asset$name, start)) {
      asset$name <- substring(asset$name, nchar(start) + 1L)
    } else if (!.gh_asset_shared(asset$name)) {
      next
    }
    view <- c(view, list(asset))
  }
  if (!is.null(names(assets))) {
    names(view) <- vapply(view, `[[`, character(1L), "name")
  }
  view
}

.gh_repo_get <- function() {
  repo <- getOption("projr.github.repo")
  if (!is.null(repo)) {
    return(repo)
  }
  if (.git_repo_is_worktree()) {
    git_file <- readLines(.path_get(".git"), warn = FALSE)
    git_file <- gsub("^gitdir: ", "", git_file)
    if (!file.exists(git_file)) {
      stop("Cannot find gitdir: ", git_file)
    }
    .gh_guess_repo(git_file)
  } else {
    .gh_guess_repo()
  }
}

.gh_guess_repo <- function(path = ".") {
  tool <- .gh_guess_repo_tool(path)

  # Try gh first if available, but fall back to git/gert if it fails
  if (tool == "gh") {
    result <- tryCatch(
      .gh_guess_repo_gh(path),
      error = function(e) NULL
    )
    if (!is.null(result)) {
      return(result)
    }
    # gh failed, fall back to git/gert
    tool <- .git_system_get()
  }

  switch(
    tool,
    "git" = .gh_guess_repo_git(path),
    "gert" = .gh_guess_repo_gert(path),
    stop(paste0(.git_system_get(), " not recognised"))
  )
}

.gh_guess_repo_tool <- function(path = ".") {
  if (.gh_guess_repo_use_gh(path)) {
    "gh"
  } else {
    .git_system_get()
  }
}

.gh_guess_repo_use_gh <- function(path = ".") {
  requireNamespace("gh", quietly = TRUE) &&
    !utils::file_test("-f", file.path(path, ".git"))
}

.gh_guess_repo_gh <- function(path = ".") {
  remote_list <- suppressWarnings(gh::gh_tree_remote(path))
  .gh_owner_repo_from_url(paste0(remote_list$username, "/", remote_list$repo))
}

# Shared flow: origin -> first remote; robustly handle git/gert errors
.gh_guess_repo_git <- function(path = ".") {
  remote_url <- .gh_remote_url_from_git(path)
  .gh_owner_repo_from_url(remote_url)
}

.gh_guess_repo_gert <- function(path = ".") {
  remote_url <- .gh_remote_url_from_gert(path)
  .gh_owner_repo_from_url(remote_url)
}

.gh_remote_url_from_git <- function(path = ".") {
  git_args <- if (file.exists(file.path(path, "config"))) {
    c("--git-dir", path)
  } else {
    c("-C", path)
  }

  remote_url <- .gh_git_remote_url(git_args, "origin")
  if (nzchar(remote_url)) {
    return(remote_url)
  }

  remotes <- .gh_git_remote_list(git_args)
  if (length(remotes) == 0) {
    stop(
      "Could not detect any git remotes. Please ensure repository has a git remote."
    )
  }

  remote_url <- .gh_git_remote_url(git_args, remotes[1])
  if (!nzchar(remote_url)) {
    stop("Could not get URL for git remote '", remotes[1], "'.")
  }
  remote_url
}

.gh_remote_url_from_gert <- function(path = ".") {
  remotes <- .gh_gert_remote_list(path)

  remote_url <- .gh_gert_remote_url(remotes, "origin")
  if (nzchar(remote_url)) {
    return(remote_url)
  }

  if (nrow(remotes) == 0) {
    stop(
      "Could not detect any git remotes. Please ensure repository has a git remote."
    )
  }

  remote_url <- .gh_gert_remote_url(remotes)
  if (!nzchar(remote_url)) {
    stop("Could not get URL for git remote '", remotes$name[[1]], "'.")
  }
  remote_url
}

.gh_owner_repo_from_url <- function(remote_url) {
  owner_repo <- .gh_parse_owner_repo(remote_url)
  paste0(owner_repo[1], "/", owner_repo[2])
}

# Alias for backwards compatibility with tests
.gh_repo_from_remote_url <- function(remote_url) {
  .gh_owner_repo_from_url(remote_url)
}

.gh_git_remote_url <- function(git_args, remote) {
  output <- .gh_git_exec(c(git_args, "remote", "get-url", remote))
  if (length(output) == 0 || !nzchar(output[1])) "" else output[1]
}

.gh_git_remote_list <- function(git_args) {
  remotes <- .gh_git_exec(c(git_args, "remote"))
  if (length(remotes) == 0) {
    return(character(0))
  }
  remotes[!.gh_git_output_has_error(remotes)]
}

.gh_git_exec <- function(args) {
  output <- suppressWarnings(tryCatch(
    system2("git", args = shQuote(args), stdout = TRUE, stderr = TRUE),
    error = function(e) character(0)
  ))
  if (.gh_git_output_has_error(output)) character(0) else output
}

.gh_git_output_has_error <- function(output) {
  any(grepl("(?i)^(fatal:|error:)|not a git repository", output, perl = TRUE))
}

.gh_gert_remote_list <- function(path) {
  try_gert <- function(repo_path) {
    suppressWarnings(
      tryCatch(
        gert::git_remote_list(repo = repo_path),
        error = function(e) NULL
      )
    )
  }

  remotes <- try_gert(path)

  # If path looks like a gitdir and gert couldn't read it, try parent-of-parent
  if (
    (is.null(remotes) || nrow(remotes) == 0) &&
      file.exists(file.path(path, "config"))
  ) {
    alt <- dirname(dirname(path))
    remotes <- try_gert(alt)
  }

  if (is.null(remotes)) {
    remotes <- data.frame(name = character(), url = character())
  }

  remotes[
    stats::complete.cases(remotes$url) & nzchar(remotes$url),
    ,
    drop = FALSE
  ]
}

.gh_gert_remote_url <- function(remotes, remote = NULL) {
  if (nrow(remotes) == 0) {
    return("")
  }
  if (!is.null(remote)) {
    match_idx <- which(remotes$name == remote)
    if (length(match_idx) > 0 && nzchar(remotes$url[[match_idx[1]]])) {
      return(remotes$url[[match_idx[1]]])
    }
  }
  remotes$url[[1]]
}

.gh_parse_owner_repo <- function(remote_url) {
  remote_url <- sub("/+$", "", remote_url)
  owner_repo <- NULL
  if (grepl("^[^@]+@[^:]+:[^/]+/.+$", remote_url)) {
    owner_repo <- sub("^.+?:", "", remote_url)
  } else if (grepl("^ssh://", remote_url)) {
    owner_repo <- sub("^ssh://[^/]+/", "", remote_url)
  } else if (grepl("^(https?)://", remote_url)) {
    owner_repo <- sub("^https?://[^/]+/", "", remote_url)
  } else if (grepl("^[^/]+/[^/]+$", remote_url)) {
    owner_repo <- remote_url
  }

  if (is.null(owner_repo) || !nzchar(owner_repo)) {
    stop("Failed to parse owner/repo from remote URL: ", remote_url)
  }

  owner_repo <- gsub("\\.git$", "", owner_repo)
  parts <- strsplit(owner_repo, "/")[[1]]
  if (length(parts) < 2 || !nzchar(parts[1]) || !nzchar(parts[2])) {
    stop(
      "Failed to get GitHub repository owner and name from git remote URL: ",
      remote_url
    )
  }
  parts
}
