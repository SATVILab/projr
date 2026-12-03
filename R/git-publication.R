# A build pushes one named branch to its upstream. An explicit, non-forced
# refspec keeps other refs and configured default push refspecs out of the push.
.git_publication_target <- function() {
  if (.git_system_get() == "git") {
    read <- function(...) {
      result <- processx::run("git", c(...), error_on_status = FALSE)
      if (result$status == 0L) trimws(result$stdout)
    }
    branch <- read("symbolic-ref", "--quiet", "--short", "HEAD")
    ref <- read("config", "--get", paste0("branch.", branch, ".merge"))
    remote <- read("config", "--get", paste0("branch.", branch, ".remote"))
    tracking <- read("rev-parse", "--symbolic-full-name", "@{upstream}")
    commit <- read("rev-parse", "--verify", "HEAD")
  } else {
    info <- gert::git_info()
    branch <- info$shorthand
    ref <- gert::git_config_get(paste0("branch.", branch, ".merge"))
    remote <- info$remote
    branches <- gert::git_branch_list()
    tracking <- branches$upstream[branches$ref %in% info$head]
    commit <- info$commit
  }
  if (
    !.is_string(branch) ||
      !.is_string(remote) ||
      !.is_string(ref) ||
      !startsWith(ref, "refs/heads/") ||
      !.is_string(tracking) ||
      !.is_string(commit)
  ) {
    stop(
      "No upstream remote detected for this build. Set an upstream for the named branch before pushing.",
      call. = FALSE
    )
  }
  list(
    branch = branch,
    remote = remote,
    ref = ref,
    tracking = tracking,
    commit = commit
  )
}

.git_publication_tip <- function(target) {
  # Fetch the named branch explicitly so even a narrow fetch configuration
  # observes the branch this build will actually publish to.
  spec <- if (startsWith(target$tracking, "refs/remotes/")) {
    paste0("+", target$ref, ":", target$tracking)
  } else {
    target$ref
  }
  if (.git_system_get() == "git") {
    .git_run_write(
      c("fetch", "--no-tags", "--", target$remote, spec),
      stdout = TRUE,
      stderr = TRUE
    )
  } else {
    gert::git_fetch(remote = target$remote, refspec = spec, verbose = FALSE)
  }
  .git_publication_tracking_id(target)
}

.git_publication_tracking_id <- function(target) {
  ref <- if (startsWith(target$tracking, "refs/remotes/")) {
    target$tracking
  } else {
    "FETCH_HEAD"
  }
  if (.git_system_get() == "git") {
    return(trimws(processx::run("git", c("rev-parse", "--verify", ref))$stdout))
  }
  gert::git_commit_id(ref)
}

.git_publication_accepted <- function(target) {
  tip <- .git_publication_tip(target)
  if (.git_system_get() == "git") {
    result <- processx::run(
      "git",
      c("merge-base", "--is-ancestor", target$commit, tip),
      error_on_status = FALSE
    )
    if (result$status > 1L) {
      stop("Could not verify the published build commit.", call. = FALSE)
    }
    return(result$status == 0L)
  }
  identical(gert::git_merge_find_base(target$commit, tip), target$commit)
}

.git_publication_push <- function(target, commit = target$commit) {
  if (.git_system_get() == "git") {
    .git_run_write(
      c(
        "push",
        "--no-follow-tags",
        .git_quiet_flag(),
        "--",
        target$remote,
        paste0(commit, ":", target$ref)
      ),
      stdout = TRUE,
      stderr = TRUE
    )
  } else {
    ref <- paste0("refs/heads/", target$branch)
    if (!identical(gert::git_commit_id(ref), commit)) {
      stop(
        "The local branch moved before its build commit could be pushed.",
        call. = FALSE
      )
    }
    gert::git_push(
      remote = target$remote,
      refspec = paste0(ref, ":", target$ref),
      force = FALSE,
      verbose = FALSE
    )
  }
  invisible(TRUE)
}

.git_publication_push_locators <- function(target, commit) {
  if (identical(commit, target$commit)) {
    return(invisible(TRUE))
  }
  tryCatch(.git_publication_push(target, commit), error = function(e) {
    locator <- target
    locator$commit <- commit
    if (
      isTRUE(tryCatch(.git_publication_accepted(locator), error = function(e) {
        FALSE
      }))
    ) {
      return(invisible(TRUE))
    }
    stop(
      "The archives received this build. Git could not publish CAS locator commit ",
      commit,
      " to ",
      target$remote,
      "/",
      sub("^refs/heads/", "", target$ref),
      ". Fetch the branch and merge the locator commit, preserving its ancestry. ",
      "After the merge reaches the upstream branch, run projr_publish_retry() in this checkout.",
      "\n",
      conditionMessage(e),
      call. = FALSE
    )
  })
  invisible(TRUE)
}
