.git_tag_is_valid <- function(tag, check_git = TRUE) {
  if (!.is_string(tag)) {
    return(FALSE)
  }
  if (
    grepl("[[:cntrl:][:space:]~^:?*\\[\\\\]", tag) ||
      grepl("\\.\\.|//|@\\{|/\\.|\\.lock(/|$)", tag) ||
      startsWith(tag, "/") ||
      startsWith(tag, ".") ||
      startsWith(tag, "-") ||
      endsWith(tag, "/") ||
      endsWith(tag, ".") ||
      identical(tag, "@")
  ) {
    return(FALSE)
  }
  if (check_git && .git_system_check_git()) {
    res <- processx::run(
      "git",
      c("check-ref-format", paste0("refs/tags/", tag)),
      error_on_status = FALSE
    )
    return(identical(res$status, 0L))
  }
  TRUE
}

.git_tag_check_valid <- function(tag, check_git = TRUE) {
  if (!.git_tag_is_valid(tag, check_git = check_git)) {
    stop(
      "Invalid Git tag '",
      if (.is_string(tag)) tag else "",
      "'. Check build.git.tag.",
      call. = FALSE
    )
  }
  tag
}

.yml_git_check_tag <- function(tag) {
  if (.is_flag(tag)) {
    return(invisible(TRUE))
  }
  if (!.is_string(tag)) {
    stop(
      "build.git.tag must be TRUE, FALSE, or a non-empty string template.",
      call. = FALSE
    )
  }
  if (grepl("@git-tag(?=$|[-_./ \\\\])", tag, perl = TRUE)) {
    stop("build.git.tag cannot reference @git-tag.", call. = FALSE)
  }
  sample <- .template_expand(
    tag,
    version = "v1.0.0",
    branch = "main",
    uuid = "00000000-0000-4000-8000-000000000000",
    git_tag = stop("build.git.tag cannot reference @git-tag.", call. = FALSE)
  )
  if (!.git_tag_is_valid(sample, check_git = FALSE)) {
    stop(
      "build.git.tag must resolve to a valid Git tag name.",
      call. = FALSE
    )
  }
  invisible(TRUE)
}

.git_tag_template <- function(
  spec = .yml_git_get_tag_spec(NULL),
  head = .template_head()
) {
  if (.is_string(spec)) {
    return(spec)
  }
  if (isTRUE(spec)) {
    if (identical(head, "ref: refs/heads/main")) {
      return("@version")
    }
    return("@version-@branch")
  }
  "@version"
}

.git_tag_resolve <- function(
  spec = .yml_git_get_tag_spec(NULL),
  version = .template_version(),
  head = .template_head(),
  uuid = .template_uuid(),
  check_git = TRUE
) {
  template <- .git_tag_template(spec = spec, head = head)
  tag <- .template_expand(
    template,
    version = version,
    branch = .template_branch(head),
    uuid = uuid,
    git_tag = stop("build.git.tag cannot reference @git-tag.", call. = FALSE)
  )
  .git_tag_check_valid(tag, check_git = check_git)
}

# Explicit, non-forced refspecs push the build's upstream branch and its
# optional version tag without following tags from the local checkout.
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
    # gert::git_config_get() needs gert >= 2.5; git_config() works in all.
    config <- gert::git_config()
    ref <- config$value[config$name == paste0("branch.", branch, ".merge")]
    ref <- if (length(ref)) ref[[length(ref)]]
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

.git_publication_accepted <- function(target, tag = NULL) {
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
    accepted <- result$status == 0L
  } else {
    accepted <- identical(
      gert::git_merge_find_base(target$commit, tip),
      target$commit
    )
  }
  accepted && (is.null(tag) || .git_publication_tag_accepted(target, tag))
}

.git_publication_tag_accepted <- function(target, tag) {
  ref <- paste0("refs/tags/", tag)
  refs <- c(ref, paste0(ref, "^{}"))
  result <- .git_run_write(
    c("ls-remote", "--", target$remote, refs),
    stdout = TRUE,
    stderr = TRUE
  )
  any(paste(target$commit, refs, sep = "\t") %in% result)
}

.git_publication_push <- function(target, commit = target$commit, tag = NULL) {
  if (!is.null(tag) || .git_system_get() == "git") {
    .git_run_write(
      c(
        "push",
        if (!is.null(tag)) "--atomic",
        "--no-follow-tags",
        .git_quiet_flag(),
        "--",
        target$remote,
        paste0(commit, ":", target$ref),
        if (!is.null(tag)) paste0(commit, ":refs/tags/", tag)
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
