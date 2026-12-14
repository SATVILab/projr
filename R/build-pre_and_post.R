# ============================
# Pre/post # nolint: commented_code_linter.
# ============================

# commit
.build_git_commit <- function(
  output_run,
  bump_component,
  version_run_on_list,
  stage,
  msg
) {
  # exit early if required
  if (!.build_git_check(output_run)) {
    return(invisible(FALSE))
  }
  .build_git_require_repo()

  initial_head <- Sys.getenv("PROJR_BUILD_HEAD")
  if (
    .yml_git_get_push(NULL) &&
      startsWith(initial_head, "ref: refs/heads/") &&
      !identical(.template_checkout_head(), initial_head)
  ) {
    stop(
      "The checkout switched branches during this build of ",
      .template_version(),
      " on ",
      .template_branch_raw(initial_head),
      ". No archive uploads were attempted. Return to the intended branch and review the working tree.",
      call. = FALSE
    )
  }

  add_untracked <- .yml_git_get_add_untracked(NULL)
  if (add_untracked) {
    .ignore_refresh_git(announce = TRUE)
  }
  on_staged <- .build_recovery_git_index(stage)
  if (stage == "post") {
    .git_stage_build_record(version_run_on_list$desc[["run"]])
  }
  msg <- .build_git_commit_get_msg(msg, stage)

  # commit
  result <- .git_commit_all(
    msg = msg,
    add_untracked = add_untracked,
    on_staged = on_staged
  )
  if (!is.null(on_staged)) {
    on_staged(done = TRUE)
  }
  if (stage == "pre" && !isFALSE(result)) {
    .cli_info("Created Git commit for the pre stage")
  }
  invisible(result)
}

.build_git_commit_get_msg <- function(msg, stage) {
  if (stage == "pre") {
    "Snapshot pre-build"
  } else {
    paste0(
      "Build v",
      projr_version_get(),
      ": ",
      trimws(msg)
    )
  }
}

.build_git_check <- function(output_run) {
  output_run && .yml_git_get_commit(NULL)
}

.build_git_require_repo <- function() {
  if (!.git_repo_check_exists()) {
    stop(
      "Git commits requested but no Git directory found. ",
      "Initialise a repository or set build.git: false.",
      call. = FALSE
    )
  }
  .ignore_check_git_file(.path_get(".gitignore"))
}

# commit
.build_git_push <- function(
  output_run,
  target = .git_publication_target(),
  pending = NULL
) {
  if (!output_run || !.yml_git_get_push(NULL)) {
    return(invisible(FALSE))
  }
  if (!.git_repo_check_exists()) {
    stop("No git repository detected but needed based on settings")
  }
  force(target)
  tag <- target$version_tag
  .cli_step(
    "Pushing build {.version_get_v()} to {target$remote}/{sub('^refs/heads/', '', target$ref)}"
  )
  if (!is.null(tag)) {
    .cli_info("Publishing version tag '{tag}' with the build commit")
  }
  tryCatch(.git_publication_push(target, tag = tag), error = function(e) {
    # A lost response may hide a successful push. Only discard the pending
    # publication when the server confirms the required refs did not land.
    accepted <- tryCatch(
      .git_publication_accepted(target, tag = tag),
      error = function(e) NA
    )
    if (isTRUE(accepted)) {
      return(invisible(TRUE))
    }
    tip <- if (isFALSE(accepted)) {
      .pub_pending_remove(pending)
      .git_publication_tracking_id(target)
    }
    stop(
      "Git push failed for build ",
      .version_get_v(),
      " on ",
      target$branch,
      " (",
      target$remote,
      "/",
      sub("^refs/heads/", "", target$ref),
      ")",
      if (!is.null(tag)) paste0(" with tag ", tag),
      if (.is_string(tip)) paste0(", upstream commit ", tip),
      ". No archive uploads were attempted. The build commit ",
      target$commit,
      " is available locally. Keep your source edits, fetch the upstream branch, ",
      "and build from its current tip if it advanced.",
      if (is.na(accepted) && !is.null(pending)) {
        " If the push succeeded, use projr_publish_retry() once connectivity is restored."
      },
      "\n",
      conditionMessage(e),
      call. = FALSE,
      class = "projr_build_push_failed"
    )
  })
  invisible(TRUE)
}
