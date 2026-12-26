# git
# -----------------

#' @rdname yml-git
#' @title Set Git options
#'
#' @description
#'
#' `projr_yml_git_set()` sets Git options for the project.
#'
#' The options are:
#' \itemize{
#' \item commit: whether to commit changes automatically upon
#' project builds.
#' \item add_untracked: whether to add untracked files automatically upon
#' project builds.
#' \item push: whether to push changes automatically upon
#' project builds.
#' }
#' The default is to leave all the settings unchanged.
#'
#' If these settings are absent from `_projr.yml`,
#' then the default is to commit, add untracked files and push.
#'
#' `projr_yml_git_set_default()` sets all Git options to their default (`TRUE`).
#'
#' @param all logical.
#' Whether to set all the options
#' to `TRUE` or `FALSE`.
#' If `NULL`, then `commit`, `add_untracked` and `push` are used.
#' Default is `NULL`.
#' @param commit logical.
#' Whether to commit changes automatically upon
#' project builds.
#' If `NULL`, then setting is not changed.
#' Default is `NULL`.
#' @param add_untracked logical.
#' Whether to add untracked files automatically upon
#' project builds.
#' If `NULL`, then setting is not changed.
#' Default is `NULL`.
#' @param push logical.
#' Whether to push changes automatically upon
#' project builds.
#' If `NULL`, then setting is not changed.
#' Default is `NULL`.
#' @param simplify_identical logical.
#' If `TRUE`, then if all the settings are the same
#' (for `commit`, `push` and `add_untracked`),
#' then only `git: TRUE` or `git: FALSE` is written to `_projr.yml`.
#' Default is `TRUE`.
#' @param simplify_default logical.
#' If `TRUE`, then if the settings are the same as the default
#' (which is TRUE),
#' then the settings are removed from `_projr.yml`.
#' Default is `TRUE`.
#' @param profile Profile to update. The default, `"default"`, updates
#'   `_projr.yml`. A named profile updates `_projr-<profile>.yml`.
#'   With `NULL`, read the merged active settings and write to `_projr.yml`.
#'
#' @return Invisibly returns `TRUE` after updating the configuration file.
#' @export
#' @examples
#' # A minimal project in the temporary directory
#' dir <- file.path(tempdir(), "projr-example-git")
#' dir.create(dir)
#' old_wd <- setwd(dir)
#' writeLines(
#'   c(
#'     "directories:",
#'     "  output:",
#'     "    path: _output"
#'   ),
#'   "_projr.yml"
#' )
#'
#' # Commit at each build, but do not push
#' projr_yml_git_set(push = FALSE)
#' projr_yml_get()$build$git
#' # Revert to the defaults
#' projr_yml_git_set_default()
#' setwd(old_wd)
#' unlink(dir, recursive = TRUE)
projr_yml_git_set <- function(
  all = NULL,
  commit = NULL,
  add_untracked = NULL,
  push = NULL,
  simplify_identical = TRUE,
  simplify_default = TRUE,
  profile = "default"
) {
  .yml_git_set_check(
    all = all,
    commit = commit,
    add_untracked = add_untracked,
    push = push,
    simplify_default = simplify_default,
    simplify_identical = simplify_identical,
    profile = profile
  )
  if (!is.null(all)) {
    commit <- all
    add_untracked <- all
    push <- all
  }
  edits <- Filter(
    Negate(is.null),
    list(commit = commit, `add-untracked` = add_untracked, push = push)
  )
  if (!.yml_git_check_expansion(profile, edits)) {
    return(invisible(TRUE))
  }

  # A profile's explicit TRUE may override a disabled option in a lower layer.
  if (!is.null(.yml_git_inherited(profile))) {
    simplify_default <- FALSE
    # A scalar would also hide inherited fields such as a tag template.
    simplify_identical <- FALSE
  }
  .yml_git_set_ind(
    commit = commit,
    add_untracked = add_untracked,
    push = push,
    simplify_default = simplify_default,
    profile = profile
  )

  .yml_git_simplify(simplify_identical, simplify_default, profile)
}

# A higher Git mapping replaces a scalar but merges with its expanded fields.
# Check the proposed mapping before the first per-field write.
.yml_git_check_expansion <- function(profile, edits) {
  if (is.null(profile) || profile == "local") {
    return(TRUE)
  }
  git <- .yml_git_get(profile)
  if (is.list(git)) {
    return(TRUE)
  }
  config <- .config_live()
  before <- config$merged$build$git
  if (!is.list(before) || !profile %in% names(config$layers)) {
    return(TRUE)
  }
  if (is.logical(git) && all(unlist(edits) == git)) {
    return(FALSE)
  }

  layers <- config$layers
  layers[[profile]]$build$git <- .yml_git_get_combn_with_written(edits, profile)
  after <- .config_merge_layers(layers, config$profiles)$build$git
  fields <- c("commit", "add-untracked", "push", "tag")
  for (key in setdiff(fields, names(edits))) {
    default <- key != "tag"
    if (!identical(before[[key]] %||% default, after[[key]] %||% default)) {
      stop(
        "Editing build.git in profile '",
        profile,
        "' would change inherited '",
        key,
        "'. Set the intended Git options explicitly or edit the overriding profile.",
        call. = FALSE
      )
    }
  }
  TRUE
}

.yml_git_set_check <- function(
  all,
  commit,
  add_untracked,
  push,
  simplify_identical,
  simplify_default,
  profile
) {
  if (!is.null(all)) {
    .assert_flag(all)
  } else {
    .assert_flag(commit)
    .assert_flag(add_untracked)
    .assert_flag(push)
  }
  .assert_flag(simplify_identical, TRUE)
  .assert_flag(simplify_default, TRUE)
  .assert_string(profile)
}

.yml_git_set_ind <- function(
  commit,
  add_untracked,
  push,
  simplify_default,
  profile
) {
  if (!is.null(commit)) {
    .yml_git_set_commit(commit, simplify_default, profile)
  }
  if (!is.null(add_untracked)) {
    .yml_git_set_add_untracked(add_untracked, simplify_default, profile)
  }
  if (!is.null(push)) {
    .yml_git_set_push(push, simplify_default, profile)
  }
}

#' @rdname yml-git
#' @export
projr_yml_git_set_default <- function(
  profile = "default",
  simplify_identical = TRUE,
  simplify_default = TRUE
) {
  projr_yml_git_set(
    all = TRUE,
    profile = profile,
    simplify_identical = simplify_identical,
    simplify_default = simplify_default
  )
}

# Generic setter for git fields (commit, add-untracked, push)
.yml_git_set_field <- function(
  field_name,
  field_value,
  simplify_default,
  profile
) {
  field_value_pre <- .yml_git_get_field(field_name, profile)
  if (isTRUE(field_value_pre) && isTRUE(field_value) && simplify_default) {
    return(invisible(FALSE))
  }
  field_list <- list()
  field_list[[field_name]] <- field_value
  .yml_git_set_mix(field_list, profile)
  invisible(TRUE)
}

# Generic getter for git fields with optional override logic
.yml_git_get_field <- function(
  field_name,
  profile,
  override_if_commit_false = FALSE
) {
  yml_git <- .yml_git_get(profile)
  if (is.null(yml_git) || isTRUE(yml_git)) {
    return(TRUE)
  }
  if (isFALSE(yml_git)) {
    return(FALSE)
  }
  # Handle override logic for add-untracked and push
  if (
    override_if_commit_false &&
      !is.null(yml_git[["commit"]]) &&
      isFALSE(yml_git[["commit"]])
  ) {
    return(FALSE)
  }
  if (is.null(yml_git[[field_name]])) {
    return(TRUE)
  }
  yml_git[[field_name]]
}

.yml_git_set_commit <- function(commit, simplify_default, profile) {
  .yml_git_set_field("commit", commit, simplify_default, profile)
}

.yml_git_get_commit <- function(profile) {
  .yml_git_get_field("commit", profile)
}

.yml_git_set_mix <- function(git_list_single, profile) {
  .yml_git_get_combn_with_written(
    git_list_single,
    profile
  ) |>
    .yml_git_get_ordered() |>
    .yml_git_set(profile)
}

.yml_git_inherited <- function(profile) {
  if (is.null(profile) || profile == "default") {
    return(NULL)
  }
  profiles <- .profile_get_var()
  if (profile != "local") {
    if (!profile %in% profiles) {
      profiles <- .profile_resolve_projr(profile, .profile_config())
    }
    profiles <- profiles[seq_along(profiles) > match(profile, profiles)]
  }
  for (name in c(profiles, "default")) {
    git <- .yml_git_get(name)
    if (!is.null(git)) return(git)
  }
  NULL
}

.yml_git_get_combn_with_written <- function(git_list_single, profile) {
  yml_git <- .yml_git_get(profile)
  if (!is.list(yml_git)) {
    # A new mapping replaces an inherited scalar, but merges with other mappings.
    inherited <- .yml_git_inherited(profile)
    if (is.null(yml_git) && is.logical(inherited)) yml_git <- inherited
  }
  if (is.logical(yml_git)) {
    yml_git <- list(commit = yml_git, `add-untracked` = yml_git, push = yml_git)
    # A scalar disables tags even if an underlying mapping has a tag template.
    if (!is.null(inherited)) yml_git$tag <- FALSE
  }
  git_list_single |>
    append(
      yml_git[setdiff(names(yml_git), names(git_list_single))]
    )
}

.yml_git_get_ordered <- function(yml_git) {
  nm_vec_actual <- names(yml_git)
  nm_vec_possible <- c("commit", "add-untracked", "push", "tag")
  nm_vec_ordered <- nm_vec_possible[nm_vec_possible %in% nm_vec_actual]
  yml_git[nm_vec_ordered]
}

.yml_git_set_add_untracked <- function(
  add_untracked,
  simplify_default,
  profile
) {
  .yml_git_set_field("add-untracked", add_untracked, simplify_default, profile)
}

.yml_git_get_add_untracked <- function(profile) {
  # override add-untracked value if commit is FALSE
  .yml_git_get_field("add-untracked", profile, override_if_commit_false = TRUE)
}

.yml_git_set_push <- function(push, simplify_default, profile) {
  .yml_git_set_field("push", push, simplify_default, profile)
}

.yml_git_get_push <- function(profile) {
  # override push value if commit is FALSE
  # (i.e. if commit is FALSE, then push is also FALSE)
  # as there is no reason to push if not committing,
  # and this makes the upfront check for Git setup easier
  # (as we can now rule out the case where commit is FALSE)
  .yml_git_get_field("push", profile, override_if_commit_false = TRUE)
}

.yml_git_get_tag_spec <- function(profile = NULL) {
  git <- .yml_git_get(profile)
  if (!is.list(git)) {
    return(NULL)
  }
  git[["tag"]]
}

.yml_git_get_tag <- function(profile) {
  tag <- .yml_git_get_tag_spec(profile)
  (isTRUE(tag) || .is_string(tag)) && .yml_git_get_push(profile)
}

.yml_git_get <- function(profile) {
  .yml_get(profile)[["build"]][["git"]]
}

.yml_git_set <- function(yml_git, profile) {
  .yml_build_set_nm(yml_git, "git", profile)
}

.yml_git_simplify <- function(simplify_identical, simplify_default, profile) {
  if ("tag" %in% names(.yml_git_get(profile))) {
    return(invisible(FALSE))
  }
  .yml_git_simplify_identical(simplify_identical, profile)
  .yml_git_simplify_default(simplify_default, profile)
}

.yml_git_simplify_identical <- function(simplify_identical, profile) {
  if (!simplify_identical) {
    return(invisible(FALSE))
  }

  commit <- .yml_git_get_commit(profile)
  # Compare configured values even when commit temporarily disables both.
  push <- .yml_git_get_field("push", profile)
  add_untracked <- .yml_git_get_field("add-untracked", profile)
  if (all(c(commit, push, add_untracked))) {
    .yml_git_set(TRUE, profile)
  } else if (!any(c(commit, push, add_untracked))) {
    # A higher mapping merges these FALSE fields but replaces a scalar entirely.
    if (!identical(profile, "local")) {
      profiles <- .yml_config_file_profile(.yml_config_files())
      if (length(setdiff(profiles, c("default", profile)))) {
        return(invisible(FALSE))
      }
    }
    .yml_git_set(FALSE, profile)
  }

  invisible(TRUE)
}

.yml_git_simplify_default <- function(simplify_default, profile) {
  if (!simplify_default) {
    return(invisible(FALSE))
  }

  commit <- .yml_git_get_commit(profile)
  push <- .yml_git_get_push(profile)
  add_untracked <- .yml_git_get_add_untracked(profile)
  if (all(c(commit, push, add_untracked))) {
    .yml_git_set(NULL, profile)
  }
  invisible(TRUE)
}
