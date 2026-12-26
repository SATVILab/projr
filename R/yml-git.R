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
  if (!length(edits)) {
    return(invisible(TRUE))
  }
  target <- profile %||% "default"
  current <- .yml_git_get(profile)
  # With profile = NULL the active value may differ from the base file.
  write_git <- function(value) {
    if (!identical(.yml_git_get(target), value)) {
      .yml_git_set(value, target)
    }
    invisible(TRUE)
  }
  views <- .yml_git_views(target)
  before <- views(current)
  git <- if (is.logical(current)) {
    list(commit = current, `add-untracked` = current, push = current)
  } else {
    current %||% list()
  }
  git[names(edits)] <- edits
  after <- views(git)

  # Mappings replace inherited scalars. Restore any lost fields explicitly,
  # then check that a single mapping works for every affected profile.
  for (key in setdiff(names(before), names(edits))) {
    if (identical(before[[key]], after[[key]])) {
      next
    }
    if (is.logical(current) && all(unlist(edits) == current)) {
      return(write_git(current))
    }
    changed <- which(!mapply(identical, before[[key]], after[[key]]))
    git[[key]] <- before[[key]][[changed[1L]]]
    after <- views(git)
    if (!identical(before[[key]], after[[key]])) {
      stop(
        "Editing build.git in profile '",
        target,
        "' would change inherited '",
        key,
        "'. Set the intended Git options explicitly or edit the overriding profile.",
        call. = FALSE
      )
    }
  }

  git <- .yml_git_get_ordered(git)
  if (is.null(git$tag)) {
    if (simplify_default && all(unlist(git)) && identical(views(NULL), after)) {
      git <- NULL
    } else if (
      simplify_identical &&
        length(unique(unlist(git))) == 1L &&
        identical(views(git[[1L]]), after)
    ) {
      git <- git[[1L]]
    }
  }
  write_git(git)
}

# Capture Git layers once and use the normal merge rules for each proposed edit.
.yml_git_views <- function(target) {
  # A nested config may serve several names, including default or local.
  declared <- unique(c("default", "local", target, .yml_config_profiles()))
  paths <- vapply(
    declared,
    function(name) {
      .path_resolve_links(.yml_get_path(name))
    },
    character(1)
  )
  targets <- declared[paths == paths[[target]]]
  here <- .yml_git_checkout_views(
    targets,
    declared,
    .profile_config(),
    .profile_get_var()
  )
  if ("local" %in% targets || !file.exists(paths[["local"]])) {
    return(here)
  }

  # A checkout without the local file also has its own default and always profiles.
  base <- .profile_config_read("default")$projr
  config <- list(profile = base$default, always = base$always)
  active <- .profile_resolve_projr(Sys.getenv("PROJR_PROFILE"), config)
  omitted <- declared[paths == paths[["local"]]]
  shared <- .yml_git_checkout_views(targets, declared, config, active, omitted)
  function(value) Map(c, here(value), shared(value))
}

.yml_git_checkout_views <- function(
  targets,
  declared,
  config,
  active,
  omitted = character()
) {
  configured <- .profile_resolve_projr("", config)
  profiles <- setdiff(
    c(declared, active, configured),
    c("local", "default")
  )
  layers <- lapply(c("default", profiles, "local"), function(name) {
    if (name %in% omitted) {
      return(list())
    }
    # A nested default or local file may select profiles even though its
    # alternate name would not be allowed to do so as a named profile.
    list(git = .yml_get_profile_ind_raw(name)[["build"]][["git"]])
  })
  names(layers) <- c("default", profiles, "local")
  selections <- unique(c(
    list(character(), active, configured),
    lapply(profiles, function(name) .profile_resolve_projr(name, config))
  ))
  if (!any(targets %in% c("default", "local"))) {
    target <- targets[[1L]]
    # Check each other profile above and below the edited one, including always
    # layers, without enumerating permutations of the whole project.
    others <- setdiff(profiles, target)
    select <- function(...) {
      .profile_resolve_projr(paste(c(...), collapse = ","), config)
    }
    selections <- unique(c(
      Filter(function(x) any(targets %in% x), selections),
      lapply(others, function(other) select(target, other)),
      lapply(others, function(other) select(other, target))
    ))
    mappings <- Filter(function(name) is.list(layers[[name]]$git), others)
    # A new first mapping can also expose a lower mapping behind a scalar.
    # One example of each scalar value suffices, regardless of profile count.
    scalars <- Filter(function(name) is.logical(layers[[name]]$git), others)
    for (middle in scalars[!duplicated(layers[scalars])]) {
      selections <- c(
        selections,
        lapply(mappings, function(lower) {
          select(target, middle, lower)
        })
      )
    }
    # For each field, one higher mapping that omits it exposes every lower
    # provider through a scalar. Other higher mappings have the same effect.
    for (key in c("commit", "add-untracked", "push", "tag")) {
      providers <- Filter(
        function(name) key %in% names(layers[[name]]$git),
        mappings
      )
      higher <- setdiff(mappings, providers)
      if (length(higher)) {
        selections <- c(
          selections,
          lapply(providers, function(lower) {
            select(higher[[1L]], target, lower)
          })
        )
      }
    }
    selections <- unique(selections)
  }
  function(value) {
    layers[targets] <- list(list(git = value))
    results <- list()
    for (selection in selections) {
      named <- .yml_profiles_merge(selection, function(name) layers[[name]])
      git <- .yml_merge(
        layers$default,
        named,
        layers$local
      )$git
      enabled <- !isFALSE(git)
      if (!is.list(git)) {
        git <- list()
      }
      results[[length(results) + 1L]] <- list(
        commit = git$commit %||% enabled,
        `add-untracked` = git[["add-untracked"]] %||% enabled,
        push = git$push %||% enabled,
        tag = git$tag %||% FALSE
      )
    }
    lapply(names(results[[1L]]), function(key) lapply(results, `[[`, key)) |>
      stats::setNames(names(results[[1L]]))
  }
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
  projr_yml_git_set(
    commit = commit,
    simplify_default = simplify_default,
    simplify_identical = FALSE,
    profile = profile
  )
}

.yml_git_get_commit <- function(profile) {
  .yml_git_get_field("commit", profile)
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
  projr_yml_git_set(
    add_untracked = add_untracked,
    simplify_default = simplify_default,
    simplify_identical = FALSE,
    profile = profile
  )
}

.yml_git_get_add_untracked <- function(profile) {
  # override add-untracked value if commit is FALSE
  .yml_git_get_field("add-untracked", profile, override_if_commit_false = TRUE)
}

.yml_git_set_push <- function(push, simplify_default, profile) {
  projr_yml_git_set(
    push = push,
    simplify_default = simplify_default,
    simplify_identical = FALSE,
    profile = profile
  )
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
