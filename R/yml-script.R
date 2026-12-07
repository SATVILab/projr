#' @rdname yml-script
#' @title Deprecated build script helpers
#' @description
#' Use [projr_yml_hooks_add()], [projr_yml_hooks_add_pre()] or
#' [projr_yml_hooks_add_post()] to configure production hooks. Set
#' `dev.hooks` in the projr YAML to configure development hooks.
#' The deprecated add helpers append paths under `build.hooks` and also under
#' `dev.hooks` when `cue` is `NULL`, `"build"` or `"dev"`.
#'
#' `projr_yml_script_rm()` and `projr_yml_script_rm_all()` remove entries
#' from the legacy `build.script` key. Edit `build.hooks` or `dev.hooks` to
#' remove individual current hooks, or use [projr_yml_hooks_rm_all()] to
#' remove all production hooks.
#'
#' @export
#' @param path character vector. Paths to scripts relative to the project
#'   root, or absolute paths.
#' @param title character. Legacy title. Used by `projr_yml_script_rm()`.
#' @param stage character. Either `"pre"` or `"post"`.
#' @param cue character. `NULL`, `"build"` and `"dev"` also register a
#'   development hook. `"patch"`, `"minor"` and `"major"` register a
#'   production hook for every production build.
#' @param overwrite logical. Retained for compatibility. The add helpers
#'   append paths without duplicates and preserve existing hooks.
#' @param profile character. Configuration profile to edit. Defaults to
#'   `"default"`.
#' @return Invisibly returns `TRUE` after updating the configuration file.
#' @examples
#' local({
#'   project <- tempfile("projr-example-script-")
#'   dir.create(project)
#'   old_wd <- setwd(project)
#'   on.exit({
#'     setwd(old_wd)
#'     unlink(project, recursive = TRUE)
#'   })
#'   writeLines("build: {}", "_projr.yml")
#'   writeLines('message("Preparing")', "prepare.R")
#'   suppressWarnings(projr_yml_script_add_pre("prepare.R", title = "prepare"))
#'   projr_yml_check()
#' })
projr_yml_script_add <- function(
  path,
  title,
  stage,
  cue = NULL,
  overwrite = TRUE,
  profile = "default"
) {
  .Deprecated("projr_yml_hooks_add")
  .yml_script_add(path, title, stage, cue, overwrite, profile)
}

.yml_script_add <- function(path, title, stage, cue, overwrite, profile) {
  .assert_chr(path, TRUE)
  .assert_string(title, TRUE)
  .assert_in_single(stage, c("pre", "post"), TRUE)
  .assert_in_single(cue, c("build", "dev", "patch", "minor", "major"))
  .assert_flag(overwrite, TRUE)
  if (.is_given_mid(profile)) {
    .assert_string(profile)
  } else {
    profile <- "default"
  }

  yml <- .yml_get(profile)
  yml[["build"]][["hooks"]] <- .yml_hooks_add(
    path,
    stage,
    profile = profile,
    overwrite = FALSE
  )
  if (is.null(cue) || cue %in% c("build", "dev")) {
    hooks <- yml[["dev"]][["hooks"]][[stage]]
    yml[["dev"]][["hooks"]][[stage]] <- union(hooks, path)
  }
  .yml_set(yml, profile)
}

#' @rdname yml-script
#' @export
projr_yml_script_rm <- function(title, path = NULL, profile = "default") {
  .assert_string(title, TRUE)
  .assert_chr(path)
  if (.is_given_mid(profile)) {
    .assert_string(profile)
  }
  .yml_script_rm(title = title, path = path, profile = profile)
}

.yml_script_rm <- function(title, path = NULL, profile = "default") {
  yml_script <- .yml_script_get(profile)
  if (!is.null(path)) {
    .yml_script_rm_path(title, path, profile = profile)
  } else if (title %in% names(yml_script)) {
    .yml_script_rm_title(title, profile = profile)
  }
}

.yml_script_rm_path <- function(title, path, profile) {
  yml_script <- .yml_script_get(profile)
  if (!title %in% names(yml_script)) {
    return(invisible(FALSE))
  }
  path_vec <- yml_script[[title]][["path"]] |>
    setdiff(path)
  if (length(path_vec) == 0) {
    yml_script[[title]] <- NULL
  } else {
    yml_script[[title]][["path"]] <- path_vec
  }
  .yml_script_set(yml_script, profile)
}

.yml_script_rm_title <- function(title, profile) {
  yml_script <- .yml_script_get(profile)
  if (!title %in% names(yml_script)) {
    return(invisible(FALSE))
  }
  yml_script[[title]] <- NULL
  .yml_script_set(yml_script, profile)
}

#' @rdname yml-script
#' @export
projr_yml_script_rm_all <- function(profile = "default") {
  .yml_script_rm_all(profile = profile)
}

.yml_script_rm_all <- function(profile = "default") {
  yml_script <- .yml_script_get(profile)
  if (!length(yml_script) > 0) {
    return(invisible(FALSE))
  }
  .yml_script_set(NULL, profile)
}

.yml_script_get <- function(profile) {
  .yml_build_get_script(profile)
}

.yml_script_set <- function(yml_script, profile = NULL) {
  .yml_build_set_nm(yml_script, "script", profile)
}

#' @rdname yml-script
#' @export
projr_yml_script_add_pre <- function(
  path,
  title,
  cue = NULL,
  overwrite = TRUE,
  profile = "default"
) {
  .Deprecated("projr_yml_hooks_add_pre")
  .yml_script_add(
    path = path,
    title = title,
    stage = "pre",
    cue = cue,
    profile = profile,
    overwrite = overwrite
  )
}

#' @rdname yml-script
#' @export
projr_yml_script_add_post <- function(
  path,
  title,
  cue = NULL,
  overwrite = TRUE,
  profile = "default"
) {
  .Deprecated("projr_yml_hooks_add_post")
  .yml_script_add(
    path = path,
    title = title,
    stage = "post",
    cue = cue,
    profile = profile,
    overwrite = overwrite
  )
}
