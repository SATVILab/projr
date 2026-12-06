# renv
# -----------------

#' @rdname yml-renv
#' @title Set renv snapshot options
#'
#' @description
#'
#' `projr_yml_renv_set` sets renv snapshot options for the project.
#'
#' The option controls whether `renv::snapshot()` is called
#' before and after production rendering.
#'
#' @param renv Snapshot phase in a project with a renv lockfile or activation
#' script. Use `"pre"`, `"post"`, `"pre-and-post"` (the default), or `"never"`.
#' `TRUE` and `"auto"` select both phases. `FALSE` selects neither.
#' Initialize renv separately before building.
#' If `NULL`, then setting is not changed.
#' Default is `NULL`.
#' @param simplify_default logical.
#' If `TRUE`, then if the setting is the same as the default
#' (`"pre-and-post"`),
#' then the setting is removed from the default profile. Named profiles
#' retain an explicit override.
#' Default is `TRUE`.
#' @param profile character.
#' Profile to add the setting to.
#' If `"default"` (the default),
#' the setting is added to the default profile,
#' which is `_projr.yml`.
#' If `NULL`, then the active profile is used
#' (i.e the merge of `_projr-local.yml`, `_projr-<profile>.yml`
#' and `_projr.yml`) and written to `_projr.yml`.
#' If another character vector, then the corresponding profile is used
#' and written to `_projr-<profile>.yml`.
#'
#' @return Invisibly returns `TRUE` after updating the configuration file.
#' @export
#' @examples
#' # A minimal project in the temporary directory
#' dir <- file.path(tempdir(), "projr-example-renv")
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
#' # Do not snapshot renv at builds
#' projr_yml_renv_set(FALSE)
#' projr_yml_get()$build$renv
#' setwd(old_wd)
#' unlink(dir, recursive = TRUE)
projr_yml_renv_set <- function(
  renv = NULL,
  simplify_default = TRUE,
  profile = "default"
) {
  .assert_flag(simplify_default, TRUE)
  .assert_string(profile)
  if (is.null(renv)) {
    return(invisible(TRUE))
  }
  mode <- .yml_renv_mode(renv)
  if (
    simplify_default &&
      mode == "pre-and-post" &&
      (is.null(profile) || identical(profile, "default"))
  ) {
    renv <- NULL
  }
  .yml_build_set_nm(renv, "renv", profile)
  invisible(TRUE)
}

.yml_renv_get <- function(profile) {
  .yml_renv_mode(.yml_build_get(profile)[["renv"]])
}

.yml_renv_mode <- function(value) {
  if (isFALSE(value)) {
    return("never")
  }
  if (is.null(value) || isTRUE(value) || identical(value, "auto")) {
    return("pre-and-post")
  }
  .assert_in_single(
    value,
    c("pre", "post", "pre-and-post", "never"),
    TRUE,
    nm = "build.renv"
  )
  value
}
