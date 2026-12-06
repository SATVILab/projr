#' @title Initialise project
#'
#' @description Initialise project
#'
#' @param yml_path_from character.
#' Path to YAML file to use as `_projr.yml`.
#' If not supplied, then default `_projr.yml`
#' file is used.
#'
#' @param renv_force Logical.
#' Passed to `renv::init()`.
#' If \code{FALSE}, then `renv::init()` will not run
#' if it detects that the working directory
#' already is registered with renv.
#' Default is \code{FALSE}.
#' @param renv_bioconductor Logical.
#' Whether \code{renv} should look for packages
#' on Bioconductor.
#' Default is \code{TRUE}.
#' @param public logical.
#' Whether the GitHub repo created (if any)
#' is public or not.
#' Default is `FALSE`.
#' @return Invisibly returns `TRUE` after initialising the project.
#' @export
#' @examples
#' \dontrun{
#' # Asks questions in an interactive session
#' projr_init_prompt()
#' }
projr_init_prompt <- function(
  yml_path_from = NULL,
  renv_force = FALSE,
  renv_bioconductor = TRUE,
  public = FALSE
) {
  .Deprecated("projr_init_full")
  # create initial _proj.yml
  .init_yml(yml_path_from) # nolint: object_usage_linter.

  # get metadata from user
  nm_list <- .init_prompt_init()

  # DESCRIPTION file
  .init_description(nm_list)

  # add document-engine docs
  .init_engine(nm_list)

  # add various files
  .init_dep() # _dependencies.R
  .init_ignore() # ignore files
  .init_r() # R folder
  .init_license(nm_list) # license

  # initialise readme
  .init_readme(nm_list)

  # renv
  .init_renv(force = renv_force, bioc = renv_bioconductor)

  # finalise README
  .readme_render()

  # add citation files
  .init_cite(nm_list[["answer_readme"]])

  # initialise Git repo
  .init_git_init(nm_list[["answer_git"]])

  # create GitHub remote
  .init_github(
    !is.null(nm_list[["gh"]]),
    user = nm_list[["gh"]],
    org = NULL,
    public = public
  )

  # create github remote
  invisible(TRUE)
}


.init_git_git <- function(commit) {
  # initialise Git repo
  .init_git_init(answer_git = 1L, commit = commit)
}

.init_git_github <- function(
  username,
  public,
  use_gh_if_available = TRUE,
  use_gitcreds_if_needed = TRUE
) {
  if (!.git_remote_check_exists()) {
    if (
      !.git_gh_check_auth(
        use_gh_if_available = use_gh_if_available,
        use_gitcreds_if_needed = use_gitcreds_if_needed
      )
    ) {
      stop(call. = FALSE)
    }
    .init_github_impl(user = username, org = NULL, public = public)
  }
}

#' @export
#' @rdname projr_init
#' @param license Character. License type for \code{projr_init_license} (e.g. "ccby", "apache",
#'   "cc0", "proprietary").
#' @param first_name Character. First name used for proprietary license templates.
#' @param last_name Character. Last name used for proprietary license templates.
projr_init_license <- function(license, first_name, last_name) {
  if (tolower(license) == "proprietary") {
    .assert_string(first_name, TRUE)
    .assert_string(last_name, TRUE)
  }
  .init_license_create_impl(license, first_name, last_name)
}

#' @export
#' @rdname projr_init
projr_init_ignore <- function() {
  .init_ignore()
}
