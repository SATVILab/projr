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
