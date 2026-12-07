#' Clear projr's user cache
#'
#' @description
#' Removes files that projr keeps in its user cache directory,
#' `tools::R_user_dir("projr", "cache")`. Nothing in a project depends on
#' them, and projr recreates what it needs on next use.
#'
#' The cache holds:
#'
#' * `github/`: copies of small metadata files (`VERSION.zip`,
#'   `manifest.zip`) read from GitHub releases outside builds, so repeated
#'   restores do not download them again. projr removes entries unused for
#'   30 days, and the least recently used beyond 50, whenever it adds one.
#' * `uv/`: the uv executable installed by [projr_uv_install()], and the
#'   Python and packages uv downloads for projr's Python helpers (unless
#'   `UV_CACHE_DIR` or `UV_PYTHON_INSTALL_DIR` is set).
#'
#' @param what character. `"all"` (default) removes the whole cache
#'   directory, `"github"` the GitHub metadata and `"uv"` the uv files.
#'
#' @return The removed paths that existed, invisibly.
#' @seealso [projr_uv_install()]
#' @export
#' @examples
#' # Point R's user cache at the temporary directory for this example
#' old <- Sys.getenv("R_USER_CACHE_DIR", unset = NA)
#' Sys.setenv(R_USER_CACHE_DIR = file.path(tempdir(), "projr-example-cache"))
#' dir.create(
#'   file.path(tools::R_user_dir("projr", "cache"), "github"),
#'   recursive = TRUE
#' )
#'
#' projr_cache_clear()
#' dir.exists(tools::R_user_dir("projr", "cache"))
#'
#' if (is.na(old)) {
#'   Sys.unsetenv("R_USER_CACHE_DIR")
#' } else {
#'   Sys.setenv(R_USER_CACHE_DIR = old)
#' }
#' unlink(file.path(tempdir(), "projr-example-cache"), recursive = TRUE)
projr_cache_clear <- function(what = "all") {
  .assert_in_single(what, c("all", "github", "uv"), TRUE)
  root <- tools::R_user_dir("projr", "cache")
  paths <- switch(
    what,
    all = root,
    github = file.path(root, "github"),
    uv = .uv_managed_dir()
  )
  paths <- paths[dir.exists(paths)]
  if (length(paths)) {
    unlink(paths, recursive = TRUE, expand = FALSE)
    .cli_info("Removed {paths}")
  }
  # A uv runner chosen earlier in the session may no longer exist.
  if (what %in% c("all", "uv")) {
    .hf_state$runner <- NULL
    .hf_state$runner_bucket <- NULL
    .hf_state$checked <- NULL
  }
  invisible(paths)
}
