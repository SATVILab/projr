#' @rdname cat
#' @title Cat useful information
#' @description
#' Print the most recent rows of `CHANGELOG.md` to the console.
#' @param n_row integer.
#' Number of rows to cat.
#' @return Invisibly returns `NULL`, called for its side effect of printing
#'   changelog lines.
#' @export
#' @examples
#' # A minimal project in the temporary directory
#' dir <- file.path(tempdir(), "projr-example-cat-changelog")
#' dir.create(dir)
#' old_wd <- setwd(dir)
#' writeLines("build: {git: false}", "_projr.yml")
#' writeLines(
#'   c("# CHANGELOG", "", "- Patch (v0.0.1)", "  - First build"),
#'   "CHANGELOG.md"
#' )
#' projr_cat_changelog()
#' setwd(old_wd)
#' unlink(dir, recursive = TRUE)
projr_cat_changelog <- function(n_row = 10) {
  n_row <- n_row %||% 10
  .assert_count(n_row, required = TRUE)
  cat(utils::head(.changelog_read(), n_row))
}
