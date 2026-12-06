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
#' writeLines(
#'   c(
#'     "directories:",
#'     "  output:",
#'     "    path: _output",
#'     "build:",
#'     "  git: false"
#'   ),
#'   "_projr.yml"
#' )
#' writeLines(
#'   'writeLines("result", projr::projr_path_get("output", "result.txt"))',
#'   "analysis.R"
#' )
#' \donttest{
#' \dontshow{old_opt <- options(projr.supervise = FALSE)}
#' # Builds take a few seconds
#' projr_build_patch(msg = "First build", project = dir)
#' projr_cat_changelog()
#' \dontshow{options(old_opt)}
#' }
#' setwd(old_wd)
#' unlink(dir, recursive = TRUE)
projr_cat_changelog <- function(n_row = 10) {
  n_row <- n_row %||% 10
  .assert_count(n_row, required = TRUE)
  cat(utils::head(.changelog_read(), n_row))
}
