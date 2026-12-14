#' @title Generate the project changelog
#' @description Render the production build records in descending version
#'   order. Use this to include changelog entries in a README or to rebuild
#'   `CHANGELOG.md` after merging build records from multiple branches.
#' @param regenerate Logical. Write the generated Markdown to `CHANGELOG.md`.
#'   In a checkout with no JSON build records, return its existing changelog.
#' @return A character vector of Markdown lines, returned invisibly when
#'   `regenerate = TRUE`.
#' @export
#' @examples
#' # A minimal project in the temporary directory
#' dir <- file.path(tempdir(), "projr-example-changelog")
#' dir.create(dir)
#' old_wd <- setwd(dir)
#' writeLines(
#'   c(
#'     "directories:",
#'     "  output:",
#'     "    path: _output",
#'     "build:",
#'     "  git: false",
#'     "  r-packages: {snapshot: false}"
#'   ),
#'   "_projr.yml"
#' )
#' writeLines(
#'   'writeLines("result", projr::projr_path_get("output", "result.txt"))',
#'   "analysis.R"
#' )
#' \donttest{
#' # Builds take a few seconds
#' \dontshow{old_opt <- options(projr.supervise = FALSE, repos = character())}
#' \dontshow{tryCatch(}
#' projr_build_patch(msg = "First build", project = dir)
#' \dontshow{, finally = options(old_opt))}
#' cat(projr_changelog(), sep = "\n")
#' }
#' setwd(old_wd)
#' unlink(dir, recursive = TRUE)
projr_changelog <- function(regenerate = FALSE) {
  .assert_flag(regenerate, required = TRUE)
  versions <- .buildlog_versions()
  if (!length(versions)) {
    lines <- .changelog_read()
  } else {
    records <- lapply(versions, .buildlog_read_record)
    lines <- c("# CHANGELOG", "", unlist(lapply(records, .changelog_entry)))
    if (file.exists(.path_get(".projr", "legacy", "CHANGELOG.md"))) {
      lines <- c(
        lines,
        "",
        "Earlier entries are archived in [the legacy changelog](.projr/legacy/CHANGELOG.md)."
      )
    }
    if (regenerate) {
      .changelog_write(lines)
    }
  }
  if (regenerate) invisible(lines) else lines
}

.changelog_regenerate <- function() {
  projr_changelog(regenerate = TRUE)
}

.changelog_read <- function() {
  path_changelog <- .path_get("CHANGELOG.md")
  if (!file.exists(path_changelog)) {
    return(c("# CHANGELOG", ""))
  }
  readLines(path_changelog, warn = FALSE)
}

.changelog_entry <- function(record) {
  bump <- .changelog_get_bump_component(record$bump_component)
  lines <- c(
    paste0(
      "- ",
      bump,
      " (",
      record$version,
      "): ",
      .buildlog_author_time(record)
    ),
    paste0("  - ", record$message)
  )
  .changelog_get_entry(lines, record$bump_component)
}

.changelog_get_bump_component <- function(bump_component) {
  switch(
    bump_component,
    "patch" = tools::toTitleCase(bump_component),
    "minor" = paste0("*", tools::toTitleCase(bump_component), "*"),
    "major" = paste0("**", tools::toTitleCase(bump_component), "**")
  )
}

.changelog_get_entry <- function(line, bump_component) {
  switch(
    bump_component,
    "patch" = line,
    "minor" = c(line, ""),
    "major" = c(line, "", "___", "")
  )
}

.changelog_write <- function(txt) {
  path <- .project_write_path(.path_get("CHANGELOG.md"))
  temporary <- tempfile(tmpdir = dirname(path))
  on.exit(unlink(temporary), add = TRUE)
  writeLines(txt, temporary)
  fs::file_move(temporary, path)
}
