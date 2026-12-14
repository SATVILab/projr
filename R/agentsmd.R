#' Add projr guidance to a research project's AGENTS.md
#'
#' @description Run this optional helper after [projr_init()] or in an existing
#'   projr checkout. It creates AGENTS.md at the project root or adds a managed
#'   section covering configuration, development builds and verification.
#'   Rerun it after upgrading projr to refresh just that section. Keep project
#'   instructions outside the markers. The helper stops if the markers are
#'   duplicated, incomplete or reversed.
#' @return The path to AGENTS.md, invisibly.
#' @export
#' @examples
#' dir <- tempfile()
#' dir.create(dir)
#' old_wd <- setwd(dir)
#' file.create("_projr.yml")
#' projr_agentsmd_add_projify()
#' file.exists("AGENTS.md")
#' setwd(old_wd)
#' unlink(dir, recursive = TRUE)
projr_agentsmd_add_projify <- function() {
  root <- .path_get()
  path <- file.path(root, "AGENTS.md")
  .path_check_no_links(root, "AGENTS.md")
  .project_write_path(path, root)
  if (dir.exists(path)) {
    stop("AGENTS.md is a directory.", call. = FALSE)
  }

  lines <- .ignore_path_read(path)
  start <- "<!-- projr-guidance:start -->"
  end <- "<!-- projr-guidance:end -->"
  .ignore_path_get_check(
    paste0("^", start, "$"),
    paste0("^", end, "$"),
    lines,
    path
  )
  guidance <- .init_template_render("projr-agents.md")
  if (start %in% lines) {
    before <- lines[seq_len(match(start, lines))]
    after <- lines[match(end, lines):length(lines)]
  } else {
    before <- c(
      lines,
      if (length(lines) && nzchar(lines[length(lines)])) "",
      start
    )
    after <- end
  }
  .ignore_path_write(
    c(before, guidance, after),
    path,
    refresh_directories = FALSE
  )
}
