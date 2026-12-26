#' @title Undo manual Git and R package ignore rules
#'
#' @description
#' Add Git exceptions and remove exact manual R package exclusions.
#' Use the `_git` or `_rbuild` helpers to change only one file.
#' [projr_unignore_manual()] treats missing paths as files unless they end
#' in a slash.
#'
#' @details
#' Git exceptions start with `!` and follow the managed section. Git may
#' still ignore files under an excluded parent directory. The Git-only helpers
#' accept an optional `!` prefix and a `/**` suffix for directories.
#' A Git exception must name a target after removing these markers.
#' The combined helpers check every target before editing either file.
#' They reject leading `!`, backslashes and Git wildcard characters, and
#' anchor file exceptions to the project root so a basename cannot expose
#' files in other directories. A valid Git exception can still be added
#' when no matching R rule can be removed.
#'
#' R combines all exclusions in `.Rbuildignore`. An exception cannot override
#' another rule. The R helpers remove exact manual rules written by
#' [projr_ignore_file_rbuild()] and [projr_ignore_dir_rbuild()] outside the
#' managed section. Supply literal project-relative paths without wildcards,
#' `./` or `../`. The combined and R helpers refuse paths with leading or
#' trailing whitespace before editing either file.
#' The R helpers leave the file unchanged if a selected path
#' lacks a manual rule or its generated pattern is not fully literal.
#' R matches exclusions without regard to case. Removing a single rule can
#' include every case variant of a file or directory name in the source package.
#' Review any remaining exclusions, including those on parent directories.
#' Change managed rules through project settings. Check the source tarball
#' from `R CMD build` to confirm inclusion, since R also applies built-in
#' exclusions and individual files in a directory can have their own rules.
#'
#' @param unignore Character vector of file or directory paths.
#' @return Invisibly, `TRUE` for a Git update. For helpers that also edit
#'   `.Rbuildignore`, `TRUE` means a manual rule was removed for each path
#'   and no remaining rule matches those paths or their parents. Otherwise
#'   returns `FALSE`, including for empty input.
#'
#' @seealso [projr_ignore()], [projr_ignore_auto()]
#'
#' @export
#' @examples
#' # A minimal project in the temporary directory
#' dir <- file.path(tempdir(), "projr-example-unignore")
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
#' projr_ignore_file("README.md")
#' projr_unignore_manual("README.md")
#' projr_unignore_manual_dir("data")
#' readLines(".gitignore")
#' setwd(old_wd)
#' unlink(dir, recursive = TRUE)
projr_unignore_manual <- function(unignore) {
  .unignore_manual(unignore, directory = NULL, git = TRUE)
}

#' @rdname projr_unignore_manual
#' @export
projr_unignore_manual_dir <- function(unignore) {
  .unignore_manual(unignore, directory = TRUE, git = TRUE)
}

#' @rdname projr_unignore_manual
#' @export
projr_unignore_manual_file <- function(unignore) {
  .unignore_manual(unignore, directory = FALSE, git = TRUE)
}

#' @rdname projr_unignore_manual
#' @export
projr_unignore_manual_file_git <- function(unignore) {
  unignore <- setdiff(unignore, "")
  if (!.is_chr(unignore) || .unignore_empty_target(unignore)) {
    return(invisible(FALSE))
  }
  # Remove any existing "!" to avoid duplication, then prepend it
  unignore <- gsub("^!+", "", unignore)
  unignore <- paste0("!", unignore)
  .unignore_manual_path_add(unignore, .path_get(".gitignore"))
}

#' @rdname projr_unignore_manual
#' @export
projr_unignore_manual_dir_git <- function(unignore) {
  unignore <- setdiff(unignore, "")
  if (!.is_chr(unignore) || .unignore_empty_target(unignore)) {
    return(invisible(FALSE))
  }
  unignore <- paste0(sub("/+(\\*\\*)?$", "", unignore), "/**")
  # Remove any existing "!" and prepend it
  unignore <- gsub("^!+", "", unignore)
  unignore <- paste0("!", unignore)
  .unignore_manual_path_add(unignore, .path_get(".gitignore"))
}

#' @rdname projr_unignore_manual
#' @export
projr_unignore_manual_file_rbuild <- function(unignore) {
  .unignore_manual(unignore, directory = FALSE)
}

#' @rdname projr_unignore_manual
#' @export
projr_unignore_manual_dir_rbuild <- function(unignore) {
  .unignore_manual(unignore, directory = TRUE)
}

# Git strips trailing spaces, so even "!/** " exposes unrelated files.
.unignore_empty_target <- function(paths) {
  any(grepl("^!*(/|/\\*\\*)* *$", paths))
}

.unignore_manual <- function(unignore, directory, git = FALSE) {
  unignore <- setdiff(unignore, "")
  if (
    !.is_chr(unignore) ||
      any(grepl("^[[:space:]]|[[:space:]]/*$|[\r\n]", unignore)) ||
      (git && any(grepl("^!|[][?*\\\\]", unignore)))
  ) {
    return(invisible(FALSE))
  }
  paths <- sub("/+$", "", unignore)
  # R lists package files using canonical relative paths. glob2rx can
  # also leave active regex operators in a rule.
  exact <- utils::glob2rx(paths)
  if (
    any(
      !nzchar(paths) |
        fs::is_absolute_path(paths) |
        paths != fs::path_norm(paths) |
        grepl("^\\.\\.?(/|$)", paths) |
        exact != paste0("^", .regex_escape(paths), "$")
    )
  ) {
    return(invisible(FALSE))
  }
  if (git) {
    if (is.null(directory)) {
      directory <- fs::is_dir(.path_get(paths)) | endsWith(unignore, "/")
    }
    # Git already anchors paths containing a slash.
    files <- sub("^([^/]+)$", "/\\1", paths[!directory])
    projr_unignore_manual_file_git(files)
    projr_unignore_manual_dir_git(paths[directory])
  }
  path <- .path_get(".Rbuildignore")
  lines <- .ignore_path_read(path)
  indices <- .ignore_path_get_ind(lines, path)
  manual <- rep(TRUE, length(lines))
  if (!is.na(indices[["top"]])) {
    manual[indices[["top"]]:indices[["bot"]]] <- FALSE
  }
  prefix <- sub("\\$$", "/", exact)
  rules <- lines[manual]
  if (!all(exact %in% rules | (directory & prefix %in% rules))) {
    return(invisible(FALSE))
  }
  remove <- manual & lines %in% c(exact, prefix[directory])
  remaining <- lines[!remove]
  targets <- paths
  parents <- dirname(paths)
  while (length(parents <- setdiff(parents, c(".", "/", targets)))) {
    targets <- c(targets, parents)
    parents <- dirname(parents)
  }
  targets <- c(targets, paste0(paths[directory], "/", recycle0 = TRUE))
  for (rule in remaining[nzchar(remaining)]) {
    if (any(grepl(rule, targets, perl = TRUE, ignore.case = TRUE))) {
      warning(
        "An exclusion still matches in .Rbuildignore: ",
        rule,
        call. = FALSE
      )
      return(invisible(FALSE))
    }
  }
  .ignore_path_write(lines, path, refresh_directories = FALSE, remove = remove)
  invisible(TRUE)
}

# ===========================================================================
# Helper for appending unignore lines after projr-managed blocks
# ===========================================================================

.unignore_manual_path_add <- function(unignore, path) {
  unignore <- setdiff(unignore, "")
  if (!.is_chr(unignore)) {
    return(invisible(FALSE))
  }
  .assert_string(path, TRUE)
  unignore <- unignore |> unique()

  file_vec <- .unignore_manual_path_add_get_updated(path, unignore)
  .ignore_path_write(file_vec, path)
  invisible(TRUE)
}

.unignore_manual_path_add_get_updated <- function(path, unignore) {
  # Retrieve the current state of the ignore file in a structured way
  ignore_list <- .ignore_path_get_list(path, unignore)
  # Append unignore patterns after the 'end' portion
  c(
    ignore_list[["start"]],
    ignore_list$content,
    .unignore_manual_path_add_get_updated_end(unignore, ignore_list$end)
  )
}

.unignore_manual_path_add_get_updated_end <- function(ignore, end) {
  # Git uses the last matching rule. Only reuse exceptions after all exclusions.
  exclusions <- which(grepl("^[^!#]", end, useBytes = TRUE))
  active <- end[seq_along(end) > max(0L, exclusions)]
  if (.is_len_1(end) && end != "") {
    end <- c(end, "")
  }
  c(end, ignore[!ignore %in% active])
}
