# Select directory subtrees in the active development staging area. Plan
# before removing anything. An excluded child keeps its ancestors, but does
# not protect their unexcluded siblings or ordinary files. Never follow
# directory links or delete special entries in selective mode.
.staging_clear_selected <- function(root, patterns) {
  patterns <- .staging_clear_value(patterns, "clear_staging")
  negative <- startsWith(patterns, "!")
  include <- patterns[!negative]
  exclude <- substring(patterns[negative], 2L)
  matches <- function(path, patterns) {
    matched <- vapply(
      patterns,
      function(pattern) {
        withCallingHandlers(
          grepl(pattern, path, perl = TRUE),
          warning = function(w) {
            stop(
              "Cannot match staging cleanup regular expression ",
              pattern,
              " against ",
              path,
              ": ",
              conditionMessage(w),
              call. = FALSE
            )
          }
        )
      },
      logical(1L)
    )
    if (anyNA(matched)) {
      stop("Cannot determine staging cleanup selection for ", path, call. = FALSE)
    }
    any(matched)
  }
  keep <- list(whole = FALSE, paths = character())
  walk <- function(path, selected = FALSE) {
    relative <- .path_force_rel(path, root)
    if (
      relative == "old" ||
        (!length(include) && relative == "docs") ||
        matches(relative, exclude)
    ) {
      return(keep)
    }
    selected <- selected || !length(include) || matches(relative, include)
    entries <- as.character(fs::dir_ls(path, all = TRUE))
    dirs <- entries[fs::is_dir(entries, follow = FALSE)]
    files <- entries[fs::is_file(entries, follow = FALSE)]
    special <- setdiff(entries, c(dirs, files))
    children <- lapply(dirs, walk, selected = selected)
    whole <- selected &&
      !length(special) &&
      all(vapply(children, `[[`, logical(1L), "whole"))
    if (whole) {
      return(list(whole = TRUE, paths = path))
    }
    paths <- unlist(lapply(children, `[[`, "paths"), use.names = FALSE)
    list(whole = FALSE, paths = c(if (selected) files, paths))
  }
  entries <- as.character(fs::dir_ls(root, all = TRUE))
  dirs <- entries[fs::is_dir(entries, follow = FALSE)]
  plan <- unlist(lapply(lapply(dirs, walk), `[[`, "paths"), use.names = FALSE)
  if (!length(plan)) {
    return(invisible(FALSE))
  }
  # Check every removal before modifying the tree. The staging-root checks
  # protect raw inputs, direct inputs, project state and CAS stores.
  for (path in plan) {
    if (fs::is_link(path)) {
      stop("Staging selection changed to a link: ", path, call. = FALSE)
    }
    if (fs::is_dir(path, follow = FALSE)) {
      .dir_clear_check(path)
    }
  }
  for (path in plan) {
    status <- unlink(
      path,
      recursive = fs::is_dir(path, follow = FALSE),
      expand = FALSE
    )
    if (status != 0L) {
      stop("Cannot clear staged path: ", path, call. = FALSE)
    }
  }
  invisible(TRUE)
}
