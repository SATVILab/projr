# Where configured directories may be written or cleared
# =======================================================
#
# `_projr.yml` can name any directory, and a configuration can arrive with a
# clone or a pull. Restoring, fetching and clearing therefore touch only
# directories inside the checkout, the R session's temporary directory, or
# next to the checkout, unless the user has approved more. Approvals live in
# the user's projr configuration directory, never in the checkout or an
# environment variable a project could set.

#' @title Allow projr to write outside a checkout
#' @description
#' Setup can create directories named in project configuration, and restores,
#' raw-input fetches and build clean-ups can write to or clear them. These
#' operations allow directories in the checkout or the R session's temporary
#' directory. They also allow visible sibling directories and their contents
#' when the checkout's parent is neither a filesystem root nor your home
#' directory or an ancestor of it. `projr_path_allow()` approves other locations.
#'
#' Approvals are saved in your projr configuration directory
#' (`tools::R_user_dir("projr", "config")`), outside every checkout, so a
#' project's own files cannot grant them. In an interactive session projr
#' also asks before writing to an unapproved directory and saves a yes for
#' that checkout and directory.
#'
#' @param paths character. Directories projr may write to and clear, including
#'   their subdirectories. Use the path to the intended directory. A missing
#'   directory is allowed, but a broken link or a path where resolving a link
#'   changes the meaning of `..` is rejected. `"*"` allows any path.
#' @param projects character. Which projr projects the approval covers: `NULL`
#'   (default) for the current checkout, directories for every project in or
#'   below them, or `"*"` for all projects.
#'
#' @return `projr_path_allow()` and `projr_path_allow_rm()` invisibly return
#'   the saved approvals. `projr_path_allow_get()` returns them as a data frame
#'   with columns `projects` and `paths`.
#' @export
#' @examples
#' # A minimal project in the temporary directory
#' dir <- file.path(tempdir(), "projr-example-path-allow")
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
#' # Keep this example's approvals in the temporary directory
#' old_config <- Sys.getenv("R_USER_CONFIG_DIR", unset = NA)
#' Sys.setenv(R_USER_CONFIG_DIR = file.path(tempdir(), "projr-example-config"))
#'
#' # Let this checkout restore into a shared data directory
#' projr_path_allow(file.path(tempdir(), "shared"))
#' projr_path_allow_get()
#' projr_path_allow_rm(file.path(tempdir(), "shared"))
#'
#' if (is.na(old_config)) {
#'   Sys.unsetenv("R_USER_CONFIG_DIR")
#' } else {
#'   Sys.setenv(R_USER_CONFIG_DIR = old_config)
#' }
#' unlink(file.path(tempdir(), "projr-example-config"), recursive = TRUE)
#' setwd(old_wd)
#' unlink(dir, recursive = TRUE)
projr_path_allow <- function(paths = "*", projects = NULL) {
  rules <- .path_allow_rules(paths, projects)
  saved <- unique(rbind(.path_allow_read(), rules))
  .path_allow_write(saved)
}

#' @rdname projr_path_allow
#' @export
projr_path_allow_get <- function() {
  .path_allow_read()
}

#' @rdname projr_path_allow
#' @export
projr_path_allow_rm <- function(paths = "*", projects = NULL) {
  rules <- .path_allow_rules(paths, projects)
  saved <- .path_allow_read()
  keep <- !paste(saved$projects, saved$paths) %in%
    paste(rules$projects, rules$paths)
  .path_allow_write(saved[keep, , drop = FALSE])
}

.path_allow_rules <- function(paths, projects) {
  .assert_chr(paths, TRUE)
  .assert_chr(projects)
  projects <- projects %||% .path_get()
  expand.grid(
    projects = .path_allow_norm(projects),
    paths = .path_allow_norm(paths),
    stringsAsFactors = FALSE
  )
}

.path_allow_norm <- function(paths) {
  vapply(
    paths,
    function(path) {
      if (identical(path, "*")) {
        return("*")
      }
      .path_allow_resolve(path)
    },
    character(1L),
    USE.NAMES = FALSE
  )
}

# Check the path that filesystem operations receive. Normalizing ".." before
# resolving a directory link can select a different parent. Refuse ambiguous
# spellings so base R and fs operations always use the same approved target.
.path_allow_resolve <- function(path) {
  path <- path.expand(path)
  if (!fs::is_absolute_path(path)) {
    path <- file.path(getwd(), path)
  }
  actual <- .path_resolve_links(path)
  if (".." %in% fs::path_split(path)[[1L]]) {
    normalized <- .path_resolve_links(fs::path_abs(path))
    if (
      ".." %in%
        fs::path_split(actual)[[1L]] ||
        !.path_within(actual, normalized) ||
        !.path_within(normalized, actual)
    ) {
      stop(
        "Cannot approve an ambiguous path containing '..': ",
        path,
        call. = FALSE
      )
    }
  }
  as.character(fs::path_norm(actual))
}

.path_allow_empty <- function() {
  data.frame(projects = character(), paths = character())
}

# The approvals file, or NULL when the configuration directory is inside the
# checkout (a project cannot approve itself with its own files).
.path_allow_file <- function(root = .path_get()) {
  file <- file.path(tools::R_user_dir("projr", "config"), "path-approvals.csv")
  actual <- .path_allow_resolve(file)
  if (!.path_within(actual, fs::path_real(root))) actual
}

.path_allow_read <- function() {
  file <- .path_allow_file()
  if (is.null(file) || !file.exists(file)) {
    return(.path_allow_empty())
  }
  rules <- utils::read.csv(
    file,
    colClasses = "character",
    na.strings = character()
  )
  if (!identical(names(rules), c("projects", "paths"))) {
    stop("Unreadable projr path approvals in ", file, call. = FALSE)
  }
  rules
}

.path_allow_write <- function(rules) {
  file <- .path_allow_file()
  if (is.null(file)) {
    stop(
      "Cannot save approvals: the projr configuration directory is inside ",
      "this checkout.",
      call. = FALSE
    )
  }
  fs::dir_create(dirname(file), mode = "u=rwx")
  rownames(rules) <- NULL
  utils::write.csv(rules, file, row.names = FALSE)
  Sys.chmod(file, "0600")
  invisible(rules)
}

# Whether `path` is `dir` or inside it, ignoring case on Windows.
.path_within <- function(path, dir) {
  if (.Platform$OS.type == "windows") {
    path <- tolower(path)
    dir <- tolower(dir)
  }
  fs::path_has_parent(path, dir)
}

# Test canonical filenames directly before asking fs to rebuild long paths.
.path_files_within <- function(files, dir) {
  paths <- fs::path_real(files)
  root <- fs::path_real(dir)
  all(startsWith(paths, paste0(root, "/"))) || all(.path_within(paths, root))
}

# The inputs are resolved absolute paths. Confirm alternate spellings on the
# filesystem itself because case sensitivity varies by volume.
.path_within_resolved <- function(path, dir) {
  if (fs::path_has_parent(path, dir)) {
    return(TRUE)
  }
  if (!fs::path_has_parent(tolower(path), tolower(dir))) {
    return(FALSE)
  }
  depth <- length(fs::path_split(dir)[[1L]])
  parts <- fs::path_split(path)[[1L]][seq_len(depth)]
  ancestor <- do.call(fs::path, as.list(parts))
  info <- fs::file_info(c(ancestor, dir), follow = TRUE, fail = FALSE)
  isTRUE(
    info$device_id[1L] == info$device_id[2L] && info$inode[1L] == info$inode[2L]
  )
}

.path_resolved_overlap <- function(path, other) {
  .path_within_resolved(path, other) || .path_within_resolved(other, path)
}

.path_is_fs_root <- function(path) {
  parts <- fs::path_split(path)[[1L]]
  length(parts) <= if (startsWith(parts[[1L]], "//")) 2L else 1L
}

.path_home_dirs <- function() {
  homes <- c(path.expand("~"), Sys.getenv(c("HOME", "USERPROFILE")))
  homes <- unique(homes[nzchar(homes) & dir.exists(homes)])
  as.character(fs::path_real(homes))
}

# Directories a configuration may use without approval: the checkout, the
# session's temporary directory, and non-hidden directories next to the
# checkout when its parent is neither a filesystem root nor contains a home
# directory. All paths are absolute and resolved.
.path_write_default <- function(
  target,
  root,
  temp = as.character(fs::path_real(tempdir())),
  homes = .path_home_dirs()
) {
  if (.path_within(target, root) || .path_within(target, temp)) {
    return(TRUE)
  }
  parent <- dirname(root)
  if (
    !.path_within(target, parent) ||
      .path_is_fs_root(parent) ||
      any(.path_within(homes, parent))
  ) {
    return(FALSE)
  }
  first <- fs::path_split(fs::path_rel(target, parent))[[1L]][[1L]]
  !startsWith(first, ".")
}

.path_write_approved <- function(target, root, rules = .path_allow_read()) {
  projects <- rules$projects == "*" | .path_within(root, rules$projects)
  paths <- rules$paths == "*" | .path_within(target, rules$paths)
  any(projects & paths)
}

# Whether projr may write to or clear `path` for this checkout, asking in an
# interactive session and saving a yes for this checkout and directory.
.path_write_allowed <- function(path, action) {
  root <- as.character(fs::path_real(.path_get()))
  target <- .path_allow_resolve(path)
  if (.path_write_default(target, root) || .path_write_approved(target, root)) {
    return(TRUE)
  }
  if (!.build_is_interactive()) {
    return(FALSE)
  }
  prompt <- paste0(
    "projr wants to ",
    action,
    " ",
    target,
    ", which is outside this checkout (",
    root,
    ").\nAllow this checkout to write there? See ?projr_path_allow for ",
    "broader approvals."
  )
  if (!isTRUE(.path_ask(prompt))) {
    return(FALSE)
  }
  projr_path_allow(target)
  TRUE
}

# Interactive approval, separate so tests can answer it.
.path_ask <- function(prompt) {
  utils::askYesNo(prompt, default = FALSE)
}

# Stop unless every path may be written for `action`.
.path_write_require <- function(paths, action) {
  for (path in paths) {
    if (!.path_write_allowed(path, action)) {
      stop(
        "projr will not ",
        action,
        " ",
        path,
        ": it is outside this checkout and not approved. Approve it with ",
        "projr_path_allow(",
        encodeString(path, quote = '"'),
        ").",
        call. = FALSE
      )
    }
  }
  invisible(TRUE)
}
