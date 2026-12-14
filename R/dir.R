#' @title Return path to profile-specific directory
#' @description Returns path to \code{projr} profile-specific directory.
#' Also creates the directory if it does not exist, and
#' ignores it if requested by `_projr.yml`.
#' If the path is relative, then it is calculated with respect to the project directory, but returned relative to the current working directory.
#' @param label character.
#' The built-in `data` label or a directory label declared under `directories`.
#' For other labels, the active configuration supplies the `path`.
#' @param ... Specifies sub-directory of directory returned.
#' Passed to `file.path`.
#' @param create logical.
#' If \code{TRUE}, then the directory
#' is created if it does not exist and
#' it is ignored (or not) from \code{.gitignore}
#' and \code{.Rbuildignore} as specified
#' in \code{_projr.yml}.
#' Default is \code{TRUE}.
#' @param format character.
#' One of \code{"auto"}, \code{"relative"} or \code{"absolute"}.
#' If \code{"auto"}, then the format of the path returned
#' is inherited from the format of the path specified in \code{_projr.yml}.
#' If \code{"relative"}, then the path returned is relative to the current working directory.
#' If \code{"absolute"}, then the path returned is absolute.
#' @param staged logical.
#' When `TRUE` (the default), stage outputs, documentation and package data under
#' [projr_path_get_staging_dir()] for the current build version. When `FALSE`, return
#' their configured final paths. Both settings use the resolved source directory
#' for direct inputs in a development build and leave that directory untouched.
#' Other input and cache directories use their configured paths.
#' @return Character.
#' Path to directory requested.
#' @examples
#' # A minimal project in the temporary directory
#' dir <- file.path(tempdir(), "projr-example-dir")
#' dir.create(dir)
#' old_wd <- setwd(dir)
#' writeLines(
#'   c("directories:", "  raw-data:", "    path: _raw_data"),
#'   "_projr.yml"
#' )
#'
#' projr_path_get_dir("raw-data")
#' dir.exists("_raw_data")
#'
#' setwd(old_wd)
#' unlink(dir, recursive = TRUE)
#' @rdname projr_path_get_dir
#' @export
projr_path_get_dir <- function(
  label,
  ...,
  create = TRUE,
  format = c("auto", "relative", "absolute"),
  staged = TRUE
) {
  .assert_unnamed_paths(...)
  format <- match.arg(format)

  .assert_flag(create, TRUE)
  .assert_flag(staged, TRUE)
  .assert_string(label, TRUE)
  config <- .config_current()
  restore_config <- .config_scope(config)
  on.exit(restore_config(), add = TRUE)

  # Get the raw path (inheriting the format from config)
  path_raw <- .dir_get(label = label, ..., staged = staged)

  # Determine the inherited format from the YAML
  is_yaml_abs <- all(fs::is_absolute_path(path_raw))
  direct <- .config_direct_inputs(config)[label]
  path_raw <- if (is.na(direct)) {
    .dir_get_create(path_raw, create)
  } else {
    # The source path is a read-only input for projr.
    .path_get_full(direct, ...)
  }
  path_abs <- .path_resolve_root(path_raw)

  if (format == "absolute" || (format == "auto" && is_yaml_abs)) {
    return(path_abs)
  }
  .path_force_rel(path_abs, normalizePath(".", winslash = "/"))
}

.dir_require_writable_labels <- function(labels, action = "write to") {
  direct <- intersect(labels, names(.config_direct_inputs()))
  if (length(direct)) {
    stop(
      "Cannot ",
      action,
      " ",
      paste(direct, collapse = ", "),
      ". Direct inputs are read-only during the build.",
      call. = FALSE
    )
  }
  invisible(TRUE)
}

#' @title Return path
#'
#' @description Returns path to \code{projr} profile-specific directory.
#' Differs from [projr_path_get_dir()] in that it does not assume
#' that the path is to a directory.
#'
#' Will create the parent directory of the specified
#' path if it does not exist, and ignore it
#' if requested by `_projr.yml`.
#'
#' @param label character.
#' The built-in `data` label or a directory label declared in the active configuration.
#' @param ... Specifies sub-path of directory returned.
#' @param create logical.
#' If \code{TRUE}, then the parent directory
#' is created if it does not exist and
#' it is ignored (or not) from \code{.gitignore}
#' and \code{.Rbuildignore} as specified
#' in \code{_projr.yml}.
#' Default is \code{TRUE}.
#' @inheritParams projr_path_get_dir
#'
#' @return Character.
#' Path to directory requested.
#'
#' @examples
#' # A minimal project in the temporary directory
#' dir <- file.path(tempdir(), "projr-example-path")
#' dir.create(dir)
#' old_wd <- setwd(dir)
#' writeLines(
#'   c("directories:", "  output:", "    path: _output"),
#'   "_projr.yml"
#' )
#'
#' # Staging path during a build
#' projr_path_get("output", "table.csv")
#' # Final path
#' projr_path_get("output", "table.csv", staged = FALSE)
#'
#' setwd(old_wd)
#' unlink(dir, recursive = TRUE)
#' @rdname projr_path_get
#' @export
projr_path_get <- function(
  label,
  ...,
  create = TRUE,
  format = c("auto", "relative", "absolute"),
  staged = TRUE
) {
  .assert_unnamed_paths(...)
  args_dotted <- list(...)

  if (length(args_dotted) == 0) {
    path_dir <- projr_path_get_dir(
      label = label,
      create = create,
      format = format,
      staged = staged
    )
    return(path_dir)
  }
  path_dir <- do.call(
    projr_path_get_dir,
    c(
      list(label = label),
      args_dotted[-length(args_dotted)],
      list(create = create, format = format, staged = staged)
    )
  )
  file.path(path_dir, args_dotted[length(args_dotted)]) |>
    fs::path_norm() |>
    as.character()
}

.assert_unnamed_paths <- function(...) {
  if (any(nzchar(...names()))) {
    stop("Path components must be unnamed.", call. = FALSE)
  }
}

.dir_check_label <- function(label, profile) {
  .assert_string(label, TRUE)
  .dir_check_label_found(label, profile)
}

.dir_check_label_found <- function(label, profile) {
  missing <- setdiff(label, names(.yml_dir_get(profile)))
  if (length(missing)) {
    stop(
      "label '",
      paste(missing, collapse = "', '"),
      "' not found in _projr.yml",
      call. = FALSE
    )
  }
  invisible(TRUE)
}

.dir_check_label_strip <- function(label) {
  label_strip <- .dir_label_strip(label)
  label_valid <- grepl("^docs|^raw|^cache|^output|^scripts", label_strip) ||
    label %in% c("project", "data", "code")
  if (!label_valid) {
    stop(
      paste0("label '", label, "' not valid.\n"),
      "Use 'project', 'code', 'data' or a label beginning with 'docs', 'raw', 'cache', 'output' or 'scripts'\n",
      "However, it can:\n",
      " - be capitalised any which way, e.g. RAW-DATA or rAw-dAtA)\n",
      " - have any suffix, e.g. 'raw-data-foo' or 'raw-data-foo-bar'\n",
      " - use a hyphen, underscore or neither, e.g. 'raw', 'raw-data' or rawdata\n",
      call. = FALSE
    )
  }
  invisible(TRUE)
}

.dir_label_strip <- function(x) {
  gsub("_", "", gsub("-", "", x)) |>
    tolower()
}


.dir_get_create <- function(path, create) {
  if (create) {
    # Resolve to absolute just for creation to prevent Quarto working-directory bugs
    # This safely relies on the .dir_create(path_dir) function located in path.R
    .dir_create(.path_resolve_root(path))
  }
  invisible(path)
}

# Renamed from .dir_create to avoid shadowing the system path creator in path.R
.dir_create_by_label <- function(label, ..., staged = TRUE) {
  # create directories by their projr labels
  for (x in label) {
    projr_path_get_dir(
      label = x,
      ...,
      create = TRUE,
      staged = staged
    )
  }
  invisible(TRUE)
}
