# Helper functions - getting paths
# ===========================================================================

.dir_get <- function(label, ..., staged) {
  .dir_get_label(label, staged) |> .path_get_full(...)
}

.dir_get_tmp_random <- function(...) {
  file.path(tempdir(), "projr", signif(stats::rnorm(1))) |>
    .path_get_full(...)
}

.dir_get_label <- function(label, staged) {
  path <- .dir_get_label_final(label)
  if (staged) {
    path <- .dir_get_label_staged(label, path)
  }
  .dir_get_label_check_not_root(path, label)
}

.dir_get_label_check_not_root <- function(path, label) {
  if (label %in% c("code", "project")) {
    return(path)
  }
  absolute <- fs::path_norm(.path_resolve_root(path))
  if (
    dir.exists(absolute) &&
      normalizePath(absolute, winslash = "/") == .path_get()
  ) {
    stop(
      paste0(
        "The path for label ",
        label,
        " is the root directory of the project."
      ),
      call. = FALSE
    )
  }
  path
}

.dir_get_label_staged <- function(
  label,
  configured = .dir_get_label_final(label)
) {
  if (!.dir_label_is_staged(label)) {
    return(configured)
  }

  .dir_get_label_staged_path(label)
}

.dir_label_is_staged <- function(label) {
  .yml_dir_label_class_detect_output(label) |
    .yml_dir_label_class_detect_docs(label) |
    .yml_dir_label_class_detect_data(label)
}

.dir_get_label_staged_path <- function(label) {
  .assert_directory_labels(label)
  .dir_get_staging(label, profile = NULL)
}

.dir_get_label_final <- function(label) {
  .yml_dir_get_path(label, NULL)
}

.dir_set_docs_staged <- function(path, label) {
  if (!.dir_set_docs_staged_check(label)) {
    return(invisible(FALSE))
  }
  switch(
    .engine_get_auto(),
    "quarto_project" = .dir_set_docs_quarto_project(path),
    "bookdown" = .dir_set_docs_bookdown(path)
  )
  invisible(TRUE)
}

.dir_set_docs_staged_check <- function(label) {
  .dir_label_strip(label) |>
    (\(x) grepl("^docs$", x))()
}


# quarto
.dir_set_docs_quarto_project <- function(path) {
  .yml_quarto_set_output_dir(path)
  return(invisible(TRUE))
}

# bookdown
.dir_set_docs_bookdown <- function(path) {
  .yml_bd_set_output_dir(path)
}

# get cache directory to save to
.path_get_cache_auto_dir <- function(..., create = FALSE, profile) {
  .dir_get_cache_auto_path(profile) |>
    .path_get_full(...) |>
    .dir_get_create(create)
}

.path_get_cache_auto <- function(..., create = FALSE, profile) {
  path_dir <- .dir_get_cache_auto_path(profile) |>
    .path_get_full(...)
  .dir_get_create(dirname(path_dir), create)
  path_dir
}

.dir_get_staging <- function(..., create = FALSE, profile) {
  .dir_get_build_root(profile) |>
    .version_append() |>
    .path_get_full(...) |>
    .dir_get_create(create)
}

.path_get_staging <- function(..., create = FALSE, profile) {
  path_dir <- .dir_get_build_root(profile) |>
    .version_append() |>
    .path_get_full(...)
  .dir_get_create(dirname(path_dir), create)
  path_dir
}

#' @title Get the `projr` build folder
#' @rdname projr_path_get_staging
#'
#' @description Get the folder where `projr` stages a build.
#' It is `.projr/v<version>/`, or `<cache>/projr/v<version>/` for the cache
#' directory that sets `projr: true` in `_projr.yml`.
#' For development builds, this is the final
#' directory for `output` and `docs` items.
#' For production builds, this is the staging
#' directory. After the documents are rendered, they are copied
#' to their final directories.
#'
#' `projr_path_get_staging()` assumes the path is to a file,
#' whereas `projr_path_get_staging_dir()` assumes the path
#' is to a directory.
#' This distinction is only relevant when `create = TRUE`, as it
#' determines what directory is attempted to be created.
#'
#' @param ... comma-separated strings specified initially the
#' label (e.g. `"docs"` or `"output"`) as well as, optionally, sub-directories
#' (e.g. `"img"`). For example, `projr_path_get_staging_dir("docs", "img")`
#' returns the path to the `img` directory in the `docs` sub-directory
#' of the build folder.
#' @param create logical.
#' If \code{TRUE}, then the directory
#' is created if it does not exist.
#' @param profile character.
#' The name of the `projr` profile to use.
#' Default is \code{NULL}, which uses the current `projr` profile.
#' @return character.
#' Path to the requested staged file or directory.
#' @seealso [projr_path_get()], [projr_path_get_dir()]
#' @export
projr_path_get_staging_dir <- function(
  ...,
  create = FALSE,
  profile = NULL
) {
  .assert_unnamed_paths(...)
  .assert_flag(create, TRUE)
  .staging_path_for_caller(.dir_get_staging(
    ...,
    create = create,
    profile = profile
  ))
}

#' @rdname projr_path_get_staging
#' @export
#' @examples
#' # A minimal project in the temporary directory
#' dir <- file.path(tempdir(), "projr-example-staging")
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
#' # Where a build stages output before moving it to _output
#' projr_path_get_staging("output", "table.csv")
#' projr_path_get_staging_dir("output")
#' setwd(old_wd)
#' unlink(dir, recursive = TRUE)
projr_path_get_staging <- function(..., create = FALSE, profile = NULL) {
  .assert_unnamed_paths(...)
  .assert_flag(create, TRUE)
  .staging_path_for_caller(.path_get_staging(
    ...,
    create = create,
    profile = profile
  ))
}

.staging_path_for_caller <- function(path) {
  if (fs::is_absolute_path(path)) {
    return(path)
  }
  .path_force_rel(.path_resolve_root(path), normalizePath(".", winslash = "/"))
}


# Versioned build folders (`v<version>/`) live directly under `.projr/`, or
# under `<cache>/projr/` for the cache directory that sets `projr: true`.
.dir_get_build_root <- function(profile) {
  directories <- .yml_get_null(profile)[["directories"]]
  selected <- names(Filter(
    function(x) is.list(x) && isTRUE(x[["projr"]]),
    directories
  ))
  if (!length(selected)) {
    return(".projr")
  }
  path <- directories[[selected[[1L]]]][["path"]]
  .assert_string(
    path,
    TRUE,
    nm = paste0("directories.", selected[[1L]], ".path")
  )
  file.path(.template_expand(path), "projr")
}

# Only build folders (`v<version>`, or `dev` before a version exists) are ever
# removed from the build root, which can be `.projr/` itself.
.dir_build_version_dirs <- function(dirs) {
  dirs[grepl("^(v[0-9]+([.-][0-9]+)*|dev)$", basename(dirs))]
}

.dir_get_cache_auto_path <- function(profile) {
  directories <- .yml_get_null(profile)[["directories"]]
  labels <- names(directories)
  cache <- labels[startsWith(.dir_label_strip(labels), "cache")]
  if (!length(cache)) {
    stop(
      "No cache directory specified, but required for projr builds.",
      call. = FALSE
    )
  }
  path <- directories[[cache[[1L]]]][["path"]]
  .assert_string(path, TRUE, nm = paste0("directories.", cache[[1L]], ".path"))
  .template_expand(path)
}
