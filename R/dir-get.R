# Helper functions - getting paths
# ===========================================================================

.dir_get <- function(label, ..., safe) {
  .dir_get_label(label, safe) |> .path_get_full(...)
}

.dir_get_tmp_random <- function(...) {
  file.path(tempdir(), "projr", signif(stats::rnorm(1))) |>
    .path_get_full(...)
}

.dir_get_label <- function(label, safe) {
  path <- .dir_get_label_unsafe(label)
  if (safe) {
    path <- .dir_get_label_safe(label, path)
  }
  .dir_get_label_check_not_root(path, label)
}

.dir_get_label_check_not_root <- function(path, label) {
  if (label %in% c("code", "project", "docs")) {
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

.dir_get_label_safe <- function(
  label,
  configured = .dir_get_label_unsafe(label)
) {
  if (!.dir_get_label_safe_check_unsafe(label)) {
    return(configured)
  }

  .dir_get_label_safe_path(label, configured)
}

.dir_get_label_safe_check_unsafe <- function(label) {
  .yml_dir_label_class_detect_output(label) |
    .yml_dir_label_class_detect_docs(label) |
    .yml_dir_label_class_detect_data(label)
}

.dir_get_label_safe_path <- function(
  label,
  configured = .yml_dir_get_path(label, NULL)
) {
  .dir_get_cache_auto_version(profile = NULL) |>
    file.path(
      .dir_get_label_safe_path_get_label(label, configured)
    )
}

.dir_get_label_safe_path_get_label <- function(
  label,
  configured = .yml_dir_get_path(label, NULL)
) {
  if (label != "docs") {
    .assert_directory_labels(label)
    return(label)
  }
  docs <- .path_resolve_root(configured)
  root <- .path_get()
  if (fs::path_has_parent(docs, root) && docs != root) {
    return(as.character(fs::path_rel(docs, root)))
  }
  "docs"
}

.dir_get_label_unsafe <- function(label) {
  .yml_dir_get_path(label, NULL)
}

.dir_set_docs_safe <- function(path, label) {
  if (!.dir_set_docs_safe_check(label)) {
    return(invisible(FALSE))
  }
  switch(
    .engine_get_auto(),
    "quarto_project" = .dir_set_docs_quarto_project(path),
    "bookdown" = .dir_set_docs_bookdown(path)
  )
  invisible(TRUE)
}

.dir_set_docs_safe_check <- function(label) {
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

.dir_get_cache_auto_version <- function(..., create = FALSE, profile) {
  .dir_get_build_root(profile) |>
    .version_append() |>
    .path_get_full(...) |>
    .dir_get_create(create)
}

.path_get_cache_auto_version <- function(..., create = FALSE, profile) {
  path_dir <- .dir_get_build_root(profile) |>
    .version_append() |>
    .path_get_full(...)
  .dir_get_create(dirname(path_dir), create)
  path_dir
}

#' @title Get the `projr` build folder
#' @rdname projr_path_get_cache_build
#'
#' @description Get the folder where `projr` stages a build.
#' It is `.projr/v<version>/` (`.projr/dev/` before the project has a
#' version), or `<cache>/projr/v<version>/` for the cache directory that sets
#' `projr: true` in `_projr.yml`.
#' For development builds, this is the final
#' directory for `output` and `docs` items.
#' For production builds, this is the staging
#' directory. After the documents are rendered, they are copied
#' to their final directories.
#'
#' `projr_path_get_cache_build()` assumes the path is to a file,
#' whereas `projr_path_get_cache_build_dir()` assumes the path
#' is to a directory.
#' This distinctiion is only relevant when `create = TRUE`, as it
#' determines what directory is attempted to be created.
#'
#' @param ... comma-separated strings specified initially the
#' label (e.g. `"docs"` or `"output"`) as well as, optionally, sub-directories
#' (e.g. `"img"`). For example, `projr_path_get_cache_build_dir("docs", "img")`
#' returns the path to the `img` directory in the `docs` sub-directory
#' of the build folder.
#' @param create logical.
#' If \code{TRUE}, then the directory
#' is created if it does not exist.
#' @param profile character.
#' The name of the `projr` profile to use.
#' Default is \code{NULL}, which uses the current `projr` profile.
#' @return character.
#' Path to the cache (sub-)directory for `projr` builds.
#' @seealso [projr_path_get()], [projr_path_get_dir()]
#' @export
projr_path_get_cache_build_dir <- function(
  ...,
  create = FALSE,
  profile = NULL
) {
  .cache_path_for_caller(.dir_get_cache_auto_version(
    ...,
    create = create,
    profile = profile
  ))
}

#' @rdname projr_path_get_cache_build
#' @export
#' @examples
#' # A minimal project in the temporary directory
#' dir <- file.path(tempdir(), "projr-example-cache-build")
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
#' projr_path_get_cache_build("output", "table.csv")
#' projr_path_get_cache_build_dir("output")
#' setwd(old_wd)
#' unlink(dir, recursive = TRUE)
projr_path_get_cache_build <- function(..., create = FALSE, profile = NULL) {
  .cache_path_for_caller(.path_get_cache_auto_version(
    ...,
    create = create,
    profile = profile
  ))
}

.cache_path_for_caller <- function(path) {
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
  path <- .yml_dir_path_value(directories[[selected[[1L]]]])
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
  path <- .yml_dir_path_value(directories[[cache[[1L]]]])
  .assert_string(path, TRUE, nm = paste0("directories.", cache[[1L]], ".path"))
  .template_expand(path)
}
