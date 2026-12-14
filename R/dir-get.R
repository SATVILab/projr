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
  dir <- .dir_get_staging(profile = NULL)
  .path_check_no_links(.path_resolve_root(dir), label)
  file.path(dir, label)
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
  .staging_version(profile) |>
    .path_get_full(...) |>
    .dir_get_create(create)
}

.path_get_staging <- function(..., create = FALSE, profile) {
  path_dir <- .staging_version(profile) |>
    .path_get_full(...)
  .dir_get_create(dirname(path_dir), create)
  path_dir
}

#' @title Get the staging path for the current build
#' @rdname projr_path_get_staging
#'
#' @description
#' Development builds leave outputs and documents in staging. Production
#' builds move them to their final directories before publication.
#'
#' Without Git or on `main`, staging uses `.projr/staging/v<version>/`.
#' Other branches use `.projr/staging/<branch>/v<version>/`.
#' A cache label with `projr: true` moves staging under that cache, to
#' `.projr/staging/<branch>-<checkout-id>/v<version>/`. The identifier comes
#' from the canonical project path. Outside Git the project name stands
#' in for the branch. Branch names use the same encoding as `@branch`.
#'
#' @param ... Unnamed path components below the version folder. For example,
#'   `projr_path_get_staging_dir("docs", "img")` locates the `img` directory
#'   inside the staged `docs` directory.
#' @param create logical. If `TRUE`, create the directory for
#'   `projr_path_get_staging_dir()` or just its parent for
#'   `projr_path_get_staging()`.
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


.staging_subtree <- ".projr/staging"

.dir_get_build_root <- function(profile) {
  directories <- .yml_get_null(profile)[["directories"]]
  selected <- names(Filter(
    function(x) is.list(x) && isTRUE(x[["projr"]]),
    directories
  ))
  if (!length(selected)) {
    return(.staging_subtree)
  }
  path <- directories[[selected[[1L]]]][["path"]]
  .assert_string(
    path,
    TRUE,
    nm = paste0("directories.", selected[[1L]], ".path")
  )
  file.path(.template_expand(path), .staging_subtree)
}

.staging_version <- function(profile) {
  root <- .dir_get_build_root(profile)
  head <- .template_head()
  branch <- if (nzchar(head)) .template_branch(head)
  if (root != .staging_subtree) {
    checkout <- enc2utf8(as.character(fs::path_real(.path_get())))
    id <- digest::digest(checkout, algo = "sha256", serialize = FALSE)
    branch <- branch %||% .path_encode_component(basename(checkout))
    branch <- paste0(branch, "-", substr(id, 1L, 16L))
  } else if (identical(branch, "main")) {
    branch <- NULL
  }
  # A branch called dev or v1 must survive cleanup on main.
  if (length(branch) && length(.dir_build_version_dirs(branch))) {
    branch <- paste0("__branch-", branch)
  }
  if (length(branch) && nchar(branch) > 96L) {
    hash <- digest::digest(branch, algo = "sha256", serialize = FALSE)
    branch <- paste0(substr(branch, 1L, 64L), "__", substr(hash, 1L, 16L))
  }
  dir <- basename(root)
  if (length(branch)) {
    dir <- file.path(dir, branch)
  }
  version <- .version_append(dir)
  if (dirname(version) != dir || !length(.dir_build_version_dirs(version))) {
    stop("Invalid staging version: ", version, call. = FALSE)
  }
  parent <- dirname(root)
  .path_check_no_links(.path_resolve_root(parent), version)
  file.path(parent, version)
}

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
