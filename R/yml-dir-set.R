# Directory path setting functions
# ==============================================================================

#' @rdname yml-dir-path
#' @title Set directory path
#'
#' @description
#' `projr_yml_dir_path_set` sets the path for a directory label in the project.
#'
#' `projr_yml_dir_path_rm` removes the custom path setting for a directory,
#' allowing an inherited path to take effect. An empty directory entry is removed.
#'
#' @param label character.
#' Directory label to configure (e.g., "output", "raw-data", "cache").
#' Must be a valid directory label.
#' @param path character.
#' Path to the directory.
#' @param profile character.
#' Profile to modify.
#' If `"default"` (the default), modifies the default profile (`_projr.yml`).
#' If another character vector, modifies `_projr-<profile>.yml`.
#'
#' @return Invisibly returns `TRUE` after updating the configuration file.
#' @export
#' @examples
#' # A minimal project in the temporary directory
#' dir <- file.path(tempdir(), "projr-example-dir-path")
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
#' projr_yml_dir_path_set("output", "results")
#' projr_yml_get()$directories$output
#' projr_yml_dir_path_rm("output")
#' setwd(old_wd)
#' unlink(dir, recursive = TRUE)
projr_yml_dir_path_set <- function(label, path, profile = "default") {
  .assert_string(label, TRUE)
  .dir_check_label_strip(label)
  .yml_dir_check_not_project(label)
  .assert_string(path, TRUE)
  .assert_string(profile)

  # Use existing internal function to set path
  .yml_dir_set_path(path, label, profile)

  invisible(TRUE)
}

#' @rdname yml-dir-path
#' @export
projr_yml_dir_path_rm <- function(label, profile = "default") {
  .assert_string(label, TRUE)
  .assert_string(profile)

  yml <- .yml_get(profile)
  directory <- yml[["directories"]][[label]]
  if (is.list(directory)) {
    directory[["path"]] <- NULL
  }
  yml[["directories"]][[label]] <- if (
    length(directory) && is.list(directory)
  ) {
    directory
  }
  .yml_set(yml, profile)
  invisible(TRUE)
}
