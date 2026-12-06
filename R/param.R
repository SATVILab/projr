#' @title Get project parameters
#'
#' @description
#' Get project parameters from `param` key
#' in `projr` configuration.
#'
#' @param ... character.
#' Sequential names to specify path in list.
#' For example, `projr_param_get("a", "b")`
#' returns the value of `projr$param$a$b`.
#' @param profile character.
#' If `NULL`, then the active profile is used.
#' Default is `NULL`.
#' @return The requested parameter value, a list of all parameters when `...`
#'   is empty, or `NULL` if not found.
#' @export
#' @examples
#' # A minimal project in the temporary directory
#' dir <- file.path(tempdir(), "projr-example-par-get")
#' dir.create(dir)
#' old_wd <- setwd(dir)
#' writeLines(
#'   c(
#'     "directories:",
#'     "  output:",
#'     "    path: _output",
#'     "parameters:",
#'     "  alpha: 0.05",
#'     "  groups:",
#'     "    treated: 10"
#'   ),
#'   "_projr.yml"
#' )
#'
#' projr_par_get()
#' projr_par_get("alpha")
#' projr_par_get("groups", "treated")
#' setwd(old_wd)
#' unlink(dir, recursive = TRUE)
projr_par_get <- function(..., profile = NULL) {
  yml_projr_param <- .par_get_list(profile)
  if (is.null(yml_projr_param)) {
    return(NULL)
  }
  par_vec <- list(...) |> unlist()
  if (length(par_vec) == 0) {
    return(yml_projr_param)
  }
  .par_get_option(yml_projr_param, par_vec)
}

.par_get_list <- function(profile) {
  yml_projr <- .yml_get(profile)
  par_vec_in <- which(par_nm_vec %in% names(yml_projr))
  if (length(par_vec_in) > 1) {
    stop(paste0(
      "Multiple `parameters` keys found in `projr` configuration: ",
      paste0(par_nm_vec[par_vec_in], collapse = ", ")
    ))
  }
  if (length(par_vec_in) == 0) {
    return(NULL)
  }
  yml_projr[[par_nm_vec[par_vec_in]]]
}

.par_get_option <- function(par_list, par_vec) {
  .assert_chr_min(par_vec, TRUE)
  tryCatch(par_list[[par_vec]], error = function(e) NULL)
}

#' @rdname projr_par_get
#' @export
projr_param_get <- projr_par_get

#' @title Add the `parameters` key
#'
#' @description
#' Add the `parameters` key to the `projr` configuration.
#'
#' @param profile character.
#' If `NULL`, then the default profile is used.
#' Default is `"default"`.
#' @return Invisibly returns `TRUE` if the `parameters` key was added, or
#'   `FALSE` if it already existed.
#' @export
#' @examples
#' # A minimal project in the temporary directory
#' dir <- file.path(tempdir(), "projr-example-par-add")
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
#' projr_yml_par_add()
#' projr_yml_get()$parameters
#' setwd(old_wd)
#' unlink(dir, recursive = TRUE)
projr_yml_par_add <- function(profile = "default") {
  profile <- if (is.null(profile)) "default" else profile
  .assert_string(profile, TRUE)
  .yml_par_add_empty(profile)
}

.yml_par_add_empty <- function(profile) {
  yml_projr <- .yml_get(profile)
  if (!.yml_par_add_empty_check(yml_projr)) {
    return(invisible(FALSE))
  }
  yml_projr[["parameters"]] <- list()
  .yml_order(yml_projr) |>
    .yml_set(profile)
  invisible(TRUE)
}
.yml_par_add_empty_check <- function(yml) {
  !any(par_nm_vec %in% names(yml))
}
