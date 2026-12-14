#' @title Set environment variables from files
#'
#' @description
#' Activate environment variables by reading default values from a set of files.
#' If `file` is `NULL`,
#' all existing files are used in order of decreasing priority:
#' first `_environment.local` (machine-specific overrides),
#' then any `_environment-<profile>` files (profile-specific),
#' and finally `_environment` (global defaults).
#'
#' The profiles activated are those set in the `QUARTO_PROFILE`
#' and the `PROJR_PROFILE` environment variables, with
#' `QUARTO_PROFILE` priorities.
#' When a variable is unset, projr uses the active configuration.
#' Named projr profiles can supply `profile.quarto`.
#' The `QUARTO_PROFILE` variable can specify multiple profiles,
#' separated by commas.
#' The `PROJR_PROFILE` variable can also specify multiple profiles,
#' separated by either commas or semi-colons.
#' In both cases, the earlier profile takes precedence, e.g.
#' `QUARTO_PROFILE=test,basic` will activate the `test` profile first.
#'
#' @param file character vector.
#'   Paths to files with environment variables to activate.
#'   If provided, only these files will be read; otherwise the default set
#'   (`_environment.local`, `_environment-<profile>`, `_environment`) is used.
#'
#' @return Invisibly returns `TRUE` if any files were successfully activated,
#'   or `FALSE` if none existed.
#'
#' @export
#' @examples
#' # A minimal project in the temporary directory
#' dir <- file.path(tempdir(), "projr-example-env")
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
#' writeLines("EXAMPLE_SETTING=on", "_environment.local")
#'
#' # Activate only the local overrides
#' projr_env_set("_environment.local")
#' Sys.getenv("EXAMPLE_SETTING")
#'
#' Sys.unsetenv("EXAMPLE_SETTING")
#' setwd(old_wd)
#' unlink(dir, recursive = TRUE)
projr_env_set <- function(file = NULL) {
  .env_set(file)
}

.env_set <- function(
  file = NULL,
  previous = NULL,
  ignore = TRUE,
  quarto = NULL
) {
  .assert_chr_min(file)
  if (length(file)) {
    .assert_chr(file)
  }
  if (!is.null(file)) {
    for (x in file) {
      .env_file_activate_ind(file = x, previous, ignore)
    }
    return(invisible(TRUE))
  }
  .env_file_activate_ind("_environment.local", previous, ignore)
  env_profile_vec <- .env_profile_get(quarto)
  for (i in seq_along(env_profile_vec)) {
    .env_file_activate_ind(
      paste0("_environment-", env_profile_vec[[i]]),
      previous,
      ignore
    )
  }
  .env_file_activate_ind("_environment", previous, ignore)
  invisible(TRUE)
}

.env_profile_get <- function(quarto = NULL) {
  quarto_profile_vec <- quarto %||% .env_profile_get_quarto()
  profile_vec <- .env_profile_get_projr()
  profiles <- c(quarto_profile_vec, profile_vec)
  if (any(grepl("[/\\\\]|[[:cntrl:]]", profiles))) {
    stop(
      "Environment profile names must be single filename components.",
      call. = FALSE
    )
  }
  profiles |>
    setdiff("required") |>
    unique()
}

.env_profile_get_quarto <- function() {
  quarto_profile <- Sys.getenv("QUARTO_PROFILE")
  if (!nzchar(quarto_profile)) {
    return(.profile_config("quarto")$profile)
  }
  quarto_profile_vec <- strsplit(quarto_profile, ",")[[1]]
  vapply(quarto_profile_vec, trimws, character(1)) |> stats::setNames(NULL)
}

.env_profile_get_projr <- function() {
  .profile_get_var()
}

.build_env_check <- function(output_run) {
  if (!output_run) {
    return(invisible(FALSE))
  }
  .build_env_file_required_check()
  invisible(TRUE)
}

.env_file_activate_ind <- function(file, previous = NULL, ignore = TRUE) {
  path_env <- .path_get(file)
  if (!file.exists(path_env)) {
    return(invisible(FALSE))
  }
  if (ignore) {
    .env_file_activate_ind_ignore(file)
  }
  fn_vec_local <- readLines(path_env, warn = FALSE)
  for (i in seq_along(fn_vec_local)) {
    .env_var_set_line(fn_vec_local[[i]], previous)
  }
}

.env_file_activate_ind_ignore <- function(file) {
  if (!fs::path_has_parent(file, .path_get())) {
    return(invisible(FALSE))
  }
  if (file == "_environment.local") {
    projr_ignore_file(file)
    return(invisible(TRUE))
  }
  invisible(FALSE)
}

.env_var_set_line <- function(line, previous = NULL) {
  # handle comments
  line <- sub("^#.*$", "", line)
  line <- sub("\\s+#.*$", "", line)
  env_var_nm <- .env_var_nm_get(line)
  env_var_val <- .env_var_val_get(line)
  specification_correct <- nzchar(env_var_nm) && nzchar(env_var_val)
  # Approval locations and destinations for API credentials belong to the user.
  # Environment variable names are case-insensitive on Windows.
  key <- if (.Platform$OS.type == "windows") toupper(env_var_nm) else env_var_nm
  # Do not let an unapproved checkout configure subprocesses such as Git
  # during local inspection. Only apply inputs to the planning decisions.
  if (
    isTRUE(attr(previous, "preview")) &&
      !(key %in%
        c(
          "AWS_SHARED_CREDENTIALS_FILE",
          "PROJR_AUTO_INSTALL",
          "PROJR_CLEAR_OUTPUT",
          "PROJR_PROFILE",
          "PROJR_PYTHON",
          "RENV_PROFILE",
          "QUARTO_PROFILE",
          "QUARTO_PATH",
          "PROJR_UV",
          "ZENODO_TOKEN"
        ) ||
        startsWith(key, "ZENODO_TOKEN_") ||
        startsWith(key, "RENV_PATHS_"))
  ) {
    return(invisible(FALSE))
  }
  if (
    startsWith(key, "PROJR_BUILD_") ||
      key %in%
        c(
          "R_USER_CONFIG_DIR",
          "XDG_CONFIG_HOME",
          "PROJR_RUN_CONFIG",
          "PROJR_MAX_DOWNLOAD_SIZE",
          "PROJR_UV_VERSION",
          "GITHUB_API_URL",
          "PROJR_ZENODO_API",
          "HF_ENDPOINT"
        )
  ) {
    return(invisible(FALSE))
  }
  unspecified <- !nzchar(Sys.getenv(env_var_nm))
  if (!specification_correct || !unspecified) {
    return(invisible(FALSE))
  }
  if (!is.null(previous)) {
    previous[[env_var_nm]] <- Sys.getenv(env_var_nm, unset = NA_character_)
  }
  .env_var_set(nm = env_var_nm, val = env_var_val)
  invisible(TRUE)
}

.build_env_file_required_check <- function() {
  path_required <- .path_get("_environment.required")
  if (!file.exists(path_required)) {
    return(invisible(FALSE))
  }
  fn_vec_required <- readLines(path_required, warn = FALSE)
  for (i in seq_along(fn_vec_required)) {
    .build_env_var_required_check(fn_vec_required[[i]])
  }
}

.build_env_var_required_check <- function(line) {
  env_var_nm <- .env_var_nm_get(line)
  unspecified <- !nzchar(Sys.getenv(env_var_nm))
  if (unspecified) {
    warning(paste0(
      "Environment variable `",
      env_var_nm,
      "` unset but in _environment.required"
    ))
  }
  invisible(TRUE)
}

# Keep each build's cleanup private, including when a nested build starts or
# activation fails after loading the first file.
.build_env_start <- function(
  file = NULL,
  ignore = TRUE,
  quarto = .env_profile_get_quarto(),
  preview = FALSE
) {
  previous <- new.env(parent = emptyenv())
  attr(previous, "preview") <- preview
  restore <- function() {
    values <- as.list(previous, all.names = TRUE)
    if (length(values)) {
      .set_envvar(unlist(values, use.names = TRUE))
    }
    invisible(NULL)
  }
  complete <- FALSE
  on.exit(if (!complete) restore())
  # Resolve the profile after _environment.local, before profile-specific
  # files can themselves set QUARTO_PROFILE. Keep the final value separately.
  .env_set(file, previous, ignore, quarto)
  if (is.null(file)) {
    attr(restore, "quarto") <- list(
      profiles = quarto,
      variable = Sys.getenv("QUARTO_PROFILE")
    )
  }
  complete <- TRUE
  restore
}
