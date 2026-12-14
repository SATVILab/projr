#' @title Add projr profile file
#'
#' @description
#' Creates a new `projr` profile that can override
#' settings in `_projr.yml`.
#' If the associated file does not exists, it
#' creates a blank file.
#' The file is ignored from the R build process and, if
#' it is the `local` profile, from Git as well.
#'
#' @param profile character.
#' Name of the profile.
#' If not supplied, then the profile is named `default`
#' (and the file `_projr.yml` is created).
#'
#' @return
#' Invisibly returns `TRUE` if the file was created,
#' and `FALSE` if the file already exists.
#'
#' @seealso [projr_profile_create_local()], [projr_profile_get()]
#' @export
#' @examples
#' # A minimal project in the temporary directory
#' dir <- file.path(tempdir(), "projr-example-profile-create")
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
#' projr_profile_create("test")
#' file.exists("_projr-test.yml")
#' projr_profile_delete("test")
#' setwd(old_wd)
#' unlink(dir, recursive = TRUE)
projr_profile_create <- function(profile) {
  # Validate that profile is provided
  if (missing(profile)) {
    stop("profile parameter is required", call. = FALSE)
  }

  .assert_len_1(profile)
  .assert_string(profile, required = TRUE)

  # Reject protected profile names
  if (profile %in% c("local", "default")) {
    stop(
      "Cannot create profile named '",
      profile,
      "' as it is reserved for internal use.",
      call. = FALSE
    )
  }

  # Validate profile name characters
  .profile_check(profile)

  # Create the profile file
  .profile_create(profile = profile, silent = TRUE)
}

#' @title Create a local `projr` profile
#'
#' @description Create a Git-ignored `_projr-local.yml` with commented examples
#' for directory and cache paths, R and Python executables and profile selection.
#' Creation stops if the file exists, Git tracks the path, or an ignore
#' exception would expose the local file.
#'
#' @details
#' The template leaves the active settings unchanged. Remove the leading
#' `# ` from the setting you want and its parent keys, keeping the indentation.
#' Edit the value for this machine. Local settings override named profiles
#' and the base configuration. See `vignette("config-reference", package = "projr")`
#' for all settings.
#' @return Invisibly returns `TRUE` if `_projr-local.yml` was created.
#' @export
#' @examples
#' # A minimal project in the temporary directory
#' dir <- file.path(tempdir(), "projr-example-profile-local")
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
#' before <- projr_yml_get()
#' projr_profile_create_local()
#' readLines("_projr-local.yml")
#' identical(before, projr_yml_get())
#' projr_profile_delete_local()
#' setwd(old_wd)
#' unlink(dir, recursive = TRUE)
projr_profile_create_local <- function() {
  .profile_create_local()
}

# Internal function to create a profile file
.profile_create <- function(profile, silent = TRUE) {
  # Validate input
  if (missing(profile)) {
    # Get profile from environment if not provided
    profile <- .profile_get_raw()
    if (!nzchar(profile)) {
      profile <- "default"
    }
  }

  .assert_flag(silent, TRUE)

  .assert_string(profile, required = TRUE)

  # Check if profile name is valid
  .profile_check(profile)

  # Create profile file
  path_file <- .yml_get_path(profile)

  # Add to rbuildignore
  projr_ignore_file_rbuild(as.character(fs::path_rel(path_file, .path_get())))

  # Check if file already exists
  if (file.exists(path_file)) {
    if (!silent) {
      .cli_info("projr profile {profile} already exists")
    }
    return(invisible(FALSE))
  }

  # Create the file
  file.create(.project_write_path(path_file))
  .config_state$live <- NULL

  if (!silent) {
    .cli_info("Added the following profile: {profile}")
  }

  invisible(TRUE)
}

# Internal function to create local profile with proper structure
.profile_create_local <- function() {
  path_file <- .yml_get_path("local")

  # Check if file already exists
  if (file.exists(path_file)) {
    stop("_projr-local.yml already exists", call. = FALSE)
  }

  config <- projr_yml_get()
  paths <- config[["directories"]]
  paths[["data"]] <- NULL
  if (!any(.yml_dir_label_class_detect_cache(names(paths)))) {
    paths[["cache"]] <- list(path = "_tmp")
  }
  settings <- config[["settings"]]
  examples <- list(
    directories = lapply(paths, function(x) list(path = x[["path"]])),
    settings = list(
      r = list(path = settings[["r"]][["path"]] %||% "/path/to/Rscript"),
      python = list(
        path = settings[["python"]][["path"]] %||% "/path/to/python"
      )
    ),
    profile = config[["profile"]] %||% "cluster"
  )
  lines <- strsplit(yaml::as.yaml(examples), "\\R", perl = TRUE)[[1L]]
  template <- c(
    "# Uncomment a setting and its parent keys, keeping the indentation.",
    "# Edit the value for this machine. Commented settings inherit shared values.",
    paste0("# ", lines)
  )

  .project_write_path(path_file)
  relative <- as.character(fs::path_rel(path_file, .path_get()))
  repo <- tryCatch(
    rprojroot::find_root(rprojroot::is_git_root, path = .path_get()),
    error = function(e) NULL
  )
  if (!is.null(repo)) {
    # Reject aliases of this reserved name even on a case-sensitive checkout.
    # The CLI works from the project. gert returns the entire repository index.
    cli <- .git_system_get() == "git"
    git_path <- if (cli) {
      relative
    } else {
      as.character(fs::path_rel(path_file, repo))
    }
    tracked <- .git_tracked_paths(
      if (cli) paste0(":(icase,literal)", relative) else git_path,
      cli = cli
    )
    conflict <- match(tolower(git_path), tolower(tracked))
    if (!is.na(conflict)) {
      stop(
        tracked[[conflict]],
        " is tracked by Git. Check the index before creating local settings.",
        call. = FALSE
      )
    }
  }
  projr_ignore_file(relative)
  if (
    !is.null(repo) &&
      !git_path %in% .git_check_ignored(git_path, cli = cli)$path
  ) {
    stop(
      relative,
      " is not ignored by Git. Check exceptions in .gitignore.",
      call. = FALSE
    )
  }

  con <- file(path_file, open = "wx", encoding = "UTF-8")
  # A concurrent replacement belongs to its writer, even on failure.
  identity <- function() {
    fs::file_info(path_file, follow = FALSE, fail = FALSE)[c(
      "device_id",
      "inode"
    )]
  }
  created <- identity()
  on.exit(if (identical(created, identity())) unlink(path_file, expand = FALSE))
  tryCatch(
    withCallingHandlers(
      writeLines(template, con),
      warning = function(w) stop(conditionMessage(w), call. = FALSE)
    ),
    finally = status <- close(con)
  )
  if (isTRUE(status != 0L)) {
    stop("Could not finish writing ", relative, call. = FALSE)
  }
  on.exit(NULL)
  .config_state$live <- NULL
  invisible(TRUE)
}

.profile_check <- function(x) {
  if (nzchar(gsub("\\w|-|_", "", x))) {
    stop(
      "If projr profile settings are kept in a file,
    then the profile can only use alphumeric characters,
    the underscore and the hyphen."
    )
  }
  invisible(TRUE)
}


#' @title Get active projr profile
#'
#' @description
#' Get active \code{projr} profile(s).
#'
#' @return
#' Character vector of length equal to number of active profiles.
#'
#' @details
#' Note that `local` and `default` are not returned, but are always active (if
#' they exist).
#' `local` corresponds to `_projr-local.yml` and `default` to `_projr.yml`.
#'
#' @examples
#' projr_profile_get()
#'
#' # Profiles are selected with an environment variable
#' old <- Sys.getenv("PROJR_PROFILE", unset = NA)
#' Sys.setenv(PROJR_PROFILE = "test")
#' projr_profile_get()
#' if (is.na(old)) Sys.unsetenv("PROJR_PROFILE") else Sys.setenv(PROJR_PROFILE = old)
#' @export
projr_profile_get <- function() {
  profile <- .profile_get_var()
  # Return "default" if no profile is set
  if (length(profile) == 0) {
    return("default")
  }
  profile
}

# Internal function to get the active profile name (including "default")
.profile_get <- function() {
  profile <- .profile_get_raw()
  if (!nzchar(profile)) {
    return("default")
  }
  profile
}

.profile_get_var <- function() {
  .profile_split(.profile_get_raw())
}

.profile_split <- function(profile) {
  if (!length(profile) || !nzchar(profile)) {
    return(character())
  }
  profile_vec <- strsplit(profile, ",|;")[[1]]
  vapply(profile_vec, trimws, character(1)) |>
    setdiff(c("default", "local", "")) |>
    stats::setNames(NULL)
}

.profile_get_raw <- function() {
  run <- .config_run()
  if (!is.null(run)) {
    return(paste(run$profiles, collapse = ","))
  }
  env_profile <- Sys.getenv("PROJR_PROFILE")
  projr_config <- .profile_config("projr")
  paste(.profile_resolve_projr(env_profile, projr_config), collapse = ",")
}

.profile_get_source <- function() {
  if (nzchar(Sys.getenv("PROJR_PROFILE"))) {
    return("PROJR_PROFILE")
  }
  .profile_config()$source
}

# Profiles named by the `profile` key, local file first. Read the raw files:
# the merged reader needs the resolved profiles.
.profile_config <- function(kind = "projr") {
  run <- .config_run()
  if (!is.null(run)) {
    return(run$profile_settings[[kind]])
  }
  root <- .path_project_root(required = FALSE)
  if (!length(root)) {
    return(list(
      profile = character(),
      always = character(),
      source = "default"
    ))
  }
  files <- c(default = "default", local = "local")
  paths <- vapply(files, .yml_get_path, character(1), root = root)
  settings <- lapply(files, .profile_config_read)
  .profile_config_resolve(settings, paths, root)[[kind]]
}

.profile_config_resolve <- function(settings, paths, root) {
  pick_projr <- function(field) {
    for (file in c("local", "default")) {
      val <- settings[[file]]$projr[[field]]
      if (!is.null(val)) {
        return(list(
          value = val,
          source = paste0("profile in ", fs::path_rel(paths[[file]], root))
        ))
      }
    }
    list(value = character(), source = NULL)
  }
  default <- pick_projr("default")
  always <- pick_projr("always")

  quarto <- list(profile = character(), source = "default")
  for (file in c("local", "default")) {
    val <- settings[[file]]$quarto
    if (!is.null(val)) {
      quarto <- list(
        profile = val,
        source = paste0("profile in ", fs::path_rel(paths[[file]], root))
      )
      break
    }
  }

  renv <- list(profile = character(), source = "default")
  for (file in c("local", "default")) {
    val <- settings[[file]]$renv
    if (!is.null(val)) {
      renv <- list(
        profile = val,
        source = paste0("profile in ", fs::path_rel(paths[[file]], root))
      )
      break
    }
  }

  list(
    projr = list(
      profile = default$value,
      always = always$value,
      source = default$source %||% always$source %||% "default"
    ),
    quarto = quarto,
    renv = renv
  )
}

.profile_renv_resolve <- function() {
  config <- .profile_config("renv")
  configured <- length(config$profile) > 0L
  env <- Sys.getenv("RENV_PROFILE", unset = "")
  if (nzchar(env)) {
    return(list(
      profile = .profile_config_renv(env),
      source = "RENV_PROFILE",
      configured = configured
    ))
  }
  if (configured) {
    return(list(
      profile = config$profile[[1L]],
      source = config$source,
      configured = TRUE
    ))
  }
  list(profile = NULL, source = "default", configured = FALSE)
}

.profile_renv_record <- function() {
  info <- .profile_renv_resolve()
  if (is.null(info$profile)) {
    return(NULL)
  }
  project <- as.character(.path_get())
  if (info$configured || .renv_project_has_renv(project)) {
    info$profile
  }
}

.profile_resolve_projr <- function(env_profile, projr_config) {
  selected <- if (nzchar(env_profile)) {
    .profile_split(env_profile)
  } else {
    .profile_split(paste(projr_config$profile, collapse = ","))
  }
  always <- .profile_split(paste(projr_config$always, collapse = ","))
  unique(c(selected, always))
}

.profile_config_read <- function(file) {
  .profile_config_value(.yml_get_profile_ind_raw(file)[["profile"]])
}

.profile_config_chr <- function(x, nm) {
  if (is.null(x)) {
    return(NULL)
  }
  if (is.list(x) && !length(x) && is.null(names(x))) {
    return(character())
  }
  .assert_chr(x, nm = nm)
  x
}

.profile_config_projr <- function(x) {
  if (is.null(x)) {
    return(list())
  }
  if (is.list(x) && !is.null(names(x))) {
    if (length(x)) {
      .assert_in(names(x), c("default", "always"), nm = "profile.projr")
    }
    return(list(
      default = .profile_config_chr(x[["default"]], "profile.projr.default"),
      always = .profile_config_chr(x[["always"]], "profile.projr.always")
    ))
  }
  list(default = .profile_config_chr(x, "profile.projr"), always = NULL)
}

.profile_config_renv <- function(x) {
  if (is.null(x)) {
    return(NULL)
  }
  .assert_string(x, required = TRUE, nm = "profile.renv")
  x <- trimws(x)
  if (!nzchar(x) || !grepl("^[A-Za-z0-9][A-Za-z0-9_.-]*$", x)) {
    stop(
      "profile.renv must be a valid renv profile name (letters, digits, '.', '_' or '-').",
      call. = FALSE,
      class = "projr_invalid_input"
    )
  }
  x
}

.profile_config_value <- function(value) {
  if (is.null(value)) {
    return(list())
  }
  if (!is.list(value) || is.null(names(value))) {
    value <- list(projr = value)
  }
  # Shorthand: `profile: {always: [...], default: [...]}` means profile.projr.
  shorthand <- intersect(names(value), c("default", "always"))
  if (length(shorthand)) {
    if ("projr" %in% names(value)) {
      stop(
        "Set profile.",
        shorthand[[1]],
        " either directly or under profile.projr, not both.",
        call. = FALSE
      )
    }
    value$projr <- value[shorthand]
    value[shorthand] <- NULL
  }
  if (length(value)) {
    .assert_in(names(value), c("projr", "quarto", "renv"), nm = "profile")
  }
  list(
    projr = .profile_config_projr(value[["projr"]]),
    quarto = .profile_config_chr(value[["quarto"]], "profile.quarto"),
    renv = .profile_config_renv(value[["renv"]])
  )
}

#' @title Delete a projr profile from _projr.yml
#'
#' @description
#' Deletes a \code{projr} profile from \code{_projr.yml}
#' and/or its corresponding `_projr-<profile>.yml` file.
#'
#' @param profile character.
#' \code{projr} profile to delete.
#'
#' @return \code{invisible(TRUE)}.
#'
#' @export
#' @examples
#' # A minimal project in the temporary directory
#' dir <- file.path(tempdir(), "projr-example-profile-delete")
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
#' projr_profile_create("test")
#' projr_profile_delete("test")
#' file.exists("_projr-test.yml")
#' setwd(old_wd)
#' unlink(dir, recursive = TRUE)
projr_profile_delete <- function(profile) {
  .profile_delete_check(profile)
  .profile_delete_impl(profile)
}

.profile_delete_check <- function(profile) {
  .assert_string(profile, TRUE)
  if (.is_opt(profile, "default")) {
    stop("Cannot delete profile named 'default' as it is used internally.")
  }
}

.profile_delete_impl <- function(profile) {
  path_fn <- .yml_get_path(profile)
  if (!file.exists(path_fn)) {
    .cli_info("No such profile detected: {profile}")
    return(invisible(FALSE))
  }
  .config_state$live <- NULL
  invisible(file.remove(.project_write_path(path_fn)))
}

# Internal wrapper function for profile deletion
.profile_delete <- function(profile) {
  .profile_delete_impl(profile)
}

#' @title Delete local `projr` settings file.
#'
#' @description Deletes `_projr-local.yml` file.
#' @return Invisibly returns `TRUE` if `_projr-local.yml` was deleted, or
#'   `FALSE` if it did not exist.
#' @export
#' @examples
#' # A minimal project in the temporary directory
#' dir <- file.path(tempdir(), "projr-example-profile-delete-local")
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
#' projr_profile_create_local()
#' projr_profile_delete_local()
#' file.exists("_projr-local.yml")
#' setwd(old_wd)
#' unlink(dir, recursive = TRUE)
projr_profile_delete_local <- function() {
  .profile_delete("local")
}
