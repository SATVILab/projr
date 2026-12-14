#' @title Check if required packages for build are available
#'
#' @description
#' Checks if all packages required for the current project build are installed.
#' Returns structured information about missing packages and installation commands.
#'
#' This is particularly useful in CI/CD environments where the installation
#' commands need to be captured and executed programmatically.
#'
#' @param profile character.
#' `projr` profile to use. Default is NULL (use current profile).
#'
#' @return A list with the following elements:
#' \describe{
#'   \item{available}{Logical. TRUE if all required packages are installed, FALSE otherwise.}
#'   \item{missing}{Character vector of missing package names. Empty if all packages are available.}
#'   \item{install_cmds}{Character vector of R commands to install missing packages. Empty if all packages are available.}
#'   \item{message}{Character. Human-readable message about package status.}
#' }
#'
#' @export
#'
#' @examples
#' # A minimal project in the temporary directory
#' dir <- file.path(tempdir(), "projr-example-check-packages")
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
#' projr_build_check_packages()
#' setwd(old_wd)
#' unlink(dir, recursive = TRUE)
projr_build_check_packages <- function(profile = NULL) {
  if (!is.null(profile)) {
    previous <- .set_envvar(c(PROJR_PROFILE = paste(profile, collapse = ",")))
    on.exit(.set_envvar(previous), add = TRUE)
  }
  restore_environment <- .build_env_start(ignore = FALSE)
  on.exit(restore_environment(), add = TRUE, after = FALSE)
  restore_library <- .build_renv_library_start()
  on.exit(restore_library(), add = TRUE, after = FALSE)
  stages <- .stage_plan(.pipeline_plan("build"), inspect_quarto = FALSE)
  engines <- .build_planned_engines(
    stages,
    NULL,
    "patch",
    NULL,
    inspect_quarto = FALSE
  )
  missing <- .build_renv_missing_renderers(engines, inspect = FALSE)
  .build_check_packages(NULL, names(engines), missing)
}

.build_check_packages <- function(
  profile,
  engines,
  render_missing = character()
) {
  project <- .build_project_dependencies(TRUE)
  packages <- unique(c(
    render_missing,
    .build_check_packages_engine(profile, engines),
    .build_check_packages_remote(profile),
    .build_check_packages_citations(profile),
    project$packages
  ))
  if ("quarto" %in% packages && .build_quarto_available()) {
    packages <- setdiff(packages, "quarto")
  }
  .build_package_status(
    packages,
    project$constraints,
    project$external,
    render_missing
  )
}

# Explicit lib.loc avoids a package loaded before the project library was selected.
.build_package_versions <- function(packages, libraries = .libPaths()) {
  versions <- stats::setNames(rep(NA_character_, length(packages)), packages)
  if (length(packages)) {
    paths <- find.package(packages, lib.loc = libraries, quiet = TRUE)
    for (path in paths) {
      versions[[basename(path)]] <- read.dcf(
        file.path(path, "DESCRIPTION"),
        fields = "Version"
      )[[1L]]
    }
  }
  versions
}

.build_package_status <- function(
  packages,
  constraints,
  external,
  render_missing
) {
  if (any(!grepl("^[a-zA-Z][a-zA-Z0-9.]*$", packages))) {
    stop("Invalid package name in build requirements.", call. = FALSE)
  }
  versions <- .build_package_versions(packages)
  missing <- names(versions)[is.na(versions)]
  issues <- character()
  for (i in seq_along(constraints)) {
    package <- names(constraints)[[i]]
    installed <- if (package == "R") {
      unique(c(as.character(getRversion()), .r_child()$version))
    } else {
      versions[[package]]
    }
    if (
      !all(vapply(
        installed,
        .build_package_satisfies,
        logical(1),
        constraints[[i]]
      ))
    ) {
      issues <- c(issues, paste(package, constraints[[i]], "required"))
      if (package != "R") missing <- union(missing, package)
    }
  }
  for (tool in external) {
    if (
      !nzchar(Sys.which(tool)) &&
        !(tool == "pandoc" &&
          file.exists(file.path(Sys.getenv("RSTUDIO_PANDOC"), "pandoc")))
    ) {
      issues <- c(
        issues,
        paste("Install", tool, "to build the package vignettes.")
      )
    }
  }
  available <- !length(missing) && !length(issues)
  commands <- .dep_get_install_cmds(missing)
  message <- if (available) {
    "All required packages are installed."
  } else if (length(render_missing)) {
    status <- .build_renv_render_status(missing)
    commands <- status$install_cmds
    status$message
  } else if (length(missing)) {
    paste0(
      "Missing or incompatible packages: ",
      toString(missing),
      ".\nInstall with:\n  ",
      paste(commands, collapse = "\n  ")
    )
  }
  list(
    available = available,
    missing = missing,
    install_cmds = commands,
    message = paste(c(issues, message), collapse = "\n")
  )
}

.build_check_packages_engine <- function(
  profile = NULL,
  engines = .engine_get_auto()
) {
  packages <- c(
    bookdown = "bookdown",
    quarto_project = "quarto",
    quarto_document = "quarto",
    notebook = "quarto",
    rmd = "rmarkdown"
  )
  required <- unname(packages[intersect(engines, names(packages))])
  if (.build_readme_rmd_render_check(output_run = TRUE)) {
    required <- c(required, "rmarkdown")
    if (.build_readme_rmd_render_detect_pkg_use()) {
      required <- c(required, "pkgbuild")
    }
  }
  unique(required)
}

.build_check_packages_remote <- function(profile = NULL) {
  pkg_needed <- character(0)

  # Get list of remote destinations
  remote_vec <- .remote_ls()
  if (length(remote_vec) == 0L) {
    return(pkg_needed)
  }

  # Check which packages are needed for each remote type
  for (remote in remote_vec) {
    if (remote == "github") {
      pkg_needed <- c(pkg_needed, "gh")
    }
  }

  unique(pkg_needed)
}

.build_check_packages_citations <- function(profile = NULL) {
  packages <- c(cff = "cffr", codemeta = "codemeta", "inst-citation" = "cffr")
  unique(unname(packages[.build_cite_get_yml(profile)]))
}
