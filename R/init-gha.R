#' Initialize a GitHub Actions workflow
#'
#' Analysis workflows run only on manual dispatch and perform development
#' builds. In a compendium they clone the configured repositories, restore
#' dependencies in each checkout and override all child build modes to dev.
#' Production workflows manually bump the version and run a production build
#' on the default branch, using Git and the configured build destinations.
#' Reproduction workflows replay a selected GitHub build in an offline
#' sandbox and upload its file comparison. See the configuration vignette
#' for credentials, dependency requirements and publication recovery.
#' A devcontainer workflow validates with the Dev Container CLI and can
#' optionally publish to GHCR on a manual run of the default branch. The
#' registry credential is used only by the job that publishes the built image.
#'
#' @param template Workflow to generate. One of analysis, devcontainer, production or reproduce.
#' @param compendium Whether to run a compendium. NULL detects `comp`.
#' @param profile Projr profile(s) for analysis or the production dispatch default.
#' @param r_version Exact R version to set up for the R workflows.
#' @param projr_ref GitHub ref of projr to install in the workflow.
#' @param publish Enable GHCR publishing for the devcontainer workflow.
#' @param badge Add an analysis status badge to README.Rmd, or README.md if
#'   there is no README.Rmd.
#' @param repository GitHub repository for the badge. Defaults to GitHub origin.
#' @param overwrite Replace an existing workflow file.
#' @param project Checkout root. Defaults to the enclosing projr root or cwd.
#' @return Invisibly, the workflow path.
#' @export
#' @examples
#' # A minimal project in the temporary directory
#' dir <- file.path(tempdir(), "projr-example-gha")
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
#' # A GitHub Actions workflow that builds the project
#' projr_init_gha()
#' list.files(".github/workflows")
#' setwd(old_wd)
#' unlink(dir, recursive = TRUE)
projr_init_gha <- function(
  template = c("analysis", "devcontainer", "production", "reproduce"),
  compendium = NULL,
  profile = NULL,
  r_version = as.character(getRversion()),
  projr_ref = "main",
  publish = FALSE,
  badge = FALSE,
  repository = NULL,
  overwrite = FALSE,
  project = NULL
) {
  template <- match.arg(template)
  .assert_flag(compendium)
  .assert_flag(publish, TRUE)
  .assert_flag(badge, TRUE)
  .assert_flag(overwrite, TRUE)
  .assert_chr(profile)
  if (length(profile)) {
    invisible(lapply(profile, .init_profile_name))
  }
  if (publish && template != "devcontainer") {
    stop("publish applies to the devcontainer template.", call. = FALSE)
  }
  if (badge && template != "analysis") {
    stop("badge applies to the analysis template.", call. = FALSE)
  }
  if (!is.null(compendium) && template != "analysis") {
    stop("compendium applies to the analysis template.", call. = FALSE)
  }
  if (!is.null(profile) && !template %in% c("analysis", "production")) {
    stop(
      "profile applies to the analysis and production templates.",
      call. = FALSE
    )
  }
  if (template != "devcontainer") {
    .assert_detect_single(r_version, "^[0-9]+\\.[0-9]+\\.[0-9]+$", TRUE)
    .assert_detect_single(projr_ref, "^[A-Za-z0-9_./-]+$", TRUE)
  }
  root <- .init_project_root(project)
  filename <- paste0("projr-", template, ".yml")
  path <- .init_project_file(
    root,
    file.path(root, ".github", "workflows", filename)
  )
  if (badge) {
    repository <- .init_github_repository(root, repository)
    readme <- file.path(root, "README.Rmd")
    if (!file.exists(readme)) {
      readme <- file.path(root, "README.md")
    }
    readme <- .init_project_file(root, readme)
  }
  if (file.exists(path) && !overwrite) {
    stop(
      "Workflow already exists: ",
      path,
      ". Use overwrite = TRUE.",
      call. = FALSE
    )
  }
  lines <- .gha_template(template)
  if (template != "devcontainer") {
    setup <- match("      @setup_steps@", lines)
    lines <- append(lines[-setup], .gha_template("setup-r"), after = setup - 1L)
    if (template == "analysis" && is.null(compendium)) {
      compendium <- FALSE
      if (file.exists(.yml_get_path("default", root))) {
        comp <- .comp_get(profile, root)
        compendium <- length(comp$projects) > 0L || length(comp$repos) > 0L
      }
    }
    values <- c(
      mode = if (isTRUE(compendium)) "compendium" else "project",
      profile = paste(profile, collapse = ","),
      r_version = r_version,
      extra_packages = if (template != "analysis") ", any::pak" else "",
      projr_ref = projr_ref
    )
    for (name in names(values)) {
      lines <- gsub(paste0("@", name, "@"), values[[name]], lines, fixed = TRUE)
    }
  }
  if (publish) {
    lines <- c(lines, .gha_template("devcontainer-publish"))
  }
  .init_write(path, function(file) writeLines(lines, file))
  if (badge) {
    .gha_badge(readme, repository, filename)
  }
  invisible(path)
}

.gha_template <- function(name) {
  readLines(system.file(
    "templates",
    "gha",
    paste0(name, ".yml"),
    package = "projr"
  ))
}

.gha_badge <- function(readme, repository, workflow) {
  lines <- if (file.exists(readme)) {
    readLines(readme, warn = FALSE)
  } else {
    character()
  }
  url <- paste0(
    "https://github.com/",
    repository,
    "/actions/workflows/",
    workflow
  )
  if (any(grepl(paste0(url, "/badge.svg"), lines, fixed = TRUE))) {
    return(invisible())
  }
  badge <- paste0("[![Projr analysis](", url, "/badge.svg)](", url, ")")
  .init_write(readme, function(file) {
    writeLines(c(lines, if (length(lines)) "", badge), file)
  })
}

.gha_analysis_run <- function() {
  profile <- Sys.getenv("PROJR_CI_PROFILE")
  if (!nzchar(profile)) {
    profile <- NULL
  }
  if (Sys.getenv("PROJR_CI_MODE") == "compendium") {
    if (length(.comp_get(profile)$repos)) {
      projr_comp_clone(profile)
    }
    projr_comp_run(profile, build = "dev", restore = TRUE)
  } else {
    .gha_restore_dependencies()
    projr_build_dev(profile = profile, project = getwd())
  }
}

.gha_production_run <- function() {
  bump <- Sys.getenv("PROJR_CI_BUMP")
  .assert_in_single(bump, c("patch", "minor", "major"), TRUE)
  profile <- Sys.getenv("PROJR_CI_PROFILE")
  if (nzchar(profile)) {
    profiles <- trimws(strsplit(profile, ",", fixed = TRUE)[[1L]])
    invisible(lapply(profiles, .init_profile_name))
    profiles <- paste(profiles, collapse = ",")
  } else {
    profiles <- NULL
  }
  if (!is.null(profiles)) {
    previous <- .set_envvar(c(PROJR_PROFILE = profiles))
    on.exit(.set_envvar(previous), add = TRUE)
  }
  .gha_check_python_environment()
  .gha_restore_dependencies()
  projr_build(bump, profile = profiles, project = getwd())
}

.gha_check_python_environment <- function(recorded = NULL) {
  root <- .path_project_root(required = FALSE)
  if (
    !is.null(recorded) ||
      (!is.null(root) && !is.null(.python_environment_settings()))
  ) {
    stop(
      "The generated GitHub Actions workflows do not support managed Python environments (build.python). Run the build or projr_reproduce() locally.",
      call. = FALSE
    )
  }
}

.gha_restore_dependencies <- function() {
  info <- .profile_renv_resolve()
  .build_renv_profile_validate(getwd(), info)
  if (!is.null(info$profile)) {
    Sys.setenv(RENV_PROFILE = info$profile)
  }
  lockfile <- .renv_lockfile_path_for(getwd(), info$profile)
  if (file.exists(lockfile)) {
    library <- renv::paths$library(project = getwd())
    renv::restore(
      project = getwd(),
      lockfile = lockfile,
      library = library,
      prompt = FALSE
    )
    .libPaths(c(library, .libPaths()))
  } else if (file.exists("DESCRIPTION")) {
    library <- tempfile("projr-ci-library-")
    dir.create(library)
    pak::local_install_deps(root = getwd(), lib = library, ask = FALSE)
    .libPaths(c(library, .libPaths()))
  }
  Sys.setenv(R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep))
  invisible(NULL)
}
