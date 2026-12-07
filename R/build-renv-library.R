.build_renv_profile_validate <- function(
  project = as.character(.path_get()),
  info = .profile_renv_resolve()
) {
  if (is.null(info$profile)) {
    return(invisible(FALSE))
  }
  if (!info$configured && !.renv_project_has_renv(project)) {
    return(invisible(FALSE))
  }
  if (!.renv_profile_exists(project, info$profile)) {
    lockfile <- .renv_lockfile_path_for(project, info$profile)
    rel <- if (fs::path_has_parent(lockfile, project)) {
      as.character(fs::path_rel(lockfile, project))
    } else {
      lockfile
    }
    stop(
      "renv profile '",
      info$profile,
      "' (from ",
      info$source,
      ") has no lockfile (",
      rel,
      ") or activation in this project. Initialize or activate it with renv before building.",
      call. = FALSE
    )
  }
  invisible(TRUE)
}

# Adding a package DESCRIPTION can move renv's default library outside the
# checkout. Keep the parent and child R processes on the same project library,
# and apply any selected renv profile consistently across checks and children.
.build_renv_library_start <- function() {
  project <- as.character(.path_get())
  info <- .profile_renv_resolve()
  .build_renv_profile_validate(project, info)
  use_profile <- !is.null(info$profile) &&
    (info$configured || .renv_project_has_renv(project))
  old_renv_profile <- if (use_profile) {
    .cli_debug("renv profile: {info$profile} (from {info$source})")
    .set_envvar(c(RENV_PROFILE = info$profile))
  }
  restore_profile <- function() {
    if (!is.null(old_renv_profile)) {
      .set_envvar(old_renv_profile)
    }
    invisible(NULL)
  }

  active <- renv::project()
  lockfile <- .renv_lockfile_path_get()
  if (
    is.null(active) &&
      !file.exists(file.path(project, "renv", "activate.R")) &&
      !file.exists(lockfile)
  ) {
    return(restore_profile)
  }
  if (!is.null(active) && fs::path_real(active) != fs::path_real(project)) {
    return(restore_profile)
  }
  if (
    any(nzchar(Sys.getenv(c(
      "RENV_PATHS_LIBRARY",
      "RENV_PATHS_LIBRARY_ROOT"
    ))))
  ) {
    return(restore_profile)
  }

  renv_root <- fs::path_abs(
    Sys.getenv("RENV_PATHS_RENV", "renv"),
    start = project
  )
  analysis_root <- if (use_profile && !identical(info$profile, "default")) {
    file.path(renv_root, "profiles", info$profile, "renv", "library")
  } else {
    file.path(renv_root, "library")
  }
  canonical <- renv::paths$library(project = project)
  populated <- function(library) {
    entries <- setdiff(list.files(library), "renv")
    length(entries) > 0L &&
      any(file.exists(file.path(library, entries, "DESCRIPTION")))
  }

  has_desc <- file.exists(file.path(project, "DESCRIPTION"))
  use_analysis <- FALSE
  chosen <- NULL
  narrow <- FALSE
  if (
    has_desc &&
      dir.exists(analysis_root) &&
      fs::path_has_parent(analysis_root, project)
  ) {
    previous <- .set_envvar(c(RENV_PATHS_LIBRARY = analysis_root))
    analysis <- tryCatch(
      renv::paths$library(project = project),
      finally = .set_envvar(previous)
    )
    if (
      !identical(canonical, analysis) &&
        dir.exists(analysis) &&
        populated(analysis)
    ) {
      use_analysis <- !populated(canonical)
      chosen <- if (use_analysis) analysis else canonical
      narrow <- TRUE
    }
  }
  if (
    is.null(chosen) && dir.exists(canonical) && (use_profile || is.null(active))
  ) {
    chosen <- canonical
  }
  if (is.null(chosen)) {
    return(restore_profile)
  }

  libs <- .libPaths()
  # In an unactivated caller, global site packages can be absent from the
  # renderer's renv library. Honor renv's explicit external and user libraries.
  others <- if (narrow && is.null(active)) {
    c(
      renv::settings$external.libraries(project = project),
      renv::config$external.libraries(project),
      if (renv::config$user.library()) {
        strsplit(Sys.getenv("R_LIBS_USER"), .Platform$path.sep, fixed = TRUE)[[
          1L
        ]]
      }
    )
  } else if (narrow) {
    setdiff(libs, c(canonical, analysis))
  } else {
    libs[!vapply(libs, fs::path_has_parent, logical(1), parent = renv_root)]
  }
  paths <- unique(c(chosen, others, .Library))
  env <- .set_envvar(c(
    RENV_PATHS_LIBRARY = if (use_analysis) analysis_root else NA_character_,
    R_LIBS_USER = paste(paths, collapse = .Platform$path.sep)
  ))
  .libPaths(paths, include.site = FALSE)
  function() {
    .set_envvar(env)
    .libPaths(libs, include.site = FALSE)
    restore_profile()
  }
}

.build_renv_missing_renderers <- function(
  engines,
  output_run = TRUE,
  inspect = TRUE
) {
  quarto <- engines[
    names(engines) %in% c("quarto_project", "quarto_document", "notebook")
  ]
  readme <- .build_readme_rmd_render_check(output_run)
  rmd <- readme || any(names(engines) %in% c("rmd", "bookdown"))
  if (!length(quarto) && !rmd) {
    return(character())
  }
  project <- as.character(.path_get())
  active <- renv::project()
  if (
    is.null(active) &&
      !file.exists(file.path(project, "renv", "activate.R")) &&
      !file.exists(.renv_lockfile_path_get())
  ) {
    return(character())
  }
  if (!is.null(active) && fs::path_real(active) != fs::path_real(project)) {
    return(character())
  }

  required <- c(
    if (length(quarto) && !nzchar(.build_quarto_path())) "quarto",
    if ("bookdown" %in% names(engines)) "bookdown",
    if (readme && .build_readme_rmd_render_detect_pkg_use()) "pkgbuild"
  )
  missing <- function(packages) {
    setdiff(
      packages,
      basename(find.package(packages, lib.loc = .libPaths(), quiet = TRUE))
    )
  }
  absent <- missing(required)
  runtime <- missing(c("rmarkdown", "knitr"))
  if (length(runtime) && !rmd && length(quarto) && !"quarto" %in% absent) {
    # Let Quarto identify the engine, including project metadata and markdown-
    # only or Jupyter documents that can render without an R runtime.
    if (!.build_quarto_available()) {
      # Some versions of the R wrapper import rmarkdown themselves.
      absent <- c(absent, runtime)
    } else {
      inputs <- as.character(fs::path_abs(
        unique(as.character(unlist(quarto, use.names = FALSE))),
        start = project
      ))
      full_project <- "quarto_project" %in%
        names(quarto) &&
        is.null(quarto[["quarto_project"]])
      if (inspect) {
        # Inspect an explicit member in its native project so its metadata is
        # inherited and excluded chapters cannot make R a requirement.
        if (full_project) {
          excluded <- attr(engines, "excluded_documents", exact = TRUE)
          members <- if (length(excluded)) {
            metadata <- .build_quarto_inspect(project)
            setdiff(as.character(metadata$files$input), excluded)
          } else {
            project
          }
          inputs <- c(inputs, members)
        }
        rmd <- any(vapply(
          inputs,
          function(input) {
            metadata <- .build_quarto_inspect(input)
            "knitr" %in% c(metadata$engines, metadata$engine)
          },
          logical(1)
        ))
      } else {
        # The public package query must leave Quarto's project cache alone.
        if (full_project) {
          config <- .yml_quarto_get()
          render <- unlist(
            config$project$render %||% config$book$chapters,
            use.names = FALSE
          )
          inputs <- if (length(render)) {
            unique(.scripts_drop(
              .scripts_expand_patterns(render[!startsWith(render, "!")]),
              .scripts_get_exc(render)
            ))
          } else {
            c(
              list.files(
                project,
                pattern = "[.]qmd$",
                ignore.case = TRUE,
                full.names = TRUE
              ),
              .build_document_sources(quarto)
            )
          }
          rmd <- identical(config$engine, "knitr") || !is.null(config$knitr)
        }
        inputs <- setdiff(
          inputs[file.exists(inputs)],
          attr(engines, "excluded_documents")
        )
        if (!rmd && length(inputs)) {
          rmd <- "rmarkdown" %in%
            renv::dependencies(
              inputs,
              root = project,
              progress = FALSE,
              errors = "ignored"
            )$Package
        }
      }
    }
  }
  if (rmd) {
    absent <- unique(c(absent, runtime))
  }
  absent
}

.build_renv_render_status <- function(missing) {
  project <- as.character(.path_get())
  library <- renv::paths$library(project = project)
  pkgs <- paste(encodeString(missing, quote = '"'), collapse = ", ")
  install <- paste0(
    "renv::install(c(",
    pkgs,
    "), project = ",
    encodeString(project, quote = '"'),
    ", library = ",
    encodeString(library, quote = '"'),
    ")"
  )
  list(
    available = FALSE,
    missing = missing,
    install_cmds = install,
    message = paste0(
      "Missing renv render packages: ",
      paste(missing, collapse = ", "),
      ".\nProject: ",
      project,
      "\nLibrary: ",
      library,
      "\nInstall them before building with ",
      install
    )
  )
}
