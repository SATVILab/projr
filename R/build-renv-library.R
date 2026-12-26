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
  separate <- !is.null(.interpreter_settings("r")$library)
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

  if (separate) {
    return(restore_profile)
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

  selection <- .renv_library_selection(project, if (use_profile) info$profile)
  canonical <- selection$canonical
  chosen <- selection$chosen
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
  others <- if (selection$narrow && is.null(active)) {
    c(
      renv::settings$external.libraries(project = project),
      renv::config$external.libraries(project),
      if (renv::config$user.library()) {
        strsplit(Sys.getenv("R_LIBS_USER"), .Platform$path.sep, fixed = TRUE)[[
          1L
        ]]
      }
    )
  } else if (selection$narrow) {
    setdiff(libs, c(canonical, selection$analysis))
  } else {
    libs[
      !vapply(libs, fs::path_has_parent, logical(1), parent = selection$root)
    ]
  }
  paths <- unique(c(chosen, others, .Library))
  env <- .set_envvar(c(
    RENV_PATHS_LIBRARY = selection$override,
    R_LIBS_USER = paste(paths, collapse = .Platform$path.sep)
  ))
  .libPaths(paths, include.site = FALSE)
  function() {
    .set_envvar(env)
    .libPaths(libs, include.site = FALSE)
    restore_profile()
  }
}

.renv_library_selection <- function(project, profile) {
  renv_root <- fs::path_abs(
    Sys.getenv("RENV_PATHS_RENV", "renv"),
    start = project
  )
  analysis_root <- if (!is.null(profile) && !identical(profile, "default")) {
    file.path(renv_root, "profiles", profile, "renv", "library")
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
  analysis <- NULL
  if (
    !any(nzchar(Sys.getenv(c(
      "RENV_PATHS_LIBRARY",
      "RENV_PATHS_LIBRARY_ROOT"
    )))) &&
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
  list(
    root = renv_root,
    canonical = canonical,
    analysis = analysis,
    chosen = chosen,
    narrow = narrow,
    override = if (use_analysis) analysis_root else NA_character_
  )
}

# Resolve the study library without activating renv or adding it to the driver.
.analysis_library <- function(
  library = .interpreter_settings("r")$library,
  validate = TRUE,
  follow_missing = FALSE
) {
  if (is.null(library)) {
    return(NULL)
  }
  project <- as.character(.path_get())
  if (identical(library, "renv")) {
    info <- .profile_renv_resolve()
    if (!is.null(info$profile)) {
      previous <- .set_envvar(c(RENV_PROFILE = info$profile))
      on.exit(.set_envvar(previous))
    }
    if (validate) {
      .build_renv_profile_validate(project, info)
      if (!.packages_managed()) {
        stop(
          "settings.r.library: renv needs an existing renv project.",
          call. = FALSE
        )
      }
    }
    selection <- .renv_library_selection(project, info$profile)
    path <- selection$chosen %||% selection$canonical
  } else {
    path <- as.character(.path_get(path.expand(library)))
  }
  # Wildcards and file lookup also work before the library is populated.
  if (!validate) {
    return(.path_resolve_links(
      path,
      allow_broken = TRUE,
      follow_missing = follow_missing
    ))
  }
  if (!dir.exists(path)) {
    stop("Missing settings.r.library directory: ", path, call. = FALSE)
  }
  path <- normalizePath(path, winslash = "/", mustWork = TRUE)
  if (
    grepl(.Platform$path.sep, path, fixed = TRUE) ||
      .path_within_resolved(project, path) ||
      any(vapply(.libPaths(), .path_resolved_overlap, logical(1), other = path))
  ) {
    stop(
      "settings.r.library must select one separate library. Start projr from a tooling library with Rscript --vanilla.",
      call. = FALSE
    )
  }
  # R always appends .Library, even with include.site = FALSE.
  system <- utils::installed.packages(lib.loc = .Library)
  if (any(is.na(system[, "Priority"]))) {
    stop(
      "settings.r.library needs an R system library containing only base and recommended packages. Move extra packages to a separate library.",
      call. = FALSE
    )
  }
  path
}

.analysis_library_check <- function(study) {
  if (is.null(study)) {
    return(invisible(NULL))
  }
  labels <- .yml_dir_get_label_nm_raw("^(output|docs|raw|cache)", NULL)
  protected <- c(
    .path_resolve_links(
      .path_resolve_root(.dir_get_build_root(NULL)),
      allow_broken = TRUE
    ),
    vapply(c(labels, "data"), .dir_resolve_check_path, character(1))
  )
  if (
    any(vapply(protected, .path_resolved_overlap, logical(1), other = study))
  ) {
    stop(
      "settings.r.library overlaps a build directory. Keep the study library separate from inputs, outputs and staging.",
      call. = FALSE
    )
  }
}

.analysis_libraries <- function() {
  run <- .build_user_state$current
  if (!is.null(run)) {
    return(run$libraries)
  }
  .analysis_library_paths(.analysis_library())
}

.analysis_library_paths <- function(study) {
  if (is.null(study)) .libPaths() else c(study, .Library)
}

.build_renderer_packages <- function(
  engines,
  output_run = TRUE,
  inspect = TRUE,
  quarto_profiles = .build_quarto_profiles(names(engines), list()),
  study = NULL
) {
  required <- .build_check_packages_engine(
    engines = names(engines),
    output_run = output_run
  )
  runtime <- c("rmarkdown", "knitr")
  if (any(required %in% c("bookdown", "rmarkdown"))) {
    required <- union(required, runtime)
  }
  if (!"quarto" %in% required) {
    return(required)
  }
  if (
    !is.null(study) ||
      (!.build_quarto_pkg_available() && .build_quarto_available())
  ) {
    required <- setdiff(required, "quarto")
  }
  # Skip Quarto inspection when the R runtime is already covered. Markdown
  # and Jupyter documents can run without either R package.
  if (
    "rmarkdown" %in%
      required ||
      length(find.package(
        runtime,
        lib.loc = if (is.null(study)) .libPaths() else c(study, .Library),
        quiet = TRUE
      )) ==
        2L
  ) {
    return(required)
  }
  quarto <- intersect(
    names(engines),
    c("quarto_project", "quarto_document", "notebook")
  )
  for (engine in quarto) {
    if (
      .build_renv_quarto_needs_r(
        engines[names(engines) == engine],
        quarto_profiles[[engine]],
        as.character(.path_get()),
        .project_excluded_documents(engines),
        inspect && .build_quarto_available()
      )
    ) {
      return(union(required, runtime))
    }
  }
  required
}

.build_renv_quarto_needs_r <- function(
  selected,
  profile,
  project,
  excluded,
  inspect
) {
  inputs <- as.character(fs::path_abs(
    unique(as.character(unlist(selected, use.names = FALSE))),
    start = project
  ))
  is_project <- names(selected)[[1L]] == "quarto_project"
  full_project <- is_project && is.null(selected[[1L]])
  # The generated YAML is not on disk yet. Inspecting the native project
  # would use the wrong input list and miss retained appendices.
  if (
    is_project &&
      (!full_project || !.quarto_inspect_matches_build(profile))
  ) {
    inspect <- FALSE
  }
  if (inspect) {
    if (full_project) {
      inputs <- if (length(excluded)) {
        metadata <- .build_quarto_inspect(project, profile)
        files <- as.character(metadata$files$input)
        files[!.build_path_excluded(files, excluded, project)]
      } else {
        project
      }
    }
    return(any(vapply(
      inputs,
      function(input) {
        metadata <- .build_quarto_inspect(input, profile)
        "knitr" %in% c(metadata$engines, metadata$engine)
      },
      logical(1)
    )))
  }

  if (is_project) {
    config <- .build_quarto_project_config(profile, selected[[1L]])
    inputs <- .build_quarto_project_files(config)
  }
  inputs <- inputs[
    file.exists(inputs) & !.build_path_excluded(inputs, excluded, project)
  ]
  if (!length(inputs)) {
    return(FALSE)
  }
  if (
    is_project && (identical(config$engine, "knitr") || !is.null(config$knitr))
  ) {
    return(TRUE)
  }
  "rmarkdown" %in%
    renv::dependencies(
      inputs,
      root = project,
      progress = FALSE,
      errors = "ignored"
    )$Package
}
