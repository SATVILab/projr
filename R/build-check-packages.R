#' @title Check if required packages for build are available
#'
#' @description
#' Check the selected build steps without installing software, fetching inputs
#' or contacting publication destinations. The check uses the active project
#' library, including the selected renv profile and any locked tool versions.
#' With `settings.r.library` set to an existing study library path or `renv`,
#' renderer and project dependencies use that library and R's system library.
#' Build tools use the calling session's libraries. Missing study packages
#' appear in `missing` and `message`. Only tools receive installation commands.
#' Inspection uses the calling R version and looks for Python and uv on disk.
#' Only an approved build runs configured executables to check the child R
#' version, Python modules and uv. During development, missing production-only
#' requirements are optional.
#' Actual builds use `settings.build-dependencies.install` to ask interactively
#' (the default), always install or never install missing build tools.
#' `PROJR_AUTO_INSTALL=TRUE` or `FALSE` overrides that policy in both modes.
#'
#' @param profile character.
#' `projr` profile to use. Default is NULL (use current profile).
#'
#' @param dev logical. Check development steps and include a separate production
#' preview. The default checks the configured production build.
#' @param all_remotes logical. Include clients for unused registered remotes
#' and the optional GitHub client in this check.
#'
#' @return A list with the following elements:
#' \describe{
#'   \item{available}{Logical. TRUE when selected requirements are satisfied.}
#'   \item{missing}{Character vector of missing or incompatible R packages.}
#'   \item{install_cmds}{Character vector of R commands to install missing packages. Empty if all packages are available.}
#'   \item{message}{Character. Package status and any missing external tools.}
#'   \item{production}{With `dev = TRUE`, the corresponding result for production.}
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
#' \dontshow{old_opt <- options(repos = character())}
#' \dontshow{tryCatch(}
#' projr_build_check_packages()
#' \dontshow{, finally = options(old_opt))}
#' setwd(old_wd)
#' unlink(dir, recursive = TRUE)
projr_build_check_packages <- function(
  profile = NULL,
  dev = FALSE,
  all_remotes = FALSE
) {
  .assert_flag(dev, TRUE)
  .assert_flag(all_remotes, TRUE)
  if (!is.null(profile)) {
    previous <- .set_envvar(c(PROJR_PROFILE = paste(profile, collapse = ",")))
    on.exit(.set_envvar(previous), add = TRUE)
  }
  restore_environment <- .build_env_start(ignore = FALSE)
  on.exit(restore_environment(), add = TRUE, after = FALSE)
  restore_library <- .build_renv_library_start()
  on.exit(restore_library(), add = TRUE, after = FALSE)
  restore_config <- .config_scope(.config_current())
  on.exit(restore_config(), add = TRUE, after = FALSE)
  plan <- .build_package_plan(!dev, all_remotes = all_remotes)
  status <- .build_package_report(plan)
  if (dev) {
    status$production <- .build_package_report(.build_production_preview())
  }
  status
}

# A different mode may select different pipelines, exclusions, hooks and
# destinations. An incomplete production configuration cannot block development.
.build_production_preview <- function() {
  tryCatch(
    .build_package_plan(TRUE),
    error = function(e) {
      list(blocked = paste("Production preview:", conditionMessage(e)))
    }
  )
}

.build_package_plan <- function(
  output_run,
  engines = NULL,
  sources = .yml_build_source_get(),
  quarto_profiles = .build_quarto_profiles(names(engines), list()),
  bump_component = if (output_run) "patch",
  always_archive = TRUE,
  all_remotes = FALSE,
  preview = TRUE,
  stages = NULL
) {
  if (is.null(engines)) {
    stages <- .stage_plan(
      .pipeline_plan(.pipeline_mode(bump_component)),
      inspect_quarto = FALSE
    )
    engines <- .build_planned_engines(
      stages,
      NULL,
      bump_component,
      NULL,
      inspect_quarto = FALSE
    )
  }
  study <- .analysis_library()
  renderer <- .build_renderer_packages(
    engines,
    output_run,
    !preview,
    quarto_profiles,
    study
  )
  project <- .build_project_dependencies(output_run)
  remotes <- .build_check_packages_remote(
    sources,
    bump_component,
    always_archive,
    all_remotes,
    preview
  )
  tools <- unique(c(
    remotes$packages,
    if (.build_git_check(output_run) && .git_system_get() == "gert") "gert",
    if (output_run) .build_check_packages_citations()
  ))
  packages <- unique(c(renderer, tools, project$packages))
  if (anyNA(packages) || any(!grepl("^[a-zA-Z][a-zA-Z0-9.]*$", packages))) {
    stop("Invalid package name in build requirements.", call. = FALSE)
  }
  required <- if (is.null(study)) packages else tools
  constraints <- c(
    if (is.null(study)) project$constraints,
    if ("paws.storage" %in% required) c(paws.storage = ">= 0.7.0"),
    if ("gert" %in% required) c(gert = ">= 1.9.3"),
    if ("cffr" %in% required) c(cffr = ">= 1.0.0")
  )
  blocked <- character()
  if (
    !is.null(study) &&
      any(
        names(engines) %in% c("quarto_project", "quarto_document", "notebook")
      ) &&
      !nzchar(.build_quarto_path())
  ) {
    blocked <- "Install the Quarto CLI to render with settings.r.library."
  }
  if (preview) {
    for (engine in intersect(names(engines), c("typst", "latex", "pandoc"))) {
      problem <- tryCatch(
        {
          .build_native_document_command(engine)
          NULL
        },
        error = conditionMessage
      )
      blocked <- c(blocked, problem)
    }
    if (
      .build_uses_python(engines, !output_run, stages) ||
        !is.null(.interpreter_settings("python")$version) ||
        !is.null(.python_environment_settings())
    ) {
      # A configured executable can be a project script. Do not run it in a preview.
      if (!is.null(.python_environment_settings())) {
        problem <- tryCatch(
          {
            .python_environment_interpreter()
            NULL
          },
          error = conditionMessage
        )
        blocked <- c(blocked, problem)
      } else {
        python <- Sys.getenv(
          "PROJR_PYTHON",
          unset = .interpreter_settings("python")$path %||% ""
        )
        if (
          !any(nzchar(Sys.which(
            if (nzchar(python)) python else c("python3", "python")
          )))
        ) {
          blocked <- c(
            blocked,
            "Selected scripts or hooks require Python. Set PROJR_PYTHON or settings.python.path."
          )
        }
      }
    }
  }
  for (tool in project$external) {
    if (!.build_package_external(tool)) {
      blocked <- c(
        blocked,
        paste("Install", tool, "to build the package vignettes.")
      )
    }
  }
  .build_package_status(list(
    preview = preview,
    packages = packages,
    tools = required,
    constraints = constraints,
    analysis_constraints = if (!is.null(study)) project$constraints,
    renderer = renderer,
    library = study,
    analysis = if (!is.null(study)) union(renderer, project$packages),
    uv = remotes$uv || identical(.python_environment_settings()$manager, "uv"),
    blocked = blocked
  ))
}

.build_package_external <- function(tool) {
  if (nzchar(Sys.which(tool))) {
    return(TRUE)
  }
  if (tool != "pandoc") {
    return(FALSE)
  }
  bundled <- Sys.getenv("RSTUDIO_PANDOC")
  nzchar(bundled) &&
    file.exists(file.path(
      bundled,
      if (.is_windows()) "pandoc.exe" else "pandoc"
    ))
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

.build_package_issues <- function(versions, constraints, locked, preview) {
  missing <- names(versions)[is.na(versions)]
  issues <- blocked <- character()
  for (package in intersect(names(versions), names(locked))) {
    pin <- locked[[package]]$Version
    actual <- versions[[package]]
    if (!is.na(actual) && .is_string(pin) && !identical(actual, pin)) {
      missing <- union(missing, package)
      issues <- c(
        issues,
        paste(package, actual, "installed, locked version", pin)
      )
    }
  }
  for (i in seq_along(constraints)) {
    package <- names(constraints)[[i]]
    installed <- if (package == "R") {
      unique(c(
        as.character(getRversion()),
        if (!preview) .r_child()$version
      ))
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
      issue <- paste(package, constraints[[i]], "required")
      if (package == "R") {
        blocked <- union(blocked, issue)
      } else {
        missing <- union(missing, package)
        issues <- c(issues, issue)
      }
    }
  }
  list(missing = missing, issues = issues, blocked = blocked)
}

.build_package_status <- function(plan) {
  # A project import can be an unrelated build tool at a different version.
  versions <- .build_package_versions(plan$tools)
  # A broken wrapper can still have a DESCRIPTION on disk. The renderer
  # already selected the CLI instead when it could run without the wrapper.
  if ("quarto" %in% plan$renderer && !.build_quarto_pkg_available()) {
    versions[["quarto"]] <- NA_character_
  }
  locked <- if (
    length(plan$analysis) || (length(versions) && is.null(plan$library))
  ) {
    .build_locked_packages()
  }
  tools <- .build_package_issues(
    versions,
    plan$constraints,
    if (is.null(plan$library)) locked,
    plan$preview
  )
  study <- NULL
  if (length(plan$analysis)) {
    analysis <- .build_package_versions(
      plan$analysis,
      c(plan$library, .Library)
    )
    study <- .build_package_issues(
      analysis,
      plan$analysis_constraints,
      locked,
      plan$preview
    )
    versions <- c(versions, analysis[setdiff(names(analysis), names(versions))])
  }
  plan$versions <- versions
  plan$issues <- c(tools$issues, study$issues)
  plan$blocked <- unique(c(plan$blocked, tools$blocked, study$blocked))
  plan$missing_tools <- tools$missing
  plan$missing_analysis <- study$missing
  plan$missing <- union(tools$missing, study$missing)
  plan$uv_path <- if (plan$uv) {
    if (plan$preview) {
      paths <- .uv_candidates()
      if (nzchar(Sys.getenv("PROJR_UV"))) {
        paths <- paths[1L]
      }
      found <- paths[
        nzchar(paths) & !dir.exists(paths) & file.access(paths, 1L) == 0L
      ]
      if (length(found)) found[[1L]]
    } else {
      .uv_find()
    }
  }
  plan$missing_uv <- plan$uv && is.null(plan$uv_path)
  plan
}

.build_package_report <- function(plan) {
  missing <- plan$missing %||% character()
  available <- !length(missing) &&
    !length(plan$blocked) &&
    !isTRUE(plan$missing_uv)
  commands <- character()
  details <- c(plan$blocked, plan$issues)
  study <- intersect(missing, plan$missing_analysis)
  if (length(study)) {
    details <- c(
      details,
      paste0(
        "Missing or incompatible R analysis packages: ",
        toString(study),
        ". Restore or install them in the selected analysis library: ",
        plan$library,
        ". Build tool installation leaves that library unchanged."
      )
    )
  }
  tools <- intersect(missing, plan$missing_tools)
  if (length(tools)) {
    target <- .build_install_target(tools)
    commands <- .build_install_commands(target)
    label <- if (any(missing %in% plan$renderer) && target$renv) {
      "Missing renv render packages: "
    } else {
      "Missing or incompatible packages: "
    }
    details <- c(
      details,
      paste0(label, toString(tools), ".\nLibrary: ", target$library)
    )
  }
  if (isTRUE(plan$missing_uv)) {
    commands <- c(commands, "projr::projr_uv_install()")
    details <- c(
      details,
      paste("uv is missing. Install to", .uv_managed_path())
    )
  }
  if (length(commands)) {
    details <- c(
      details,
      paste0("Install with:\n  ", paste(commands, collapse = "\n  "))
    )
  }
  list(
    available = available,
    missing = missing,
    install_cmds = commands,
    message = if (available) {
      "All required packages are installed."
    } else {
      paste(details, collapse = "\n")
    }
  )
}

.build_check_packages_engine <- function(
  profile = NULL,
  engines = .engine_get_auto(),
  output_run = TRUE
) {
  packages <- c(
    bookdown = "bookdown",
    quarto_project = "quarto",
    quarto_document = "quarto",
    notebook = "quarto",
    rmd = "rmarkdown"
  )
  required <- unname(packages[intersect(engines, names(packages))])
  if (.build_readme_rmd_render_check(output_run)) {
    required <- c(required, "rmarkdown")
    if (.build_readme_rmd_render_detect_pkg_use()) {
      required <- c(required, "pkgbuild")
    }
  }
  unique(required)
}

# GitHub uses curl and gitcreds from Imports. gh is an optional fallback.
.build_check_packages_remote <- function(
  sources = .yml_build_source_get(),
  bump_component = "patch",
  always_archive = TRUE,
  all_remotes = FALSE,
  preview = TRUE
) {
  remotes <- .yml_get(NULL)[["remotes"]]
  selected <- function(type) {
    if (all_remotes) {
      return(names(remotes[[type]]))
    }
    titles <- if (.build_get_output_run(bump_component)) {
      .dest_send_publish_titles(
        type,
        bump_component,
        FALSE,
        .dest_send_get_always_archive(type, always_archive)
      )
    }
    for (ref in names(sources)) {
      source <- sources[[ref]]
      if (
        source$type != type ||
          .source_is_direct(source) ||
          source$cue == "never"
      ) {
        next
      }
      if (
        source$cue == "if-empty" ||
          (!preview &&
            source$cue != "always" &&
            grepl("^[0-9]", source$version))
      ) {
        if (
          !is.null(.source_offline_status(source, ref, .source_hashes(source)))
        ) {
          next
        }
      }
      titles <- c(titles, source$title)
    }
    unique(titles)
  }
  hf <- selected("hf")
  uv <- if (!length(hf)) {
    FALSE
  } else if (preview) {
    # Only an approved build can probe Python for the HF client.
    python <- Sys.getenv("PROJR_PYTHON")
    candidates <- if (nzchar(python)) python else c("python3", "python")
    !any(nzchar(Sys.which(candidates)))
  } else {
    any(vapply(
      hf,
      function(title) {
        bucket <- .hf_is_bucket(remotes$hf[[title]])
        is.null(.hf_python_runner(bucket))
      },
      logical(1)
    ))
  }
  list(
    packages = as.character(c(
      if (length(selected("s3"))) "paws.storage",
      if (all_remotes && length(remotes$github)) "gh"
    )),
    uv = uv
  )
}

.build_check_packages_citations <- function(profile = NULL) {
  packages <- c(cff = "cffr", codemeta = "codemeta", "inst-citation" = "cffr")
  paths <- c(
    cff = "CITATION.cff",
    codemeta = "codemeta.json",
    "inst-citation" = "inst/CITATION"
  )
  selected <- .build_cite_get_yml(profile)
  selected <- selected[file.exists(.path_get(paths[selected]))]
  unique(unname(packages[selected]))
}
