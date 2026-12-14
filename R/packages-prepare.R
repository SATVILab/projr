#' Restore or install R analysis packages
#'
#' @description
#' `projr_packages_restore()` installs missing packages from the selected
#' lockfile without scanning the project. `projr_packages_install()` discovers
#' and installs missing dependencies, including new ones outside the lockfile.
#' Both operations use the active library and require no build selection.
#' Set `settings.r.library` to an existing path or `renv` to target a separate
#' study library or the selected renv profile's library. These operations
#' can change that library. Projr and its tools stay in the calling session.
#'
#' @details
#' Under `settings.r.packages.tool: auto`, restore uses renv for an renv
#' lockfile and pak for a pak lockfile. Install uses renv in an existing renv
#' project and pak elsewhere. Select `renvvv` explicitly for its restore or
#' install routines. These commands never initialize renv.
#'
#' The default `settings.r.packages.restore: missing` leaves existing versions
#' in place and reports differences. Use `exact` to also replace mismatched
#' versions. Neither mode removes unrelated packages. An incomplete operation
#' stops the call unless its `settings.r.packages.must-work` policy is false.
#' Successful installs can remain available after an error. Retry to pick up
#' what is still missing.
#'
#' @param profile Character vector of projr profiles. Defaults to the active
#'   selection.
#' @return Invisibly, a list with `tool`, `status` (complete, partial or
#'   failed), affected `packages` and any failure `reason`.
#' @export
#' @examples
#' \dontrun{
#' # Downloads packages and changes the active R library
#' projr_packages_restore()
#' projr_packages_install()
#' }
projr_packages_restore <- function(profile = NULL) {
  .packages_standalone("restore", function() .packages_run("restore"), profile)
}

#' @rdname projr_packages_restore
#' @export
projr_packages_install <- function(profile = NULL) {
  .packages_standalone("install", function() .packages_run("install"), profile)
}

.packages_prepare <- function(output_run) {
  selection <- .packages_selection(output_run)
  for (operation in c("restore", "install")) {
    if (isTRUE(selection[[operation]])) {
      .cli_step("R analysis packages: {operation}")
      .packages_record(operation, .packages_run(operation))
    }
  }
}

# Prefer the selected renv profile. Ordinary checkouts can retain both
# managed files after a change of snapshot tool.
.packages_restore_tool <- function(managed) {
  if (managed) {
    return("renv")
  }
  paths <- c(renv = ".projr/renv.lock", pak = ".projr/pkg.lock")
  available <- paths[file.exists(.path_get(paths))]
  if (length(available) > 1L) {
    result <- .packages_snapshot_success(projr_buildlog()$r_packages$snapshot)
    if (.is_string(result$lockfile) && result$lockfile %in% available) {
      return(names(available)[available == result$lockfile])
    }
    stop("Both lockfiles exist. Choose settings.r.packages.tool.")
  }
  if (length(available)) names(available) else "pak"
}

.packages_read_lock <- function(path, tool, candidate = FALSE) {
  if (!file.exists(path)) {
    stop("No suitable lockfile at ", basename(path), ".")
  }
  lock <- jsonlite::read_json(path)
  if (candidate) {
    # The candidate can be committed automatically. Check both repository
    # definitions and per-package URLs, without echoing a private address.
    urls <- grep("://", unlist(lock, use.names = FALSE), value = TRUE)
    sensitive <- paste0(
      "://[^/?#[:space:]]+@|[?&][^=&[:space:]]*",
      "(token|signature|sig|credential|password|secret|api[-_]?key|access[-_]?key)="
    )
    if (any(grepl(sensitive, urls, ignore.case = TRUE))) {
      stop(
        "A lockfile URL contains credentials. Configure authentication outside the URL."
      )
    }
    header <- if (tool == "pak") lock$lockfile_version else lock$R$Version
    if (length(header) != 1L || !(.is_string(header) || is.numeric(header))) {
      stop("Missing lockfile version.")
    }
  }
  if (tool == "pak") {
    records <- Filter(
      function(item) !identical(item$type, "deps"),
      lock$packages
    )
    pins <- vapply(records, function(item) item$version, "")
    names(pins) <- vapply(records, function(item) item$package, "")
    records <- lapply(records, function(item) item$metadata)
  } else {
    records <- lock$Packages
    pins <- vapply(records, function(item) item$Version, "")
    for (name in names(records)) {
      package <- records[[name]]$Package
      if ((candidate || !is.null(package)) && !identical(package, name)) {
        stop("Inconsistent package names in lockfile.")
      }
    }
  }
  if (
    !is.list(records) ||
      (tool == "pak" && !is.list(lock$packages)) ||
      (length(pins) && is.null(names(pins))) ||
      any(!grepl("^[A-Za-z][A-Za-z0-9.]*$", names(pins))) ||
      anyDuplicated(names(pins)) ||
      anyNA(pins) ||
      any(!grepl("^[0-9]+([.-][0-9]+)+$", pins))
  ) {
    stop("Invalid package records in ", basename(path), ".")
  }
  # GitHub releases can share a package version with later commits.
  commits <- vapply(records, function(record) record$RemoteSha %||% "", "")
  git <- grepl("^[0-9a-fA-F]{40}$", commits)
  if (any(git)) {
    attr(pins, "commits") <- stats::setNames(commits[git], names(pins)[git])
  }
  pins
}

.packages_mismatch <- function(versions, pins, libraries) {
  changed <- names(which(versions[names(pins)] != pins))
  reasons <- if (length(changed)) {
    stats::setNames(
      paste0(
        changed,
        " ",
        versions[changed],
        " installed, locked ",
        pins[changed]
      ),
      changed
    )
  }
  commits <- attr(pins, "commits")
  for (package in names(commits)) {
    if (is.na(versions[[package]])) {
      next
    }
    path <- find.package(package, lib.loc = libraries)
    actual <- read.dcf(file.path(path, "DESCRIPTION"), fields = "RemoteSha")[[
      1L
    ]]
    if (!identical(actual, commits[[package]])) {
      reasons[[package]] <- paste(
        package,
        "does not match locked commit",
        commits[[package]]
      )
    }
  }
  reasons
}

.packages_run <- function(operation) {
  settings <- .packages_settings()
  project <- as.character(.path_get())
  managed <- .packages_managed()
  tool <- settings$tool
  restore <- operation == "restore"
  run <- .build_user_state$current
  packages <- character()
  tryCatch(
    {
      if (tool == "auto") {
        tool <- if (restore) {
          .packages_restore_tool(managed)
        } else {
          .packages_snapshot_fallback()
        }
      }
      study <- if (!is.null(run)) run$r$library else .analysis_library()
      target <- if (!is.null(study)) {
        study
      } else if (managed) {
        renv::paths$library(project = project)
      } else {
        .libPaths()[[1L]]
      }
      libraries <- if (is.null(study)) {
        unique(c(target, .libPaths()))
      } else {
        c(study, .Library)
      }
      lockfile <- NULL
      if (restore) {
        lockfile <- as.character(.path_get(.packages_snapshot_target(
          tool,
          managed
        )))
        pins <- .packages_read_lock(lockfile, tool)
        packages <- names(pins)
      } else {
        packages <- .packages_dependencies(project, managed)
        if (!is.null(run)) {
          run$package_dependencies <- packages
        }
        pins <- run$package_pins
      }
      if (length(packages)) {
        .assert_detect(
          packages,
          "^[A-Za-z][A-Za-z0-9.]*$",
          TRUE,
          "package names"
        )
      }
      versions <- .build_package_versions(packages, libraries)
      requested <- names(versions)[is.na(versions)]
      if (restore && settings$restore == "exact") {
        requested <- union(
          requested,
          names(.packages_mismatch(versions, pins, libraries))
        )
      }
      error <- NULL
      if (length(requested)) {
        error <- tryCatch(
          {
            .packages_provision(
              tool,
              project,
              target,
              requested,
              lockfile,
              exclude = setdiff(packages, requested)
            )
            NULL
          },
          error = conditionMessage
        )
      }
      if (
        is.null(study) &&
          dir.exists(target) &&
          !identical(target, .libPaths()[[1L]])
      ) {
        .libPaths(libraries, include.site = FALSE)
        if (!is.null(run)) run$libraries <- .libPaths()
      }
      # Some tools signal success even when every attempt failed. Check the
      # actual files, including any restored pins affected by later installs.
      versions <- .build_package_versions(
        union(packages, names(pins)),
        libraries
      )
      missing <- names(versions)[is.na(versions)]
      differences <- .packages_mismatch(versions, pins, libraries)
      affected <- union(missing, names(differences))
      if (!length(affected) && is.null(error)) {
        if (restore && !is.null(run)) {
          run$package_pins <- pins
        }
        return(list(status = "complete", tool = tool, packages = requested))
      }
      reason <- c(
        if (length(missing)) "Unavailable packages",
        differences,
        error
      )
      list(
        status = if (any(!is.na(versions))) "partial" else "failed",
        tool = tool,
        packages = if (length(affected)) affected else requested,
        reason = paste(reason, collapse = ". ")
      )
    },
    error = function(e) {
      list(
        status = "failed",
        tool = tool,
        packages = packages,
        reason = conditionMessage(e)
      )
    }
  )
}

.packages_provision <- function(
  tool,
  project,
  library,
  packages,
  lockfile,
  exclude
) {
  if (tool != "pak") {
    .packages_renv_paths(project)
  }
  # pak installs an entire plan. Retain the original records and URLs of
  # missing packages without replacing already available versions.
  if (tool == "pak" && !is.null(lockfile) && length(exclude)) {
    plan <- jsonlite::read_json(lockfile)
    plan$packages <- Filter(
      function(item) item$package %in% packages,
      plan$packages
    )
    lockfile <- tempfile(fileext = ".lock")
    on.exit(unlink(lockfile), add = TRUE)
    jsonlite::write_json(plan, lockfile, auto_unbox = TRUE, null = "null")
  }
  provision <- function(
    tool,
    project,
    library,
    packages,
    lockfile,
    exclude,
    libraries,
    opts
  ) {
    .libPaths(libraries, include.site = FALSE)
    options(opts)
    options(
      renv.config.auto.snapshot = FALSE,
      renv.config.activate.prompt = FALSE
    )
    Sys.unsetenv("RENV_PYTHON")
    Sys.setenv(PKG_SYSREQS = "false")
    if (tool == "pak") {
      # pak starts its own worker with the current project profile.
      setwd(tempdir())
      if (!is.null(lockfile)) {
        pak::lockfile_install(lockfile, lib = library, update = FALSE)
      } else {
        pak::pkg_install(packages, lib = library, ask = FALSE)
      }
    } else if (tool == "renvvv") {
      args <- list(project = project, library = library)
      if (!is.null(lockfile)) {
        restore <- getExportedValue("renvvv", "renv3_restore")
        restore(
          args_restore = c(args, list(lockfile = lockfile)),
          args_install = args,
          skip = exclude,
          backend = "native",
          prompt = FALSE,
          binary_policy = NULL,
          prefer_cache = FALSE
        )
      } else {
        install <- getExportedValue("renvvv", "renv3_install")
        install(
          packages,
          args_install = args,
          prompt = FALSE,
          backend = "native"
        )
      }
    } else if (!is.null(lockfile)) {
      renv::restore(
        project = project,
        library = library,
        lockfile = lockfile,
        packages = packages,
        exclude = exclude,
        transactional = FALSE,
        prompt = FALSE
      )
    } else {
      renv::install(
        packages,
        project = project,
        library = library,
        transactional = FALSE,
        prompt = FALSE
      )
    }
    TRUE
  }
  environment(provision) <- baseenv()
  opts <- options()
  opts <- opts[startsWith(names(opts), "renv.") | names(opts) == "repos"]
  .rscript_call(
    provision,
    list(
      tool,
      project,
      library,
      packages,
      lockfile,
      exclude,
      .libPaths(),
      opts
    ),
    vanilla = TRUE
  )
}
