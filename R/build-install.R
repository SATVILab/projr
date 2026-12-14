# This policy covers only tools needed by selected build steps.
.build_install_policy <- function(profile = NULL) {
  settings <- .yml_get(profile)[["settings"]][["build-dependencies"]]
  .yml_check_remote_mapping(settings, "settings.build-dependencies", "install")
  policy <- settings[["install"]] %||% "ask"
  .assert_in_single(
    policy,
    c("ask", "always", "never"),
    TRUE,
    nm = "settings.build-dependencies.install"
  )
  if (!is.null(getOption("projr.reproduce.session"))) {
    return("never")
  }
  override <- .get_env_var_formatted("PROJR_AUTO_INSTALL")
  if (.is_var_string_true(override)) {
    return("always")
  }
  if (override %in% c("false", "f", "0", "no", "n")) {
    return("never")
  }
  policy
}

.build_locked_packages <- function(lockfile = .renv_lockfile_path_get()) {
  if (file.exists(lockfile)) jsonlite::read_json(lockfile)$Packages
}

.build_install_target <- function(packages) {
  project <- as.character(.path_get())
  if (!is.null(.analysis_library())) {
    return(list(packages = packages, library = .libPaths()[[1L]], renv = FALSE))
  }
  lockfile <- .renv_lockfile_path_get()
  renv <- file.exists(lockfile) ||
    file.exists(file.path(project, "renv", "activate.R"))
  library <- if (renv) {
    renv::paths$library(project = project)
  } else {
    .libPaths()[[1L]]
  }
  list(
    packages = packages,
    project = project,
    library = library,
    renv = renv,
    lockfile = lockfile,
    locked = .build_locked_packages(lockfile)
  )
}

# Construct calls from package names and paths, never by parsing project text.
# The manual commands and the operations we run with consent are identical.
.build_install_calls <- function(target) {
  packages <- target$packages
  if (!length(packages)) {
    return(list())
  }
  library <- target$library
  if (!target$renv) {
    return(list(bquote(utils::install.packages(.(packages), lib = .(library)))))
  }
  project <- target$project
  pinned <- intersect(packages, names(target$locked))
  other <- setdiff(packages, pinned)
  calls <- list()
  if (length(pinned)) {
    calls$restore <- bquote(renv::restore(
      packages = .(pinned),
      project = .(project),
      library = .(library),
      lockfile = .(target$lockfile),
      prompt = FALSE
    ))
  }
  if (length(other)) {
    calls$install <- bquote(renv::install(
      .(other),
      project = .(project),
      library = .(library),
      prompt = FALSE
    ))
  }
  calls
}

.build_install_commands <- function(target) {
  vapply(
    .build_install_calls(target),
    deparse1,
    character(1),
    USE.NAMES = FALSE
  )
}

.build_install_tools <- function(packages, uv) {
  if (length(packages)) {
    target <- .build_install_target(packages)
    for (operation in .build_install_calls(target)) {
      eval(operation)
    }
    if (
      target$renv &&
        dir.exists(target$library) &&
        !identical(target$library, .libPaths()[[1L]])
    ) {
      .libPaths(c(target$library, .libPaths()), include.site = FALSE)
      run <- .build_user_state$current
      if (!is.null(run)) run$libraries <- .libPaths()
    }
    for (package in intersect(packages, names(target$locked))) {
      version <- target$locked[[package]]$Version
      if (
        !identical(
          .build_package_versions(package, target$library)[[1L]],
          version
        )
      ) {
        stop(
          "Could not restore ",
          package,
          " at locked version ",
          version,
          ".",
          call. = FALSE
        )
      }
    }
  }
  if (uv) {
    .uv_install()
  }
  invisible(NULL)
}

.build_install_ask <- function(message) {
  answer <- readline(paste0(
    message,
    "\nInstall these build requirements now? [y/N] "
  ))
  .is_var_string_true(answer)
}

.build_check_packages_available <- function(output_run, engines = NULL, ...) {
  current <- .build_package_plan(output_run, engines, ..., preview = FALSE)
  status <- .build_package_report(current)
  if (length(current$blocked) || length(current$missing_analysis)) {
    stop(status$message, call. = FALSE)
  }
  preview <- if (!output_run) .build_production_preview()
  extra <- setdiff(preview$missing_tools, current$missing_tools)
  extra_uv <- isTRUE(preview$missing_uv) && !current$missing_uv
  policy <- .build_install_policy()
  offer <- if (output_run && .packages_enabled("snapshot", output_run)) {
    .packages_snapshot_offer(policy)
  }
  if (!status$available || length(extra) || extra_uv || !is.null(offer)) {
    info <- if (!status$available) status$message
    if (length(extra) || extra_uv) {
      preview$missing <- extra
      preview$missing_uv <- extra_uv
      info <- c(
        info,
        "For production only (optional):",
        .build_package_report(preview)$message
      )
    }
    message <- paste(c(info, offer), collapse = "\n")
    interactive <- policy == "ask" &&
      .is_interactive_and_not_test() &&
      isTRUE(getOption("projr.prompt_install", TRUE))
    approved <- policy == "always" ||
      (interactive && .build_install_ask(message))
    if (approved) {
      if (!interactive) {
        .cli_info("{message}")
      }
      if (!status$available) {
        tryCatch(
          .build_install_tools(current$missing, current$missing_uv),
          error = function(e) {
            stop(
              "Build tool installation failed: ",
              conditionMessage(e),
              "\n",
              status$message,
              call. = FALSE
            )
          }
        )
        current <- .build_package_status(current)
        status <- .build_package_report(current)
      }
      if (status$available && !is.null(offer)) {
        .packages_snapshot_install()
      }
      if (status$available && (length(extra) || extra_uv)) {
        tryCatch(
          {
            .build_install_tools(extra, extra_uv)
            remaining <- .build_package_status(preview)
            if (length(remaining$missing_tools) || remaining$missing_uv) {
              .cli_info(
                "Production requirements still unavailable: {.build_package_report(remaining)$message}"
              )
            }
          },
          error = function(e) {
            .cli_info("Production installation failed: {conditionMessage(e)}")
          }
        )
        # A production-only install can change shared dependencies.
        status <- .build_package_report(.build_package_status(current))
      }
    } else if (!interactive && status$available) {
      .cli_info("{message}")
    }
    if (!status$available) {
      stop(
        status$message,
        "\nFor programmatic access, use projr::projr_build_check_packages()$install_cmds.",
        call. = FALSE
      )
    }
  }
  if (output_run) {
    run <- .build_user_state$current
    if (!is.null(run)) {
      versions <- as.list(current$versions)
      if (current$uv) {
        versions$uv <- .uv_version(current$uv_path)
      }
      run$build_tools <- versions
    }
  }
  invisible(output_run)
}
