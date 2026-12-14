# Settings describe how to prepare the analysis, independently of which
# operations a development or production build has selected.
.packages_settings <- function(profile = NULL) {
  config <- .yml_get(profile)
  key <- "settings.r.packages"
  r <- config[["settings"]][["r"]]
  settings <- r[["packages"]]
  if ("packages" %in% names(r) && is.null(names(settings))) {
    stop(key, " must be a YAML mapping.", call. = FALSE)
  }
  choices <- list(
    tool = c("auto", "renv", "renvvv", "pak"),
    restore = c("missing", "exact"),
    install = "missing",
    snapshot = c("pre-and-post", "pre", "post")
  )
  .yml_check_remote_mapping(settings, key, c(names(choices), "must-work"))
  for (name in names(choices)) {
    value <- if (name %in% names(settings)) {
      settings[[name]]
    } else {
      choices[[name]][[1L]]
    }
    .assert_in_single(value, choices[[name]], TRUE, paste0(key, ".", name))
    settings[[name]] <- value
  }

  operations <- c("restore", "install", "snapshot")
  policy <- if ("must-work" %in% names(settings)) {
    settings[["must-work"]]
  } else {
    "auto"
  }
  overrides <- paste0(key, ".must-work")
  if (is.list(policy)) {
    if (is.null(names(policy))) {
      stop(
        overrides,
        " must be auto, true, false or a YAML mapping.",
        call. = FALSE
      )
    }
    .yml_check_remote_mapping(policy, overrides, operations)
  } else {
    policy <- stats::setNames(rep(list(policy), length(operations)), operations)
  }
  for (name in operations) {
    value <- if (name %in% names(policy)) policy[[name]] else "auto"
    if (!identical(value, "auto")) {
      .assert_flag(value, TRUE, paste0(overrides, ".", name))
    }
    policy[[name]] <- value
  }
  settings[["must-work"]] <- policy[operations]
  settings
}

.packages_selection <- function(output_run, profile = NULL) {
  mode <- if (output_run) "build" else "dev"
  key <- paste0(mode, ".r-packages")
  group <- .yml_get(profile)[[mode]]
  selection <- group[["r-packages"]]
  if ("r-packages" %in% names(group) && is.null(names(selection))) {
    stop(key, " must be a YAML mapping.", call. = FALSE)
  }
  .yml_check_remote_mapping(
    selection,
    key,
    c("restore", "install", if (output_run) "snapshot")
  )
  for (name in names(selection)) {
    .assert_flag(selection[[name]], TRUE, paste0(key, ".", name))
  }
  selection
}

.packages_enabled <- function(operation, output_run) {
  .packages_selection(output_run)[[operation]] %||%
    (output_run && operation == "snapshot")
}

.packages_results <- function() {
  .build_user_state$current$r_packages
}

.packages_complete <- function() {
  results <- .packages_results()
  for (name in c("restore", "install")) {
    result <- results[[name]]
    if (!is.null(result) && result$status != "complete") return(FALSE)
  }
  TRUE
}

# Build records may be committed. Exclude repository URLs, local paths and
# credential values from tool diagnostics.
.packages_diagnostic <- function(text) {
  if (!length(text)) {
    return(NULL)
  }
  text <- paste(text, collapse = " ")
  text <- gsub("[[:alpha:]]+://[^[:space:]]+", "<url>", text)
  text <- gsub("([A-Za-z]:)?[/\\\\][^[:space:]]+", "<path>", text)
  text <- sub(
    "(?i)(token|password|authorization|secret|bearer|api.key|pat)[ :=]+.*",
    "[redacted]",
    text,
    perl = TRUE
  )
  substr(gsub("[[:space:]]+", " ", text), 1L, 500L)
}

.packages_record <- function(
  operation,
  result,
  phase = NULL,
  standalone = FALSE
) {
  run <- .build_user_state$current
  result$reason <- .packages_diagnostic(result$reason)
  if (!standalone && !is.null(run)) {
    if (is.null(phase)) {
      run$r_packages[[operation]] <- result
    } else {
      run$r_packages[[operation]][[phase]] <- result
    }
  }
  label <- paste(
    c("R package", operation, phase, result$status),
    collapse = " "
  )
  if (result$status %in% c("complete", "skipped")) {
    .cli_debug("{label} ({result$tool})")
    return(invisible(result))
  }
  detail <- paste(c(result$reason, result$packages), collapse = ", ")
  message <- paste0(label, " (", result$tool, "): ", detail)
  policy <- .packages_settings()[["must-work"]][[operation]]
  if (isTRUE(policy) || (standalone && !isFALSE(policy))) {
    stop(message, call. = FALSE)
  }
  if (standalone || is.null(run)) {
    warning(message, call. = FALSE)
  } else {
    .cli_debug("{message}")
    run$package_warnings <- c(run$package_warnings, message)
  }
  invisible(result)
}

.packages_standalone <- function(operation, run, profile) {
  if (!is.null(profile)) {
    .assert_chr(profile, TRUE)
    previous <- .set_envvar(c(PROJR_PROFILE = paste(profile, collapse = ",")))
    on.exit(.set_envvar(previous), add = TRUE)
  }
  root <- .path_project_root(FALSE) %||% getwd()
  old_dir <- setwd(root)
  on.exit(setwd(old_dir), add = TRUE)
  initial <- .config_scope(.config_live(root))
  on.exit(initial(), add = TRUE, after = FALSE)
  restore_environment <- .build_env_start(ignore = FALSE)
  on.exit(restore_environment(), add = TRUE, after = FALSE)
  restore_config <- .config_scope(.config_live())
  on.exit(restore_config(), add = TRUE, after = FALSE)
  .packages_settings()
  libraries <- .libPaths()
  on.exit(.libPaths(libraries, include.site = FALSE), add = TRUE, after = FALSE)
  restore_library <- .build_renv_library_start()
  on.exit(restore_library(), add = TRUE, after = FALSE)
  .packages_record(operation, run(), standalone = TRUE)
}

.packages_dependencies <- function(project, managed) {
  run <- .build_user_state$current
  # The pre-build snapshot can reuse the install scan. A post-build
  # snapshot must discover changes made by scripts and hooks.
  if (!is.null(run$package_dependencies)) {
    dependencies <- run$package_dependencies
    run$package_dependencies <- NULL
    return(dependencies)
  }
  description <- file.path(project, "DESCRIPTION")
  desc <- if (file.exists(description)) {
    read.dcf(
      description,
      fields = c("Package", "Config/renv/snapshot/include-self")
    )[1L, ]
  }
  type <- if (managed) {
    renv::settings$snapshot.type(project = project)
  } else if (!is.null(desc) && !is.na(desc[["Package"]])) {
    "explicit"
  } else {
    "implicit"
  }
  if (type == "all") {
    return(NULL)
  }
  if (type == "custom") {
    filter <- getOption("renv.snapshot.filter")
    if (is.character(filter)) {
      filter <- eval(str2lang(filter), envir = .GlobalEnv)
    }
    if (!is.function(filter)) {
      stop("A custom renv snapshot needs a renv.snapshot.filter function.")
    }
    packages <- filter(project)
  } else {
    path <- if (type == "explicit") description else project
    if (!file.exists(path)) {
      stop("Explicit dependency discovery requires DESCRIPTION.", call. = FALSE)
    }
    packages <- renv::dependencies(
      path = path,
      root = project,
      dev = managed && renv::settings$snapshot.dev(project = project),
      progress = FALSE,
      errors = "fatal"
    )$Package
  }
  ignored <- c(
    "R",
    if (managed) renv::settings$ignored.packages(project = project)
  )
  if (!is.null(desc)) {
    include <- desc[["Config/renv/snapshot/include-self"]]
    include_self <- if (is.na(include)) {
      identical(desc[["Package"]], "renv") ||
        file.exists(file.path(project, "inst", "golem-config.yml"))
    } else {
      include %in% c("TRUE", "True", "true", "T", "1")
    }
    if (isTRUE(getOption("renv.snapshot.ignore.self", !include_self))) {
      ignored <- c(ignored, desc[["Package"]])
    }
  }
  setdiff(c(as.character(packages), if (managed) "renv"), ignored)
}

# Native renv and renvvv may update existing activation code on restore and
# snapshot, and the project's build ignores on snapshot. These are in-place writes.
.packages_renv_paths <- function(project, snapshot = FALSE) {
  folder <- Sys.getenv("RENV_PATHS_RENV", "renv")
  activation <- as.character(fs::path_abs(
    file.path(folder, "activate.R"),
    start = project
  ))
  if (file.exists(activation) || fs::link_exists(activation)) {
    .project_write_path(activation, project)
    .path_check_no_links(
      project,
      as.character(fs::path_rel(activation, project))
    )
  }
  if (snapshot) {
    .project_write_path(file.path(project, ".Rbuildignore"), project)
    .path_check_no_links(project, ".Rbuildignore")
  }
  invisible(NULL)
}

.packages_tool <- function(
  operation,
  tool = .packages_settings()$tool,
  managed = .packages_managed()
) {
  if (tool != "auto") {
    return(tool)
  }
  if (operation == "restore") {
    return(.packages_restore_tool(managed))
  }
  if (operation == "snapshot" && .packages_renvvv_available()) {
    return("renvvv")
  }
  .packages_snapshot_fallback()
}
