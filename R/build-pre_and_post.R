# ============================
# Pre/post # nolint: commented_code_linter.
# ============================

# renv
.build_renv_snapshot <- function(output_run, phase = "pre") {
  mode <- if (output_run) .yml_renv_get(NULL)
  if (!.build_renv_snapshot_check(output_run, mode)) {
    return(invisible(FALSE))
  }
  project <- as.character(.path_get())
  # A post-only snapshot still needs a dependency check before scripts run.
  if (phase == "post" && mode == "pre") {
    return(invisible(FALSE))
  }
  packages <- .build_renv_packages(project)
  if (phase == "pre" && mode == "post") {
    return(invisible(FALSE))
  }
  .cli_step("Snapshotting renv dependencies")
  # renv's missing-package menu can be interactive even with prompt = FALSE.
  # Carry the caller's libraries and renv options into a noninteractive R.
  write_snapshot <- function(project, packages, libraries, opts) {
    .libPaths(libraries)
    options(opts)
    renv::snapshot(
      project = project,
      packages = packages,
      library = libraries,
      prompt = FALSE
    )
    TRUE
  }
  environment(write_snapshot) <- baseenv()
  opts <- options()
  opts <- opts[startsWith(names(opts), "renv.") | names(opts) == "repos"]
  .rscript_call(
    write_snapshot,
    list(project, packages, .libPaths(), opts),
    vanilla = TRUE
  )
  invisible(TRUE)
}

.build_renv_snapshot_check <- function(output_run, mode = .yml_renv_get(NULL)) {
  if (!output_run || .is_test()) {
    return(FALSE)
  }
  mode != "never" &&
    (.renv_detect() || file.exists(.path_get("renv", "activate.R")))
}

.build_renv_packages <- function(project) {
  type <- renv::settings$snapshot.type(project = project)
  if (type == "all") {
    return(NULL)
  }
  description <- file.path(project, "DESCRIPTION")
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
    packages <- if (file.exists(path)) {
      renv::dependencies(
        path = path,
        root = project,
        dev = renv::settings$snapshot.dev(project = project),
        progress = FALSE,
        errors = renv::config$dependency.errors()
      )$Package
    }
  }
  packages <- unique(c(packages, "renv"))
  ignored <- renv::settings$ignored.packages(project = project)
  if (file.exists(description)) {
    desc <- read.dcf(
      description,
      fields = c("Package", "Config/renv/snapshot/include-self")
    )[1L, ]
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
  required <- setdiff(packages, ignored)
  missing <- setdiff(
    required,
    basename(find.package(required, lib.loc = .libPaths(), quiet = TRUE))
  )
  if (length(missing)) {
    stop(
      "Missing renv snapshot dependencies: ",
      paste(sort(missing), collapse = ", "),
      ". Install them in the project library before building. See renv::dependencies() for their sources.",
      call. = FALSE
    )
  }
  packages
}

# commit
.build_git_commit <- function(
  output_run,
  bump_component,
  version_run_on_list,
  stage,
  msg
) {
  # exit early if required
  if (!.build_git_check(output_run)) {
    return(invisible(FALSE))
  }
  if (!.git_repo_check_exists()) {
    stop("Git commits requested but no Git directory found")
  }

  msg <- .build_git_commit_get_msg(msg, stage)

  # commit
  result <- .git_commit_all(
    msg = msg,
    add_untracked = .yml_git_get_add_untracked(NULL)
  )
  if (!isFALSE(result)) {
    .cli_info("Created Git commit for the {stage} stage")
  }
  invisible(result)
}

.build_git_commit_get_msg <- function(msg, stage) {
  if (stage == "pre") {
    "Snapshot pre-build"
  } else {
    paste0(
      "Build v",
      projr_version_get(),
      ": ",
      trimws(msg)
    )
  }
}

.build_git_check <- function(output_run) {
  output_run && .yml_git_get_commit(NULL)
}

# commit
.build_git_push <- function(output_run) {
  if (!output_run || !.yml_git_get_push(NULL)) {
    return(invisible(FALSE))
  }
  if (!.git_repo_check_exists()) {
    stop("No git repository detected but needed based on settings")
  }
  if (!.git_remote_check_upstream()) {
    warning("No upstream remote detected")
  }
  .cli_step("Pushing to Git remote")
  .git_push()
  invisible(TRUE)
}
