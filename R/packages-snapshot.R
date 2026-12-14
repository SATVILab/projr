#' Record the R packages needed by an analysis
#'
#' Create one snapshot using the active analysis library, regardless of the
#' build selection or snapshot timing. An incomplete result preserves the
#' last good lockfile and stops the call unless
#' `settings.r.packages.must-work.snapshot` is false.
#'
#' @details Under `settings.r.packages.tool: auto`, projr prefers renvvv with
#' `renv3_snapshot()`. If unavailable, it uses renv for an existing renv
#' project and pak otherwise. Both renv tools record installed versions in
#' the active renv lockfile or, outside renv, in `.projr/renv.lock`. A pak
#' lockfile at `.projr/pkg.lock` describes a resolved installation plan.
#' Snapshotting does not initialize renv or install analysis dependencies.
#' With `settings.r.library` set to an existing path or `renv`, installed
#' versions come from the study and system libraries.
#' @param profile Character vector of projr profiles. Defaults to the active
#'   selection.
#' @return Invisibly, a list with the tool, status and, on success, relative
#'   lockfile path and SHA-256. Projects without R dependencies are skipped.
#' @export
#' @examples
#' \dontrun{
#' # Writes a lockfile for an analysis and can require network access
#' projr_packages_snapshot()
#' }
projr_packages_snapshot <- function(profile = NULL) {
  .packages_standalone(
    "snapshot",
    function() {
      offer <- .packages_snapshot_offer(.build_install_policy())
      if (!is.null(offer) && .build_install_ask(offer)) {
        .packages_snapshot_install()
      }
      .packages_snapshot()
    },
    profile
  )
}

.packages_managed <- function() {
  .renv_detect() || file.exists(.path_get("renv", "activate.R"))
}

.packages_snapshot_target <- function(tool, managed = .packages_managed()) {
  if (tool == "pak") {
    return(".projr/pkg.lock")
  }
  if (!managed) {
    return(".projr/renv.lock")
  }
  path <- .project_write_path(.renv_lockfile_path_get())
  as.character(fs::path_rel(path, .path_get()))
}

# A session-local install must never change the project's pinned packages.
.packages_snapshot_library <- function() file.path(tempdir(), "projr-tools")

.packages_snapshot_tools <- function() {
  c(.packages_snapshot_library(), .libPaths())
}

.packages_renvvv_available <- function() {
  # Check the export on disk. An upgrade can leave an old namespace loaded.
  path <- find.package(
    "renvvv",
    lib.loc = .packages_snapshot_tools(),
    quiet = TRUE
  )
  if (!length(path)) {
    return(FALSE)
  }
  tryCatch(
    {
      info <- readRDS(file.path(path, "Meta", "nsInfo.rds"))
      "renv3_snapshot" %in% info$exports
    },
    error = function(e) FALSE
  )
}

.packages_snapshot_fallback <- function() {
  if (.packages_managed()) "renv" else "pak"
}

.packages_snapshot_offer <- function(policy) {
  if (
    policy == "never" ||
      !.is_interactive_and_not_test() ||
      !isTRUE(getOption("projr.prompt_install", TRUE)) ||
      .packages_settings()$tool != "auto" ||
      .packages_renvvv_available()
  ) {
    return(NULL)
  }
  paste0(
    "Optional snapshot tool: install renvvv v0.13.0 from ",
    "MiguelRodo/renvvv on GitHub in the temporary session library ",
    .packages_snapshot_library(),
    ". Otherwise use ",
    .packages_snapshot_fallback(),
    "."
  )
}

.packages_snapshot_install <- function() {
  library <- .packages_snapshot_library()
  tryCatch(
    {
      fs::dir_create(library)
      utils::install.packages(
        "https://github.com/MiguelRodo/renvvv/archive/refs/tags/v0.13.0.tar.gz",
        lib = library,
        repos = NULL,
        type = "source"
      )
      if (!.packages_renvvv_available()) {
        stop("renv3_snapshot() is unavailable.")
      }
    },
    error = function(e) {
      .cli_info(
        "Could not install renvvv. Using {.packages_snapshot_fallback()}."
      )
    }
  )
}

.build_renv_snapshot <- function(output_run, phase = "pre") {
  if (
    !output_run ||
      .is_test() ||
      !.packages_enabled("snapshot", output_run)
  ) {
    return(invisible(FALSE))
  }
  timing <- .packages_settings()$snapshot
  if (phase == "post" && timing == "pre") {
    return(invisible(FALSE))
  }
  run <- .build_user_state$current
  if (phase == "post" && !is.null(run)) {
    run$package_dependencies <- NULL
  }
  result <- .packages_snapshot(check_only = phase == "pre" && timing == "post")
  if (is.null(result)) {
    return(invisible(FALSE))
  }
  .packages_record("snapshot", result, phase)
  invisible(result$status == "complete")
}

.packages_snapshot <- function(check_only = FALSE) {
  tool <- .packages_settings()$tool
  if (tool == "auto") {
    tool <- if (.packages_renvvv_available()) {
      "renvvv"
    } else {
      .packages_snapshot_fallback()
    }
  }
  # Keep native renv's early check even for a post-only snapshot.
  # renvvv does its own discovery once, at the selected phase.
  if (check_only && tool != "renv") {
    return(NULL)
  }
  result <- list(
    tool = tool,
    kind = if (tool == "pak") "installation-plan" else "installed-library"
  )
  tryCatch(
    {
      if (!.packages_complete()) {
        stop("Incomplete R package preparation. Preserving intended pins.")
      }
      project <- as.character(.path_get())
      managed <- .packages_managed()
      libraries <- .analysis_libraries()
      if (tool == "renvvv") {
        if (!.packages_renvvv_available()) {
          stop("Install renvvv with renv3_snapshot().")
        }
        packages <- NULL
      } else {
        packages <- .packages_dependencies(project, managed)
        base <- rownames(utils::installed.packages(
          lib.loc = .Library,
          priority = "base"
        ))
        if (tool == "pak" && is.null(packages)) {
          packages <- rownames(utils::installed.packages(lib.loc = libraries))
        }
        if (!is.null(packages)) {
          packages <- setdiff(packages, base)
          if (!length(packages)) {
            if (check_only) {
              return(NULL)
            }
            return(c(result, list(status = "skipped")))
          }
        }
        if (tool == "renv" && length(packages)) {
          found <- find.package(packages, lib.loc = libraries, quiet = TRUE)
          missing <- setdiff(packages, basename(found))
          if (length(missing)) {
            result$packages <- missing
            stop("Missing renv snapshot dependencies")
          }
        }
      }

      if (check_only) {
        return(NULL)
      }
      .packages_snapshot_write(result, project, managed, libraries, packages)
    },
    error = function(e) {
      result$status <- "failed"
      result$reason <- .packages_diagnostic(conditionMessage(e))
      result
    }
  )
}

.packages_snapshot_write <- function(
  result,
  project,
  managed,
  libraries,
  packages
) {
  tool <- result$tool
  path <- .packages_snapshot_target(tool, managed)
  target <- .project_write_path(file.path(project, path))
  .path_check_no_links(project, path)
  if (dir.exists(target)) {
    stop("The lockfile is a directory.")
  }
  fs::dir_create(dirname(target))
  stage <- .dir_create_private(".snapshot-", dirname(target))
  on.exit(unlink(stage, recursive = TRUE, expand = FALSE))
  candidate <- file.path(stage, basename(path))
  .cli_step("Snapshotting R dependencies with {tool}")
  if (tool == "pak") {
    .packages_snapshot_pak(project, managed, packages, candidate)
  } else {
    .packages_renv_paths(project, snapshot = TRUE)
    # Both renv implementations retain platform-specific pins from an existing file.
    if (
      file.exists(target) &&
        !file.copy(target, candidate, copy.mode = FALSE)
    ) {
      stop("Cannot stage the previous snapshot.")
    }
    report <- .packages_snapshot_renv(
      tool,
      project,
      managed,
      libraries,
      packages,
      candidate
    )
    if (report$status != "complete") {
      result$status <- report$status
      result$omitted <- names(report$omitted)
      result$unresolved <- lapply(report$unresolved, .packages_diagnostic)
      result$packages <- union(result$omitted, names(result$unresolved))
      result$reason <- .packages_diagnostic(c(
        report$snapshot_error,
        report$omitted,
        unlist(result$unresolved)
      )) %||%
        "Incomplete renvvv snapshot"
      return(result)
    }
  }

  .path_check_no_links(project, c(path, fs::path_rel(candidate, project)))
  records <- .packages_read_lock(candidate, tool, candidate = TRUE)
  if (!all(packages %in% names(records))) {
    stop("Incomplete R lockfile.")
  }
  if (!length(records) && !managed) {
    return(c(result, list(status = "skipped")))
  }
  if (
    !is.null(.build_user_state$current) &&
      .build_git_check(TRUE) &&
      nrow(.git_check_ignored(setdiff(path, .git_tracked_paths(path))))
  ) {
    stop(
      "Git ignores ",
      path,
      ". Update the ignore rules before snapshotting."
    )
  }
  sha256 <- .environment_lock_hash(candidate)
  run <- .build_user_state$current
  if (!is.null(run)) {
    run$build_tools[[tool]] <- .build_package_versions(
      tool,
      .packages_snapshot_tools()
    )[[1L]]
  }
  if (!file.rename(candidate, .project_write_path(target))) {
    stop("Cannot replace the R lockfile.")
  }
  c(result, list(status = "complete", lockfile = path, sha256 = sha256))
}

.packages_snapshot_pak <- function(project, managed, packages, candidate) {
  if (
    !length(find.package(
      "pak",
      lib.loc = .packages_snapshot_tools(),
      quiet = TRUE
    ))
  ) {
    stop("Install pak to create pkg.lock.")
  }
  if (any(!grepl("^[A-Za-z][A-Za-z0-9.]*$", packages))) {
    stop("Invalid package name.")
  }
  refs <- if (!managed && !is.null(.build_package_name())) {
    paste0("deps::", fs::path_rel(project, dirname(candidate)))
  } else {
    packages
  }
  # A populated target library can omit already-installed dependencies.
  empty <- file.path(dirname(candidate), "library")
  fs::dir_create(empty)
  # A fresh pak worker reads the working directory's .Rprofile.
  with_dir(
    dirname(candidate),
    pak::lockfile_create(refs, lockfile = candidate, lib = empty)
  )
}

.packages_snapshot_renv <- function(
  tool,
  project,
  managed,
  libraries,
  packages,
  candidate
) {
  write_snapshot <- function(
    tool,
    project,
    managed,
    libraries,
    packages,
    candidate,
    profile,
    tools,
    opts
  ) {
    .libPaths(tools, include.site = FALSE)
    options(opts)
    options(renv.config.snapshot.validate = TRUE)
    # The Python manager owns requirements.txt, independently of R snapshots.
    Sys.unsetenv("RENV_PYTHON")
    Sys.setenv(RENV_PATHS_LOCKFILE = candidate)
    if (!managed) {
      Sys.unsetenv(c("RENV_PROJECT", "RENV_PROFILE"))
    }
    if (!identical(renv::paths$lockfile(project = project), candidate)) {
      stop("Wrong renv lockfile destination.")
    }
    if (tool == "renvvv") {
      snapshot <- getExportedValue(tool, "renv3_snapshot")
      report <- snapshot(
        project = project,
        profile = profile,
        library = libraries,
        packages = NULL
      )
      if (
        !identical(report$lockfile, candidate) ||
          !report$status %in% c("complete", "partial", "failed") ||
          (report$status == "complete" &&
            !identical(report$candidate, candidate))
      ) {
        stop("Invalid renvvv snapshot result.")
      }
      return(report[c("status", "omitted", "unresolved", "snapshot_error")])
    }
    # Avoid renv infrastructure writes in ordinary projects.
    renv::snapshot(
      project = if (managed) project else dirname(candidate),
      packages = packages,
      library = libraries,
      lockfile = candidate,
      prompt = FALSE
    )
    list(status = "complete")
  }
  environment(write_snapshot) <- baseenv()
  opts <- options()
  opts <- opts[startsWith(names(opts), "renv.") | names(opts) == "repos"]
  .rscript_call(
    write_snapshot,
    list(
      tool,
      project,
      managed,
      libraries,
      packages,
      candidate,
      .profile_renv_record(),
      .packages_snapshot_tools(),
      opts
    ),
    vanilla = TRUE
  )
}

.packages_snapshot_success <- function(snapshot) {
  for (phase in c("post", "pre")) {
    if (identical(snapshot[[phase]]$status, "complete")) {
      return(snapshot[[phase]])
    }
  }
  NULL
}

# Scripts can edit a pre-build snapshot, and the post-build attempt can
# fail. Only offer replay of the exact lockfile validated by the writer.
.packages_snapshot_verify <- function() {
  snapshot <- .packages_results()$snapshot
  for (phase in c("post", "pre")) {
    record <- snapshot[[phase]]
    if (!identical(record$status, "complete")) {
      next
    }
    path <- .path_get(record$lockfile)
    valid <- tryCatch(
      {
        .path_check_no_links(.path_get(), record$lockfile)
        fs::is_file(path) &&
          identical(.environment_lock_hash(path), record$sha256)
      },
      error = function(e) FALSE
    )
    if (valid) {
      break
    }
    .packages_record(
      "snapshot",
      list(
        tool = record$tool,
        status = "failed",
        reason = "The lockfile changed after snapshotting."
      ),
      phase
    )
  }
  invisible(NULL)
}
