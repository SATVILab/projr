#' @title Clone and build the projects of a compendium
#' @description
#' A compendium's `_projr.yml` can list the repositories it is made of under
#' `comp.repos` and the projects to build, in order, under `comp.projects`:
#'
#' ```yaml
#' comp:
#'   repos:                          # repos.list lines, verbatim
#'     - SATVILab/AnalysisPrimary@primary AnalysisPrimary
#'     - SATVILab/ReportPrimary ReportPrimary
#'   projects:                       # built in this order
#'     - project: AnalysisPrimary    # directory relative to the compendium
#'       profile: storeacscytof      # projr profile(s) for that project
#'       build: dev                  # dev (default), patch, minor or major
#'     - ReportPrimary               # default profile, dev build
#' ```
#'
#' `projr_comp_clone()` passes `comp.repos` to `repos clone`, so every option
#' `repos` supports works. It needs the `repos` command-line tool.
#'
#' `projr_comp_run()` builds each project in a fresh R session started in its
#' directory, so its own `.Rprofile` (and renv library) applies. Each project
#' needs projr installed in that library. It calls `projr_build_dev()` or
#' `projr_build()` with the project's root as `project`, which authorizes that
#' build without asking. It stops at the first failure. Projects get their
#' inputs from their own `build.source`, for example a `project` remote with
#' `stage: dev` pointing at the previous project.
#'
#' A compendium profile can replace `comp.repos` or `comp.projects`, so each
#' entry point (e.g. "build the report only") can be a profile.
#'
#' @param profile character. Compendium profile(s) to read `comp` from.
#'   `NULL` uses the usual profile selection.
#' @param build Optional build mode to apply to every project for this run.
#' @param restore Restore each project's `renv.lock`, or install dependencies
#'   from `DESCRIPTION` when there is no lockfile, before building.
#'   With `restore = TRUE`, the child uses the calling session's copy of
#'   projr for restoration and keeps the project's library search order.
#'   By default the project selects its own copy of projr.
#' @return `projr_comp_clone()` and `projr_comp_run()` invisibly return the
#'   cloned or built project directories.
#' @export
#' @examples
#' \dontrun{
#' # Needs the `repos` tool, Git and network access
#' projr_comp_clone()
#' projr_comp_run(profile = "report-primary")
#' }
projr_comp_clone <- function(profile = NULL) {
  .assert_chr(profile)
  comp <- .comp_get(profile)
  if (!length(comp$repos)) {
    stop("comp.repos lists no repositories.", call. = FALSE)
  }
  if (!nzchar(Sys.which("repos"))) {
    stop(
      "projr_comp_clone() needs the repos command-line tool on the PATH.",
      call. = FALSE
    )
  }
  root <- .path_get()
  # In the compendium root, so lines such as `@branch dir` resolve as they
  # would from a repos.list there.
  file <- tempfile(".projr-repos-", tmpdir = root, fileext = ".list")
  on.exit(unlink(file), add = TRUE)
  writeLines(comp$repos, file)
  processx::run(
    "repos",
    c("clone", "--file", file),
    wd = root,
    echo = TRUE
  )
  invisible(root)
}

#' @rdname projr_comp_clone
#' @export
projr_comp_run <- function(profile = NULL, build = NULL, restore = FALSE) {
  .assert_chr(profile)
  .assert_in_single(build, c("dev", "patch", "minor", "major"))
  .assert_flag(restore, TRUE)
  comp <- .comp_get(profile)
  if (!length(comp$projects)) {
    stop("comp.projects lists no projects.", call. = FALSE)
  }
  root <- .path_get()
  roots <- vapply(
    comp$projects,
    function(x) as.character(fs::path_abs(x$project, start = root)),
    character(1L)
  )
  .comp_check_projects(root, roots)
  missing <- roots[!dir.exists(roots)]
  if (length(missing)) {
    stop(
      "Missing project director",
      if (length(missing) > 1L) "ies" else "y",
      ": ",
      paste(missing, collapse = ", "),
      ". Run projr_comp_clone() first.",
      call. = FALSE
    )
  }
  names <- vapply(comp$projects, `[[`, character(1L), "project")
  listed <- function(x) if (length(x)) paste(x, collapse = ", ") else "none"
  for (i in seq_along(comp$projects)) {
    entry <- comp$projects[[i]]
    entry$build <- build %||% entry$build
    step <- paste0(
      "Building ",
      entry$project,
      " (",
      entry$build,
      if (length(entry$profile)) {
        paste0(", profile ", paste(entry$profile, collapse = ","))
      },
      ")"
    )
    .cli_step("{step}")
    tryCatch(
      .comp_build_project(roots[[i]], entry$build, entry$profile, restore),
      error = function(e) {
        stop(
          "Compendium build failed at ",
          entry$project,
          ": ",
          conditionMessage(e),
          "\nCompleted: ",
          listed(utils::head(names, i - 1L)),
          ". Not started: ",
          listed(utils::tail(names, -i)),
          ".",
          call. = FALSE
        )
      }
    )
    .cli_success("Built {entry$project}")
  }
  invisible(unname(roots))
}

# Each child build authorizes its own project, so the compendium's
# configuration must not reach projects elsewhere, and the compendium itself
# needs the same approval as a build there.
.comp_check_projects <- function(root, roots) {
  root <- as.character(fs::path_real(root))
  resolved <- vapply(
    roots,
    .path_resolve_links,
    character(1L),
    allow_broken = TRUE
  )
  outside <- roots[!.path_within(resolved, root)]
  if (length(outside)) {
    stop(
      "comp.projects must be inside the compendium (",
      root,
      "): ",
      paste(outside, collapse = ", "),
      call. = FALSE
    )
  }
  marker <- .build_project_approval_file(root)
  if (!is.null(marker) && utils::file_test("-f", marker)) {
    return(invisible(TRUE))
  }
  if (!.build_is_interactive()) {
    stop(
      "This compendium has no saved build approval: ",
      root,
      ". Run projr_comp_run() interactively once to approve it.",
      call. = FALSE
    )
  }
  prompt <- paste0(
    "Allow projr_comp_run() to build these projects?\n",
    paste(roots, collapse = "\n"),
    "\nEach build runs the project's scripts and may commit, push and ",
    "publish as its configuration says."
  )
  if (!isTRUE(.path_ask(prompt))) {
    stop("Compendium build cancelled.", call. = FALSE)
  }
  .build_project_approve(root)
  invisible(TRUE)
}

# One project's build in a fresh R session in its own directory. Clear the
# variables a calling build sets, so its profile and configuration snapshot
# cannot leak into the child.
.comp_build_project <- function(root, build, profile, restore = FALSE) {
  profile <- if (length(profile)) paste(profile, collapse = ",")
  driver <- if (restore) getNamespaceInfo(asNamespace("projr"), "path")
  libraries <- if (restore) .libPaths()
  startup <- file.path(root, ".Rprofile")
  task <- tempfile("projr-comp-")
  script <- paste0(task, ".R")
  done <- paste0(task, ".done")
  on.exit(unlink(c(task, script, done)))
  # On Windows, Rscript -e can leave its input file in user temp.
  writeLines(
    "base::eval(base::readRDS(base::commandArgs(TRUE)[[1L]]), base::baseenv())",
    script
  )
  # callr before 3.8 resets .libPaths() after the project's .Rprofile.
  # Let Rscript run it once. Nested sessions choose their own startup files.
  saveRDS(
    bquote({
      if (Sys.getenv("R_PROFILE_USER") == .(startup)) {
        Sys.unsetenv("R_PROFILE_USER")
      }
      setwd(.(root))
      if (.(restore)) {
        local({
          # Allow the driver to load its dependencies without changing the
          # member's libraries or discarding the paths added by restoration.
          member <- .libPaths()
          .libPaths(c(.(libraries), member), include.site = FALSE)
          if (!isNamespaceLoaded("projr")) {
            if (file.exists(file.path(.(driver), "Meta", "package.rds"))) {
              loadNamespace("projr", lib.loc = dirname(.(driver)))
            } else {
              getExportedValue("pkgload", "load_all")(
                .(driver),
                compile = FALSE,
                attach = FALSE,
                export_all = FALSE,
                attach_testthat = FALSE,
                quiet = TRUE
              )
            }
          }
          ns <- asNamespace("projr")
          if (
            normalizePath(getNamespaceInfo(ns, "path")) !=
              normalizePath(.(driver))
          ) {
            stop(
              "The project's startup loaded a different copy of projr before restoration."
            )
          }
          # A member may need renv or pak from the caller to restore itself.
          # Keep those fallback libraries out of the subsequent analysis.
          .libPaths(c(member, .(libraries)), include.site = FALSE)
          get(".gha_restore_dependencies", envir = ns)()
          # The helper puts the restored library first, even when shared with
          # the caller. With no restore target the member remains first.
          .libPaths(c(.libPaths()[1L], member), include.site = FALSE)
          Sys.setenv(R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep))
        })
      }
      if (.(build) == "dev") {
        projr::projr_build_dev(profile = .(profile), project = .(root))
      } else {
        projr::projr_build(.(build), profile = .(profile), project = .(root))
      }
      invisible(file.create(.(done)))
    }),
    task
  )
  env <- Sys.getenv()
  # callr::rscript() and R CMD check can leave callr's temporary files
  # selecting the parent's profile again, even without CALLR_IS_RUNNING.
  wrappers <- c(R_ENVIRON = "sev", R_ENVIRON_USER = "uev", R_PROFILE = "spr")
  is_wrapper <- function(key, path = env[key]) {
    pattern <- paste0("^callr-", wrappers[[key]], "-[[:xdigit:]]+$")
    grepl(pattern, basename(path))
  }
  generated <- vapply(names(wrappers), is_wrapper, logical(1))
  if (Sys.getenv("CALLR_IS_RUNNING") == "true" || sum(generated) >= 2L) {
    for (key in names(wrappers)[generated]) {
      backup <- Sys.getenv(paste0("CALLR_", key, "_BAK"))
      env[key] <- if (is_wrapper(key, backup)) "" else backup
    }
  }
  # Empty selectors inherited from --vanilla suppress ordinary startup lookup.
  env <- env[!names(env) %in% names(wrappers) | nzchar(env)]
  overrides <- c(
    callr::rcmd_safe_env(),
    R_PROFILE_USER = startup,
    PROJR_PROFILE = "",
    PROJR_RUN_CONFIG = ""
  )
  env[names(overrides)] <- overrides
  result <- processx::run(
    .r_interpreter(list())$rscript,
    c("--no-site-file", script, task),
    wd = root,
    env = env,
    echo = TRUE,
    error_on_status = FALSE
  )
  if (!isTRUE(result$status == 0L) || !file.exists(done)) {
    stop(
      "Project build did not complete (exit status ",
      result$status,
      ").\n",
      trimws(result$stderr),
      call. = FALSE
    )
  }
  invisible(TRUE)
}

# `comp` from the compendium's configuration, validated and normalized.
.comp_get <- function(profile = NULL, root = NULL) {
  if (length(profile)) {
    previous <- .set_envvar(c(PROJR_PROFILE = paste(profile, collapse = ",")))
    on.exit(.set_envvar(previous), add = TRUE)
  }
  config <- if (is.null(root)) .yml_get(NULL) else .config_live(root)$merged
  .comp_check(config[["comp"]])
}

.comp_check <- function(comp) {
  .yml_check_remote_mapping(comp, "comp", c("repos", "projects"))
  repos <- unlist(comp[["repos"]])
  if (length(comp[["repos"]]) && !is.character(repos)) {
    stop("comp.repos must list repos.list lines.", call. = FALSE)
  }
  projects <- lapply(seq_along(comp[["projects"]]), function(i) {
    entry <- comp[["projects"]][[i]]
    key <- paste0("comp.projects[", i, "]")
    if (is.character(entry) && length(entry) == 1L) {
      entry <- list(project = entry)
    }
    .yml_check_remote_mapping(entry, key, c("project", "profile", "build"))
    .assert_string(entry[["project"]], TRUE, nm = paste0(key, ".project"))
    .assert_chr(unlist(entry[["profile"]]), nm = paste0(key, ".profile"))
    .assert_in_single(
      entry[["build"]],
      c("dev", "patch", "minor", "major"),
      nm = paste0(key, ".build")
    )
    list(
      project = entry[["project"]],
      profile = unlist(entry[["profile"]]),
      build = entry[["build"]] %||% "dev"
    )
  })
  list(repos = repos, projects = projects)
}
