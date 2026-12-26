# The workflow runs the same preparation and replay as projr_reproduce(),
# with a process and network boundary between the two phases.
.gha_reproduce_prepare <- function() {
  input <- function(name) {
    value <- Sys.getenv(paste0("PROJR_CI_", name))
    if (nzchar(value)) value
  }
  repo <- input("REPOSITORY")
  .assert_detect_single(
    repo,
    "^[A-Za-z0-9][A-Za-z0-9-]*/[A-Za-z0-9_.-]+$",
    TRUE,
    nm = "repository"
  )

  token <- readLines("/run/projr-token", n = 1L)
  if (length(token) && nzchar(token)) {
    Sys.setenv(GITHUB_TOKEN = token)
    helper <- paste0(
      '!f() { if [ "$1" = get ]; then printf ',
      '"username=x-access-token\\npassword=%s\\n" "$GITHUB_TOKEN"; fi; }; f'
    )
    .git_run_write(
      c("config", "--global", "credential.https://github.com.helper", helper)
    )
  }

  .reproduce(
    repo,
    branch = input("BRANCH"),
    version = input("VERSION"),
    commit = input("COMMIT"),
    path = "project",
    destination = input("DESTINATION"),
    cache = "none",
    inspect_sources = FALSE,
    finish = function(
      build,
      baseline,
      scratch,
      renv_profile,
      lockfile,
      cached,
      interpreter_versions,
      python_environment,
      quarto
    ) {
      .gha_check_python_environment(python_environment)
      .gha_reproduce_plan(
        build,
        baseline,
        renv_profile,
        interpreter_versions,
        quarto,
        lockfile
      )
    }
  )
}

.gha_reproduce_plan <- function(
  build,
  baseline,
  renv_profile,
  interpreter_versions,
  quarto = NULL,
  lockfile = .reproduce_lockfile(renv_profile)
) {
  if (!is.null(lockfile) && file.exists(lockfile)) {
    # The temporary worktree holding a historical reference is removed
    # before the workflow starts its network-free replay.
    copy <- file.path("/plan", basename(lockfile))
    if (!file.copy(lockfile, copy)) {
      stop("Cannot retain the replay lockfile.")
    }
    lockfile <- copy
  }
  env <- Sys.getenv()
  env <- env[grepl(
    "^PROJR_(BUILD_|RUN_CONFIG$|PROFILE$|PIPELINE$|REPRODUCE_PIPELINE$)",
    names(env)
  )]
  saveRDS(
    list(
      build = build,
      baseline = baseline[!.reproduce_raw(names(baseline))],
      input_baseline = baseline[.reproduce_raw(names(baseline))],
      input_report = tempfile("inputs-", tmpdir = dirname(build$path)),
      renv_profile = renv_profile,
      lockfile = lockfile,
      interpreter_versions = interpreter_versions,
      quarto = quarto,
      env = stats::setNames(as.character(env), names(env))
    ),
    "/plan/build.rds"
  )
}

.gha_reproduce_download <- function() {
  plan <- readRDS("/plan/build.rds")
  setwd(plan$build$path)
  lockfile <- plan$lockfile
  if (!is.null(lockfile) && file.exists(lockfile)) {
    if (basename(lockfile) == "pkg.lock") {
      .gha_reproduce_pak(lockfile, "/replay/packages")
    } else {
      .gha_reproduce_packages(lockfile, "/replay/cellar")
    }
  } else if (file.exists("DESCRIPTION")) {
    .gha_reproduce_description("/replay/packages")
  }
}

.gha_reproduce_packages <- function(lockfile, cellar) {
  lock <- renv::lockfile_read(lockfile)
  repos <- unlist(lock$R$Repositories, use.names = TRUE)
  if (length(repos)) {
    old_options <- options(repos = repos)
    on.exit(options(old_options))
  }
  # retrieve() downloads or copies package sources without installing them.
  # Keep the cellar outside the checkout for the offline installation.
  dir.create(cellar, showWarnings = FALSE)
  renv::retrieve(lockfile = lockfile, destdir = cellar, project = getwd())
  # renv initializes Bioconductor before restoring any locked packages.
  if (
    !is.null(lock$Bioconductor$Version) && is.null(lock$Packages$BiocManager)
  ) {
    renv::retrieve("BiocManager", destdir = cellar, project = getwd())
  }
  invisible(NULL)
}

.gha_reproduce_description <- function(repository) {
  metadata <- desc::desc(file = "DESCRIPTION")
  if (any(metadata$has_fields(c("Remotes", "Additional_repositories")))) {
    stop(
      "Record nonstandard DESCRIPTION dependencies in renv.lock.",
      call. = FALSE
    )
  }
  # Index downloaded sources as a local repository for offline installation.
  # pak starts its subprocess from the working directory and may load that
  # directory's .Rprofile. Resolve the target by absolute path from scratch.
  project <- getwd()
  old_wd <- setwd(tempdir())
  plan <- tryCatch(
    pak::pkg_deps(paste0("deps::", project), dependencies = TRUE),
    error = function(error) {
      stop(
        "Could not resolve DESCRIPTION for offline replay. Record required versions in renv.lock.\n",
        conditionMessage(error),
        call. = FALSE
      )
    },
    finally = setwd(old_wd)
  )
  .gha_reproduce_repository(
    repository,
    lapply(seq_len(nrow(plan)), function(i) {
      lapply(plan, `[[`, i)
    })
  )
  invisible(NULL)
}

.gha_reproduce_pak <- function(lockfile, repository) {
  lock <- jsonlite::read_json(lockfile)
  lock$packages <- .gha_reproduce_repository(repository, lock$packages)
  jsonlite::write_json(
    lock,
    file.path(repository, "pkg.lock"),
    auto_unbox = TRUE
  )
}

.gha_reproduce_repository <- function(repository, packages) {
  contrib <- file.path(repository, "src", "contrib")
  dir.create(contrib, recursive = TRUE, showWarnings = FALSE)
  for (index in seq_along(packages)) {
    source <- packages[[index]]
    if (source$type == "deps") {
      next
    }
    if (source$type != "standard" || source$platform != "source") {
      stop(
        "Record dependencies without a standard package source in renv.lock.",
        call. = FALSE
      )
    }
    package <- source$package
    version <- source$version
    .assert_detect_single(package, "^[A-Za-z][A-Za-z0-9.]*$", TRUE)
    .assert_detect_single(version, "^[0-9]+([.-][0-9]+)+$", TRUE)
    dest <- file.path(contrib, paste0(package, "_", version, ".tar.gz"))
    for (url in source$sources) {
      tryCatch(.download_file(url, dest), error = function(error) NULL)
      if (file.exists(dest)) break
    }
    if (!file.exists(dest)) {
      stop(
        "Could not stage ",
        package,
        " ",
        version,
        " for replay.",
        call. = FALSE
      )
    }
    packages[[index]]$sources <- list(paste0("file://", utils::URLencode(dest)))
  }
  tools::write_PACKAGES(contrib, type = "source")
  if (!file.exists(file.path(contrib, "PACKAGES"))) {
    file.create(file.path(contrib, "PACKAGES"))
  }
  packages
}

.gha_reproduce_offline <- function(compare = FALSE) {
  plan <- readRDS("/plan/build.rds")
  .set_envvar(plan$env)
  setwd(plan$build$path)
  if (!compare) {
    if (dir.exists("/replay/packages")) {
      repository <- "file:///replay/packages"
      options(repos = c(CRAN = repository))
      Sys.setenv(
        PKG_CRAN_MIRROR = repository,
        PKG_USE_BIOCONDUCTOR = "false",
        PKG_SYSREQS_DB_UPDATE = "false"
      )
    }
    .interpreter_report_differences(
      plan$interpreter_versions,
      list(r = as.character(getRversion()))
    )
    replay <- .reproduce_run(
      plan$build$version,
      tempdir(),
      renv_profile = plan$renv_profile,
      input_baseline = plan$input_baseline,
      lockfile = if (file.exists("/replay/packages/pkg.lock")) {
        "/replay/packages/pkg.lock"
      } else {
        plan$lockfile
      },
      interpreter_versions = plan$interpreter_versions,
      quarto = plan$quarto,
      cellar = "/replay/cellar"
    )
    # The renderer observes inputs after pre-hooks and before analysis can
    # change them again. Keep this evidence beside the checkout in /replay.
    inputs <- jsonlite::toJSON(replay$inputs, auto_unbox = TRUE)
    if (!claim_file_create(plan$input_report, inputs)) {
      stop("The replay input report already exists.", call. = FALSE)
    }
    return(invisible(NULL))
  }
  .reproduce_check_dirs(sources = character())
  inputs <- .gha_reproduce_inputs(plan$input_report, plan$input_baseline)
  result <- .reproduce_comparison(plan$baseline, inputs)
  writeLines(
    utils::capture.output(print(result$directories, row.names = FALSE)),
    stderr()
  )
  report <- c(
    result,
    .reproduce_cache_report(),
    plan$build[c(
      "version",
      "branch",
      "code_commit",
      "build_commit",
      "metadata_commit"
    )]
  )
  cat(jsonlite::toJSON(report, auto_unbox = TRUE, pretty = TRUE), "\n")
  quit(save = "no", status = if (isTRUE(result$exact)) 0L else 1L)
}

.gha_reproduce_inputs <- function(path, baseline) {
  # Only deserialize R objects from the read-only plan. Treat the replay's
  # report as data, including when no input directories were selected.
  if (!fs::is_file(path) || fs::link_exists(path)) {
    stop("Expected a regular replay input report.", call. = FALSE)
  }
  inputs <- jsonlite::read_json(path, simplifyVector = TRUE)
  if (identical(inputs$directories, list())) {
    inputs$directories <- data.frame()
  }
  dirs <- inputs$directories
  if (
    !is.data.frame(dirs) ||
      !all(names(baseline) %in% dirs$label) ||
      (nrow(dirs) && !is.logical(dirs$exact)) ||
      !identical(inputs$exact, nrow(dirs) > 0L && all(dirs$exact))
  ) {
    stop("Invalid replay input report.", call. = FALSE)
  }
  # A positive report must account for every recorded directory and file.
  if (isTRUE(inputs$exact)) {
    files <- inputs$files
    expected <- lapply(baseline, function(x) {
      sort(as.character(names(x)), method = "radix")
    })
    paths <- unlist(expected, use.names = FALSE)
    if (
      any(vapply(baseline, is.null, logical(1))) ||
        !identical(dirs$label, names(baseline)) ||
        !identical(dirs$status, rep("compared", length(baseline))) ||
        !identical(
          as.character(files$label),
          rep(names(baseline), lengths(expected))
        ) ||
        !identical(as.character(files$path), paths) ||
        !identical(as.character(files$status), rep("identical", length(paths)))
    ) {
      stop("Invalid replay input report.", call. = FALSE)
    }
  }
  inputs
}
