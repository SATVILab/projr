# A previous tool's lockfile can remain in the checkout. Only trust the
# snapshot chosen by the reference build, even when replaying other code.
.reproduce_lockfile <- function(profile, snapshot = NULL, root = getwd()) {
  if (length(snapshot)) {
    record <- .packages_snapshot_success(snapshot)
    if (is.null(record)) {
      if (
        all(vapply(
          snapshot,
          function(x) identical(x$status, "skipped"),
          logical(1)
        ))
      ) {
        return(NULL)
      }
      stop(
        "The build has no complete R snapshot. Cannot replay a stale lockfile.",
        call. = FALSE
      )
    }
    path <- record$lockfile
    if (
      !.is_string(path) ||
        !path %in%
          c(".projr/pkg.lock", ".projr/renv.lock", .reproduce_lockfile(profile))
    ) {
      stop("Unexpected R lockfile in the build record.", call. = FALSE)
    }
    lockfile <- .path_join_remote(root, path)
    if (
      !file.exists(lockfile) ||
        !identical(.environment_lock_hash(lockfile), record$sha256)
    ) {
      stop(
        "R lockfile ",
        path,
        " does not match the build record's SHA-256.",
        call. = FALSE
      )
    }
    return(lockfile)
  }
  if (!is.null(profile) && profile != "default") {
    file.path("renv", "profiles", profile, "renv.lock")
  } else {
    "renv.lock"
  }
}

.reproduce_run <- function(
  version,
  scratch,
  renv_profile = NULL,
  cached = character(),
  input_baseline = NULL,
  interpreter_versions = NULL,
  python_environment = NULL,
  cellar = NULL,
  quarto = NULL,
  lockfile = .reproduce_lockfile(renv_profile)
) {
  child_r <- .r_interpreter()
  root <- getwd()
  if (
    !is.null(renv_profile) &&
      !identical(renv_profile, "default") &&
      (is.null(lockfile) || !file.exists(lockfile))
  ) {
    stop(
      "renv profile '",
      renv_profile,
      "' has no lockfile at ",
      lockfile,
      ".",
      call. = FALSE
    )
  }
  method <- if (!is.null(lockfile) && file.exists(lockfile)) {
    if (basename(lockfile) == "pkg.lock") "pak-lock" else "renv"
  } else if (file.exists("DESCRIPTION")) {
    "pak"
  } else {
    "session"
  }
  libs <- .libPaths()
  driver <- getNamespaceInfo(asNamespace("projr"), "path")
  library <- file.path(scratch, "library")
  cache <- Sys.getenv("RENV_PATHS_CACHE", renv::paths$root("cache"))
  vars <- c(
    R_LIBS = paste(libs, collapse = .Platform$path.sep),
    R_PROFILE_USER = file.path(root, ".Rprofile"),
    R_ENVIRON_USER = file.path(root, ".Renviron"),
    R_PROFILE = file.path(scratch, "no-site-profile"),
    R_ENVIRON = file.path(scratch, "no-site-environ"),
    R_DEFAULT_PACKAGES = NA_character_,
    R_TESTS = NA_character_,
    RENV_PROJECT = root,
    RENV_PYTHON = NA_character_,
    RENV_CONFIG_AUTOLOADER_ENABLED = "FALSE",
    RENV_CONFIG_USER_PROFILE = "FALSE",
    RENV_PATHS_ROOT = file.path(scratch, "renv"),
    RENV_PATHS_LIBRARY = library,
    RENV_PATHS_CACHE = paste(
      file.path(scratch, "renv", "cache"),
      cache,
      sep = ";"
    ),
    PKG_CACHE_DIR = file.path(scratch, "pak"),
    PKG_SYSREQS = "false",
    PROJR_REPRODUCE_ISOLATED = if (method == "session") "FALSE" else "TRUE",
    PROJR_AUTO_INSTALL = "FALSE"
  )
  if (!is.null(renv_profile) && method == "renv") {
    vars[["RENV_PROFILE"]] <- renv_profile
  }
  if (method == "renv" && !is.null(cellar) && dir.exists(cellar)) {
    cellar <- normalizePath(cellar, winslash = "/")
    vars[["RENV_PATHS_CELLAR"]] <- cellar
    vars[["RENV_CONFIG_REPOS_OVERRIDE"]] <- paste0(
      "file://",
      if (!startsWith(cellar, "/")) "/",
      utils::URLencode(cellar)
    )
  }
  # An activated caller may have supplied absolute paths to its own lockfile,
  # library, or renv profile. Keep the caller's package cache available for reads.
  inherited <- grep(
    "^(RENV_PATHS_|RENV_PROFILE$|RENV_CONFIG_(EXTERNAL_LIBRARIES|REPOS_OVERRIDE)$|PKG_(METADATA|PACKAGE)_CACHE_DIR$)",
    names(Sys.getenv()),
    value = TRUE
  )
  clear <- setdiff(inherited, names(vars))
  old <- .set_envvar(c(
    vars,
    stats::setNames(rep(NA_character_, length(clear)), clear)
  ))
  on.exit(.set_envvar(old))
  if (method == "renv") {
    .packages_renv_paths(root)
  }

  # Development checkouts have no installed namespace for child renderers.
  if (!file.exists(file.path(driver, "Meta", "package.rds"))) {
    driver_lib <- file.path(scratch, "driver")
    # R CMD INSTALL can write native objects in its source directory.
    source_copy <- file.path(scratch, "source", "projr")
    fs::dir_create(c(driver_lib, source_copy))
    parts <- file.path(
      driver,
      c("DESCRIPTION", "NAMESPACE", "LICENSE", "R", "inst", "src", "man")
    )
    if (!all(file.copy(parts, source_copy, recursive = TRUE))) {
      stop("Could not stage the development replay driver.", call. = FALSE)
    }
    old_profile_user <- .set_envvar(c(
      R_PROFILE_USER = file.path(scratch, "no-site-profile")
    ))
    output <- tryCatch(
      suppressWarnings(system2(
        if (child_r$arch == "same") {
          file.path(R.home("bin"), "R")
        } else if (.is_windows()) {
          # callr launches Rterm.exe, but CMD INSTALL runs through R.exe.
          file.path(dirname(child_r$arch), "R.exe")
        } else {
          child_r$arch
        },
        shQuote(c(
          "CMD",
          "INSTALL",
          "--no-test-load",
          "--no-multiarch",
          "--preclean",
          "--no-byte-compile",
          "--no-docs",
          "-l",
          driver_lib,
          source_copy
        )),
        stdout = TRUE,
        stderr = TRUE
      )),
      finally = .set_envvar(old_profile_user)
    )
    if (!is.null(attr(output, "status"))) {
      stop(
        "Could not install the replay driver:\n",
        paste(output, collapse = "\n"),
        call. = FALSE
      )
    }
    driver <- file.path(driver_lib, "projr")
    libs <- c(driver_lib, libs)
  }

  call <- function(fun, args) {
    environment(fun) <- baseenv()
    .rscript_call(fun, args, vanilla = TRUE, arch = child_r$arch)
  }
  analysis_libs <- libs
  if (method != "session") {
    analysis_libs <- call(
      .reproduce_install,
      list(method, library, libs, getOption("repos"), lockfile)
    )
  }
  call(
    .reproduce_worker,
    list(
      version,
      method,
      analysis_libs,
      driver,
      libs,
      renv_profile,
      cached,
      input_baseline,
      interpreter_versions,
      python_environment,
      quarto
    )
  )
}

# Resolve dependencies in a separate process: pak and the renv used to restore
# the library may differ from the versions required when running the analysis.
.reproduce_install <- function(
  method,
  library,
  bootstrap_libs,
  repos,
  lockfile = "renv.lock"
) {
  .libPaths(bootstrap_libs, include.site = FALSE)
  if (method == "renv") {
    message("Restoring packages from ", lockfile)
    library <- renv::paths$library(project = getwd())
    dir.create(library, recursive = TRUE, showWarnings = FALSE)
    cellar <- Sys.getenv("RENV_PATHS_CELLAR")
    bootstrap <- list.files(
      cellar,
      "^BiocManager_.*[.]tar[.]gz$",
      full.names = TRUE
    )
    if (length(bootstrap)) {
      Sys.setenv(
        R_PROFILE_USER = tempfile("projr-no-profile-"),
        R_ENVIRON_USER = tempfile("projr-no-environ-")
      )
      utils::install.packages(
        bootstrap[[1L]],
        lib = library,
        repos = NULL,
        type = "source"
      )
      if (!file.exists(file.path(library, "BiocManager", "DESCRIPTION"))) {
        stop("Could not install the staged BiocManager source.", call. = FALSE)
      }
    }
    renv::restore(
      project = getwd(),
      library = library,
      lockfile = lockfile,
      prompt = FALSE
    )
  } else {
    if (!requireNamespace("pak", quietly = TRUE)) {
      stop("Install pak to reproduce this analysis.", call. = FALSE)
    }
    dir.create(library, recursive = TRUE, showWarnings = FALSE)
    # pak's worker process loads pak from .libPaths(); `lib` alone decides
    # which installed packages count.
    .libPaths(c(library, dirname(find.package("pak"))), include.site = FALSE)
    options(repos = repos)
    project <- getwd()
    if (method == "pak-lock") {
      lockfile <- normalizePath(lockfile, mustWork = TRUE)
    }
    setwd(tempdir())
    on.exit(setwd(project), add = TRUE)
    if (method == "pak-lock") {
      message("Restoring packages from ", lockfile)
      pak::lockfile_install(lockfile = lockfile, lib = library, update = FALSE)
    } else {
      message(
        "Installing DESCRIPTION dependencies with pak. Package versions are unpinned."
      )
      pak::local_install_deps(
        root = project,
        lib = library,
        dependencies = TRUE,
        ask = FALSE
      )
    }
  }
  library
}

.reproduce_worker <- function(
  version,
  method,
  analysis_libs,
  driver,
  bootstrap_libs,
  renv_profile = NULL,
  cached = character(),
  input_baseline = NULL,
  interpreter_versions = NULL,
  python_environment = NULL,
  quarto = NULL
) {
  if (method == "session") {
    message(
      "No renv.lock or DESCRIPTION. Using available R libraries with unpinned versions."
    )
  }
  # Only the replay driver can use its installed dependencies as a fallback.
  # Analysis processes inherit the resolved libraries independently.
  .libPaths(c(analysis_libs, bootstrap_libs), include.site = FALSE)
  ns <- loadNamespace("projr", lib.loc = dirname(driver))
  child_libs <- paste(analysis_libs, collapse = .Platform$path.sep)
  Sys.setenv(
    R_LIBS = child_libs,
    R_LIBS_USER = child_libs,
    R_LIBS_SITE = "NULL"
  )
  report <- get(".reproduce_render", envir = ns)(
    version,
    cached = cached,
    input_baseline = input_baseline,
    interpreter_versions = interpreter_versions,
    python_environment = python_environment,
    quarto = quarto
  )
  dependencies <- list(
    method = method,
    pinned = method %in% c("renv", "pak-lock"),
    renv_profile = if (method == "renv") renv_profile,
    packages = get(".reproduce_packages", envir = ns)(analysis_libs)
  )
  if (!is.null(python_environment)) {
    dependencies$python_environment <- python_environment
  }
  if (is.null(input_baseline)) dependencies else c(dependencies, report)
}

.reproduce_packages <- function(analysis_libs) {
  available <- utils::installed.packages(
    lib.loc = unique(c(analysis_libs, .Library)),
    noCache = TRUE
  )
  available <- available[!duplicated(available[, "Package"]), , drop = FALSE]
  packages <- data.frame(
    package = available[, "Package"],
    version = available[, "Version"],
    row.names = NULL
  )
  packages[order(packages$package), , drop = FALSE]
}
