#' @title Test renv restore
#'
#' @description
#' Tests `renv::restore()` without using the cache in
#' a clean, temporary environment.
#' Automatically creates a temporary project directory, initializes `renv`,
#' copies required files, disables the cache via
#' `.Rprofile`, and then performs `renv::restore()`.
#' Afterwards, it removes the temporary project's own `renv/library` if requested.
#'
#' **Note:**
#' To ensure isolation, the test runs in a directory that is completely separate
#' from the parent project and executes `Rscript` with the `--vanilla` option.
#' The `--vanilla` flag seems essential to prevent the project
#' `renv` settings from being affected by testing.
#'
#' @param files_to_copy character vector.
#' Relative paths to files in the project directory to copy before restoring.
#' The test always includes `renv.lock`.
#' @param delete_lib Logical.
#' If `TRUE` (default), remove the temporary project's `renv/library` after
#' the test.
#'
#' @return `TRUE` if `renv::restore()` succeeds, `FALSE` otherwise.
#' @export
#' @examples
#' \dontrun{
#' # Installs packages from the network into a temporary library
#' projr_renv_test()
#' }
projr_renv_test <- function(files_to_copy = NULL, delete_lib = TRUE) {
  # Creates a temporary environment to test renv::restore()
  # without using the cache.
  # Initializes renv, copies files, disables cache, and runs renv::restore().
  # Optionally deletes the restored library path afterwards.

  .assert_flag(delete_lib, TRUE)
  .assert_chr(files_to_copy)
  if (!all(.path_rel_is_safe(files_to_copy))) {
    stop(
      "files_to_copy must contain relative file paths within the project.",
      call. = FALSE
    )
  }
  working_dir <- tempfile("projr_renv_test_")
  dir.create(working_dir, recursive = TRUE, showWarnings = FALSE)

  wd_old <- getwd()
  on.exit(setwd(wd_old), add = TRUE)
  setwd(working_dir)
  .cli_debug("Testing renv in {working_dir}")

  .renv_rest_init()
  .renv_rest_activate()

  .dir_copy_file(files_to_copy |> union("renv.lock"), wd_old, working_dir)

  .renv_rest_disable_cache()

  success <- .renv_rest_restore()

  if (delete_lib) {
    .renv_rest_cleanup_lib()
  }

  success
}


#----------------- Sub-Functions -----------------#

.renv_rest_init <- function() {
  # Initializes renv in the current working directory using Rscript.
  # Stops execution on failure.

  cmd <- paste0("renv::init(); message(renv::project())")
  res <- .renv_rest_run_rscript(cmd, FALSE, TRUE)

  if (!res$success) {
    stop("Failed to initialize renv: ", res$error)
  }
}

.renv_rest_activate <- function() {
  # Activates renv in the current working directory using Rscript.
  # Stops execution on failure.

  working_dir <- getwd()
  cmd <- paste0(
    "renv::activate(",
    .r_string(working_dir),
    "); message(renv::project())"
  )
  res <- .renv_rest_run_rscript(cmd, FALSE, TRUE)

  if (!res$success) {
    stop("Failed to activate renv: ", res$error)
  }
}

.renv_test_test_snapshot <- function() {
  # Creates a _dependencies.R file, installs 'tinytest',
  # and snapshots the environment.
  # Uses Rscript to run commands under renv. Stops on failure.

  working_dir <- getwd()
  writeLines(
    "library(tinytest)\nrenv::install('tinytest')\n",
    "_dependencies.R"
  )
  cmd <- paste0(
    "renv::activate(project = ",
    .r_string(working_dir),
    ");",
    "renv::install('tinytest', project = ",
    .r_string(working_dir),
    ", prompt = FALSE);",
    "renv::snapshot(project = ",
    .r_string(working_dir),
    ", prompt = FALSE)"
  )
  res <- .renv_rest_run_rscript(cmd, FALSE, TRUE)

  if (!res$success) {
    stop("Failed to run commands: ", res$error)
  }
}

.renv_test_test_lockfile_create <- function(file_path, bad = FALSE) {
  # Creates a renv.lock file for testing.
  # If 'bad' is TRUE, sets an unrealistic package version and hash.

  current_r_version <- R.version$major
  current_r_minor_version <- R.version$minor
  full_version <- paste(current_r_version, current_r_minor_version, sep = ".")
  renv_lock <- list(
    R = list(
      Version = full_version,
      Repositories = list(
        list(Name = "CRAN", URL = "https://p3m.dev/cran/latest"),
        list(Name = "PPM", URL = "https://p3m.dev/cran/latest"),
        list(Name = "RSPM", URL = "https://p3m.dev/cran/latest")
      )
    ),
    Packages = list(
      tinytest = list(
        Package = "tinytest",
        Version = if (bad) "1000000000000.0.0" else "1.4.1",
        Source = "Repository",
        Repository = "CRAN",
        Requirements = c("R", "parallel", "utils"),
        Hash = if (bad) {
          "1f344373b4f0fe61b6zzzze3d3c842ca"
        } else {
          "1f344373b4f0fe61b6a0d4e3d3c842ca"
        }
      )
    )
  )

  jsonlite::write_json(
    renv_lock,
    path = file_path,
    pretty = TRUE,
    auto_unbox = TRUE
  )
}

.renv_rest_copy_files <- function(files_to_copy) {
  # Removes existing files and copies specified files (including renv.lock)
  # into the working directory.
  # Stops if file operations fail.

  files_to_copy <- union(files_to_copy, "renv.lock")

  # Note: the snippet references 'files_in_dir' but it isn't defined.
  # If needed, define or implement removal logic here.
  # i.e. .file_rm(files_in_dir)

  if (!is.null(files_to_copy) && length(files_to_copy) > 0) {
    .dir_copy_file(fn = files_to_copy, path_dir_to = getwd())
  }
}

.renv_rest_disable_cache <- function() {
  # Disables the renv cache by appending a setting to
  # .Rprofile in the current directory.
  # Stops execution on failure.

  append_success <- tryCatch(
    {
      cat(
        "renv::settings$use.cache(FALSE)\n",
        file = ".Rprofile",
        append = TRUE
      )
      TRUE
    },
    error = function(e) {
      FALSE
    }
  )

  if (!append_success) {
    stop("Failed to modify .Rprofile to disable renv cache.")
  }
}

.renv_rest_restore <- function() {
  # Runs renv::restore() via Rscript with --vanilla in the current directory.
  # Returns TRUE if successful, FALSE otherwise.

  wd <- getwd()
  cmd <- paste0(
    "renv::activate(",
    .r_string(wd),
    "); ",
    "renv::restore(project = ",
    .r_string(wd),
    ", prompt = FALSE, rebuild = TRUE)"
  )
  res <- .renv_rest_run_rscript(cmd, vanilla = TRUE)

  if (!res$success) {
    cli::cli_alert_danger("renv::restore() failed: {res$error}")
    return(FALSE)
  } else {
    .cli_success("Restored the renv environment")
  }

  res$success
}

.renv_rest_cleanup_lib <- function() {
  # Only the disposable project's own library belongs to this test.
  library <- file.path(getwd(), "renv", "library")
  .project_write_path(library, getwd())
  unlink(library, recursive = TRUE, expand = FALSE)
}

.renv_rest_run_rscript <- function(expr, message_path = TRUE, vanilla = FALSE) {
  # Runs the given R expression in a separate Rscript process.
  # If `vanilla` is TRUE, uses --vanilla.
  # If `message_path` is TRUE, logs stdout/stderr file paths.
  # Returns a list with 'success' and 'error'.

  rscript <- .path_rscript_get()

  stdout_file <- tempfile("rscript_stdout_")
  stderr_file <- tempfile("rscript_stderr_")

  if (message_path) {
    .cli_debug("Rscript output: {stdout_file} (stdout), {stderr_file} (stderr)")
  }

  if (vanilla) {
    args <- c("--vanilla", "-e", shQuote(expr))
  } else {
    args <- c("-e", shQuote(expr))
  }

  # Ensure system2() runs in a valid directory to prevent "getcwd() failed" errors
  # This can happen if the current directory has been deleted by tests
  # We need to check if getwd() fails or if the directory doesn't exist
  orig_dir <- tryCatch(getwd(), error = function(e) NULL)

  # Check if we need a temporary directory:
  # - orig_dir is NULL (getwd() returned NULL, often when directory is deleted)
  # - orig_dir is empty string (another way getwd() can signal issues)
  # - orig_dir doesn't exist
  needs_temp <- is.null(orig_dir) ||
    (is.character(orig_dir) && length(orig_dir) == 1 && nchar(orig_dir) == 0)

  if (!needs_temp && !is.null(orig_dir)) {
    # Even if getwd() returned something, the directory might have been deleted
    needs_temp <- tryCatch(!dir.exists(orig_dir), error = function(e) TRUE)
  }

  if (needs_temp) {
    # Change to a safe directory temporarily
    safe_dir <- tempdir()
    # Ensure tempdir exists
    if (!dir.exists(safe_dir)) {
      dir.create(safe_dir, recursive = TRUE, showWarnings = FALSE)
    }

    # Try to change to safe directory
    setwd_success <- tryCatch(
      {
        setwd(safe_dir)
        TRUE
      },
      error = function(e) {
        FALSE
      }
    )

    # Verify we successfully changed directory
    if (setwd_success) {
      new_dir <- tryCatch(getwd(), error = function(e) NULL)
      if (is.null(new_dir) || new_dir != safe_dir) {
        setwd_success <- FALSE
      }
    }

    # If tempdir didn't work, try /tmp as last resort
    if (!setwd_success) {
      tryCatch(
        {
          setwd("/tmp")
        },
        error = function(e) {
          # If even /tmp fails, we'll try to proceed anyway
          # system2() might still work in some environments
        }
      )
    }
  }

  res <- tryCatch(
    {
      system2(
        command = rscript,
        args = args,
        stdout = stdout_file,
        stderr = stderr_file
      )
    },
    error = function(e) {
      return(-1)
    }
  )

  # Restore original directory if it was valid and still exists
  if (!needs_temp && !is.null(orig_dir) && dir.exists(orig_dir)) {
    tryCatch(setwd(orig_dir), error = function(e) NULL)
  }

  if (res != 0) {
    output <- unlist(lapply(c(stderr_file, stdout_file), function(path) {
      tryCatch(readLines(path, warn = FALSE), error = function(e) character())
    }))
    error_msg <- paste(
      c(paste0("Rscript exited with status ", res, "."), output),
      collapse = "\n"
    )
    return(list(success = FALSE, error = error_msg))
  }

  list(success = TRUE, error = NULL)
}

.generate_random_string <- function(length = 10) {
  # Generates a random string of a given length (default 10)
  # consisting of letters and digits.

  chars <- c(letters, LETTERS, 0:9)
  paste0(sample(chars, length, replace = TRUE), collapse = "")
}

.ensure_cli <- function() {
  # Ensures that the 'cli' package is available.
  # If not installed, attempts to install it using renv.

  if (!requireNamespace("cli", quietly = TRUE)) {
    try(renv::install("cli", prompt = FALSE))
  }
}

.ensure_biocmanager <- function() {
  if (!requireNamespace("BiocManager", quietly = TRUE)) {
    project <- getwd()
    renv::install("BiocManager", project = project, prompt = FALSE)
    loadNamespace(
      "BiocManager",
      lib.loc = renv::paths$library(project = project)
    )
  }
}

.check_renv <- function() {
  # Checks if 'renv' is installed.
  # Stops execution if not available.

  if (!requireNamespace("renv", quietly = TRUE)) {
    stop("The 'renv' package is required but not installed.")
  }
}

.check_renv_params <- function(github, non_github, biocmanager_install) {
  # Validates parameters for renv functions.
  # Checks that parameters are logical and at least one package source is selected.

  .assert_flag(github, TRUE)
  .assert_flag(non_github, TRUE)
  .assert_flag(biocmanager_install, TRUE)

  if (!github && !non_github) {
    stop("At least one of 'github' or 'non_github' must be TRUE.")
  }
}

.check_renv_lockfile <- function() {
  # Checks if renv.lock file exists in the current project.
  # Stops execution if not found.

  if (!file.exists("renv.lock")) {
    stop(
      "renv.lock file not found in the current directory. ",
      "Please ensure you are in a project with an renv lockfile."
    )
  }
}


#' @title Restore or Update renv Lockfile Packages
#'
#' @description
#' Functions to manage the restoration and updating of packages specified in the `renv` lockfile.
#'
#' - .renv_restore()`: Restores packages from the lockfile, attempting to install the lockfile versions.
#' - .renv_update()`: Updates packages to their latest available versions, ignoring the lockfile versions.
#' - .renv_restore_and_update()`: First restores packages from the lockfile, then updates them to the latest versions.
#'
#' @details
#' Control whether to process GitHub packages, non-GitHub packages (CRAN and Bioconductor), or both using the `github` and `non_github` arguments.
#'
#' @param github Logical. Whether to process GitHub packages. Default is `TRUE`.
#' @param non_github Logical. Whether to process non-GitHub packages (CRAN and Bioconductor). Default is `TRUE`.
#' @param biocmanager_install Logical.
#' If `TRUE`, Bioconductor packages will be installed using `BiocManager::install`; otherwise,
#' `renv::install("bioc::<package_name>")` will be used.
#' Default is `FALSE`.
#'
#' @return Invisibly returns `TRUE` upon successful completion.
#'
#' @examples
#' \dontrun{
#' # Installs packages from the network into the project library
#' # Restore all packages
#' projr_renv_restore()
#'
#' # Update all packages
#' projr_renv_update()
#'
#' # Restore and then update all packages
#' projr_renv_restore_and_update()
#'
#' # Only restore non-GitHub packages
#' projr_renv_restore(github = FALSE)
#'
#' # Only update GitHub packages
#' projr_renv_update(non_github = FALSE)
#' }
#'
#' @export
#' @rdname projr_renv_restore
projr_renv_restore <- function(
  github = TRUE,
  non_github = TRUE,
  biocmanager_install = FALSE
) {
  # Restores packages from the lockfile, installing specified versions.

  .check_renv()
  .check_renv_params(github, non_github, biocmanager_install)
  .check_renv_lockfile()
  .ensure_cli()

  .cli_info("Reading renv.lock for package restoration")

  package_list <- .renv_lockfile_pkg_get()
  .renv_restore_or_update_impl(
    package_list = package_list,
    non_github = non_github,
    github = github,
    restore = TRUE,
    biocmanager_install = biocmanager_install
  )
  invisible(TRUE)
}

#' @export
#' @rdname projr_renv_restore
projr_renv_update <- function(
  github = TRUE,
  non_github = TRUE,
  biocmanager_install = FALSE
) {
  # Updates packages to their latest versions, ignoring the lockfile.

  .check_renv()
  .check_renv_params(github, non_github, biocmanager_install)
  .check_renv_lockfile()
  .ensure_cli()

  .cli_info("Reading renv.lock for package updates")

  package_list <- .renv_lockfile_pkg_get()
  .renv_restore_or_update_impl(
    package_list = package_list,
    non_github = non_github,
    github = github,
    restore = FALSE,
    biocmanager_install = biocmanager_install
  )
  invisible(TRUE)
}

#' @export
#' @rdname projr_renv_restore
projr_renv_restore_and_update <- function(
  github = TRUE,
  non_github = TRUE,
  biocmanager_install = FALSE
) {
  # First restores packages to the lockfile versions, then updates them to the latest versions.

  .check_renv()
  .check_renv_params(github, non_github, biocmanager_install)
  .check_renv_lockfile()

  projr_renv_restore(github, non_github, biocmanager_install)
  projr_renv_update(github, non_github, biocmanager_install)
}

.renv_lockfile_pkg_get <- function() {
  # Reads the current renv lockfile, extracts and categorizes packages as regular, Bioconductor, or GitHub.
  # Returns a list of package vectors.

  lockfile_list_pkg <- renv::lockfile_read("renv.lock")[["Packages"]]
  pkg_vec_regular <- character()
  pkg_vec_bioc <- character()
  pkg_vec_gh <- character()

  for (package_name in names(lockfile_list_pkg)) {
    package_info <- lockfile_list_pkg[[package_name]]
    remote_username <- package_info$RemoteUsername
    source <- tolower(package_info$Source)

    if (is.null(remote_username)) {
      is_bioc <- grepl("bioc", source)
      if (is_bioc) {
        pkg_vec_bioc <- c(pkg_vec_bioc, package_name)
      } else {
        pkg_vec_regular <- c(pkg_vec_regular, package_name)
      }
    } else {
      pkg_vec_gh <- c(pkg_vec_gh, paste0(remote_username, "/", package_name))
    }
  }

  list(
    regular = pkg_vec_regular,
    bioc = pkg_vec_bioc,
    gh = pkg_vec_gh
  )
}

.renv_restore_or_update_impl <- function(
  package_list,
  github,
  non_github,
  restore,
  biocmanager_install
) {
  # Internal helper for.renv_restore and.renv_update.
  # Calls the appropriate wrapper for CRAN, Bioconductor, and GitHub packages
  # based on whether restore or update operations are requested.

  .renv_restore_or_update_actual_wrapper(
    pkg = package_list[["regular"]],
    act = non_github,
    restore = restore,
    source = "CRAN",
    biocmanager_install = biocmanager_install
  )

  .renv_restore_or_update_actual_wrapper(
    pkg = package_list[["bioc"]],
    act = non_github,
    restore = restore,
    source = "Bioconductor",
    biocmanager_install = biocmanager_install
  )

  .renv_restore_or_update_actual_wrapper(
    pkg = package_list[["gh"]],
    act = github,
    restore = restore,
    source = "GitHub",
    biocmanager_install = biocmanager_install
  )
  invisible(TRUE)
}

.renv_restore_or_update_actual_wrapper <- function(
  pkg,
  act,
  restore,
  source,
  biocmanager_install
) {
  # Wraps the restore/update operations for a given source type (CRAN, Bioconductor, GitHub).
  # If 'act' is TRUE, proceed. Otherwise, skip.

  if (!act || !length(pkg)) {
    return(invisible(FALSE))
  }
  .renv_restore_update_impl(
    pkg,
    restore,
    biocmanager_install,
    is_bioc = (source == "Bioconductor")
  )
}

.renv_restore_update_impl <- function(
  pkg,
  restore,
  biocmanager_install,
  is_bioc
) {
  # Performs the actual restore or update of packages.
  # On restore, attempts renv::restore() and checks for missing packages.
  # On update, installs the latest versions.
  # Also attempts to install remaining missing packages after the main operation.

  if (length(pkg) == 0L) {
    return(invisible(FALSE))
  }

  .ensure_cli()

  pkg_type <- if (is_bioc) {
    # nolint: object_usage_linter.
    "Bioconductor"
  } else if (all(grepl("/", pkg))) {
    "GitHub"
  } else {
    "CRAN"
  }
  pkg_names <- vapply(
    pkg,
    function(x) sub("^.*/", "", x),
    character(1),
    USE.NAMES = FALSE
  )

  if (restore) {
    .cli_info(
      "Attempting to restore {pkg_type} packages: {paste(pkg_names, collapse = ', ')}"
    )
    tryCatch(
      renv::restore(
        project = getwd(),
        lockfile = "renv.lock",
        packages = pkg_names,
        transactional = FALSE,
        prompt = FALSE
      ),
      error = function(e) {
        cli::cli_alert_danger(
          "Failed to restore {pkg_type} packages: {paste(pkg_names, collapse = ', ')}. Error: {e$message}"
        )
      }
    )

    .renv_restore_remaining(pkg_names)
  } else {
    .renv_install(pkg, biocmanager_install, is_bioc)
  }

  .renv_install_remaining(pkg, biocmanager_install, is_bioc)
  invisible(TRUE)
}

.renv_restore_remaining <- function(pkg) {
  # Checks for packages that failed to restore and tries restoring them individually.

  .ensure_cli()

  pkg_remaining <- pkg[!.renv_project_has_packages(pkg)]

  if (length(pkg_remaining) == 0L) {
    return(invisible(FALSE))
  }

  cli::cli_alert_warning(
    "Packages that failed to restore: {.pkg {pkg_remaining}}"
  )
  .cli_info("Attempting to restore packages individually.")

  for (x in pkg_remaining) {
    if (!.renv_project_has_packages(x)) {
      tryCatch(
        renv::restore(
          project = getwd(),
          lockfile = "renv.lock",
          packages = x,
          transactional = FALSE
        ),
        error = function(e) {
          cli::cli_alert_danger(
            "Failed to restore package: {.pkg {x}}. Error: {e$message}"
          )
        }
      )
    }
  }
}

.renv_project_has_packages <- function(packages) {
  project <- getwd()
  libraries <- c(
    renv::paths$library(project = project),
    renv::settings$external.libraries(project = project),
    .Library
  )
  packages %in%
    basename(find.package(packages, lib.loc = libraries, quiet = TRUE))
}

.renv_install <- function(pkg, biocmanager_install, is_bioc) {
  # Installs packages using renv. If is_bioc and biocmanager_install are TRUE, uses BiocManager::install().
  # Otherwise, uses renv::install(). Logs errors on failure.

  .ensure_cli()

  if (is_bioc) {
    if (biocmanager_install) {
      .cli_info(
        "Installing Bioconductor packages using BiocManager: {paste(pkg, collapse = ', ')}"
      )
      tryCatch(
        {
          .ensure_biocmanager()
          library <- renv::paths$library(project = getwd())
          dir.create(library, recursive = TRUE, showWarnings = FALSE)
          BiocManager::install(pkg, lib = library, update = TRUE, ask = FALSE)
        },
        error = function(e) {
          cli::cli_alert_danger(
            "Failed to install Bioconductor packages using BiocManager: {paste(pkg, collapse = ', ')}. Error: {e$message}"
          )
        }
      )
    } else {
      .cli_info(
        "Installing Bioconductor packages using renv: {paste(pkg, collapse = ', ')}"
      )
      tryCatch(
        renv::install(paste0("bioc::", pkg), project = getwd(), prompt = FALSE),
        error = function(e) {
          cli::cli_alert_danger(
            "Failed to install Bioconductor packages via renv: {paste(pkg, collapse = ', ')}. Error: {e$message}"
          )
        }
      )
    }
  } else {
    .cli_info("Installing packages: {paste(pkg, collapse = ', ')}")
    tryCatch(
      renv::install(pkg, project = getwd(), prompt = FALSE),
      error = function(e) {
        cli::cli_alert_danger(
          "Failed to install packages: {paste(pkg, collapse = ', ')}. Error: {e$message}"
        )
      }
    )
  }
}

.renv_install_remaining <- function(pkg, biocmanager_install, is_bioc) {
  # Checks for packages still missing after the initial restore/update process.
  # Attempts to install them again, and if they remain missing, tries one by one.

  .ensure_cli()

  # Extract package names once to avoid repeated sub() calls
  pkg_names <- vapply(
    pkg,
    function(x) sub("^.*/", "", x),
    character(1),
    USE.NAMES = FALSE
  )
  pkg_remaining <- pkg[!.renv_project_has_packages(pkg_names)]

  if (length(pkg_remaining) == 0L) {
    return(invisible(FALSE))
  }

  cli::cli_alert_warning(
    "Packages that are still missing: {.pkg {pkg_remaining}}"
  )
  .cli_info("Attempting to install remaining packages.")
  .renv_install(pkg_remaining, biocmanager_install, is_bioc)

  # Extract package names for remaining packages
  pkg_remaining_names <- vapply(
    pkg_remaining,
    function(x) sub("^.*/", "", x),
    character(1),
    USE.NAMES = FALSE
  )
  pkg_still_missing <- pkg_remaining[
    !.renv_project_has_packages(pkg_remaining_names)
  ]

  if (length(pkg_still_missing) == 0L) {
    .cli_success("All remaining packages installed successfully.")
    return(invisible(TRUE))
  }

  cli::cli_alert_warning(
    "Packages that failed to install: {.pkg {pkg_still_missing}}"
  )
  .cli_info("Attempting to install missing packages individually.")

  # Extract package names once for loop and final check
  pkg_still_missing_names <- vapply(
    pkg_still_missing,
    function(x) sub("^.*/", "", x),
    character(1),
    USE.NAMES = FALSE
  )
  for (i in seq_along(pkg_still_missing)) {
    if (!.renv_project_has_packages(pkg_still_missing_names[i])) {
      .renv_install(pkg_still_missing[i], biocmanager_install, is_bioc)
    }
  }

  pkg_final_missing <- pkg_still_missing[
    !.renv_project_has_packages(pkg_still_missing_names)
  ]

  if (length(pkg_final_missing) == 0L) {
    .cli_success(
      "All packages installed successfully after individual attempts."
    )
  } else {
    cli::cli_alert_danger(
      "Some packages failed to install: {.pkg {pkg_final_missing}}"
    )
  }
}

# A path as an R string literal, for code passed to Rscript -e.
.r_string <- function(x) {
  encodeString(x, quote = "\"")
}
