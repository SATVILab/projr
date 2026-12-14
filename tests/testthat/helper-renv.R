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
