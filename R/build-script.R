.script_run <- function(path) {
  if (!file.exists(path)) {
    stop(paste0("Script '", path, "' does not exist."))
  }
  if (.script_is_python(path)) {
    .cli_step("Running Python script {fs::path_rel(path)}")
    return(.python_run(path))
  }
  .cli_step("Running R script {fs::path_rel(path)}")
  .build_source(path)
}

.script_is_python <- function(path) {
  tolower(tools::file_ext(path)) == "py"
}

# Resolve the selected interpreter once per build, including parallel scripts.
.python_get <- function() {
  .build_user_state$current$python %||% .python_select()
}

.python_select <- function(
  settings = if (!is.null(.path_project_root(FALSE))) {
    .interpreter_settings("python")
  }
) {
  configured <- Sys.getenv("PROJR_PYTHON")
  key <- "PROJR_PYTHON"
  if (!nzchar(configured) && !is.null(settings$path)) {
    configured <- as.character(.path_get(path.expand(settings$path)))
    key <- "settings.python.path"
  }
  candidates <- if (nzchar(configured)) configured else c("python3", "python")
  python <- .python_find(candidates)
  if (nzchar(python)) {
    return(python)
  }
  if (nzchar(configured)) {
    stop(
      key,
      " ('",
      configured,
      "') is not a working Python executable, so Python scripts and hooks cannot run.",
      call. = FALSE
    )
  }
  stop(
    "Python scripts and hooks need Python, but neither python3 nor python ",
    "was found on the PATH. Install Python or set settings.python.path or PROJR_PYTHON.",
    call. = FALSE
  )
}

.python_version <- function(path) {
  out <- tryCatch(
    processx::run(path, "--version", error_on_status = FALSE, timeout = 10000),
    error = function(e) NULL
  )
  if (!is.null(out) && out$status == 0L) {
    # Older Python releases printed this on stderr.
    line <- trimws(paste(out$stdout, out$stderr))
    if (grepl("^Python [0-9]+([.][0-9]+)+", line)) {
      return(sub("^Python ([0-9]+([.][0-9]+)+).*", "\\1", line))
    }
  }
  NULL
}

# A Windows Store alias may exist on the PATH but fail to run.
.python_find <- function(candidates) {
  for (candidate in candidates) {
    path <- unname(Sys.which(candidate))
    if (nzchar(path) && !is.null(.python_version(path))) {
      return(path)
    }
  }
  ""
}

# Run a Python script from the project root, in this process's environment.
# Output streams to the console as the script runs; stderr is also kept for
# the error message.
.python_run <- function(path) {
  python <- .python_get()
  script <- path
  path <- normalizePath(path, winslash = "/", mustWork = TRUE)
  result <- processx::run(
    python,
    path,
    wd = .path_get(),
    env = .build_user_context()$env,
    echo = TRUE,
    error_on_status = FALSE
  )
  if (!identical(as.integer(result$status), 0L)) {
    stderr_lines <- sub("\n$", "", result$stderr)
    stop(
      "Python script '",
      fs::path_rel(script, .path_get()),
      "' failed with exit status ",
      result$status,
      if (nzchar(stderr_lines)) ":\n",
      stderr_lines,
      .python_missing_help(stderr_lines),
      call. = FALSE
    )
  }
  invisible(NULL)
}

.build_source <- function(path, phase = "script", launch = .build_user_call) {
  launch(
    function(path) {
      source(path, local = globalenv())
      invisible(NULL)
    },
    list(path),
    step = list(type = phase, path = as.character(fs::path_rel(path)))
  )
}

.python_missing_help <- function(stderr) {
  if (
    any(grepl("ModuleNotFoundError: No module named", stderr, fixed = TRUE))
  ) {
    "\nInstall the package providing this module in the selected Python environment or sync the project lockfile before rebuilding."
  }
}
