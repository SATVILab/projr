.build_script_run <- function(stage) {
  yml_script <- .yml_script_get(NULL)
  if (.is_len_0(yml_script)) {
    return(invisible(FALSE))
  }
  for (x in yml_script) {
    .build_script_run_title(x, stage = stage)
  }
}

.build_post_script_run <- function() {
  .build_script_run("post")
}

.build_pre_script_run <- function() {
  .build_script_run("pre")
}

.build_script_run_title <- function(x, stage) {
  if (!.is_opt(x[["stage"]], stage)) {
    return(invisible(FALSE))
  }
  for (i in seq_along(x[["path"]])) {
    .script_run(x[["path"]][i])
  }
}

.script_run <- function(path) {
  if (!file.exists(path)) {
    stop(paste0("Script '", path, "' does not exist."))
  }
  if (.script_is_python(path)) {
    .cli_step("Running Python script {fs::path_rel(path)}")
    return(.python_run(path))
  }
  # Run script in an isolated child environment of the global environment
  # This prevents scripts from cluttering the global environment or affecting each other
  .cli_step("Running R script {fs::path_rel(path)}")
  .build_source(path)
}

.script_is_python <- function(path) {
  tolower(tools::file_ext(path)) == "py"
}

# Use `PROJR_PYTHON`, else the first working `python3` or `python` on the PATH.
.python_get <- function() {
  configured <- Sys.getenv("PROJR_PYTHON")
  candidates <- if (nzchar(configured)) configured else c("python3", "python")
  python <- .python_find(candidates)
  if (nzchar(python)) {
    return(python)
  }
  if (nzchar(configured)) {
    stop(
      "PROJR_PYTHON ('",
      configured,
      "') is not a working Python executable, so Python scripts and hooks cannot run.",
      call. = FALSE
    )
  }
  stop(
    "Python scripts and hooks need Python, but neither python3 nor python ",
    "was found on the PATH. Install Python or set PROJR_PYTHON to its executable.",
    call. = FALSE
  )
}

# Return the first candidate that runs, or "". A Windows Store alias exists
# on the PATH but fails to run.
.python_find <- function(candidates) {
  for (candidate in candidates) {
    path <- unname(Sys.which(candidate))
    if (!nzchar(path)) {
      next
    }
    status <- suppressWarnings(system2(
      path,
      "--version",
      stdout = FALSE,
      stderr = FALSE
    ))
    if (identical(as.integer(status), 0L)) {
      return(path)
    }
  }
  ""
}

# Run a Python script from the project root, in this process's environment.
.python_run <- function(path) {
  python <- .python_get()
  script <- path
  path <- normalizePath(path, winslash = "/", mustWork = TRUE)
  output <- tempfile("projr-python-")
  on.exit(unlink(paste0(output, c(".out", ".err"))), add = TRUE)
  previous <- setwd(.path_get())
  on.exit(setwd(previous), add = TRUE, after = FALSE)
  status <- suppressWarnings(system2(
    python,
    shQuote(path),
    stdout = paste0(output, ".out"),
    stderr = paste0(output, ".err")
  ))
  read <- function(file) {
    if (file.exists(file)) readLines(file, warn = FALSE) else character()
  }
  stdout_lines <- read(paste0(output, ".out"))
  stderr_lines <- read(paste0(output, ".err"))
  if (length(stdout_lines)) {
    cat(stdout_lines, sep = "\n")
  }
  if (!identical(as.integer(status), 0L)) {
    stop(
      "Python script '",
      fs::path_rel(script, .path_get()),
      "' failed with exit status ",
      status,
      if (length(stderr_lines)) ":\n",
      paste(stderr_lines, collapse = "\n"),
      call. = FALSE
    )
  }
  if (length(stderr_lines)) {
    cat(stderr_lines, sep = "\n", file = stderr())
  }
  invisible(NULL)
}

.build_source <- function(path) {
  .build_user_call(
    function(path) {
      source(path, local = new.env(parent = .GlobalEnv))
      invisible(NULL)
    },
    list(path)
  )
}

# Production executes in the caller. A replay can supply its own R session
# so that user code loads the analysis's locked packages, including projr.
.build_user_call <- function(fun, args) {
  session <- getOption("projr.reproduce.session")
  if (is.null(session)) {
    return(do.call(fun, args, envir = parent.frame()))
  }
  result <- session$run_with_output(fun, args)
  cat(result$stdout)
  cat(result$stderr, file = stderr())
  if (!is.null(result$error)) {
    stop(result$error)
  }
  result$result
}
