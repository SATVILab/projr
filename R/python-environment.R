.python_environment_settings <- function(profile = NULL) {
  value <- .yml_build_get(profile)[["python"]]
  if (is.null(value) || identical(value, FALSE)) {
    return(NULL)
  }
  if (!is.list(value) || is.null(names(value))) {
    stop("build.python must be a YAML mapping or false.", call. = FALSE)
  }
  .assert_in(names(value), c("manager", "snapshot"), nm = "build.python")
  manager <- value[["manager"]]
  .assert_in_single(
    manager,
    c("uv", "requirements"),
    TRUE,
    nm = "build.python.manager"
  )
  snapshot <- value[["snapshot"]] %||% "pre-and-post"
  .assert_in_single(
    snapshot,
    c("pre", "post", "pre-and-post", "never"),
    TRUE,
    nm = "build.python.snapshot"
  )
  list(
    manager = manager,
    snapshot = snapshot,
    declaration = if (manager == "uv") "pyproject.toml" else "requirements.txt",
    lockfile = if (manager == "uv") "uv.lock" else "requirements.lock"
  )
}

.python_environment_paths <- function(settings) {
  root <- .path_get()
  files <- c(".venv", settings$declaration, settings$lockfile)
  .path_check_no_links(root, files)
  if (!utils::file_test("-f", .path_get(settings$declaration))) {
    stop(
      "build.python requires ",
      settings$declaration,
      " at the project root.",
      call. = FALSE
    )
  }
  reserved <- .path_get(files)
  labels <- c(
    .yml_dir_get_label_raw(NULL),
    .yml_dir_get_label_cache(NULL),
    .yml_dir_get_label_output(NULL),
    .yml_dir_get_label_docs(NULL)
  )
  for (label in labels) {
    path <- projr_path_get_dir(
      label,
      staged = FALSE,
      create = FALSE,
      format = "absolute"
    )
    path <- .path_resolve_links(path)
    if (any(.path_within(path, reserved) | .path_within(reserved, path))) {
      stop(
        "Directory '",
        label,
        "' overlaps the project Python environment or its dependency files.",
        call. = FALSE
      )
    }
  }
  if (.git_repo_check_exists()) {
    tracked <- .git_tracked_paths(".venv")
    if (any(tracked == ".venv" | startsWith(tracked, ".venv/"))) {
      stop(
        "The project .venv contains tracked files. Keep the virtual environment Git-ignored.",
        call. = FALSE
      )
    }
  }
}

.python_environment_interpreter <- function() {
  config <- .path_get(".venv", "pyvenv.cfg")
  python <- if (.is_windows()) {
    .path_get(".venv", "Scripts", "python.exe")
  } else {
    .path_get(".venv", "bin", "python")
  }
  if (!utils::file_test("-f", config) || !file.exists(python)) {
    stop(
      "build.python requires an existing project .venv. Set it up with 'uv sync' or 'python -m venv .venv' and install the declared dependencies before building.",
      call. = FALSE
    )
  }
  if (
    any(grepl(
      "^include-system-site-packages[[:space:]]*=[[:space:]]*true[[:space:]]*$",
      readLines(config, warn = FALSE),
      ignore.case = TRUE
    ))
  ) {
    stop(
      "Set up .venv without system site packages so its dependencies can be restored.",
      call. = FALSE
    )
  }
  as.character(python)
}

.python_environment_command <- function(exe, args, action, env = NULL) {
  result <- processx::run(
    exe,
    args,
    wd = .path_get(),
    env = env,
    error_on_status = FALSE,
    cleanup_tree = TRUE
  )
  if (result$status != 0L) {
    stop(
      action,
      " failed:\n",
      trimws(paste(result$stderr, result$stdout)),
      call. = FALSE
    )
  }
  result$stdout
}

.python_environment_uv_find <- function() {
  uv <- .uv_find()
  if (is.null(uv)) {
    stop(
      "build.python needs uv. Run projr_uv_install() or set PROJR_UV to a working uv executable.",
      call. = FALSE
    )
  }
  uv
}

.python_environment_uv <- function(uv, args, action) {
  env <- Sys.getenv()
  env <- env[!names(env) %in% c("UV_PROJECT", "UV_ACTIVE", "VIRTUAL_ENV")]
  overrides <- c(
    .uv_env(),
    UV_PROJECT_ENVIRONMENT = as.character(.path_get(".venv"))
  )
  env[names(overrides)] <- overrides
  .python_environment_command(
    uv,
    c(args, "--directory", as.character(.path_get()), "--no-python-downloads"),
    action,
    env
  )
}

.python_environment_uv_workspace <- function(uv) {
  root <- trimws(.python_environment_uv(
    uv,
    c("workspace", "dir", "--offline"),
    "Checking the Python workspace (use a recent uv, such as the version from projr_uv_install())"
  ))
  if (
    !dir.exists(root) ||
      !identical(fs::path_real(root), fs::path_real(.path_get()))
  ) {
    stop(
      "build.python requires uv's workspace root to be the projr project root.",
      call. = FALSE
    )
  }
}

.python_environment_pip <- function(python, args, action) {
  .python_environment_command(
    python,
    c(
      "-I",
      "-B",
      "-m",
      "pip",
      "--isolated",
      "--require-virtualenv",
      "--disable-pip-version-check",
      "--no-input",
      args
    ),
    action
  )
}

.python_requirements_declaration <- function(path) {
  lines <- trimws(sub("[[:blank:]]+#.*$", "", readLines(path, warn = FALSE)))
  lines <- lines[nzchar(lines) & !startsWith(lines, "#")]
  version <- "[[:blank:]]*(===|==|~=|!=|<=|>=|<|>)[[:blank:]]*[0-9][a-zA-Z0-9.!+*-]*"
  named <- paste0(
    "^[a-zA-Z0-9][a-zA-Z0-9_.-]*(",
    version,
    "([[:blank:]]*,",
    version,
    ")*)?$"
  )
  if (!all(grepl(named, lines))) {
    stop(
      "requirements.txt supports named packages with optional version constraints. Use build.python.manager: uv for editable, path or URL dependencies.",
      call. = FALSE
    )
  }
  lines
}

.python_requirements_pins <- function(lines) {
  lines <- trimws(lines)
  lines <- lines[nzchar(lines) & !startsWith(lines, "#")]
  if (
    !all(grepl("^[[:alnum:]][[:alnum:]_.-]*==[0-9][a-zA-Z0-9.!+-]*$", lines))
  ) {
    stop(
      "requirements.lock supports exact package pins (name==version). Use build.python.manager: uv for editable, path or URL dependencies.",
      call. = FALSE
    )
  }
  sort(lines, method = "radix")
}

.python_requirements_freeze <- function(python) {
  stdout <- .python_environment_pip(
    python,
    "freeze",
    "Reading installed Python packages"
  )
  .python_requirements_pins(strsplit(stdout, "\n", fixed = TRUE)[[1L]])
}

.python_environment_lock <- function(settings) {
  path <- .path_get(settings$lockfile)
  .path_check_no_links(.path_get(), settings$lockfile)
  if (!utils::file_test("-f", path)) {
    stop(
      "Missing Python lockfile ",
      settings$lockfile,
      ". Prepare and lock the project environment before building or replaying it.",
      call. = FALSE
    )
  }
  path
}

.python_environment_check <- function(settings, python, require_lock = FALSE) {
  if (settings$manager == "uv") {
    .python_environment_lock(settings)
    uv <- .python_environment_uv_find()
    .python_environment_uv_workspace(uv)
    .python_environment_uv(
      uv,
      c("sync", "--check", "--locked", "--offline", "--python", python),
      "Checking .venv against uv.lock (run 'uv sync' to update the project environment)"
    )
  } else {
    requirements <- tempfile("projr-requirements-")
    on.exit(unlink(requirements), add = TRUE)
    writeLines(
      .python_requirements_declaration(settings$declaration),
      requirements
    )
    .python_environment_pip(
      python,
      "check",
      "Checking installed Python dependencies"
    )
    report <- .python_environment_pip(
      python,
      c(
        "install",
        "--dry-run",
        "--no-index",
        "--no-cache-dir",
        "--no-build-isolation",
        "--quiet",
        "--report",
        "-",
        "-r",
        requirements
      ),
      "Checking requirements.txt (install its dependencies in .venv before building)"
    )
    if (length(jsonlite::fromJSON(report, simplifyVector = FALSE)$install)) {
      stop("Install requirements.txt in .venv before building.", call. = FALSE)
    }
    if (require_lock) {
      pins <- .python_requirements_pins(readLines(
        .python_environment_lock(settings),
        warn = FALSE
      ))
      if (!identical(pins, .python_requirements_freeze(python))) {
        stop(
          "Installed Python packages differ from requirements.lock. Update .venv or choose a snapshot phase that records the changes.",
          call. = FALSE
        )
      }
    }
  }
  invisible(NULL)
}

.build_python_snapshot <- function(output_run, phase) {
  run <- .build_user_state$current
  settings <- run$python_environment
  if (
    !output_run ||
      is.null(settings) ||
      !settings$snapshot %in% c(phase, "pre-and-post")
  ) {
    return(invisible(NULL))
  }
  lock <- .project_write_path(.path_get(settings$lockfile))
  .path_check_no_links(.path_get(), settings$lockfile)
  .cli_step("Snapshotting Python dependencies in {settings$lockfile}")
  if (settings$manager == "uv") {
    uv <- .python_environment_uv_find()
    .python_environment_uv_workspace(uv)
    .python_environment_uv(
      uv,
      c("lock", "--offline", "--python", run$python),
      "Updating uv.lock"
    )
  } else {
    pins <- .python_requirements_freeze(run$python)
    temporary <- tempfile(".python-lock-", tmpdir = dirname(lock))
    on.exit(unlink(temporary))
    writeLines(pins, temporary, useBytes = TRUE)
    fs::file_move(temporary, lock)
  }
  invisible(NULL)
}

.python_environment_lock_hash <- function(path) {
  # Git can convert line endings when a lockfile moves across platforms.
  lines <- readLines(path, warn = FALSE, encoding = "UTF-8")
  text <- if (length(lines)) paste0(paste(lines, collapse = "\n"), "\n") else ""
  digest::digest(enc2utf8(text), algo = "sha256", serialize = FALSE)
}

.python_environment_record <- function() {
  run <- .build_user_state$current
  settings <- run$python_environment
  if (is.null(settings)) {
    return(NULL)
  }
  .python_environment_check(settings, run$python, require_lock = TRUE)
  list(
    manager = settings$manager,
    lockfile = settings$lockfile,
    sha256 = .python_environment_lock_hash(.python_environment_lock(settings))
  )
}

.python_environment_restore <- function(record) {
  settings <- .python_environment_settings()
  if (is.null(settings) && is.null(record)) {
    return(invisible(NULL))
  }
  if (
    is.null(settings) ||
      !is.list(record) ||
      !identical(settings$manager, record$manager) ||
      !identical(settings$lockfile, record$lockfile)
  ) {
    stop(
      "The replay checkout's build.python configuration does not match the recorded Python environment.",
      call. = FALSE
    )
  }
  .python_environment_paths(settings)
  lock <- .python_environment_lock(settings)
  if (!identical(.python_environment_lock_hash(lock), record$sha256)) {
    stop(
      "Python lockfile ",
      settings$lockfile,
      " does not match the build record's SHA-256.",
      call. = FALSE
    )
  }
  venv <- as.character(.path_get(".venv"))
  if (file.exists(venv)) {
    stop(
      "Replaying the Python environment requires a fresh checkout without .venv.",
      call. = FALSE
    )
  }
  python_settings <- .interpreter_settings("python")
  python <- .python_select(python_settings)
  .interpreter_check(.python_version(python), python_settings, "Python")
  .cli_step("Restoring Python dependencies from {settings$lockfile}")
  if (settings$manager == "uv") {
    uv <- .python_environment_uv_find()
    .python_environment_uv_workspace(uv)
    .python_environment_uv(
      uv,
      c("sync", "--locked", "--python", python),
      "Restoring uv.lock"
    )
  } else {
    pins <- .python_requirements_pins(readLines(lock, warn = FALSE))
    uv <- .uv_find()
    if (is.null(uv)) {
      .python_environment_command(
        python,
        c("-I", "-m", "venv", venv),
        "Creating .venv"
      )
    } else {
      .python_environment_uv(
        uv,
        c("venv", "--no-project", "--seed", "--python", python, venv),
        "Creating .venv with uv"
      )
    }
    if (length(pins)) {
      .python_environment_pip(
        .python_environment_interpreter(),
        c("install", "--no-deps", "-r", settings$lockfile),
        "Restoring requirements.lock"
      )
    }
  }
  invisible(NULL)
}
