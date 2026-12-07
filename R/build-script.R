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
      call. = FALSE
    )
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

.build_user_state <- new.env(parent = emptyenv())

# Start the analysis session only when there is R code to run. A nested
# build gets its own scope and returns to the previous one on exit.
.build_user_start <- function(
  libraries = .libPaths(),
  r = NULL,
  python = NULL,
  versions = NULL,
  python_environment = NULL
) {
  previous <- .build_user_state$current
  run <- new.env(parent = emptyenv())
  run$libraries <- libraries
  run$r <- r
  run$python <- python
  run$versions <- versions
  run$python_environment <- python_environment
  .build_user_state$current <- run
  function() {
    .build_user_state$current <- previous
    session <- run$session
    run$session <- NULL
    if (!is.null(session)) {
      on.exit(session$kill_tree())
      session$close()
    }
    invisible(NULL)
  }
}

.build_user_call <- function(fun, args) {
  if (is.null(.build_user_state$current)) {
    restore <- .build_user_start()
    on.exit(restore())
  }
  run <- .build_user_state$current
  current <- Sys.getenv()
  if (is.null(run$session)) {
    run$parent_env <- current
    # Export the libraries so R processes the session starts, such as
    # Quarto's knitr engine, use them too.
    libs <- paste(run$libraries, collapse = .Platform$path.sep)
    run$session <- callr::r_session$new(callr::r_session_options(
      libpath = run$libraries,
      arch = .r_child()$arch,
      user_profile = FALSE,
      env = c(
        callr::rcmd_safe_env(),
        TERM = "dumb",
        R_LIBS = libs,
        R_LIBS_USER = libs,
        R_LIBS_SITE = "NULL"
      ),
      # The supervisor also kills the session if the calling R process dies.
      # Help-page examples turn it off: it keeps two connections open.
      extra = list(
        cleanup_tree = TRUE,
        supervise = !isFALSE(getOption("projr.supervise"))
      )
    ))
    # Use the same source checkout when the caller loaded projr with pkgload.
    path <- getNamespaceInfo(asNamespace("projr"), "path")
    source <- if (!file.exists(file.path(path, "Meta", "package.rds"))) path
    attach <- "package:projr" %in% search()
    run$session$run(
      function(source, attach, warn) {
        options(warn = warn)
        if (!is.null(source)) {
          getExportedValue("pkgload", "load_all")(
            source,
            compile = FALSE,
            attach = attach,
            export_all = FALSE,
            attach_testthat = FALSE,
            quiet = TRUE
          )
        } else if (attach) {
          attachNamespace(loadNamespace("projr"))
        }
        invisible(NULL)
      },
      list(source, attach, getOption("warn", 0L))
    )
  }

  # The parent can change build metadata between steps. Apply its changes
  # without discarding environment changes made by an earlier R step.
  keys <- union(names(run$parent_env), names(current))
  changed <- which(
    is.na(run$parent_env[keys]) != is.na(current[keys]) |
      run$parent_env[keys] != current[keys]
  )
  vars <- stats::setNames(unname(current[keys[changed]]), keys[changed])
  run$parent_env <- current
  environment(fun) <- globalenv()
  result <- run$session$run_with_output(
    function(fun, args, vars, wd) {
      if (length(vars)) {
        Sys.unsetenv(names(vars)[is.na(vars)])
        if (any(!is.na(vars))) {
          do.call(Sys.setenv, as.list(vars[!is.na(vars)]))
        }
      }
      setwd(wd)
      conditions <- list()
      failure <- NULL
      failed <- function(condition) {
        failure <<- condition
        NULL
      }
      value <- tryCatch(
        withCallingHandlers(
          do.call(fun, args),
          message = function(condition) {
            conditions[[length(conditions) + 1L]] <<- condition
            tryInvokeRestart("muffleMessage")
          },
          warning = function(condition) {
            warn <- getOption("warn", 0L)
            if (warn >= 2L) {
              return(invisible(NULL))
            }
            if (warn >= 0L) {
              conditions[[length(conditions) + 1L]] <<- condition
            }
            tryInvokeRestart("muffleWarning")
          }
        ),
        error = failed,
        interrupt = failed
      )
      list(value = value, conditions = conditions, failure = failure)
    },
    list(fun, args, vars, getwd())
  )
  cat(result$stdout)
  cat(result$stderr, file = stderr())
  if (!is.null(result$error)) {
    stop(result$error$parent %||% result$error)
  }
  if (result$code != 200L) {
    stop("Build R session ended: ", result$message, call. = FALSE)
  }
  # Report child conditions through the caller's build log and R handlers.
  response <- result$result
  for (condition in response$conditions) {
    if (inherits(condition, "message")) {
      message(condition)
    } else {
      warning(condition)
    }
  }
  if (!is.null(response$failure)) {
    stop(response$failure)
  }
  response$value
}

# Subprocesses and stage checks see the environment and libraries that an
# earlier R hook or script set for this build.
.build_user_context <- function() {
  run <- .build_user_state$current
  if (is.null(run$session)) {
    return(list(libraries = run$libraries %||% .libPaths()))
  }
  .build_user_call(
    function() list(env = Sys.getenv(), libraries = .libPaths()),
    list()
  )
}
