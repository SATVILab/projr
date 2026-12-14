.build_user_state <- new.env(parent = emptyenv())

# Each build owns its analysis sessions, including a build inside another checkout.
.build_user_start <- function(
  libraries = .libPaths(),
  r = .r_interpreter(),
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
  run$analysis <- c(
    r[c("session", "startup")],
    list(inventories = list(), changes = list(), steps = list())
  )
  if (!is.null(r$library)) {
    run$analysis$separate_library <- TRUE
  }
  .build_user_state$current <- run
  function() {
    .build_user_state$current <- previous
    session <- run$session
    run$session <- NULL
    .analysis_close(session)
    invisible(NULL)
  }
}

.analysis_separate <- function() {
  !is.null(.build_user_state$current$r$library)
}

.build_user_call <- function(
  fun,
  args,
  step = NULL,
  cleanup = NULL,
  private = FALSE
) {
  if (is.null(.build_user_state$current)) {
    restore <- .build_user_start()
    on.exit(restore())
  }
  run <- .build_user_state$current
  shared <- !private && identical(run$r$session, "shared")
  session <- .analysis_submit(
    fun,
    args,
    step,
    cleanup,
    session = if (shared) run$session,
    shared = shared,
    context = list(libraries = run$libraries, env = Sys.getenv())
  )
  if (shared) {
    run$session <- session
  } else {
    on.exit(.analysis_close(session), add = TRUE)
  }
  while (!.analysis_ready(session)) {
    session$process$wait(25L)
  }
  .analysis_collect(session)
}

# Only a shared analysis can pass its environment to Python or a new group.
.build_user_context <- function() {
  run <- .build_user_state$current
  if (is.null(run$session)) {
    return(list(libraries = run$libraries %||% .libPaths(), env = Sys.getenv()))
  }
  context <- .build_user_call(
    function() list(env = Sys.getenv(), libraries = .libPaths()),
    list()
  )
  context$changes <- .analysis_changes(Sys.getenv(), context$env)
  context
}

.analysis_changes <- function(before, after) {
  keys <- union(names(before), names(after))
  old <- before[keys]
  current <- after[keys]
  changed <- which(is.na(old) != is.na(current) | old != current)
  stats::setNames(unname(current[changed]), keys[changed])
}

# Run at site-profile time, before R chooses its user profile. A site
# environment file may reset either selector, so choose both files explicitly.
.analysis_startup <- function(paths) {
  site_profile <- paths[[1L]]
  if (!is.na(paths[[2L]])) {
    Sys.setenv(R_ENVIRON = paths[[2L]])
  }
  project <- getwd()
  if (is.na(site_profile)) {
    Sys.unsetenv("R_PROFILE")
  } else {
    Sys.setenv(R_PROFILE = site_profile)
  }
  site <- function(key, name) {
    path <- Sys.getenv(key, unset = "")
    if (nzchar(path)) {
      return(path)
    }
    etc <- R.home("etc")
    arch <- file.path(paste0(etc, Sys.getenv("R_ARCH")), name)
    if (file.exists(arch)) arch else file.path(etc, name)
  }
  for (path in c(
    site("R_ENVIRON", "Renviron.site"),
    file.path(project, ".Renviron")
  )) {
    if (file.exists(path)) readRenviron(path)
  }
  profile <- site("R_PROFILE", "Rprofile.site")
  if (file.exists(profile)) {
    sys.source(profile, envir = .GlobalEnv)
  }
  Sys.setenv(
    R_ENVIRON_USER = file.path(project, ".Renviron"),
    R_PROFILE_USER = file.path(project, ".Rprofile"),
    RENV_CONFIG_USER_PROFILE = "FALSE"
  )
}

.analysis_env <- function(context, r) {
  libs <- paste(context$libraries, collapse = .Platform$path.sep)
  env <- context$env
  # R --vanilla can leave empty selectors in its environment. Let the
  # analysis R choose its site, project and home files independently.
  selectors <- c("R_PROFILE", "R_ENVIRON", "R_PROFILE_USER", "R_ENVIRON_USER")
  env <- env[!names(env) %in% selectors | nzchar(env)]
  env[c("R_LIBS", "R_LIBS_USER", "R_LIBS_SITE", "R_TESTS")] <- c(
    libs,
    libs,
    "NULL",
    ""
  )
  if (identical(r$startup, "exclude-user")) {
    # Point both independent lookups at the project, even for a missing file.
    env["R_PROFILE_USER"] <- file.path(getwd(), ".Rprofile")
    env["R_ENVIRON_USER"] <- file.path(getwd(), ".Renviron")
    env["RENV_CONFIG_USER_PROFILE"] <- "FALSE"
  }
  env
}

# Rscript owns startup and has no stdin. Keep commands off stdin too: a script
# reading from the console must never block on or consume the next command.
.analysis_submit <- function(
  fun,
  args,
  step,
  cleanup,
  session,
  shared,
  context
) {
  submitted <- FALSE
  on.exit(
    if (!submitted) {
      unlink(cleanup)
      if (is.null(session$process)) unlink(session$folder, recursive = TRUE)
    }
  )
  environment(fun) <- baseenv()
  task <- list(fun = fun, args = args, wd = getwd())
  if (is.null(session)) {
    session <- new.env(parent = emptyenv())
    session$folder <- tempfile("projr-analysis-")
    dir.create(session$folder, mode = "0700")
    session$shared <- shared
    session$input <- file.path(session$folder, "input")
    session$output <- file.path(session$folder, "output")
    session$logs <- file.path(session$folder, c("stdout", "stderr"))
    session$offset <- c(0, 0)
    runner <- .analysis_worker
    reader <- .analysis_read
    environment(reader) <- baseenv()
    environment(runner) <- list2env(
      list(.analysis_read = reader),
      parent = baseenv()
    )
    launcher <- file.path(session$folder, "runner")
    saveRDS(runner, launcher)
    task$separate <- .analysis_separate()
    if (task$separate) {
      # Let the child supply its own R system library.
      context$libraries <- setdiff(context$libraries, .Library)
    } else {
      path <- getNamespaceInfo(asNamespace("projr"), "path")
      if (!file.exists(file.path(path, "Meta", "package.rds"))) {
        task$source <- path
        task$driver <- .libPaths()
      }
    }
    task$libraries <- context$libraries
    task$vars <- context$changes
  } else {
    task$vars <- .analysis_changes(session$parent_env, context$env)
  }
  # Startup and shared scripts cannot replace the orchestrator's run identity.
  managed <- grep(
    "^PROJR_(BUILD_|RUN_CONFIG$|PARALLEL_WORKER$)",
    names(context$env),
    value = TRUE
  )
  task$vars[managed] <- context$env[managed]
  session$busy <- TRUE
  session$step <- step
  session$cleanup <- cleanup
  session$parent_env <- context$env
  temporary <- file.path(session$folder, "pending")
  saveRDS(task, temporary)
  if (!file.rename(temporary, session$input)) {
    stop("Cannot submit the R step.")
  }
  if (is.null(session$process)) {
    r <- .r_child()
    env <- .analysis_env(context, r)
    # The library is already selected. An autoloader could bootstrap or
    # switch renv before the worker gets control.
    if (task$separate) {
      env["RENV_CONFIG_AUTOLOADER_ENABLED"] <- "FALSE"
    }
    exclude <- identical(r$startup, "exclude-user")
    if (exclude) {
      startup <- file.path(session$folder, "Rprofile.site")
      site <- unname(env[c("R_PROFILE", "R_ENVIRON")])
      writeLines(
        c(
          "(",
          deparse(.analysis_startup),
          paste0(")(", paste(deparse(site), collapse = " "), ")")
        ),
        startup
      )
      env["R_PROFILE"] <- startup
    }
    # On Windows, killing a worker can leave Rscript's -e file in user temp.
    script <- file.path(session$folder, "launch.R")
    writeLines("base::readRDS(base::commandArgs(TRUE)[[1L]])()", script)
    session$process <- processx::process$new(
      r$rscript,
      c(if (exclude) "--no-environ", script, launcher),
      env = env,
      stdout = session$logs[[1L]],
      stderr = session$logs[[2L]],
      cleanup_tree = TRUE,
      supervise = !isFALSE(getOption("projr.supervise"))
    )
  }
  submitted <- TRUE
  session
}

.analysis_ready <- function(session) {
  !session$process$is_alive() ||
    (!is.null(session$output) && file.exists(session$output))
}

.analysis_close <- function(session) {
  if (is.null(session)) {
    return(invisible(NULL))
  }
  on.exit({
    unlink(session$folder, recursive = TRUE)
    unlink(session$cleanup)
  })
  if (!is.null(session$folder) && !session$busy && session$process$is_alive()) {
    file.create(file.path(session$folder, "stop"))
    session$process$wait(250L)
  }
  .parallel_stop(session$process)
}

.analysis_collect <- function(session, label = NULL) {
  on.exit(unlink(session$cleanup))
  for (i in 1:2) {
    path <- session$logs[[i]]
    detail <- .parallel_print(
      path,
      label,
      if (i == 1L) stdout() else stderr(),
      session$offset[[i]]
    )
    session$offset[[i]] <- file.size(path)
  }
  status <- session$process$get_exit_status()
  if (!file.exists(session$output) || (!is.null(status) && status != 0L)) {
    stop(
      "Build R session ended with status ",
      status,
      ".",
      if (length(detail)) paste0("\n", paste(detail, collapse = "\n")),
      call. = FALSE
    )
  }
  response <- .analysis_read(session$output)
  session$busy <- !is.null(response$failure)
  if (unlink(session$output)) {
    stop("Cannot remove the previous R step result.")
  }
  if (!is.null(session$step)) {
    .analysis_record(session$step, response$inventory, response$changes)
  }
  for (condition in response$conditions) {
    if (inherits(condition, "message")) {
      message(condition)
    } else {
      warning(condition)
    }
  }
  if (
    inherits(response$failure, "packageNotFoundError") && !is.null(session$step)
  ) {
    if (.analysis_separate()) {
      package <- response$failure$package
      stop(
        "Missing R analysis package ",
        package,
        " in ",
        session$step$type,
        " ",
        session$step$path,
        ". ",
        if (identical(package, "projr")) {
          "For code that calls projr directly, remove settings.r.library."
        } else {
          "Restore or install it in the selected analysis library (settings.r.library)."
        },
        call. = FALSE
      )
    }
    stop(
      "Missing R package in ",
      session$step$type,
      " ",
      session$step$path,
      ": ",
      conditionMessage(response$failure),
      ". Install it before building with ",
      "install.packages(",
      encodeString(response$failure$package, quote = '"'),
      ").",
      call. = FALSE
    )
  }
  if (!is.null(response$failure)) {
    stop(response$failure)
  }
  response$value
}

.analysis_record <- function(step, inventory, changes) {
  run <- .build_user_state$current
  if (fs::is_absolute_path(step$path) || startsWith(step$path, "../")) {
    step$path <- basename(step$path)
  }
  record <- run$analysis
  for (key in c("inventories", "changes")) {
    item <- if (key == "inventories") inventory else changes
    index <- match(TRUE, vapply(record[[key]], identical, logical(1), item))
    if (is.na(index)) {
      index <- length(record[[key]]) + 1L
      record[[key]][[index]] <- item
      .log_build_append(
        paste("R", key, index, jsonlite::toJSON(item, auto_unbox = TRUE)),
        "debug"
      )
    }
    step[[key]] <- index
  }
  record$steps[[length(record$steps) + 1L]] <- step
  run$analysis <- record
  .log_build_append(
    paste("R step", jsonlite::toJSON(step, auto_unbox = TRUE)),
    "debug"
  )
}

# On Windows a renamed request or result can be visible before it opens.
.analysis_read <- function(path) {
  # Register cleanup before opening. An interrupted open can leak a slot on R 4.1.
  connection <- gzfile(path)
  on.exit(close(connection))
  for (attempt in seq_len(10L)) {
    if (attempt > 1L) {
      Sys.sleep(0.025)
    }
    failure <- tryCatch(
      open(connection, "rb"),
      warning = identity,
      error = identity
    )
    if (isOpen(connection)) {
      return(readRDS(connection))
    }
  }
  stop(
    "Cannot open R step file ",
    path,
    ": ",
    conditionMessage(failure),
    call. = FALSE
  )
}

# The worker and reader use only base R so a plain R script needs no projr.
.analysis_worker <- function() {
  folder <- dirname(commandArgs(TRUE)[[1L]])
  input <- file.path(folder, "input")
  output <- file.path(folder, "output")
  pending <- file.path(folder, "result")
  done <- file.path(folder, "stop")
  packages <- function() {
    names <- sort(loadedNamespaces(), method = "radix")
    vapply(
      names,
      function(x) as.character(getNamespaceVersion(x)),
      character(1)
    )
  }
  first <- TRUE
  repeat {
    while (!file.exists(input)) {
      if (file.exists(done) || !dir.exists(folder)) {
        return(invisible(NULL))
      }
      Sys.sleep(0.025)
    }
    task <- .analysis_read(input)
    if (unlink(input)) {
      stop("Cannot remove the R step request.")
    }
    if (first) {
      if (!is.null(task$source)) {
        .libPaths(task$driver, include.site = FALSE)
        getExportedValue("pkgload", "load_all")(
          task$source,
          compile = FALSE,
          attach = FALSE,
          export_all = FALSE,
          attach_testthat = FALSE,
          quiet = TRUE
        )
      }
      .libPaths(task$libraries, include.site = FALSE)
      if (task$separate) {
        # Startup may have loaded a package from a different library.
        for (pkg in setdiff(loadedNamespaces(), "base")) {
          path <- getNamespaceInfo(asNamespace(pkg), "path")
          selected <- find.package(pkg, lib.loc = .libPaths(), quiet = TRUE)
          if (
            !length(selected) || normalizePath(path) != normalizePath(selected)
          ) {
            stop(
              "R startup loaded ",
              pkg,
              " outside the selected analysis library."
            )
          }
        }
        if (!all(dir.exists(task$libraries))) {
          stop("Missing R analysis library.")
        }
        libs <- paste(.libPaths(), collapse = .Platform$path.sep)
        Sys.setenv(R_LIBS = libs, R_LIBS_USER = libs, R_LIBS_SITE = "NULL")
      }
      first <- FALSE
    }
    if (length(task$vars)) {
      vars <- task$vars
      Sys.unsetenv(names(vars)[is.na(vars)])
      if (any(!is.na(vars))) do.call(Sys.setenv, as.list(vars[!is.na(vars)]))
    }
    setwd(task$wd)
    conditions <- list()
    failure <- NULL
    failed <- function(condition) {
      failure <<- condition
      NULL
    }
    before <- packages()
    value <- tryCatch(
      withCallingHandlers(
        do.call(task$fun, task$args),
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
    after <- packages()
    common <- intersect(names(before), names(after))
    changed <- common[before[common] != after[common]]
    response <- list(
      value = value,
      conditions = conditions,
      failure = failure,
      inventory = list(
        r = as.character(getRversion()),
        packages = as.list(before)
      ),
      changes = list(
        loaded = as.list(after[setdiff(names(after), names(before))]),
        unloaded = setdiff(names(before), names(after)),
        changed = as.list(after[changed])
      )
    )
    flush(stdout())
    flush(stderr())
    saveRDS(response, pending)
    if (!file.rename(pending, output)) {
      stop("Cannot return the R step result.")
    }
    # Stay alive until the parent has collected the result. On failure it
    # needs the live process tree to stop children before restoring files.
  }
}
