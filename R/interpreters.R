# Comma-separated comparisons use numeric version ordering, so 3.10 > 3.9.
.interpreter_rules <- function(value, key) {
  if (is.null(value)) {
    return(NULL)
  }
  .assert_string(value, TRUE, nm = key)
  comparison <- "(>=|<=|==|!=|>|<|=)?[[:space:]]*([0-9]+([.][0-9]+)*)"
  pattern <- paste0("^[[:space:]]*", comparison, "[[:space:]]*$")
  parts <- trimws(strsplit(paste0(value, " "), ",", fixed = TRUE)[[1L]])
  if (!length(parts) || !all(grepl(pattern, parts))) {
    stop(
      key,
      " must contain comma-separated version comparisons, e.g. '>= 3.10, < 3.13'.",
      call. = FALSE
    )
  }
  list(
    operator = sub(pattern, "\\1", parts),
    version = numeric_version(sub(pattern, "\\2", parts))
  )
}

.interpreter_settings <- function(engine) {
  key <- paste0("settings.", engine)
  value <- .yml_get(NULL)[["settings"]][[engine]]
  if (is.null(value)) {
    return(list())
  }
  if (!is.list(value) || (length(value) && is.null(names(value)))) {
    stop(key, " must be a YAML mapping.", call. = FALSE)
  }
  keys <- c("version", "path")
  if (engine == "r") {
    keys <- c(keys, "session", "startup", "packages", "library")
    if ("library" %in% names(value)) {
      .assert_string(value$library, TRUE, nm = "settings.r.library")
    }
    .assert_in_single(
      value$session,
      c("isolated", "shared"),
      nm = "settings.r.session"
    )
    .assert_in_single(
      value$startup,
      c("normal", "exclude-user"),
      nm = "settings.r.startup"
    )
  }
  .assert_in(names(value), keys, nm = key)
  .assert_string(value$path, nm = paste0(key, ".path"))
  value$rules <- .interpreter_rules(value$version, paste0(key, ".version"))
  value
}

.interpreter_check <- function(version, settings, name) {
  rules <- settings$rules
  if (is.null(rules)) {
    return(invisible(NULL))
  }
  installed <- numeric_version(version)
  components <- length(unclass(installed)[[1L]])
  ok <- vapply(
    seq_along(rules$operator),
    function(i) {
      target <- rules$version[i]
      # Compare only the requested components, including explicit zeroes.
      precision <- min(components, length(unclass(target)[[1L]]))
      actual <- installed[1L, seq_len(precision)]
      switch(
        rules$operator[[i]],
        ">=" = actual >= target,
        "<=" = actual <= target,
        ">" = actual > target,
        "<" = actual < target,
        "!=" = actual != target,
        actual == target
      )
    },
    logical(1)
  )
  if (!all(ok)) {
    stop(
      name,
      " version ",
      version,
      " does not satisfy the required range '",
      settings$version,
      "'.",
      call. = FALSE
    )
  }
}

.interpreter_warn_shared_paths <- function(config) {
  files <- c(config$base$paths, config$named$paths)
  paths <- vapply(
    config$layers,
    function(layer) {
      settings <- layer[["settings"]]
      is.list(settings) &&
        any(vapply(
          settings[c("r", "python")],
          function(value) {
            is.list(value) &&
              (!is.null(value$path) ||
                (!is.null(value$library) && !identical(value$library, "renv")))
          },
          logical(1)
        ))
    },
    logical(1)
  )
  if (any(paths)) {
    relative <- as.character(fs::path_rel(files[paths], config$root))
    local <- .yml_get_path("local", config$root)
    shared <- files[paths] != local
    tracked <- if (.git_repo_check_exists()) {
      .git_tracked_paths(relative)
    } else {
      character()
    }
    warn <- relative[shared | relative %in% tracked]
    if (length(warn)) {
      warning(
        "Keep machine-specific interpreter paths and analysis library paths in a Git-ignored _projr-local.yml. Found paths in ",
        paste(warn, collapse = ", "),
        ".",
        call. = FALSE
      )
    }
  }
}

.r_interpreter <- function(
  settings = if (!is.null(.path_project_root(FALSE))) {
    .interpreter_settings("r")
  }
) {
  policy <- list(
    session = settings$session %||% "isolated",
    startup = settings$startup %||% "normal"
  )
  path <- settings$path
  if (is.null(path)) {
    return(c(
      policy,
      list(
        version = as.character(getRversion()),
        rscript = paste0(
          .path_rscript_get(),
          if (.is_windows()) ".exe" else ""
        ),
        arch = "same"
      )
    ))
  }
  path <- as.character(.path_get(path.expand(path)))
  result <- tryCatch(
    processx::run(
      path,
      c(
        "--vanilla",
        "-e",
        "cat(as.character(getRversion()), R.home('bin'), sep = '\\n')"
      ),
      error_on_status = FALSE,
      timeout = 10000
    ),
    error = function(e) NULL
  )
  lines <- if (!is.null(result) && result$status == 0L) {
    trimws(strsplit(trimws(result$stdout), "\r?\n")[[1L]])
  }
  if (length(lines) != 2L || !grepl("^[0-9]+([.][0-9]+)+$", lines[[1L]])) {
    stop(
      "settings.r.path ('",
      path,
      "') is not a working Rscript executable.",
      call. = FALSE
    )
  }
  arch <- file.path(
    trimws(lines[[2L]]),
    if (.is_windows()) "Rterm.exe" else "R"
  )
  if (!file.exists(arch)) {
    stop(
      "Cannot find the R executable for settings.r.path at '",
      arch,
      "'.",
      call. = FALSE
    )
  }
  c(policy, list(version = lines[[1L]], rscript = path, arch = arch))
}

.r_child <- function() {
  .build_user_state$current$r %||% .r_interpreter()
}

.interpreter_report_differences <- function(recorded, current) {
  for (key in intersect(names(recorded), names(current))) {
    if (
      !is.null(recorded[[key]]) && !identical(recorded[[key]], current[[key]])
    ) {
      warning(
        "Reproduction ",
        key,
        " version is ",
        current[[key]],
        "; the build recorded ",
        recorded[[key]],
        ".",
        call. = FALSE
      )
    }
  }
}
