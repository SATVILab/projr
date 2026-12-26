.build_quarto_pkg_available <- function() {
  length(find.package("quarto", lib.loc = .libPaths(), quiet = TRUE)) > 0L &&
    requireNamespace("quarto", quietly = TRUE)
}

.build_quarto_path <- function() {
  env <- Sys.getenv("QUARTO_PATH", unset = "")
  path <- if (nzchar(env)) {
    if (file.exists(env) && !dir.exists(env)) env else unname(Sys.which(env))
  } else {
    unname(Sys.which("quarto"))
  }
  if (!nzchar(path) && .build_quarto_pkg_available()) {
    path <- tryCatch(quarto::quarto_path(), error = function(error) "")
  }
  if (length(path) && !is.na(path) && nzchar(path)) path else ""
}

.build_quarto_check_cli <- function(quarto, required) {
  help_flags <- function(command) {
    if (!nzchar(quarto)) {
      return(character())
    }
    result <- tryCatch(
      processx::run(
        quarto,
        c(command, "--help"),
        error_on_status = FALSE,
        timeout = 30
      ),
      error = function(e) NULL
    )
    if (is.null(result) || result$status != 0L) {
      return(character())
    }
    help <- paste(result$stdout, result$stderr)
    regmatches(
      help,
      gregexpr(
        "(?<![[:alnum:]_-])--?[[:alpha:]][[:alnum:]-]*",
        help,
        perl = TRUE
      )
    )[[1L]]
  }
  # Quarto incorporates Pandoc flags that its own render help omits.
  missing <- setdiff(names(required), help_flags("render"))
  if (length(missing)) {
    missing <- setdiff(missing, help_flags("pandoc"))
  }
  if (length(missing)) {
    options <- paste0(required[missing], " (", missing, ")")
    stop(
      "The installed Quarto R package and CLI cannot render with ",
      paste(options, collapse = ", "),
      ". Update the quarto R package and install a Quarto CLI that supports the listed flags.",
      call. = FALSE
    )
  }
}

.build_quarto_available <- function() {
  .build_quarto_pkg_available() || nzchar(.build_quarto_path())
}

.build_quarto_require <- function() {
  if (.build_quarto_available()) {
    return(invisible(TRUE))
  }
  stop(
    "Quarto is required to render Quarto documents and projects. ",
    "Install the Quarto CLI (https://quarto.org) and ensure it is on PATH ",
    "(or set QUARTO_PATH), or install the 'quarto' R package.",
    call. = FALSE
  )
}

.build_quarto_inspect <- function(input = .path_get(), profile = NULL) {
  if (.build_quarto_pkg_available() && !length(profile)) {
    inspect <- quarto::quarto_inspect
    if ("quiet" %in% names(formals(inspect))) {
      return(inspect(as.character(input), quiet = TRUE))
    }
  }
  quarto <- .build_quarto_path()
  if (!nzchar(quarto)) {
    stop("Quarto is required to inspect the project inputs.", call. = FALSE)
  }
  result <- processx::run(
    quarto,
    c(
      "inspect",
      as.character(input),
      if (length(profile)) c("--profile", paste(profile, collapse = ","))
    ),
    error_on_status = FALSE,
    cleanup_tree = TRUE
  )
  if (result$status != 0L) {
    stop(
      "Could not inspect Quarto input: ",
      trimws(result$stderr),
      call. = FALSE
    )
  }
  jsonlite::fromJSON(result$stdout)
}

.build_quarto_project_inspect <- function(profile = NULL) {
  if (is.null(profile) && !nzchar(Sys.getenv("QUARTO_PROFILE"))) {
    profile <- .profile_config("quarto")$profile
  }
  .build_quarto_inspect(.path_get(), profile = profile)
}

.build_quarto_cli_args <- function(args, allow_extra = FALSE) {
  known <- c(
    "input",
    "output_format",
    "output_file",
    "execute",
    "execute_params",
    "execute_dir",
    "execute_daemon",
    "execute_daemon_restart",
    "execute_debug",
    "use_freezer",
    "cache",
    "cache_refresh",
    "metadata",
    "metadata_file",
    "debug",
    "quiet",
    "profile",
    "quarto_args",
    "pandoc_args",
    "as_job"
  )
  extra <- setdiff(names(args), known)
  if (length(extra) && !allow_extra) {
    stop(
      "Unsupported Quarto CLI option(s): ",
      paste(extra, collapse = ", "),
      ". Pass additional flags via quarto_args.",
      call. = FALSE
    )
  }

  cli <- "render"
  temp_files <- character()
  if (!is.null(args$input)) {
    cli <- c(cli, as.character(args$input))
  }
  if (!is.null(args$output_format)) {
    cli <- c(
      cli,
      "--to",
      paste(as.character(args$output_format), collapse = ",")
    )
  }
  if (!is.null(args$output_file)) {
    cli <- c(cli, "--output", as.character(args$output_file))
  }
  if (isTRUE(args$execute)) {
    cli <- c(cli, "--execute")
  } else if (isFALSE(args$execute)) {
    cli <- c(cli, "--no-execute")
  }
  if (!is.null(args$execute_params)) {
    if (
      is.character(args$execute_params) &&
        length(args$execute_params) == 1L &&
        file.exists(args$execute_params)
    ) {
      cli <- c(cli, "--execute-params", args$execute_params)
    } else {
      params_file <- tempfile("projr-quarto-params-", fileext = ".yml")
      yaml::write_yaml(
        args$execute_params,
        params_file,
        handlers = list(logical = .build_quarto_yaml_logical)
      )
      temp_files <- c(temp_files, params_file)
      cli <- c(cli, "--execute-params", params_file)
    }
  }
  if (!is.null(args$execute_dir)) {
    cli <- c(cli, "--execute-dir", as.character(args$execute_dir))
  }
  if (!is.null(args$execute_daemon)) {
    daemon <- if (isFALSE(args$execute_daemon)) {
      "0"
    } else if (isTRUE(args$execute_daemon)) {
      "300"
    } else {
      as.character(args$execute_daemon)
    }
    cli <- c(cli, "--execute-daemon", daemon)
  }
  if (isTRUE(args$execute_daemon_restart)) {
    cli <- c(cli, "--execute-daemon-restart")
  }
  if (isTRUE(args$execute_debug)) {
    cli <- c(cli, "--execute-debug")
  }
  if (isTRUE(args$use_freezer)) {
    cli <- c(cli, "--use-freezer")
  }
  if (isTRUE(args$cache)) {
    cli <- c(cli, "--cache")
  } else if (isFALSE(args$cache)) {
    cli <- c(cli, "--no-cache")
  }
  if (isTRUE(args$cache_refresh)) {
    cli <- c(cli, "--cache-refresh")
  }
  if (!is.null(args$metadata)) {
    if (allow_extra && length(args$metadata_file) == 1L) {
      metadata <- yaml::read_yaml(args$metadata_file, eval.expr = FALSE)
      metadata[names(args$metadata)] <- args$metadata
      args$metadata <- metadata
      args$metadata_file <- NULL
    }
    meta_file <- tempfile("projr-quarto-meta-", fileext = ".yml")
    yaml::write_yaml(
      args$metadata,
      meta_file,
      handlers = list(logical = .build_quarto_yaml_logical)
    )
    temp_files <- c(temp_files, meta_file)
    cli <- c(cli, "--metadata-file", meta_file)
  }
  if (!is.null(args$metadata_file)) {
    for (mf in as.character(args$metadata_file)) {
      cli <- c(cli, "--metadata-file", mf)
    }
  }
  if (isTRUE(args$debug)) {
    cli <- c(cli, "--debug")
  }
  if (isTRUE(args$quiet)) {
    cli <- c(cli, "--quiet")
  }
  if (length(args$profile)) {
    cli <- c(
      cli,
      "--profile",
      paste(as.character(args$profile), collapse = ",")
    )
  }
  for (option in extra) {
    value <- args[[option]]
    if (is.null(value)) {
      next
    }
    if (!is.atomic(value) || length(value) != 1L || is.na(value)) {
      stop(
        "Cannot pass Quarto option '",
        option,
        "' to the CLI. Update the quarto R package.",
        call. = FALSE
      )
    }
    flag <- paste0("--", gsub("_", "-", option, fixed = TRUE))
    if (is.logical(value)) {
      cli <- c(cli, if (value) flag else paste0("--no-", substring(flag, 3L)))
    } else {
      cli <- c(cli, flag, as.character(value))
    }
  }
  if (length(args$quarto_args)) {
    cli <- c(cli, as.character(args$quarto_args))
  }
  if (length(args$pandoc_args)) {
    cli <- c(cli, as.character(args$pandoc_args))
  }
  list(args = cli, temp_files = temp_files)
}

# yaml gained verbatim_logical() after the older versions supported here.
.build_quarto_yaml_logical <- function(value) {
  structure(tolower(as.character(value)), class = "verbatim")
}

.build_quarto_render_cli <- function(
  args,
  check = FALSE,
  launch = .build_user_call
) {
  quarto <- .build_quarto_path()
  if (!nzchar(quarto)) {
    .build_quarto_require()
  }
  cli <- .build_quarto_cli_args(args, allow_extra = check)
  if (check) {
    on.exit(unlink(cli$temp_files), add = TRUE)
    flags <- sub("=.*$", "", grep("^--?[[:alpha:]]", cli$args, value = TRUE))
    names <- gsub("-", "_", sub("^--?", "", flags))
    .build_quarto_check_cli(quarto, stats::setNames(names, flags))
  }
  # The wrapper compatibility check already runs inside the build R session.
  if (check) {
    return(.build_quarto_run_cli(quarto, cli$args))
  }
  if (.analysis_separate()) {
    return(launch(
      function(quarto, args) {
        # Use the native CLI without requiring processx in the study.
        Sys.setenv(QUARTO_R = R.home("bin"))
        status <- system2(quarto, shQuote(args))
        if (status != 0L) {
          stop("Quarto exited with status ", status)
        }
        invisible(NULL)
      },
      list(quarto, cli$args),
      cleanup = cli$temp_files
    ))
  }
  launch(
    .build_quarto_run_cli,
    list(quarto, cli$args),
    cleanup = cli$temp_files
  )
}

.build_quarto_run_cli <- function(quarto, cli_args) {
  if (!nzchar(Sys.getenv("QUARTO_R", unset = ""))) {
    old_r <- Sys.getenv("QUARTO_R", unset = NA_character_)
    Sys.setenv(QUARTO_R = R.home("bin"))
    on.exit(
      if (is.na(old_r)) {
        Sys.unsetenv("QUARTO_R")
      } else {
        Sys.setenv(QUARTO_R = old_r)
      },
      add = TRUE
    )
  }
  result <- processx::run(
    quarto,
    cli_args,
    wd = getwd(),
    error_on_status = FALSE,
    cleanup_tree = TRUE
  )
  if (result$status != 0L) {
    detail <- trimws(paste(
      c(
        if (nzchar(result$stderr)) result$stderr,
        if (!nzchar(result$stderr) && nzchar(result$stdout)) result$stdout
      ),
      collapse = "\n"
    ))
    stop(
      if (nzchar(detail)) {
        detail
      } else {
        paste0("Quarto exited with status ", result$status)
      },
      call. = FALSE
    )
  }
  invisible(NULL)
}

.build_native_document_command <- function(engine) {
  name <- switch(engine, typst = "typst", latex = "latexmk", pandoc = "pandoc")
  path <- unname(Sys.which(name))
  if (nzchar(path)) {
    return(path)
  }
  if (engine != "latex") {
    quarto <- .build_quarto_path()
    if (nzchar(quarto)) {
      return(c(quarto, name))
    }
  }
  stop(
    "Install ",
    name,
    if (engine != "latex") " or Quarto",
    " to render ",
    engine,
    " documents.",
    call. = FALSE
  )
}

.build_native_document_path <- function(script, engine) {
  paste0(
    tools::file_path_sans_ext(script),
    if (engine == "pandoc") ".html" else ".pdf"
  )
}

.build_engine_native_document <- function(script, engine, options) {
  command <- .build_native_document_command(engine)
  .assert_in(names(options), "args", nm = paste0("args_engine.", engine))
  extra <- options[["args"]]
  .assert_chr(extra, nm = paste0("args_engine.", engine, ".args"))
  output <- .build_native_document_path(script, engine)
  input <- as.character(fs::path_abs(script, start = .path_get()))
  args <- switch(
    engine,
    typst = c("compile", extra, input, basename(output)),
    latex = c(
      "-pdf",
      "-interaction=nonstopmode",
      "-halt-on-error",
      extra,
      input
    ),
    pandoc = c(
      "--standalone",
      "--self-contained",
      extra,
      input,
      "--output",
      basename(output)
    )
  )
  .cli_step("Rendering {fs::path_rel(script)} with {engine}")
  result <- processx::run(
    command[[1L]],
    c(command[-1L], args),
    wd = dirname(input),
    error_on_status = FALSE,
    cleanup_tree = TRUE
  )
  if (result$status != 0L) {
    detail <- if (nzchar(trimws(result$stderr))) {
      result$stderr
    } else {
      result$stdout
    }
    return(paste0("Error rendering ", script, ": ", trimws(detail)))
  }
  if (!fs::is_file(output)) {
    return(paste0("Rendering ", script, " did not produce ", output, "."))
  }
  list(paths = output)
}

.notebook_first_cell <- function(notebook) {
  cell <- if (length(notebook$cells)) notebook$cells[[1L]]
  if (!length(cell$cell_type) || !cell$cell_type %in% c("markdown", "raw")) {
    return(character())
  }
  strsplit(paste0(unlist(cell$source), collapse = ""), "\n", fixed = TRUE)[[1L]]
}

.notebook_execute <- function(frontmatter) {
  execute <- frontmatter[["execute"]]
  if (is.list(execute)) execute[["enabled"]] else execute
}

.build_notebooks_execute <- function() {
  !isFALSE(.yml_build_get_nm("execute-notebooks", NULL))
}

# Quarto's project-wide --execute flag would override other documents' own
# settings. Set the default in the member notebooks only and restore the bytes
# as soon as Quarto finishes, including when rendering fails.
.build_project_notebook_execution <- function(scripts, profile) {
  originals <- list()
  restore <- function() {
    for (path in names(originals)) {
      writeBin(originals[[path]], .project_write_path(path))
    }
  }
  complete <- FALSE
  on.exit(if (!complete) restore())
  # Selected chapters can retain additional notebooks in book appendices.
  notebooks <- if (
    length(scripts) &&
      !identical(.build_quarto_project_config(profile)$project$type, "book")
  ) {
    scripts[tolower(tools::file_ext(scripts)) == "ipynb"]
  } else {
    list.files(
      .path_get(),
      "[.]ipynb$",
      recursive = TRUE,
      ignore.case = TRUE
    )
  }
  if (length(notebooks)) {
    project <- .build_quarto_project_inspect(profile)
    notebooks <- if (!isFALSE(.notebook_execute(project$config))) {
      inputs <- project$files$input
      inputs[tolower(tools::file_ext(inputs)) == "ipynb"]
    }
  }
  for (path in notebooks) {
    target <- .project_write_path(path)
    original <- readBin(path, "raw", n = file.size(path))
    notebook <- jsonlite::parse_json(rawToChar(original))
    lines <- .notebook_first_cell(notebook)
    fences <- which(trimws(lines, which = "right") == "---")
    front <- .build_frontmatter_lines(lines)
    if (!is.null(.notebook_execute(front))) {
      next
    }
    front$execute$enabled <- TRUE
    logical_values <- function(x) {
      structure(tolower(as.character(x)), class = "verbatim")
    }
    header <- paste0(
      "---\n",
      yaml::as.yaml(front, handlers = list(logical = logical_values)),
      "---\n"
    )
    if (length(fences) > 1L && fences[[1L]] == 1L) {
      body <- lines[seq_along(lines) > fences[[2L]]]
      notebook$cells[[1L]]$source <- paste0(
        header,
        paste(body, collapse = "\n")
      )
    } else {
      cell <- list(
        cell_type = "raw",
        metadata = stats::setNames(list(), character()),
        source = header
      )
      if (isTRUE(notebook$nbformat_minor >= 5L)) {
        cell$id <- substr(uuid::UUIDgenerate(), 1L, 8L)
      }
      notebook$cells <- c(list(cell), notebook$cells)
    }
    originals[[path]] <- original
    jsonlite::write_json(
      notebook,
      target,
      auto_unbox = TRUE,
      null = "null"
    )
  }
  complete <- TRUE
  restore
}
