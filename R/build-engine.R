.build_engine <- function(
  scripts,
  version_run_on_list,
  args_engine,
  engine = .engine_get(scripts),
  collect_paths = FALSE
) {
  # Handle case where no documents are found
  if (identical(engine, character(1L))) {
    build_error <- paste0(
      "No Quarto or RMarkdown documents found in the project directory. ",
      "Please create either a .qmd or .Rmd file, or specify the file path explicitly."
    )
  } else {
    if (engine %in% c("bookdown", "quarto_project")) {
      .build_native_project_check(engine, args_engine, scripts)
    }
    if (engine %in% c("bookdown", "quarto_project") && length(scripts)) {
      .cli_debug(
        "Selected project documents: {paste(scripts, collapse = ', ')}"
      )
    }
    build_error <- switch(
      engine,
      "bookdown" = .build_engine_bookdown(args_engine),
      "quarto_project" = .build_engine_quarto_project(args_engine, scripts),
      "quarto_document" = .build_engine_qmd(scripts, args_engine),
      "notebook" = .build_engine_qmd(scripts, args_engine, notebook = TRUE),
      "rmd" = .build_engine_rmd(scripts, args_engine, collect_paths),
      "typst" = ,
      "latex" = ,
      "pandoc" = .build_engine_native_document(scripts, engine, args_engine),
      "r" = ,
      "python" = tryCatch(.script_run(scripts), error = function(e) {
        message <- conditionMessage(e)
        if (!is.null(attr(scripts, "parallel_group", exact = TRUE))) {
          message <- paste0(
            "Script '",
            fs::path_rel(scripts, start = .path_get()),
            "' failed: ",
            message
          )
        }
        message
      })
    )
  }

  if (is.list(build_error)) {
    return(invisible(build_error[["paths"]]))
  }
  .build_engine_error(build_error, version_run_on_list)
  if (collect_paths && engine %in% c("quarto_document", "notebook")) {
    return(invisible(.build_copy_docs_quarto_paths_get(
      .build_frontmatter_get(scripts),
      scripts,
      args_engine
    )))
  }
  invisible(TRUE)
}

.build_engine_bookdown <- function(args_engine) {
  .cli_step("Rendering Bookdown project")
  if (.analysis_separate()) {
    # A private worker needs neither callr nor projr in the study library.
    .build_user_call(
      function(args) {
        do.call(bookdown::render_book, args)
        invisible(NULL)
      },
      list(args_engine),
      private = TRUE
    )
    return(NULL)
  }
  .dep_install("bookdown")
  # Bookdown can cache a different project's YAML after a standalone R Markdown render.
  x_return <- try(.build_user_call(
    function(args, arch) {
      callr::r(
        function(args) try(do.call(bookdown::render_book, args), silent = TRUE),
        list(args),
        arch = arch,
        show = TRUE,
        system_profile = TRUE,
        user_profile = TRUE
      )
    },
    list(args_engine, .r_child()$arch)
  ))
  err_msg <- .try_err_msg_get(x_return, require_try_error = FALSE)
  if (is.null(err_msg)) {
    return(NULL)
  }
  paste0("Error rendering bookdown project ", err_msg)
}

.build_quarto_render <- function(args, launch = .build_user_call) {
  if (
    .analysis_separate() ||
      !.build_quarto_pkg_available()
  ) {
    return(.build_quarto_render_cli(args, launch = launch))
  }
  launch(
    function(args) {
      utils::getFromNamespace(".build_quarto_render_compat", "projr")(args)
    },
    list(args)
  )
}

.build_quarto_render_compat <- function(args, render = quarto::quarto_render) {
  supported <- names(formals(render))
  # A background RStudio job would return before outputs and hooks are ready.
  args$as_job <- if ("as_job" %in% supported) FALSE
  # Older wrappers append pandoc_args directly to the same Quarto command.
  if (!"quarto_args" %in% supported && "pandoc_args" %in% supported) {
    args$pandoc_args <- c(args[["quarto_args"]], args[["pandoc_args"]])
    args$quarto_args <- NULL
  }
  unsupported <- setdiff(
    names(Filter(Negate(is.null), args)),
    c("", supported, "profile")
  )
  argument_names <- names(args) %||% rep("", length(args))
  positional <- !nzchar(argument_names)
  if (length(unsupported)) {
    slots <- setdiff(supported, c(names(args), "..."))
    if (sum(positional) > length(slots)) {
      stop(
        "Name the positional Quarto options to use the CLI fallback.",
        call. = FALSE
      )
    }
    names(args)[positional] <- utils::head(slots, sum(positional))
    return(.build_quarto_render_cli(args, check = TRUE))
  }
  profile <- args[["profile"]]
  if (!"profile" %in% supported && length(profile)) {
    .build_quarto_check_cli(.build_quarto_path(), c("--profile" = "profile"))
    previous <- Sys.getenv("QUARTO_PROFILE", unset = NA_character_)
    on.exit(
      if (is.na(previous)) {
        Sys.unsetenv("QUARTO_PROFILE")
      } else {
        Sys.setenv(QUARTO_PROFILE = previous)
      }
    )
    Sys.setenv(QUARTO_PROFILE = paste(profile, collapse = ","))
  }
  do.call(render, args[positional | argument_names %in% supported])
}

.build_engine_quarto_project <- function(args_engine, scripts = NULL) {
  .build_quarto_require()
  .cli_step("Rendering Quarto project")
  if (is.null(args_engine[["execute"]]) && .build_notebooks_execute()) {
    restore <- .build_project_notebook_execution(
      scripts,
      args_engine[["profile"]]
    )
    on.exit(restore(), add = TRUE)
  }
  if (
    .build_docs_collect() &&
      (length(args_engine[["profile"]]) || nzchar(Sys.getenv("QUARTO_PROFILE")))
  ) {
    # A profile can override the staging directory set in the root Quarto YAML.
    output_dir <- .yml_quarto_get_output_dir()
    if (length(output_dir)) {
      args_engine$quarto_args <- c(
        args_engine$quarto_args,
        "--output-dir",
        output_dir
      )
    }
  }
  x_return <- try(.build_quarto_render(args_engine))
  err_msg <- .try_err_msg_get(x_return, require_try_error = FALSE)
  if (is.null(err_msg)) {
    return(NULL)
  }
  paste0("Error rendering Quarto project ", err_msg)
}

.build_qmd_args <- function(path, args_engine, notebook = FALSE) {
  args <- .build_quarto_embed_args(path, c(list(input = path), args_engine))
  if (notebook && is.null(args[["execute"]])) {
    enabled <- .notebook_execute(.build_frontmatter_get(path))
    args$execute <- enabled %||% if (.build_notebooks_execute()) TRUE
  }
  args
}

.build_engine_qmd <- function(scripts, args_engine, notebook = FALSE) {
  .build_quarto_require()
  fn_vec <- if (notebook) scripts else .build_engine_doc_fn_get(scripts, "qmd")
  for (x in fn_vec) {
    .cli_step("Rendering Quarto document {fs::path_rel(x)}")
    args <- .build_qmd_args(x, args_engine, notebook)
    x_return <- try(.build_quarto_render(args))
    if (.is_try_error(x_return)) {
      break
    }
  }
  err_msg <- .try_err_msg_get(x_return, require_try_error = FALSE)
  if (is.null(err_msg)) {
    return(NULL)
  }
  paste0("Error rendering Quarto document ", x, ": ", err_msg)
}

.build_engine_rmd <- function(scripts, args_engine, collect_paths = FALSE) {
  if (!.analysis_separate()) {
    .dep_install("rmarkdown")
  }
  fn_vec <- .build_engine_doc_fn_get(scripts = scripts, type = "rmd")
  outputs <- character()
  for (x in fn_vec) {
    .cli_step("Rendering R Markdown document {fs::path_rel(x)}")
    x_return <- try(.build_rmd_render(x, args_engine, collect_paths))
    if (.is_try_error(x_return)) {
      break
    }
    outputs <- c(outputs, x_return)
  }
  err_msg <- .try_err_msg_get(x_return, require_try_error = FALSE)
  if (is.null(err_msg)) {
    if (collect_paths) {
      return(list(paths = unique(outputs)))
    }
    return(NULL)
  }
  paste0("Error rendering RMarkdown document ", x, ": ", err_msg)
}

# GitBook otherwise writes dependencies into a shared libs/ directory.
# A NULL lib_dir lets R Markdown use the rendered document's _files folder.
.build_rmd_gitbook_args <- function(path, args) {
  gitbook <- "bookdown::gitbook"
  requested <- args[["output_format"]]
  if (
    (!is.null(requested) &&
      !identical(requested, gitbook) &&
      !identical(requested, "all")) ||
      any(!nzchar(names(args))) ||
      any(file.exists(file.path(dirname(path), c("_site.yml", "_site.yaml"))))
  ) {
    return(args)
  }
  front <- .build_frontmatter_get(path)
  files <- c(
    args[["output_yaml"]],
    front[["output_yaml"]],
    "_output.yml",
    "_output.yaml"
  )
  files <- fs::path_abs(files, start = dirname(path))
  files <- files[file.exists(files)]
  shared <- if (length(files)) {
    yaml::read_yaml(files[[1L]], eval.expr = FALSE, readLines.warn = FALSE)
  }
  document <- front[["output"]]
  formats <- function(output) {
    if (is.character(output)) output else names(output)
  }
  if (identical(requested, "all")) {
    requested <- unique(c(formats(shared), formats(document)))
  } else if (is.null(requested)) {
    requested <- c(formats(shared), formats(document))[1L]
    # Overwriting a scalar option can change the order of shared formats.
    if (
      length(shared) > 1L &&
        gitbook %in% formats(document) &&
        (!is.list(shared) ||
          !is.list(shared[[gitbook]]) ||
          (is.list(document) && !is.list(document[[gitbook]])))
    ) {
      return(args)
    }
  }
  if (!identical(requested, gitbook)) {
    return(args)
  }
  supplied <- args[["output_options"]]
  for (options in list(document, shared)) {
    if (is.list(options) && is.list(options[[gitbook]])) {
      supplied <- c(supplied, options[[gitbook]])
    }
  }
  # Split chapters can have the same stem as an unrelated _files directory.
  split <- supplied[["split_by"]]
  if (length(split) && !isTRUE(split %in% c("none", "0", "0+number"))) {
    stop(
      "Cannot collect a split standalone GitBook report (",
      path,
      "). ",
      "Set split_by to none, disable collection with build.docs-collect: false, ",
      "or render a Bookdown project.",
      call. = FALSE
    )
  }
  defaults <- list(lib_dir = NULL, split_by = "none")
  defaults[names(supplied)] <- NULL
  if (length(defaults)) {
    args[["output_options"]] <- c(args[["output_options"]], defaults)
  }
  args
}

.build_rmd_render <- function(
  path,
  args_engine,
  collect_paths,
  launch = .build_user_call
) {
  args <- .build_rmd_embed_args(path, c(list(input = path), args_engine))
  if (collect_paths && .build_docs_collect()) {
    args <- .build_rmd_gitbook_args(path, args)
  }
  launch(
    function(args, suffix) {
      if (!"envir" %in% names(args)) {
        args$envir <- globalenv()
      }
      output <- do.call(rmarkdown::render, args)
      if (is.null(suffix)) {
        return(output)
      }
      stem <- function(path) {
        tools::file_path_sans_ext(sub(
          "[.]nb[.](html|rmd)$",
          ".html",
          path,
          ignore.case = TRUE
        ))
      }
      # A format can rename its HTML after rendering. Its new basename does
      # not establish ownership of an existing companion directory.
      requested <- match.call(
        rmarkdown::render,
        as.call(c(list(quote(render)), args))
      )[["output_file"]]
      if (is.null(requested) || anyNA(requested)) {
        input <- gsub("[ <>()|:&;#?*']", "-", basename(args[["input"]]))
        requested <- c(requested, input)
      }
      outputs <- stem(output)
      assets <- paste0(
        outputs[basename(outputs) %in% stem(basename(requested))],
        getOption("rmarkdown.files.suffix", suffix),
        recycle0 = TRUE
      )
      c(output, assets)
    },
    list(
      args,
      if (collect_paths) getOption("rmarkdown.files.suffix", "_files")
    ),
    step = list(type = "rmd", path = as.character(fs::path_rel(path)))
  )
}

.build_engine_error <- function(build_error, version_run_on_list) {
  if (!is.null(build_error)) {
    .build_version_set_post(
      version_run_on_list = version_run_on_list,
      success = FALSE
    )
    stop(build_error)
  }
  invisible(TRUE)
}

.build_engine_doc_fn_get <- function(scripts, type) {
  detect_str <- switch(
    tolower(type),
    "qmd" = "\\.qmd$",
    "rmd" = "\\.rmd$",
    stop(paste0("Unknown document type: ", type), call. = FALSE)
  )

  if (is.null(scripts)) {
    fn_vec <- list.files(.path_get(), pattern = detect_str, ignore.case = TRUE)
    missing_files <- NULL
  } else {
    # Filter files by pattern and check existence
    file_matching <- scripts[grepl(detect_str, scripts, ignore.case = TRUE)]
    fn_vec <- .file_filter_exists(file_matching)
    # Track which files are missing
    missing_files <- setdiff(file_matching, fn_vec)
  }

  fn_vec <- setdiff(
    fn_vec,
    c("README.Rmd", as.character(.path_get("README.Rmd")))
  )
  .build_engine_doc_fn_get_error(fn_vec, type, scripts, missing_files)
  fn_vec
}

.build_engine_doc_fn_get_error <- function(
  fn,
  type,
  scripts,
  missing_files = NULL
) {
  # Check if there are missing files when files were specified
  if (!is.null(missing_files) && length(missing_files) > 0) {
    document_type <- switch(
      tolower(type),
      "qmd" = "Quarto",
      "rmd" = "RMarkdown"
    )
    error_msg <- paste0(
      "The following ",
      document_type,
      " document(s) could not be found: ",
      paste0(missing_files, collapse = ", "),
      ". ",
      "Please check that the file(s) exist and have the correct extension (",
      type,
      ")."
    )
    stop(error_msg, call. = FALSE)
  }

  # Check if no files were found at all
  if (.is_given_mid(fn) && .is_len_pos(fn)) {
    return(invisible(TRUE))
  }

  document_type <- switch(tolower(type), "qmd" = "Quarto", "rmd" = "RMarkdown")

  # Create appropriate error message based on whether files were specified
  if (is.null(scripts)) {
    error_msg <- paste0(
      "No ",
      document_type,
      " documents found in the project directory. ",
      "Please create a ",
      tolower(type),
      " file or specify the file path explicitly."
    )
  } else {
    # Fallback for when no files match the pattern
    error_msg <- paste0(
      "The following ",
      document_type,
      " document(s) could not be found: ",
      paste0(scripts, collapse = ", "),
      ". ",
      "Please check that the file(s) exist and have the correct extension (",
      type,
      ")."
    )
  }

  stop(error_msg, call. = FALSE)
}

# Standalone HTML should open offline, so a standalone Quarto document embeds
# its resources unless it says otherwise, the caller passes the option, or
# `settings.self-contained-html` is false. R Markdown's HTML formats already
# embed by default; when `settings.self-contained-html` is false, pass
# `self_contained = FALSE` for standalone HTML formats unless the document or
# `args_engine` sets it. Projects (sites and books) are rendered as they are.
.build_quarto_embed_args <- function(path, args) {
  if (!.yml_settings_self_contained_html(NULL)) {
    return(args)
  }
  quarto_args <- args[["quarto_args"]] %||% character()
  if (
    any(grepl(
      "embed-resources|self-contained",
      c(quarto_args, args[["pandoc_args"]], names(args[["metadata"]]))
    ))
  ) {
    return(args)
  }
  if (.build_doc_sets_embedding(path)) {
    return(args)
  }
  args[["quarto_args"]] <- c(quarto_args, "-M", "embed-resources:true")
  args
}

.build_rmd_embed_args <- function(path, args) {
  if (.yml_settings_self_contained_html(NULL)) {
    return(args)
  }
  if (inherits(args[["output_format"]], "rmarkdown_output_format")) {
    return(args)
  }
  if ("self_contained" %in% names(args[["output_options"]])) {
    return(args)
  }
  if (.build_doc_sets_embedding(path)) {
    return(args)
  }
  formats <- .build_rmd_target_formats(path, args[["output_format"]])
  if (
    !length(formats) ||
      !all(vapply(formats, .build_rmd_supports_self_contained, logical(1)))
  ) {
    return(args)
  }
  args[["output_options"]] <- c(
    args[["output_options"]],
    list(self_contained = FALSE)
  )
  args
}

.build_rmd_target_formats <- function(
  path,
  output_format = NULL,
  frontmatter = .build_frontmatter_get(path)
) {
  if (is.character(output_format) && !identical(output_format, "all")) {
    return(output_format)
  }
  output <- frontmatter[["output"]]
  if (is.null(output)) {
    return("html_document")
  }
  if (is.character(output)) {
    return(if (identical(output_format, "all")) output else output[[1L]])
  }
  if (is.list(output) && length(names(output))) {
    return(
      if (identical(output_format, "all")) {
        names(output)
      } else {
        names(output)[[1L]]
      }
    )
  }
  "html_document"
}

.build_rmd_supports_self_contained <- function(format) {
  bare <- sub("^[^:]+::", "", format)
  if (bare %in% c("html_notebook", "html_vignette")) {
    return(FALSE)
  }
  .build_copy_docs_rmd_is_html_format(format)
}

# Whether a document's front matter sets embedding itself, at any level
# (for example under `format: html:` or `output: html_document:`).
.build_doc_sets_embedding <- function(path) {
  lines <- readLines(path, warn = FALSE)
  fences <- which(trimws(lines) == "---")
  if (length(fences) < 2L || fences[[1L]] != 1L) {
    return(FALSE)
  }
  front <- tryCatch(
    yaml::yaml.load(
      paste(lines[2:(fences[[2L]] - 1L)], collapse = "\n"),
      eval.expr = FALSE
    ),
    error = function(e) NULL
  )
  keys <- names(unlist(front))
  any(grepl("(^|[.])(embed-resources|self[-_]contained)$", keys))
}
