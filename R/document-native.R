.build_quarto_path <- function() {
  path <- unname(Sys.which(Sys.getenv("QUARTO_PATH", unset = "quarto")))
  if (!nzchar(path) && requireNamespace("quarto", quietly = TRUE)) {
    path <- tryCatch(quarto::quarto_path(), error = function(error) "")
  }
  if (length(path) && !is.na(path) && nzchar(path)) path else ""
}

.build_quarto_project_inspect <- function(profile = NULL) {
  if (!length(profile) && !nzchar(Sys.getenv("QUARTO_PROFILE"))) {
    profile <- .profile_config("quarto")$profile
  }
  quarto <- .build_quarto_path()
  if (!nzchar(quarto)) {
    stop("Quarto is required to inspect the project inputs.", call. = FALSE)
  }
  result <- processx::run(
    quarto,
    c(
      "inspect",
      .path_get(),
      if (length(profile)) c("--profile", paste(profile, collapse = ","))
    ),
    error_on_status = FALSE
  )
  if (result$status != 0L) {
    stop(
      "Could not inspect Quarto project: ",
      trimws(result$stderr),
      call. = FALSE
    )
  }
  jsonlite::fromJSON(result$stdout)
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
  notebooks <- if (length(scripts)) {
    scripts[tolower(tools::file_ext(scripts)) == "ipynb"]
  } else {
    list.files(.path_get(), "[.]ipynb$", recursive = TRUE, ignore.case = TRUE)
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
