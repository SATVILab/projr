.build_copy_docs <- function(
  output_run,
  engines = .engines_get(),
  collected = .build_copy_docs_targets(engines),
  clear_output = "never"
) {
  force(collected)
  source <- fs::path_abs(collected$source, start = .path_get())
  dirs <- vapply(
    unique(collected$label),
    projr_path_get_dir,
    character(1),
    safe = !output_run,
    create = FALSE,
    format = "absolute"
  )
  destination <- fs::path_abs(file.path(
    dirs[collected$label],
    collected$target
  ))
  .files_check_docs(destination)
  .path_assert_length(destination)
  if (any(destination != source & destination %in% source)) {
    stop(
      "A docs destination would overwrite another rendered output.",
      call. = FALSE
    )
  }
  # Copy shared products until their last destination. Keep a product in place
  # when its renderer already wrote it to one of the requested destinations.
  copy_order <- order(match(collected$label, unique(collected$label)))
  keep <- logical(length(source))
  keep[copy_order] <- duplicated(source[copy_order], fromLast = TRUE) |
    source[copy_order] %in% source[source == destination]

  # Move project output before the standalone documents sharing its destination.
  if ("bookdown" %in% names(engines)) {
    .build_copy_docs_bookdown(output_run, clear_output = clear_output)
  }
  if ("quarto_project" %in% names(engines)) {
    .build_copy_docs_quarto_project(output_run)
  }
  for (label in unique(collected$label)) {
    matches <- collected$label == label
    .build_copy_docs_paths(
      collected$source[matches],
      output_run,
      collected$target[matches],
      label,
      keep[matches],
      clear_output = clear_output
    )
  }
  for (index in seq_along(engines)) {
    switch(
      names(engines)[[index]],
      "quarto_document" = .build_copy_docs_quarto(
        output_run,
        engines[[index]],
        clear_output = clear_output
      ),
      "rmd" = .build_copy_docs_rmd(
        output_run,
        engines[[index]],
        clear_output = clear_output
      )
    )
  }
}

.build_doc_output_label <- function(paths) {
  attr(paths, "docs", exact = TRUE) %||% "docs"
}

# Keep the usual flat layout when names are unique. When documents share a
# filename, keep each affected document and its assets together in its subdirectory.
.build_copy_docs_targets <- function(engines) {
  outputs <- engines[names(engines) == "document_output"]
  documents <- lapply(
    outputs,
    function(paths) {
      paths[file.exists(paths)]
    }
  )
  source <- as.character(unlist(documents, use.names = FALSE))
  group <- rep(seq_along(documents), lengths(documents))
  repeated_source <- unique(source[duplicated(fs::path_abs(
    source,
    start = .path_get()
  ))])
  routes <- lapply(outputs, .build_doc_output_label)[group]
  index <- rep(seq_along(source), lengths(routes))
  source <- source[index]
  target <- basename(source)
  group <- group[index]
  label <- as.character(unlist(routes, use.names = FALSE))
  if (!length(source)) {
    return(list(source = source, target = target, label = label))
  }

  project_dir <- if (any(names(engines) %in% c("quarto_project", "bookdown"))) {
    .dir_get_label_safe_path("docs")
  }
  in_project <- function(paths) {
    if (is.null(project_dir)) {
      return(rep(FALSE, length(paths)))
    }
    label == "docs" & file.exists(file.path(project_dir, paths))
  }
  keys <- file.path(label, target)
  overlap <- duplicated(keys) |
    duplicated(keys, fromLast = TRUE) |
    in_project(target)
  groups <- file.path(label, group)
  nested <- groups %in% groups[overlap]
  target[nested] <- as.character(fs::path_rel(
    source[nested],
    start = .path_get()
  ))
  conflict <- duplicated(file.path(label, target)) |
    source %in% repeated_source |
    startsWith(target, "../") |
    in_project(target)
  if (any(conflict)) {
    stop(
      "Document outputs share a destination. Give the rendered documents distinct ",
      "output filenames: ",
      paste(source[conflict], collapse = ", "),
      call. = FALSE
    )
  }
  list(source = source, target = target, label = label)
}

# copy docs - rmd
# ------------------

.build_copy_docs_rmd <- function(
  output_run,
  scripts = NULL,
  clear_output = "never"
) {
  fn_vec_rmd <- if (is.null(scripts)) {
    list.files(pattern = "\\.rmd$", ignore.case = TRUE)
  } else {
    grep("\\.rmd$", scripts, ignore.case = TRUE, value = TRUE)
  }

  for (fn in fn_vec_rmd) {
    .build_copy_docs_rmd_ind(fn, output_run, clear_output = clear_output)
  }

  invisible(TRUE)
}

.build_copy_docs_rmd_ind <- function(fn, output_run, clear_output = "never") {
  frontmatter_vec <- .build_frontmatter_get(fn)
  format <- .build_copy_docs_rmd_format_get(frontmatter_vec)
  fn_output_prefix <- .build_copy_docs_rmd_fn_prefix_get(fn)
  path_vec <- .build_copy_docs_rmd_path_get(format, fn_output_prefix)
  .build_copy_docs_paths(path_vec, output_run, clear_output = clear_output)
  invisible(TRUE)
}

.build_standalone_document_paths <- function(
  script,
  engine,
  frontmatter,
  args_engine = NULL
) {
  switch(
    engine,
    quarto_document = ,
    notebook = .build_copy_docs_quarto_paths_get(
      frontmatter,
      script,
      args_engine
    ),
    rmd = {
      formats <- if (is.null(args_engine)) {
        .build_copy_docs_rmd_format_get(frontmatter)
      } else {
        .build_rmd_target_formats(
          script,
          args_engine$output_format,
          frontmatter
        )
      }
      stem <- .build_copy_docs_rmd_fn_prefix_get(script)
      unlist(
        lapply(formats, .build_copy_docs_rmd_path_get, fn_prefix = stem),
        use.names = FALSE
      )
    },
    .build_native_document_path(script, engine)
  )
}

.build_copy_docs_rmd_path_get <- function(format, fn_prefix) {
  fn_suffix <- .build_copy_docs_rmd_fn_suffix_get(format)
  fn <- paste0(fn_prefix, ".", fn_suffix)
  # Check if this format produces HTML output that may have a _files folder
  if (.build_copy_docs_rmd_is_html_format(format)) {
    return(c(paste0(fn_prefix, "_files"), fn))
  }
  fn
}

.build_copy_docs_rmd_format_get <- function(frontmatter) {
  if (length(frontmatter) == 0) {
    return("html_document")
  }
  if (!"output" %in% names(frontmatter)) {
    return("html_document")
  }
  format <- frontmatter[["output"]]
  if (is.character(format)) {
    return(format)
  }
  names(format)[1]
}

.build_copy_docs_rmd_fn_prefix_get <- function(fn) {
  sub("\\.rmd$", "", fn, ignore.case = TRUE)
}

.build_copy_docs_rmd_is_html_format <- function(format) {
  # Check if the format produces HTML output that may have a _files folder
  html_formats <- c(
    "html_notebook",
    "revealjs::revealjs_presentation",
    "revealjs_presentation",
    "slidy_presentation",
    "flexdashboard::flex_dashboard",
    "flex_dashboard",
    "tufte::tufte_html",
    "tufte_html",
    "html_vignette",
    "ioslides_presentation",
    "html_document"
  )

  # Check exact match with HTML formats
  if (format %in% html_formats) {
    return(TRUE)
  }

  # Check if it's an html_document variant (e.g., prettydoc::html_pretty)
  if (grepl("html", format, ignore.case = TRUE)) {
    return(TRUE)
  }

  FALSE
}

.build_copy_docs_rmd_fn_suffix_get <- function(format) {
  switch(
    format,
    "html_notebook" = "nb.html",
    "word_document" = "docx",
    "tufte::tufte_handout" = ,
    "tufte_handout" = ,
    "tufte::tufte_book" = ,
    "tufte_book" = ,
    "context_document" = ,
    "beamer_presentation" = "pdf",
    "powerpoint_presentation" = "pptx",
    "revealjs::revealjs_presentation" = ,
    "revealjs_presentation" = ,
    "slidy_presentation" = ,
    "flexdashboard::flex_dashboard" = ,
    "flex_dashboard" = ,
    "tufte::tufte_html" = ,
    "tufte_html" = ,
    "html_vignette" = ,
    "ioslides_presentation" = "html",
    "github_document" = "md",
    gsub("_document", "", format)
  )
}

# copy docs - quarto
# ------------------

.build_copy_docs_quarto <- function(
  output_run,
  scripts = NULL,
  clear_output = "never"
) {
  fn_vec_qmd <- if (is.null(scripts)) {
    list.files(pattern = "\\.qmd$", ignore.case = TRUE)
  } else {
    grep("\\.qmd$", scripts, ignore.case = TRUE, value = TRUE)
  }

  for (fn in fn_vec_qmd) {
    .build_copy_docs_quarto_ind(fn, output_run, clear_output = clear_output)
  }

  invisible(TRUE)
}

.build_copy_docs_quarto_ind <- function(
  fn,
  output_run,
  clear_output = "never"
) {
  frontmatter_vec <- .build_frontmatter_get(fn)
  .build_copy_docs_paths(
    .build_copy_docs_quarto_paths_get(frontmatter_vec, fn),
    output_run,
    clear_output = clear_output
  )
  invisible(TRUE)
}

.build_copy_docs_quarto_paths_get <- function(
  frontmatter,
  script,
  args_engine = list()
) {
  formats <- names(frontmatter[["format"]]) %||%
    .build_copy_docs_quarto_format_get(frontmatter)
  requested_format <- args_engine[["output_format"]]
  if (!is.null(requested_format) && !identical(requested_format, "all")) {
    formats <- requested_format
  }
  paths <- lapply(formats, function(format) {
    options <- frontmatter[["format"]]
    if (is.list(options) && is.list(options[[format]])) {
      frontmatter[["output-file"]] <- options[[format]][["output-file"]] %||%
        frontmatter[["output-file"]]
    }
    frontmatter[["output-file"]] <- args_engine[["output_file"]] %||%
      frontmatter[["output-file"]]
    prefix <- .build_copy_docs_quarto_fn_prefix_get(frontmatter, script)
    .build_copy_docs_quarto_path_get(format, prefix)
  })
  paths <- unlist(paths, use.names = FALSE)
  files <- paths[!endsWith(paths, "_files")]
  assets <- paths[endsWith(paths, "_files")]
  unique(c(
    paste0(tools::file_path_sans_ext(script), "_files"),
    files,
    assets[dir.exists(assets)]
  ))
}

.build_copy_docs_quarto_format_get <- function(frontmatter) {
  if (length(frontmatter) == 0) {
    return("html")
  }
  if (!"format" %in% names(frontmatter)) {
    return("html")
  }
  format <- frontmatter[["format"]]
  if (is.character(format)) {
    return(format)
  }
  names(format)[1]
}

.build_copy_docs_quarto_path_get <- function(format, fn_prefix) {
  fn_suffix <- .build_copy_docs_quarto_fn_suffix_get(format)
  extension <- paste0(".", fn_suffix)
  has_extension <- endsWith(fn_prefix, extension)
  fn <- if (has_extension) fn_prefix else paste0(fn_prefix, extension)
  stem <- if (has_extension) tools::file_path_sans_ext(fn_prefix) else fn_prefix
  c(paste0(stem, "_files"), fn)
}

.build_copy_docs_quarto_is_html_format <- function(format) {
  html_formats <- c(
    "html",
    "revealjs",
    "dashboard",
    "s5",
    "slidy",
    "dzslides"
  )
  format %in% html_formats
}

.build_copy_docs_quarto_fn_prefix_get <- function(frontmatter, fn) {
  if (!"output-file" %in% names(frontmatter)) {
    return(tools::file_path_sans_ext(fn))
  }
  output_file <- sub(
    "\\.qmd$",
    "",
    frontmatter[["output-file"]],
    ignore.case = TRUE
  )
  if (dirname(fn) == ".") output_file else file.path(dirname(fn), output_file)
}


.build_copy_docs_quarto_fn_suffix_get <- function(format) {
  switch(
    format,
    "revealjs" = "html",
    "beamer" = "pdf",
    "typst" = "pdf",
    "gfm" = ,
    "commonmark" = ,
    "commonmark_x" = ,
    "markdown" = ,
    "markdown_phpextra" = ,
    "markdown_github" = ,
    "markdown_mmd" = ,
    "markdown_strict" = "md",
    "dashboard" = "html",
    "s5" = "html",
    "slidy" = "html",
    "dzslides" = "html",
    format
  )
}

# copy docs - bookdown
# ------------------

.build_copy_docs_bookdown <- function(output_run, clear_output = "never") {
  if (!output_run) {
    # no copying required as we build directly to the
    # temporary location, which is final if
    # not in an output run
    return(invisible(FALSE))
  }

  # Get source directory (temporary build location in cache)
  source_dir <- .path_resolve_root(.dir_get_label_safe_path("docs"))

  if (!dir.exists(source_dir)) {
    .cli_info("Bookdown output directory not found: {source_dir}")
    return(invisible(FALSE))
  }

  # Get destination directory (final docs location)
  dest_dir <- projr_path_get_dir("docs", safe = !output_run)

  # Copy all contents from source to destination
  .build_move_project_docs(source_dir, dest_dir)

  # Copy the <book_filename>_files directory if it exists
  # This contains knitr cache files (figures, etc.) from the working directory
  .build_copy_docs_bookdown_files(output_run, clear_output = clear_output)

  .cli_info("Copied bookdown output from {source_dir} to {dest_dir}")
  invisible(TRUE)
}

.build_copy_docs_bookdown_files <- function(
  output_run,
  clear_output = "never"
) {
  # Get the book filename from _bookdown.yml
  book_filename <- .yml_bd_get_book_filename()
  files_dir_name <- paste0(book_filename, "_files")

  # Source is in the cache build directory (working directory during build)
  cache_dir <- .dir_get_cache_auto_version(profile = NULL)
  source_files_dir <- file.path(cache_dir, files_dir_name)

  # Skip if the _files directory doesn't exist
  if (!dir.exists(source_files_dir)) {
    return(invisible(FALSE))
  }

  # Destination is in the final docs directory
  dest_dir <- projr_path_get_dir("docs", safe = !output_run)
  dest_files_dir <- file.path(dest_dir, files_dir_name)

  # Copy the _files directory
  .files_check_docs(dest_files_dir)
  .dir_move(
    source_files_dir,
    dest_files_dir,
    clear = !identical(clear_output, "never")
  )

  invisible(TRUE)
}

# copy docs - quarto project
# ------------------

.build_copy_docs_quarto_project <- function(output_run) {
  if (!output_run) {
    # no copying required as we build directly to the
    # temporary location, which is final if
    # not in an output run
    return(invisible(FALSE))
  }

  # Get source directory (temporary build location)
  source_dir <- .dir_get_label_safe_path("docs")

  if (!dir.exists(source_dir)) {
    .cli_info("Quarto output directory not found: {source_dir}")
    return(invisible(FALSE))
  }

  # Get destination directory (final docs location)
  dest_dir <- projr_path_get_dir("docs", safe = !output_run)

  # Copy all contents from source to destination
  .build_move_project_docs(source_dir, dest_dir)

  .cli_info("Copied quarto project output from {source_dir} to {dest_dir}")
  invisible(TRUE)
}

# copy docs - either
# ------------------

.build_frontmatter_get <- function(path) {
  txt_vec <- if (tolower(tools::file_ext(path)) == "ipynb") {
    .notebook_first_cell(jsonlite::read_json(path))
  } else {
    readLines(path, warn = FALSE)
  }
  .build_frontmatter_lines(txt_vec)
}

.build_frontmatter_lines <- function(txt_vec) {
  txt_vec <- gsub("\\s+$", "", txt_vec)
  ind_vec_frontmatter <- which(txt_vec == "---")
  # No frontmatter, or an empty frontmatter block.
  if (
    !1 %in% ind_vec_frontmatter ||
      length(ind_vec_frontmatter) < 2 ||
      ind_vec_frontmatter[2L] == 2L
  ) {
    return(list())
  }
  # frontmatter detected
  txt_vec_frontmatter <- txt_vec[
    seq(ind_vec_frontmatter[1] + 1, ind_vec_frontmatter[2] - 1)
  ]
  yaml::yaml.load(
    paste(txt_vec_frontmatter, collapse = "\n"),
    eval.expr = FALSE
  ) %||%
    list()
}

.build_copy_docs_paths <- function(
  path,
  output_run,
  target = basename(path),
  label = "docs",
  keep = rep(FALSE, length(path)),
  clear_output = "never"
) {
  count <- 0L
  for (i in seq_along(path)) {
    count <- count +
      .build_copy_docs_paths_file(
        path[[i]],
        output_run,
        target[[i]],
        label,
        keep[[i]]
      )
    .build_copy_docs_paths_dir(
      path[[i]],
      output_run,
      target[[i]],
      label,
      keep[[i]],
      clear_output = clear_output
    )
  }
  if (count > 0L) {
    destination <- if (output_run) {
      .dir_get_label_unsafe(label)
    } else {
      .dir_get_label_safe_path(label)
    }
    .cli_info(
      "Collected {count} rendered {ngettext(count, 'document', 'documents')} in {destination}"
    )
  }
  invisible(TRUE)
}

.build_copy_docs_paths_file <- function(
  path,
  output_run,
  target = basename(path),
  label = "docs",
  keep = FALSE
) {
  if (!file.exists(path) || !fs::is_file(path)) {
    return(invisible(FALSE))
  }

  file_to <- projr_path_get(label, target, safe = !output_run)
  .path_assert_length(file_to)
  fs::dir_create(dirname(file_to))
  if (fs::path_abs(path) == fs::path_abs(file_to)) {
    return(invisible(TRUE))
  }

  if (file.exists(file_to)) {
    invisible(file.remove(file_to))
  }

  if (keep) {
    fs::file_copy(path, file_to)
  } else {
    fs::file_move(path, file_to)
  }
  invisible(TRUE)
}

.build_copy_docs_paths_dir <- function(
  path,
  output_run,
  target = basename(path),
  label = "docs",
  keep = FALSE,
  clear_output = "never"
) {
  if (!file.exists(path) || !fs::is_dir(path)) {
    return(invisible(FALSE))
  }

  path_dir_to <- file.path(
    projr_path_get_dir(label, safe = !output_run),
    target
  )
  if (fs::path_abs(path) == fs::path_abs(path_dir_to)) {
    return(invisible(TRUE))
  }

  clear <- !identical(clear_output, "never")
  if (keep) {
    .dir_copy(path, path_dir_to, fn_exc = "CHANGELOG.md", clear = clear)
  } else {
    .dir_move(path, path_dir_to, fn_exc = "CHANGELOG.md", clear = clear)
    .build_copy_docs_paths_rm_dir(path)
  }
  invisible(TRUE)
}

.build_copy_docs_paths_rm_dir <- function(path) {
  for (x in path) {
    if (file.exists(x) && fs::is_dir(x)) {
      invisible(unlink(x, recursive = TRUE))
    }
  }
  invisible(TRUE)
}


.build_move_project_docs <- function(from, to) {
  if (length(.yml_files_get())) {
    entries <- .dir_move_entries(from)
    .files_check_docs(file.path(to, c(entries$files, entries$dirs)))
  }
  .dir_move(from, to)
}
