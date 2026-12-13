# Virtual groups use a dedicated payload directory only for hashing and sending.
# Scripts and hooks always use the original paths.
.build_files_payload <- function(label) {
  .dir_get_cache_auto_version("file-groups", label, profile = NULL)
}

.build_files_present <- function(paths) {
  targets <- .files_targets(paths)
  paths[file.exists(targets)]
}

.build_files_check_missing <- function(class, output_run) {
  groups <- .yml_files_get()
  labels <- names(groups)
  for (label in labels[.files_class(labels) == class]) {
    group <- groups[[label]]
    present <- .build_files_present(unname(group$paths))
    missing <- setdiff(group$paths, present)
    policy <- group$missing %||% if (output_run) "error" else "warn"
    if (!length(missing) || policy == "ignore") {
      next
    }
    message <- paste0(label, " is missing: ", paste(missing, collapse = ", "))
    if (policy == "error") {
      stop(message, call. = FALSE)
    }
    warning(message, call. = FALSE)
  }
  invisible(NULL)
}

.build_files_stage <- function(class) {
  groups <- .yml_files_get()
  labels <- names(groups)
  root <- .path_get()
  for (label in labels[.files_class(labels) == class]) {
    files <- .build_files_present(unname(groups[[label]]$paths))
    dest <- .build_files_payload(label)
    .path_check_no_links(dest)
    if (file.exists(dest)) {
      stop("File group staging already exists: ", dest, call. = FALSE)
    }
    .dir_create(dest)
    if (length(files) && !.dir_copy_file(files, root, dest)) {
      stop("Could not stage file group ", label, ".", call. = FALSE)
    }
  }
  invisible(NULL)
}

.build_files_outputs <- function() {
  groups <- .yml_files_get()
  unique(.files_paths(groups[.files_class(names(groups)) == "output"]))
}

.build_files_clear <- function(paths) {
  for (path in paths) {
    target <- .files_targets(path)
    if (file.exists(target) && unlink(target, expand = FALSE) != 0L) {
      stop("Could not clear declared output file: ", path, call. = FALSE)
    }
  }
  invisible(NULL)
}

.build_files_stamps <- function(paths) {
  paths <- .build_files_present(paths)
  if (!length(paths)) {
    return(character())
  }
  targets <- .files_targets(paths)
  stamps <- paste(
    sprintf("%.3f", as.numeric(file.mtime(targets))),
    unname(.hash_file(targets))
  )
  stats::setNames(stamps, paths)
}

.build_files_preflight <- function(engines, stages, is_dev, args) {
  if (!length(.yml_files_get())) {
    return(invisible(NULL))
  }
  if (inherits(engines, "error")) {
    stop(engines)
  }
  scripts <- c(
    unlist(engines, use.names = FALSE),
    unlist(
      lapply(stages, function(stage) c(stage$pre, stage$post)),
      use.names = FALSE
    ),
    unlist(lapply(.hook_phases, .build_hooks_paths, is_dev), use.names = FALSE)
  )
  .files_check(scripts = scripts)
  docs <- .build_docs_labels(engines)
  root <- .path_get()
  for (i in which(names(engines) %in% .standalone_document_engines())) {
    engine <- names(engines)[[i]]
    for (script in engines[[i]]) {
      front <- .build_frontmatter_get(script)
      options <- args[[engine]] %||% list()
      outputs <- switch(
        engine,
        quarto_document = ,
        notebook = .build_copy_docs_quarto_paths_get(front, script, options),
        rmd = unlist(lapply(
          .build_rmd_target_formats(script, options$output_format),
          function(format) {
            stem <- .build_copy_docs_rmd_fn_prefix_get(script)
            .build_copy_docs_rmd_path_get(format, stem)
          }
        )),
        .build_native_document_path(script, engine)
      )
      if (.is_string(options$output_file)) {
        output <- fs::path_abs(
          options$output_file,
          start = fs::path_abs(dirname(script), start = root)
        )
        outputs <- c(outputs, output)
      }
      if (.is_string(options$output_dir)) {
        directory <- fs::path_abs(options$output_dir, start = root)
        outputs <- c(outputs, file.path(directory, basename(outputs)))
      }
      .files_check_docs(fs::path_abs(outputs, start = root))
      if (!is_dev) {
        for (label in docs[[i]]) {
          dir <- .path_resolve_root(.yml_dir_get_path(label, NULL))
          .files_check_docs(file.path(dir, basename(outputs)))
        }
      }
    }
  }
  invisible(NULL)
}

.files_check_docs <- function(targets) {
  paths <- .files_paths(.yml_files_get())
  if (!length(paths) || !length(targets)) {
    return(invisible(NULL))
  }
  paths <- tolower(file.path(.path_get(), paths))
  for (target in tolower(fs::path_abs(targets, start = .path_get()))) {
    if (
      any(.path_within(paths, target) | startsWith(target, paste0(paths, "/")))
    ) {
      stop(
        "Rendered output conflicts with a declared file: ",
        target,
        call. = FALSE
      )
    }
  }
  invisible(NULL)
}
