# Virtual groups use a dedicated payload directory only for hashing and sending.
# Scripts and hooks always use the original paths.
.build_files_payload <- function(label) {
  .dir_get_staging("file-groups", label, profile = NULL)
}

.build_files_present <- function(paths) {
  targets <- .files_targets(paths)
  paths[file.exists(targets)]
}

.build_file_groups <- function(class) {
  groups <- .yml_files_get()
  if (class == "raw" && length(groups)) {
    sources <- .yml_build_source_get()
    selected <- .source_by_label(sources)
    for (label in intersect(names(selected), names(groups))) {
      groups[[label]]$paths <- .source_scope(
        sources[[selected[[label]]]],
        label,
        groups[[label]]$paths
      )
    }
  }
  groups
}

# A fetch, hook or script can supply new matches after the initial refresh.
.build_files_refresh_ignores <- function() {
  if (any(grepl("[*?]", .files_paths(.yml_get(NULL)$files)))) {
    .ignore_diryml_git(generated = NULL)
    .ignore_diryml_rbuild(generated = NULL)
  }
}

.build_files_preflight_raw <- function(sources, output_run) {
  pending <- names(.source_by_label(Filter(
    function(source) source$cue != "never",
    sources
  )))
  # Defer warnings until the final check after fetching.
  suppressWarnings(.build_files_check_missing("raw", output_run, pending))
}

.build_files_check_missing <- function(
  class,
  output_run,
  pending = character()
) {
  # A replay reports an absent output as a difference after collection.
  if (class == "output" && isTRUE(.build_user_state$current$replay)) {
    return(invisible(NULL))
  }
  groups <- .build_file_groups(class)
  labels <- names(groups)
  for (label in setdiff(labels[.files_class(labels) == class], pending)) {
    group <- groups[[label]]
    present <- .build_files_present(unname(group$paths))
    missing <- setdiff(group$paths, present)
    for (pattern in names(group$matches)) {
      if (!any(group$matches[[pattern]] %in% present)) {
        missing <- c(missing, pattern)
      }
    }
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
  groups <- .build_file_groups(class)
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

# Hooks can add glob matches. A later stage can still supply missing files.
.files_check_before_clear <- function(stages) {
  if (!length(stages)) {
    return(invisible(NULL))
  }
  output <- .build_files_outputs()
  if (length(output)) {
    for (stage in stages) {
      files <- .stage_files(
        stage$file_patterns,
        stage$id,
        glob = TRUE,
        required = FALSE
      )
      .files_check_stage_outputs(files, output)
    }
  }
  invisible(NULL)
}

.build_native_project_output <- function(engine, options, project = NULL) {
  if (engine == "bookdown") {
    path <- options$output_dir %||% .yml_bd_get_output_dir() %||% "_book"
  } else {
    project <- project %||%
      .build_quarto_project_config(options$profile)$project
    path <- project[["output-dir"]] %||%
      switch(
        project$type %||% "default",
        website = "_site",
        book = "_book",
        manuscript = "_manuscript"
      )
    path <- .quarto_output_override(options) %||% path
  }
  path
}

# A native site or book renderer can replace its entire output directory.
# Validate that target before hooks and again just before handing it over.
.build_native_project_check <- function(
  engine,
  options,
  inputs = character(),
  inspect = FALSE
) {
  if (.build_docs_collect()) {
    return(invisible(NULL))
  }
  # Only execution can inspect the final YAML after overrides and hooks.
  actual <- NULL
  if (inspect && engine == "quarto_project") {
    actual <- .build_quarto_project_inspect(options$profile)
    # A preparation step can change the output target or introduce assets
    # omitted by inspection. Keep later steps, hooks and stage files safe.
    inputs <- c(
      inputs,
      .build_user_state$current$native_inputs,
      .quarto_config_files(options$profile),
      .quarto_inspected_files(actual$files)
    )
  }
  path <- .build_native_project_output(engine, options, actual$config$project)
  if (is.null(path)) {
    return(invisible(NULL))
  }
  .assert_string(path, TRUE)
  target <- .path_resolve_links(.path_resolve_root(path), allow_broken = TRUE)
  if (isTRUE(.build_user_state$current$replay)) {
    .reproduce_check_paths(target)
  }
  .build_check_clear_raw_overlap(target, "native document output")
  .files_check_docs(target, "Native document output", resolve = TRUE)
  protected <- c(
    .path_get(c(".git", ".projr", "renv", "R", "man", "tests")),
    vapply(.yml_dir_get_label_scripts(NULL), .dir_resolve_check_path, ""),
    as.character(fs::path_abs(as.character(inputs), start = .path_get()))
  )
  if (any(vapply(protected, .path_resolved_overlap, TRUE, other = target))) {
    stop(
      "Native document output overlaps protected project files: ",
      target,
      call. = FALSE
    )
  }
  .dir_clear_check(target)
  invisible(NULL)
}

.build_files_preflight <- function(
  engines,
  stages,
  is_dev,
  args,
  readme = FALSE,
  inspect_quarto = TRUE
) {
  if (inherits(engines, "error")) {
    return(invisible(NULL))
  }
  quarto_profile <- if (is.list(args) && is.list(args[["quarto_project"]])) {
    args[["quarto_project"]][["profile"]]
  }
  scripts <- c(
    unlist(engines, use.names = FALSE),
    .build_document_sources(engines, quarto_profile, inspect_quarto),
    if ("quarto_project" %in% names(engines)) {
      .quarto_config_files(quarto_profile)
    },
    unlist(
      lapply(stages, function(stage) c(stage$pre, stage$post)),
      use.names = FALSE
    ),
    unlist(lapply(.hook_phases, .build_hooks_paths, is_dev), use.names = FALSE)
  )
  stage_files <- unlist(
    lapply(stages, `[[`, "files"),
    use.names = FALSE
  )
  protected <- c(scripts, stage_files)
  .dir_check_overlaps(scripts = protected)
  for (engine in intersect(names(engines), c("quarto_project", "bookdown"))) {
    .build_native_project_check(engine, args[[engine]], protected)
  }
  if (readme) {
    .build_readme_render_path(stage_files)
  }
  config <- .config_current()
  replay <- isTRUE(.build_user_state$current$replay)
  if (!replay && !length(config$merged$files)) {
    return(invisible(list(native_inputs = protected)))
  }
  outputs <- character()
  for (i in which(names(engines) %in% .standalone_document_engines())) {
    engine <- names(engines)[[i]]
    for (script in engines[[i]]) {
      options <- args[[engine]] %||% list()
      outputs <- c(
        outputs,
        .build_files_document_paths(script, engine, options)
      )
    }
  }
  if (replay && length(outputs)) {
    .reproduce_check_paths(as.character(fs::path_abs(
      outputs,
      start = .path_get()
    )))
  }
  # A one-off renderer override can reserve paths outside the usual docs folder.
  config$files_excluded <- c(scripts, outputs)
  restore <- .config_scope(config)
  on.exit(restore())
  groups <- .files_check(scripts = scripts, stage_files = stage_files)
  .files_check_docs(outputs, paths = .files_paths(groups))
  invisible(list(excluded = config$files_excluded, native_inputs = protected))
}

.build_files_document_paths <- function(script, engine, options) {
  root <- .path_get()
  outputs <- .build_standalone_document_paths(
    script,
    engine,
    .build_frontmatter_get(script),
    options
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
  c(
    outputs,
    .document_intermediate_paths(c(
      script,
      outputs[!endsWith(outputs, "_files")]
    )),
    paste0(tools::file_path_sans_ext(script), "_cache")
  )
}

.files_check_docs <- function(
  targets,
  producer = "Rendered output",
  paths = .files_paths(.yml_files_get()),
  resolve = FALSE
) {
  if (!length(paths) || !length(targets)) {
    return(invisible(NULL))
  }
  normalize <- function(paths) {
    paths <- fs::path_abs(paths, start = .path_get())
    if (resolve) {
      paths <- vapply(paths, .path_resolve_links, "", allow_broken = TRUE)
    }
    tolower(paths)
  }
  absolute <- normalize(paths)
  for (target in normalize(targets)) {
    conflict <- .path_within(absolute, target) |
      startsWith(target, paste0(absolute, "/"))
    if (any(conflict)) {
      stop(
        producer,
        " conflicts with a declared file: ",
        paths[conflict][[1L]],
        call. = FALSE
      )
    }
  }
  invisible(NULL)
}
