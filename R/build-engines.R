.build_args_by_engine <- function(engines, args_engine) {
  .assert_class(args_engine, "list", nm = "args_engine")
  if (!length(args_engine) || !length(engines)) {
    return(list())
  }
  selected <- unique(names(engines))
  known <- c(
    "quarto_project",
    "bookdown",
    .standalone_document_engines(),
    "r",
    "python"
  )
  keys <- names(args_engine)
  if (length(selected) == 1L && !any(keys %in% known)) {
    args_engine <- stats::setNames(list(args_engine), selected)
  } else if (
    is.null(keys) ||
      anyDuplicated(keys) ||
      !all(keys %in% known) ||
      !all(vapply(args_engine, is.list, logical(1)))
  ) {
    stop(
      "Supply args_engine as a named list of argument lists, one per engine. ",
      "Selected engines: ",
      paste(selected, collapse = ", "),
      ".",
      call. = FALSE
    )
  }
  args <- args_engine[intersect(selected, names(args_engine))]
  if ("quarto_project" %in% names(args)) {
    args$quarto_project <- .quarto_project_args(args$quarto_project)
  }
  args
}

# A configured Quarto profile applies only when neither args_engine nor
# QUARTO_PROFILE names one; Quarto reads QUARTO_PROFILE itself.
.build_args_quarto_profile <- function(args_by_engine, engines) {
  for (engine in intersect(
    engines,
    c("quarto_project", "quarto_document", "notebook")
  )) {
    profile <- args_by_engine[[engine]][["profile"]]
    source <- "args_engine"
    if (!length(profile) && nzchar(Sys.getenv("QUARTO_PROFILE"))) {
      profile <- Sys.getenv("QUARTO_PROFILE")
      source <- "QUARTO_PROFILE"
    } else if (!length(profile)) {
      config <- .profile_config("quarto")
      profile <- config$profile
      source <- config$source
      if (length(profile)) {
        args_by_engine[[engine]][["profile"]] <- profile
      }
    }
    .cli_debug(
      "Quarto profiles for {engine}: {paste(profile, collapse = ', ')} (from {source})"
    )
  }
  args_by_engine
}

.build_quarto_profiles <- function(engines, args_by_engine) {
  quarto <- intersect(
    engines,
    c("quarto_project", "quarto_document", "notebook")
  )
  profiles <- lapply(quarto, function(engine) {
    args_by_engine[[engine]][["profile"]] %||% .env_profile_get_quarto()
  })
  stats::setNames(profiles, quarto)
}

.build_engines <- function(
  engines,
  version_run_on_list,
  args_by_engine = list(),
  collected = new.env(parent = emptyenv()),
  override = identity
) {
  if (!"quarto_project" %in% names(engines)) {
    engines <- override(engines)
  }
  skipped <- NULL
  docs <- .build_docs_labels(engines)
  groups <- .parallel_groups(engines)
  workers <- if (any(nzchar(groups))) .parallel_settings() else 1L
  finished <- rep(FALSE, length(engines))
  for (index in seq_along(engines)) {
    if (finished[[index]]) {
      next
    }
    if (nzchar(groups[[index]])) {
      members <- which(groups == groups[[index]])
      group_outputs <- tryCatch(
        .parallel_run(
          engines[members],
          workers,
          args_by_engine = args_by_engine,
          collected = collected
        ),
        error = conditionMessage
      )
      if (is.character(group_outputs)) {
        .build_engine_error(group_outputs, version_run_on_list)
      }
      engines[members] <- group_outputs
      names(engines)[members] <- names(group_outputs)
      finished[members] <- TRUE
      next
    }
    engine <- names(engines)[[index]]
    # Earlier scripts may generate chapters or new exclusion matches.
    if (engine == "quarto_project" && !engine %in% names(override(engines))) {
      skipped <- index
      next
    }
    standalone <- engine %in% .standalone_document_engines()
    outputs <- .build_engine(
      scripts = engines[[index]],
      version_run_on_list = version_run_on_list,
      args_engine = args_by_engine[[engine]] %||% list(),
      engine = engine,
      collect_paths = standalone
    )
    if (standalone) {
      # Re-render each occurrence, then copy a shared output or asset only once.
      script <- engines[[index]]
      engines[[index]] <- setdiff(outputs, collected[[script]])
      attr(engines[[index]], "docs") <- docs[[index]]
      collected[[script]] <- union(collected[[script]], outputs)
      names(engines)[[index]] <- "document_output"
    }
  }
  if (length(skipped)) {
    engines <- engines[-skipped]
  }
  invisible(engines)
}

# Route standalone inputs by their source paths. Project renders share one
# output tree, including navigation and assets, and always collect into docs.
.build_docs_labels <- function(engines) {
  labels <- vector("list", length(engines))
  if (!.build_docs_collect()) {
    return(labels)
  }
  labels[names(engines) %in% c("quarto_project", "bookdown")] <- list("docs")
  standalone <- which(names(engines) %in% .standalone_document_engines())
  labels[standalone] <- list("docs")
  if (!length(standalone)) {
    return(labels)
  }

  directories <- .yml_dir_get(NULL)
  dirs <- names(directories)
  dirs <- dirs[.yml_dir_label_class_detect_docs(dirs)]
  scripts <- as.character(fs::path_abs(
    unlist(engines[standalone], use.names = FALSE),
    start = .path_get()
  ))
  patterns <- lapply(directories[dirs], function(directory) {
    unlist(directory[["documents"]], use.names = FALSE)
  })
  routes <- lapply(Filter(length, patterns), .scripts_expand_patterns)
  for (i in seq_along(standalone)) {
    targets <- names(routes)[vapply(
      routes,
      function(x) scripts[[i]] %in% x,
      logical(1)
    )]
    if (length(targets)) {
      labels[[standalone[[i]]]] <- targets
    }
  }
  labels
}

.build_docs_check <- function(
  engines,
  documents = .build_document_sources(engines)
) {
  for (engine in intersect(names(engines), c("typst", "latex", "pandoc"))) {
    .build_native_document_command(engine)
  }
  labels <- unique(unlist(.build_docs_labels(engines), use.names = FALSE))
  for (label in labels) {
    .yml_dir_get_path(label, NULL)
  }
  .dir_check_overlaps(scripts = documents)
  if (!length(labels)) {
    return(invisible(NULL))
  }
  compare <- union(labels, .yml_dir_get_label_docs(NULL))
  paths <- stats::setNames(
    vapply(
      compare,
      function(label) {
        .path_resolve_links(
          projr_path_get_dir(
            label,
            staged = TRUE,
            create = FALSE,
            format = "absolute"
          ),
          allow_broken = TRUE
        )
      },
      character(1L)
    ),
    compare
  )
  for (label in labels) {
    path <- paths[[label]]
    for (other in setdiff(compare, label)) {
      other_path <- paths[[other]]
      if (.path_resolved_overlap(path, other_path)) {
        stop(
          "Documentation staging directory for ",
          label,
          " (",
          path,
          ") overlaps ",
          other,
          " (",
          other_path,
          "). Configure a separate directory.",
          call. = FALSE
        )
      }
    }
  }
  invisible(NULL)
}

.build_quarto_project_sources <- function(profile = NULL) {
  inspected <- tryCatch(
    .build_quarto_project_inspect(profile)$files$input,
    error = function(e) NULL
  )
  if (!is.null(inspected)) {
    return(as.character(inspected))
  }
  .build_quarto_project_files(.build_quarto_project_config(profile))
}

.build_quarto_project_files <- function(yml, missing = NULL) {
  render <- as.character(unlist(yml$project$render, use.names = FALSE))
  if (identical(yml$project$type, "manuscript")) {
    article <- .quarto_reference(yml$manuscript$article) %||%
      if (
        file.exists(.path_get("index.qmd")) ||
          .path_get("index.qmd") %in% missing
      ) {
        "index.qmd"
      } else {
        "index.ipynb"
      }
    if (is.null(yml$manuscript$notebooks)) {
      yml$project$type <- "default"
      inputs <- .build_quarto_project_files(yml, missing)
    } else {
      notebooks <- vapply(
        yml$manuscript$notebooks,
        .quarto_notebook_file,
        ""
      )
      inputs <- if (length(notebooks)) .path_resolve_root(notebooks)
    }
    return(unique(as.character(c(.path_resolve_root(article), inputs))))
  }
  if (identical(yml$project$type, "book")) {
    return(.quarto_book_inputs(yml))
  }
  if (is.null(yml$project$render)) {
    return(.quarto_discover_files(yml, missing = missing))
  }
  if (!length(render)) {
    return(character())
  }
  # Keep discovery lazy so literal file selections skip the project scan.
  .quarto_render_files(
    render,
    .quarto_discover_files(yml, render, missing),
    missing = missing
  )
}

.quarto_discover_files <- function(yml, render = character(), missing = NULL) {
  root <- .path_get()
  directories <- list.dirs(root, recursive = FALSE)
  # Include the proposed chapter in the preview without creating its directory.
  top <- root
  if (!is.null(missing) && dirname(missing) != root) {
    top <- file.path(root, sub("/.*", "", .path_force_rel(missing, root)))
    directories <- union(directories, top)
  }
  # Walk a directory link only when it was explicitly selected.
  explicit <- !startsWith(render, "!") &
    (!grepl("[*?{[]", render) | grepl("^([.]/|/)", render))
  selected <- sub("/.*", "", sub("^([.]/|/)", "", render[explicit]))
  names <- basename(directories)
  skip <- grepl("^[._]|^(renv|env|venv|rsconnect|packrat|node_modules)$", names)
  directories <- directories[
    names %in% selected | !(skip | fs::is_link(directories))
  ]
  # Collection redirects Quarto to staging. The authored output directory
  # is then eligible for discovery and may contain sources we must protect.
  output_dir <- if (.build_docs_collect()) {
    .dir_get_label_staged_path("docs")
  } else {
    yml$project[["output-dir"]]
  }
  if (.is_string(output_dir)) {
    out_resolved <- .path_resolve_links(
      .path_resolve_root(output_dir),
      allow_broken = TRUE
    )
    directories <- directories[
      !vapply(
        directories,
        function(d) {
          .path_within_resolved(
            .path_resolve_links(d, allow_broken = TRUE),
            out_resolved
          )
        },
        logical(1L)
      )
    ]
  }
  # fs does not follow nested directory links, including cycles.
  documents <- function(paths, recursive) {
    as.character(fs::dir_ls(
      paths,
      regexp = paste0("[.](", paste(.quarto_extensions, collapse = "|"), ")$"),
      ignore.case = TRUE,
      type = c("file", "symlink"),
      recurse = recursive
    ))
  }
  candidate <- if (
    !is.null(missing) &&
      (top == root || top %in% directories) &&
      tolower(tools::file_ext(missing)) %in% .quarto_extensions &&
      !grepl("(^|/)[.]", .path_force_rel(missing, root))
  ) {
    missing
  }
  if (!is.null(missing) && !dir.exists(top)) {
    directories <- setdiff(directories, top)
  }
  inputs <- c(documents(root, FALSE), documents(directories, TRUE), candidate)
  if (length(inputs) && .is_string(output_dir)) {
    inputs <- inputs[
      !fs::path_has_parent(inputs, .path_resolve_root(output_dir))
    ]
  }
  # Quarto omits hidden paths and repository guidance during discovery.
  hidden <- grepl("(^|/)_", fs::path_rel(inputs, start = root))
  guidance <- grepl(
    "^README[.][Rrq]?md$|^(AGENTS|CLAUDE)([.]local)?[.]md$|[.]llms[.]md$",
    basename(inputs)
  )
  inputs[!hidden & !guidance]
}

.build_path_excluded <- function(paths, excluded, root = .path_get()) {
  if (!length(paths) || !length(excluded)) {
    return(rep(FALSE, length(paths)))
  }
  canonical <- function(x) {
    normalizePath(
      as.character(fs::path_abs(x, start = root)),
      winslash = "/",
      mustWork = FALSE
    )
  }
  canonical(paths) %in% canonical(excluded)
}

# Markdown and R Markdown can be standalone steps or inputs discovered by
# Quarto. Check after exclusions and again after applying project overrides.
.check_quarto_standalone_inputs <- function(engines, project_docs) {
  if (!"quarto_project" %in% names(engines)) {
    return(invisible(NULL))
  }
  standalone <- unlist(
    engines[names(engines) %in% c("rmd", "pandoc")],
    use.names = FALSE
  )
  if (!length(standalone)) {
    return(invisible(NULL))
  }
  overlap <- standalone[.build_path_excluded(standalone, project_docs)]
  if (length(overlap)) {
    stop(
      if (is.null(engines[["quarto_project"]])) {
        "@quarto-project"
      } else {
        "The Quarto project"
      },
      " already renders ",
      overlap[[1L]],
      ". Remove the duplicate standalone step.",
      call. = FALSE
    )
  }
  invisible(NULL)
}

.build_document_sources <- function(
  engines,
  quarto_profile = NULL,
  inspect_quarto = TRUE
) {
  documents <- as.character(unlist(
    engines[!names(engines) %in% c("r", "python", "quarto_project")],
    use.names = FALSE
  ))
  project_docs <- character()
  if ("quarto_project" %in% names(engines)) {
    scripts <- engines[["quarto_project"]]
    project_docs <- if (
      inspect_quarto &&
        is.null(scripts) &&
        .quarto_inspect_matches_build(quarto_profile)
    ) {
      .build_quarto_project_sources(quarto_profile)
    } else {
      .build_quarto_project_files(.build_quarto_project_config(
        quarto_profile,
        scripts
      ))
    }
  }
  if ("bookdown" %in% names(engines) && is.null(engines[["bookdown"]])) {
    project_docs <- c(
      project_docs,
      unique(unlist(.build_bookdown_sources(), use.names = FALSE))
    )
  }
  if (length(project_docs)) {
    root <- .path_get()
    project_docs <- as.character(fs::path_abs(project_docs, start = root))
    excluded <- .project_excluded_documents(engines)
    if (length(excluded)) {
      project_docs <- project_docs[
        !.build_path_excluded(project_docs, excluded, root)
      ]
    }
    .check_quarto_standalone_inputs(engines, project_docs)
    documents <- c(documents, project_docs)
  }
  documents
}

.build_engines_backup_project <- function(engines) {
  if ("quarto_project" %in% names(engines)) {
    path <- .quarto_root_file()
  } else if ("bookdown" %in% names(engines)) {
    path <- .path_get("_bookdown.yml")
  } else {
    return(function() invisible(NULL))
  }

  originals <- list()
  restore <- function(save = NULL) {
    if (is.null(save)) {
      for (path in names(originals)) {
        if (is.null(originals[[path]])) {
          if (file.exists(path) && !file.remove(.project_write_path(path))) {
            stop("Could not remove generated ", path, call. = FALSE)
          }
        } else {
          writeBin(originals[[path]], .project_write_path(path))
        }
      }
      originals <<- list()
    } else if (!save %in% names(originals)) {
      .project_write_path(save)
      originals[save] <<- list(.config_file_bytes(save))
    }
    invisible(NULL)
  }
  if (file.exists(path) || fs::is_link(path)) {
    restore(save = as.character(fs::path_real(path)))
  }
  restore
}

.build_engines_override_project <- function(
  engines,
  restore = .build_engines_backup_project(engines),
  quarto_profile = NULL
) {
  project <- intersect(names(engines), c("quarto_project", "bookdown"))
  if (!length(project)) {
    return(engines)
  }

  # Check after hooks but before creating the temporary root.
  implicit <- project == "quarto_project" && !.quarto_project_present()
  if (project == "quarto_project") {
    .quarto_override(
      engines[["quarto_project"]],
      restore,
      quarto_profile,
      stage = .build_docs_collect()
    )
  }
  patterns <- attr(engines, "excluded_documents", exact = TRUE)
  if (implicit || length(patterns)) {
    excluded <- .project_excluded_documents(engines) %||% character()
    excluded <- as.character(fs::path_rel(excluded, start = .path_get()))
    render <- if (project == "quarto_project") {
      .build_quarto_exclude(
        excluded,
        restore,
        quarto_profile,
        if (is.null(engines[["quarto_project"]])) patterns,
        implicit = implicit
      )
    } else {
      .build_bookdown_exclude(excluded)
    }
    if (!render) {
      return(engines[names(engines) != project])
    }
  }
  .check_quarto_standalone_inputs(
    engines,
    .build_quarto_project_inspect(quarto_profile)$files$input
  )
  if (project == "bookdown" && .build_docs_collect()) {
    .yml_bd_set_output_dir(.dir_get_label_staged_path("docs"))
  }
  if (!is.null(engines[["bookdown"]])) {
    config <- .yml_bd_get()
    config[["rmd_files"]] <- as.list(engines[["bookdown"]])
    config[["rmd_subdir"]] <- FALSE
    .yml_bd_set(config)
  }
  invisible(engines)
}

.build_quarto_exclude <- function(
  excluded,
  restore,
  profile,
  patterns = NULL,
  implicit = FALSE
) {
  # Ask Quarto which files the project would render, including nested inputs and globs.
  root <- .path_get()
  inspection <- .build_quarto_project_inspect(profile)
  inputs <- inspection$files$input
  inputs <- as.character(fs::path_rel(
    as.character(unlist(inputs, use.names = FALSE)),
    start = root
  ))
  # Quarto recognizes percent notebooks in scripts already owned by projr.
  if (implicit) {
    scripts <- tolower(tools::file_ext(inputs)) %in% c("r", "py")
    excluded <- c(excluded, inputs[scripts])
    patterns <- c(patterns, "!**/*.[rR]", "!**/*.[pP][yY]")
  }
  project <- inspection$config$project
  manuscript <- identical(project$type, "manuscript")
  book <- identical(project$type, "book")
  late <- !book &&
    !manuscript &&
    length(patterns) &&
    length(project[["pre-render"]])
  drop <- .build_path_excluded(inputs, excluded, root)
  if (!any(drop) && !late) {
    return(TRUE)
  }
  if (!late && any(drop) && all(drop)) {
    return(FALSE)
  }
  inputs <- inputs[!drop]

  if (
    manuscript &&
      !.build_path_excluded(
        .quarto_reference(inspection$config$manuscript$article),
        inputs
      )
  ) {
    stop(
      "Quarto manuscripts require their article when notebooks are selected.",
      call. = FALSE
    )
  }
  if (book && !any(startsWith(inputs, "index."))) {
    stop(
      "Quarto books require an index page when other chapters are selected.",
      call. = FALSE
    )
  }
  if (late) {
    # Quarto repeats discovery after its own pre-render commands. Keep
    # positive globs live and anchor projr exclusions at the project root.
    render <- .quarto_late_render(project$render)
    omit <- .scripts_expand_dir_ref(substring(patterns, 2L))
    # Match .scripts_expand_patterns(): an existing filename takes precedence
    # over glob syntax. Keep unmatched patterns live for generated pages.
    paths <- fs::path_abs(path.expand(omit), start = root)
    literal <- file.exists(paths) & !dir.exists(paths)
    omit <- as.character(fs::path_rel(paths, start = root))
    omit[literal] <- .quarto_literal_render(omit[literal])
    render <- c(render, paste0("!./", sub("^[.]/", "", omit)))
  } else {
    render <- .quarto_literal_render(inputs, project$type %||% "default")
  }
  main <- as.character(fs::path_real(.quarto_root_file()))
  # Quarto also reports non-YAML files such as _environment. Only edit
  # the root and the selected profile and metadata layers.
  files <- c(main, names(.quarto_layers(profile)$layers))
  for (path in unique(as.character(fs::path_real(files)))) {
    original <- .quarto_read(path)
    config <- original
    if (path == main) {
      config$project$render <- as.list(render)
    } else if (length(config$project$render)) {
      patterns <- unlist(config$project$render, use.names = FALSE)
      if (
        late ||
          !all(
            startsWith(patterns, "!") |
              fs::path_norm(.quarto_reference(patterns)) %in% inputs
          )
      ) {
        config$project$render <- NULL
      }
    }
    if (manuscript && !is.null(config$manuscript$notebooks)) {
      config$manuscript$notebooks <- .quarto_filter_notebooks(
        config$manuscript$notebooks,
        excluded
      )
    }
    if (book) {
      for (field in c("chapters", "appendices")) {
        if (!is.null(config$book[[field]])) {
          config$book[[field]] <- .build_quarto_filter_chapters(
            config$book[[field]],
            excluded
          )
        }
      }
      for (key in c("book", "website")) {
        footer <- config[[key]][["page-footer"]]
        if (is.list(footer)) {
          for (region in intersect(
            names(footer),
            c("left", "right", "center")
          )) {
            if (is.list(footer[[region]])) {
              config[[key]][["page-footer"]][[
                region
              ]] <- .build_quarto_filter_chapters(
                footer[[region]],
                excluded
              )
            }
          }
        }
      }
      references <- config$book$references
      if (
        !is.null(references) &&
          !length(.build_quarto_filter_chapters(list(references), excluded))
      ) {
        config$book$references <- NULL
      }
    }
    if (!identical(config, original)) {
      if (!fs::path_has_parent(path, fs::path_real(root))) {
        stop(
          "Excluding project documents would change Quarto configuration outside the checkout: ",
          path,
          call. = FALSE
        )
      }
      restore(save = path)
      .quarto_write(config, path)
    }
  }
  remaining <- .build_quarto_project_inspect(profile)$files$input
  rejected <- remaining[.build_path_excluded(remaining, excluded)]
  if (length(rejected)) {
    stop(
      "Quarto would still render an excluded ",
      if (book) "book page: " else "document: ",
      rejected[[1L]],
      call. = FALSE
    )
  }
  TRUE
}

.build_quarto_filter_chapters <- function(chapters, excluded) {
  result <- list()
  for (chapter in chapters) {
    link <- .quarto_chapter_link(chapter)
    drop <- length(link) && .build_path_excluded(link, excluded)
    if (is.list(chapter) && !is.null(chapter$chapters)) {
      chapter$chapters <- .build_quarto_filter_chapters(
        chapter$chapters,
        excluded
      )
      if (!length(chapter$chapters)) {
        if (length(link) && !drop) {
          result <- c(result, list(link))
        }
        next
      }
      # An excluded part introduction does not exclude its children.
      if (drop) {
        result <- c(result, chapter$chapters)
        next
      }
    } else if (drop) {
      next
    }
    result <- c(result, list(chapter))
  }
  result
}

.build_bookdown_sources <- function(config = .yml_bd_get(), missing = NULL) {
  old <- setwd(.path_get())
  on.exit(setwd(old), add = TRUE)
  pattern <- if (isTRUE(config$include_md)) "[.]R?md$" else "[.]Rmd$"
  discover <- function(dirs = ".", recursive = FALSE) {
    files <- list.files(
      dirs,
      pattern,
      recursive = recursive,
      full.names = TRUE,
      ignore.case = TRUE
    )
    if (!is.null(missing) && grepl(pattern, missing, ignore.case = TRUE)) {
      for (dir in dirs) {
        root <- .path_resolve_links(
          fs::path_abs(dir),
          allow_broken = TRUE,
          follow_missing = TRUE
        )
        if (!.path_within_resolved(missing, root)) {
          next
        }
        relative <- fs::path_rel(missing, start = root)
        if (
          !grepl("(^|/)[.]", relative) &&
            (recursive || dirname(relative) == ".")
        ) {
          files <- c(files, file.path(dir, relative))
        }
      }
    }
    fs::path_norm(files)
  }
  chapters <- config$rmd_files %||% discover()
  subdir <- config$rmd_subdir
  # Bookdown adds discovered subdirectory files even when rmd_files is set.
  extra <- if (isTRUE(subdir) || is.character(subdir)) {
    dirs <- if (isTRUE(subdir)) "." else subdir
    files <- discover(dirs, recursive = TRUE)
    files[dirname(files) != "."]
  }
  groups <- if (is.null(names(chapters))) list(chapters) else chapters
  lapply(groups, function(group) {
    files <- as.character(fs::path_norm(unique(c(
      unlist(group, use.names = FALSE),
      extra
    ))))
    files <- files[!startsWith(basename(files), "_")]
    setdiff(files, paste0(config$book_filename %||% "_main", c(".md", ".Rmd")))
  })
}

.build_bookdown_exclude <- function(excluded) {
  config <- .yml_bd_get()
  groups <- .build_bookdown_sources(config)
  if (!any(.build_path_excluded(unlist(groups, use.names = FALSE), excluded))) {
    return(TRUE)
  }
  groups <- lapply(groups, function(group) {
    as.list(group[!.build_path_excluded(group, excluded)])
  })
  if (!any(lengths(groups))) {
    return(FALSE)
  }
  config$rmd_files <- if (is.null(names(groups))) groups[[1L]] else groups
  config$rmd_subdir <- FALSE
  .yml_bd_set(config)
  TRUE
}
