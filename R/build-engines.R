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
    return(stats::setNames(list(args_engine), selected))
  }
  if (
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
  args_engine[intersect(selected, keys)]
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
  collected = new.env(parent = emptyenv())
) {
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

# Read the fields used for dependency discovery without creating Quarto's cache.
.build_quarto_project_config <- function(profile = NULL) {
  config <- .yml_quarto_get()
  profile <- profile %||% .env_profile_get_quarto()
  # Quarto appends lists and gives the first active profile precedence for scalars.
  profiles <- trimws(unlist(strsplit(profile, ",", fixed = TRUE)))
  for (name in rev(profiles)) {
    if (grepl("[/\\\\]|[[:cntrl:]]", name)) {
      stop(
        "Quarto profile names must be single filename components.",
        call. = FALSE
      )
    }
    paths <- .path_get(paste0("_quarto-", name, c(".yml", ".yaml")))
    paths <- paths[file.exists(paths)]
    if (!length(paths)) {
      next
    }
    layer <- yaml::read_yaml(
      paths[[1L]],
      eval.expr = FALSE,
      readLines.warn = FALSE
    )
    config$project[["output-dir"]] <- layer$project[["output-dir"]] %||%
      config$project[["output-dir"]]
    config$project$type <- layer$project$type %||% config$project$type
    config$project$render <- c(config$project$render, layer$project$render)
    config$book$chapters <- c(config$book$chapters, layer$book$chapters)
    config$book$appendices <- c(config$book$appendices, layer$book$appendices)
    config$engine <- layer$engine %||% config$engine
    config$knitr <- layer$knitr %||% config$knitr
  }
  config
}

.build_quarto_project_files <- function(yml, missing = NULL) {
  render <- as.character(unlist(yml$project$render, use.names = FALSE))
  if (length(render)) {
    defaults <- yml
    defaults$project$render <- NULL
    candidates <- if (any(grepl("**", render, fixed = TRUE))) {
      .build_quarto_project_files(defaults, missing)
    }
    expand <- function(patterns) {
      if (!length(patterns)) {
        return(character())
      }
      as.character(unique(unlist(
        lapply(patterns, function(p) {
          full <- .path_resolve_root(p)
          if (
            file.exists(full) ||
              (!is.null(missing) && .recovery_literal_match(full, missing))
          ) {
            return(full)
          }
          if (grepl("**", p, fixed = TRUE)) {
            rel <- fs::path_rel(candidates, start = .path_get())
            return(candidates[grepl(.source_glob_regex(p), rel)])
          }
          c(
            Sys.glob(full),
            if (!is.null(missing)) .recovery_glob_paths(full, missing)
          )
        }),
        use.names = FALSE
      )))
    }
    inc <- expand(render[!startsWith(render, "!")])
    exc <- expand(sub("^!", "", render[startsWith(render, "!")]))
    return(setdiff(inc, exc))
  }
  book <- c(
    as.character(unlist(yml$book$chapters, use.names = FALSE)),
    as.character(unlist(yml$book$appendices, use.names = FALSE))
  )
  book <- book[grepl("\\.(qmd|rmd|ipynb|md)$", book, ignore.case = TRUE)]
  if (length(book)) {
    return(as.character(.path_resolve_root(book)))
  }
  root <- .path_get()
  directories <- list.dirs(root, full.names = TRUE, recursive = FALSE)
  top <- NULL
  pattern <- "[.](qmd|rmd|ipynb|md)$"
  if (
    !is.null(missing) &&
      dirname(missing) != root &&
      grepl(pattern, missing, ignore.case = TRUE)
  ) {
    relative <- fs::path_rel(missing, root)
    if (!grepl("(^|/)[.]", relative)) {
      top <- file.path(root, fs::path_split(relative)[[1L]][1L])
      directories <- union(directories, top)
    }
  }
  directories <- directories[!grepl("^[._]|^renv$", basename(directories))]
  output_dir <- yml$project[["output-dir"]]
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
  inputs <- c(
    .scripts_get_inc_all_qmd(missing),
    .scripts_get_inc_all_rmd(missing),
    .scripts_get_inc_all_notebooks(missing),
    if (!is.null(top) && top %in% directories) missing,
    list.files(
      directories,
      pattern = pattern,
      ignore.case = TRUE,
      full.names = TRUE,
      recursive = TRUE
    )
  )
  # Quarto skips README documents and underscore-prefixed files by default.
  inputs[!grepl("^(_|README[.][Rrq]?md$)", basename(inputs))]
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

.build_document_sources <- function(
  engines,
  quarto_profile = NULL,
  inspect_quarto = TRUE
) {
  documents <- as.character(unlist(
    engines[!names(engines) %in% c("r", "python")],
    use.names = FALSE
  ))
  project_docs <- character()
  if (
    "quarto_project" %in% names(engines) && is.null(engines[["quarto_project"]])
  ) {
    project_docs <- c(
      project_docs,
      if (inspect_quarto) {
        .build_quarto_project_sources(quarto_profile)
      } else {
        .build_quarto_project_files(.build_quarto_project_config(
          quarto_profile
        ))
      }
    )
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
    excluded <- attr(engines, "excluded_documents", exact = TRUE)
    if (length(excluded)) {
      project_docs <- project_docs[
        !.build_path_excluded(project_docs, excluded, root)
      ]
    }
    documents <- c(documents, project_docs)
  }
  documents
}

.build_engines_backup_project <- function(engines) {
  if ("quarto_project" %in% names(engines)) {
    path <- .path_get("_quarto.yml")
  } else if ("bookdown" %in% names(engines)) {
    path <- .path_get("_bookdown.yml")
  } else {
    return(function() invisible(NULL))
  }

  originals <- list()
  restore <- function(save = NULL) {
    if (is.null(save)) {
      for (path in names(originals)) {
        writeBin(originals[[path]], .project_write_path(path))
      }
      originals <<- list()
    } else if (is.null(originals[[save]])) {
      .project_write_path(save)
      originals[[save]] <<- readBin(save, "raw", n = file.size(save))
    }
    invisible(NULL)
  }
  restore(save = as.character(fs::path_real(path)))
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

  excluded <- attr(engines, "excluded_documents", exact = TRUE)
  if (length(excluded)) {
    excluded <- as.character(fs::path_rel(excluded, start = .path_get()))
    render <- if (project == "quarto_project") {
      .build_quarto_exclude(excluded, restore, quarto_profile)
    } else {
      .build_bookdown_exclude(excluded)
    }
    if (!render) {
      return(engines[names(engines) != project])
    }
  }
  if (.build_docs_collect()) {
    .dir_set_docs_staged(.dir_get_label_staged_path("docs"), "docs")
  }
  if (!is.null(engines[["quarto_project"]])) {
    scripts <- as.list(engines[["quarto_project"]])
    config <- .yml_quarto_get()
    config[["project"]][["render"]] <- scripts
    if (identical(config[["project"]][["type"]], "book")) {
      config[["book"]][["chapters"]] <- scripts
      config[["book"]][["appendices"]] <- NULL
    }
    .yml_quarto_set(config)
  } else if (!is.null(engines[["bookdown"]])) {
    config <- .yml_bd_get()
    config[["rmd_files"]] <- as.list(engines[["bookdown"]])
    config[["rmd_subdir"]] <- FALSE
    .yml_bd_set(config)
  }
  invisible(engines)
}

.build_quarto_exclude <- function(excluded, restore, profile) {
  # Ask Quarto which files the project would render, including nested inputs and globs.
  root <- .path_get()
  inspection <- .build_quarto_project_inspect(profile)
  inputs <- inspection$files$input
  inputs <- as.character(fs::path_rel(
    as.character(unlist(inputs, use.names = FALSE)),
    start = root
  ))
  if (!any(.build_path_excluded(inputs, excluded, root))) {
    return(TRUE)
  }
  inputs <- inputs[!.build_path_excluded(inputs, excluded, root)]
  if (!length(inputs)) {
    return(FALSE)
  }

  book <- identical(inspection$config$project$type, "book")
  if (book && !any(startsWith(inputs, "index."))) {
    stop(
      "Quarto books require an index page when other chapters are selected.",
      call. = FALSE
    )
  }
  main <- as.character(fs::path_real(.path_get("_quarto.yml")))
  # Quarto merges render lists and book chapters across the active YAML files.
  # An excluded chapter in an include or profile can override the root selection.
  files <- inspection$files$config
  for (path in unique(as.character(fs::path_real(files[file.exists(files)])))) {
    original <- yaml::read_yaml(
      path,
      handlers = list(seq = identity),
      eval.expr = FALSE,
      readLines.warn = FALSE
    )
    config <- original
    if (path == main) {
      config$project$render <- as.list(inputs)
    } else if (length(config$project$render)) {
      patterns <- unlist(config$project$render, use.names = FALSE)
      if (
        !all(startsWith(patterns, "!") | fs::path_norm(patterns) %in% inputs)
      ) {
        config$project$render <- NULL
      }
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
      yaml::write_yaml(config, path)
    }
  }
  TRUE
}

.build_quarto_filter_chapters <- function(chapters, excluded) {
  result <- list()
  for (chapter in chapters) {
    if (is.list(chapter)) {
      if (!is.null(chapter$chapters)) {
        chapter$chapters <- .build_quarto_filter_chapters(
          chapter$chapters,
          excluded
        )
        if (!length(chapter$chapters)) {
          # A part with its own file can still render after all its children are excluded.
          if (
            !is.null(chapter$part) &&
              file.exists(chapter$part) &&
              !.build_path_excluded(chapter$part, excluded)
          ) {
            result <- c(result, list(chapter$part))
          }
          next
        }
      }
      # A part may have its own introductory document. Keep its remaining children.
      if (
        !is.null(chapter$part) && .build_path_excluded(chapter$part, excluded)
      ) {
        result <- c(result, chapter$chapters)
        next
      }
      if (
        !is.null(chapter$href) && .build_path_excluded(chapter$href, excluded)
      ) {
        next
      }
    } else if (.build_path_excluded(chapter, excluded)) {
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
